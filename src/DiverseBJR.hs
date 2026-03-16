{-# LANGUAGE BangPatterns #-}

-- | Implementation of the DiverseBJR algorithm for Diversity-aware Balanced
-- Justified Representation, following Algorithm 1 from Revel et al.
--
-- The algorithm is a GreedyCC-style two-stage procedure:
--
--   * Stage 1 greedily selects opinions to satisfy BJR budgets, using a
--     diversity criterion (fewest ε-neighbors) only for tie-breaking.
--
--   * Stage 2 fills remaining slots by maximizing a score function @f@ among
--     eligible (non-ineligible) opinions.
--
-- After each selection, ε-neighbors of the chosen opinion are marked
-- ineligible /only if/ a greedy feasibility simulator confirms that the
-- remaining BJR budgets can still be satisfied.
module DiverseBJR
  ( -- * Core algorithm
    diverseBJR

    -- * Types
  , ApprovalMatrix (..)
  , mkApprovalMatrix
  , ScoreFn
  , DistFn

    -- * Built-in distance functions
  , jaccardDist
  , hammingDist

    -- * Utilities
  , totalApproval
  , approvalCount
  , computeBudgets
  , computeEpsNeighbors
  ) where

import           Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IM
import           Data.IntSet        (IntSet)
import qualified Data.IntSet        as IS
import           Data.List          (foldl', maximumBy, minimumBy)
import           Data.Maybe         (fromMaybe)
import           Data.Ord           (Down (..), comparing)

--------------------------------------------------------------------------------
-- Types
--------------------------------------------------------------------------------

-- | Binary approval matrix with dual indexing for efficient row and column
-- access.  Voters and opinions are 0-indexed.
data ApprovalMatrix = ApprovalMatrix
  { numVoters         :: !Int              -- ^ @n@: number of voters
  , numOpinions       :: !Int              -- ^ @m@: number of opinions
  , voterApproves     :: !(IntMap IntSet)  -- ^ voter  -> set of approved opinions
  , opinionApprovedBy :: !(IntMap IntSet)  -- ^ opinion -> set of approving voters
  } deriving (Show)

-- | Score function for Stage 2 selection: @opinion -> score@.
type ScoreFn = Int -> Double

-- | Distance function between two opinions: @opinion_i -> opinion_j -> distance@.
type DistFn = Int -> Int -> Double

--------------------------------------------------------------------------------
-- Construction
--------------------------------------------------------------------------------

-- | Build an 'ApprovalMatrix' from the number of voters @n@, number of
-- opinions @m@, and a list of @(voter, opinion)@ approval pairs.
mkApprovalMatrix :: Int -> Int -> [(Int, Int)] -> ApprovalMatrix
mkApprovalMatrix n m pairs = ApprovalMatrix
  { numVoters         = n
  , numOpinions       = m
  , voterApproves     = foldl' addVoter IM.empty pairs
  , opinionApprovedBy = foldl' addOpinion IM.empty pairs
  }
  where
    addVoter  acc (v, o) = IM.insertWith IS.union v (IS.singleton o) acc
    addOpinion acc (v, o) = IM.insertWith IS.union o (IS.singleton v) acc

--------------------------------------------------------------------------------
-- Approval helpers
--------------------------------------------------------------------------------

-- | The set of voters in @v@ who approve opinion @o@.
approversIn :: ApprovalMatrix -> IntSet -> Int -> IntSet
approversIn am v o =
  IS.intersection v (fromMaybe IS.empty (IM.lookup o (opinionApprovedBy am)))

-- | How many voters in @v@ approve opinion @o@.
approvalCount :: ApprovalMatrix -> IntSet -> Int -> Int
approvalCount am v o = IS.size (approversIn am v o)

-- | Total approval for an opinion across /all/ voters.  Exported so that
-- callers can build score functions from it.
totalApproval :: ApprovalMatrix -> Int -> Int
totalApproval am o = IS.size (fromMaybe IS.empty (IM.lookup o (opinionApprovedBy am)))

--------------------------------------------------------------------------------
-- Distance functions
--------------------------------------------------------------------------------

-- | Jaccard distance between the approval vectors of two opinions.
--
-- @d(i,j) = 1 - |approvers(i) ∩ approvers(j)| / |approvers(i) ∪ approvers(j)|@
jaccardDist :: ApprovalMatrix -> DistFn
jaccardDist am i j
  | unionSz == 0 = 0.0
  | otherwise     = 1.0 - fromIntegral interSz / fromIntegral unionSz
  where
    ai      = fromMaybe IS.empty (IM.lookup i (opinionApprovedBy am))
    aj      = fromMaybe IS.empty (IM.lookup j (opinionApprovedBy am))
    interSz = IS.size (IS.intersection ai aj)
    unionSz = IS.size (IS.union ai aj)

-- | Normalized Hamming distance between approval vectors.
--
-- @d(i,j) = |symmetric_difference| / n@
hammingDist :: ApprovalMatrix -> DistFn
hammingDist am i j
  | n == 0    = 0.0
  | otherwise = fromIntegral symDiff / fromIntegral n
  where
    n       = numVoters am
    ai      = fromMaybe IS.empty (IM.lookup i (opinionApprovedBy am))
    aj      = fromMaybe IS.empty (IM.lookup j (opinionApprovedBy am))
    symDiff = IS.size (IS.union ai aj) - IS.size (IS.intersection ai aj)

--------------------------------------------------------------------------------
-- ε-neighbors
--------------------------------------------------------------------------------

-- | For each opinion, compute the set of opinions within distance @ε@.
computeEpsNeighbors :: Int -> DistFn -> Double -> IntMap IntSet
computeEpsNeighbors m dist eps = IM.fromList
  [ (i, IS.fromList [j | j <- [0 .. m - 1], j /= i, dist i j <= eps])
  | i <- [0 .. m - 1]
  ]

-- | Look up ε-neighbors.
getNeighbors :: IntMap IntSet -> Int -> IntSet
getNeighbors nbrs o = fromMaybe IS.empty (IM.lookup o nbrs)

--------------------------------------------------------------------------------
-- BJR budgets
--------------------------------------------------------------------------------

-- | Compute BJR budgets @[r_1 .. r_k]@ by distributing @n@ across @k@ slots.
--
-- @r_j = ⌊n/k⌋ + 1@ for @j ≤ n mod k@, otherwise @r_j = ⌊n/k⌋@.
computeBudgets :: Int -> Int -> [Int]
computeBudgets _ 0 = []
computeBudgets n k =
  replicate remainder (q + 1) ++ replicate (k - remainder) q
  where
    q         = n `div` k
    remainder = n `mod` k

--------------------------------------------------------------------------------
-- Algorithm 2: Greedy feasibility simulator
--------------------------------------------------------------------------------

-- | Check whether remaining BJR budgets can be greedily satisfied.
--
-- Starting from voter set @v@ and selected set @w@, the simulator attempts to
-- find, for each remaining budget @r@, an eligible opinion (not in @w@ and not
-- in @ineligible@) approved by at least @r@ voters in @v@.  It greedily picks
-- the one with maximum approval, removes the corresponding voters, and
-- continues.
greedyFeasible
  :: ApprovalMatrix
  -> IntSet     -- ^ V: current voter pool
  -> [Int]      -- ^ Remaining budgets @[r_{t+1} .. r_k]@
  -> IntSet     -- ^ W: already-selected opinions
  -> IntSet     -- ^ Proposed ineligible set
  -> Int        -- ^ m: total number of opinions
  -> Bool
greedyFeasible _  _ []     _        _          _ = True
greedyFeasible am v (r:rs) selected ineligible m =
  let allOps     = IS.fromList [0 .. m - 1]
      eligible   = IS.difference (IS.difference allOps selected) ineligible
      candidates = filter (\o -> approvalCount am v o >= r) (IS.toList eligible)
  in case candidates of
    [] -> False
    _  ->
      let p        = pickMaxApproval am v candidates
          voters_p = approversIn am v p
          toRemove = IS.fromList $ take r $ IS.toList voters_p
          v'       = IS.difference v toRemove
      in greedyFeasible am v' rs (IS.insert p selected) ineligible m

-- | Pick the opinion with the highest approval count among voters in @v@.
pickMaxApproval :: ApprovalMatrix -> IntSet -> [Int] -> Int
pickMaxApproval am v =
  fst . maximumBy (comparing snd) . map (\o -> (o, approvalCount am v o))

--------------------------------------------------------------------------------
-- Algorithm 1: DiverseBJR
--------------------------------------------------------------------------------

-- | Run the DiverseBJR algorithm.
--
-- Given:
--
--   * An approval matrix @A@ (@n@ voters × @m@ opinions)
--   * A target committee size @k@
--   * A score function @f@ (used in Stage 2)
--   * A diversity threshold @ε@
--   * A distance function on opinions (computed from @A@)
--
-- Returns a list of @k@ selected opinion indices satisfying (approximately)
-- Balanced Justified Representation with ε-diversity.
diverseBJR
  :: ApprovalMatrix
  -> Int         -- ^ @k@: target set size
  -> ScoreFn     -- ^ @f@: score function for Stage 2
  -> Double      -- ^ @ε@: diversity threshold
  -> DistFn      -- ^ distance function
  -> [Int]       -- ^ Selected opinions @W@
diverseBJR am k scoreFn eps dist =
  go [] allVoters IS.empty IS.empty budgets
  where
    n = numVoters am
    m = numOpinions am

    allVoters   = IS.fromList [0 .. n - 1]
    allOpinions = IS.fromList [0 .. m - 1]

    -- Step 0: precompute ε-neighbors for every opinion
    !epsNeighbors = computeEpsNeighbors m dist eps

    -- Step 0: compute BJR budgets
    budgets = computeBudgets n k

    -- Main loop ---------------------------------------------------------------
    go :: [Int] -> IntSet -> IntSet -> IntSet -> [Int] -> [Int]
    go wList _ _ _ [] = reverse wList
    go wList v w ineligible (r : rs) =
      let -- Unselected opinions
          unselected = IS.difference allOpinions w

          -- Stage 1 candidates: unselected opinions approved by >= r voters
          s1 = filter (\o -> approvalCount am v o >= r) (IS.toList unselected)

          -- Choose opinion p
          p = case s1 of
            -- STAGE 1: pick max approval; break ties by fewest ε-neighbors
            (_ : _) ->
              fst $ minimumBy
                (comparing $ \(o, app) ->
                  (Down app, IS.size (getNeighbors epsNeighbors o)))
                (map (\o -> (o, approvalCount am v o)) s1)

            -- STAGE 2: pick from eligible opinions maximizing score f
            [] ->
              let eligible   = IS.toList (IS.difference unselected ineligible)
                  candidates = if null eligible
                                 then IS.toList unselected  -- fallback
                                 else eligible
              in fst $ maximumBy (comparing snd)
                     $ map (\o -> (o, scoreFn o)) candidates

          -- Add p to W
          w' = IS.insert p w

          -- Remove r_t approving voters from V
          approvers = approversIn am v p
          toRemove  = IS.fromList $ take r $ IS.toList approvers
          v'        = IS.difference v toRemove

          -- Attempt to add ε-neighbors of p to ineligible set, guarded by
          -- Algorithm 2's feasibility check
          neighborsOfP       = getNeighbors epsNeighbors p
          proposedIneligible = IS.union ineligible neighborsOfP
          ineligible'
            | IS.null neighborsOfP = ineligible  -- nothing to add
            | greedyFeasible am v' rs w' proposedIneligible m
                = proposedIneligible
            | otherwise
                = ineligible

      in go (p : wList) v' w' ineligible' rs
