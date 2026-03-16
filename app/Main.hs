module Main (main) where

import           DiverseBJR
import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet        as IS
import           Data.Maybe         (fromMaybe)

--------------------------------------------------------------------------------
-- Example
--------------------------------------------------------------------------------

-- | Worked example demonstrating DiverseBJR.
--
-- 12 voters, 6 opinions arranged in 3 clusters, select k = 3.
--
-- >        o0 o1 o2 o3 o4 o5
-- > v0      1  1  .  .  .  .
-- > v1      1  1  .  .  .  .
-- > v2      1  1  .  .  .  .
-- > v3      1  .  .  .  .  .
-- > v4      .  .  1  1  .  .
-- > v5      .  .  1  1  .  .
-- > v6      .  .  1  1  .  .
-- > v7      .  .  1  .  .  .
-- > v8      .  .  .  .  1  1
-- > v9      .  .  .  .  1  1
-- > v10     .  .  .  .  1  1
-- > v11     .  .  .  .  1  .
--
-- Three clusters: {v0..v3}->o0,o1 ; {v4..v7}->o2,o3 ; {v8..v11}->o4,o5
-- Within each cluster, the two opinions are ε-neighbors (Jaccard dist = 0.25).
-- DiverseBJR picks one opinion per cluster, marking the near-duplicate
-- ineligible for Stage 2, thus promoting diversity.

exampleApprovals :: [(Int, Int)]
exampleApprovals =
  -- Cluster 1: voters 0-3, opinions 0-1
  [ (0,0), (0,1)
  , (1,0), (1,1)
  , (2,0), (2,1)
  , (3,0)
  -- Cluster 2: voters 4-7, opinions 2-3
  , (4,2), (4,3)
  , (5,2), (5,3)
  , (6,2), (6,3)
  , (7,2)
  -- Cluster 3: voters 8-11, opinions 4-5
  , (8,4), (8,5)
  , (9,4), (9,5)
  , (10,4), (10,5)
  , (11,4)
  ]

main :: IO ()
main = do
  let n   = 12
      m   = 6
      k   = 3
      eps = 0.5

      am   = mkApprovalMatrix n m exampleApprovals
      dist = jaccardDist am

      -- Score function: total approval count (used in Stage 2 fallback)
      score :: ScoreFn
      score o = fromIntegral (totalApproval am o)

      result = diverseBJR am k score eps dist

  putStrLn "DiverseBJR Algorithm"
  putStrLn (replicate 50 '=')
  putStrLn ""

  putStrLn $ "Voters (n):            " ++ show n
  putStrLn $ "Opinions (m):          " ++ show m
  putStrLn $ "Committee size (k):    " ++ show k
  putStrLn $ "Diversity threshold:   " ++ show eps
  putStrLn $ "BJR budgets:           " ++ show (computeBudgets n k)
  putStrLn ""

  putStrLn "Approval counts per opinion:"
  mapM_ (\o -> putStrLn $ "  opinion " ++ show o ++ ": "
                        ++ show (totalApproval am o) ++ " approvals")
        [0 .. m - 1]
  putStrLn ""

  putStrLn "Pairwise Jaccard distances:"
  mapM_ (\i -> mapM_ (\j ->
    if j > i
      then putStrLn $ "  d(" ++ show i ++ "," ++ show j ++ ") = "
                    ++ showF (dist i j)
      else return ()) [0 .. m - 1]) [0 .. m - 1]
  putStrLn ""

  let epsNbrs = computeEpsNeighbors m dist eps
  putStrLn $ "eps-neighbors (eps = " ++ show eps ++ "):"
  mapM_ (\o -> putStrLn $ "  opinion " ++ show o ++ ": "
                        ++ show (IS.toList (fromMaybe IS.empty (IM.lookup o epsNbrs))))
        [0 .. m - 1]
  putStrLn ""

  putStrLn $ "Selected opinions (W): " ++ show result
  putStrLn ""

  -- Show which voters are represented
  putStrLn "Representation check:"
  let selectedSet = IS.fromList result
  mapM_ (\v ->
    let approved = fromMaybe IS.empty (IM.lookup v (voterApproves am))
        represented = not (IS.null (IS.intersection approved selectedSet))
    in putStrLn $ "  voter " ++ show v ++ ": "
               ++ (if represented then "represented" else "UNREPRESENTED")
               ++ " (approves " ++ show (IS.toList approved) ++ ")")
    [0 .. n - 1]

-- | Format a Double to 3 decimal places.
showF :: Double -> String
showF x = show (fromIntegral (round (x * 1000) :: Int) / 1000.0 :: Double)
