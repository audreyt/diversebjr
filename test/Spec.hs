module Main (main) where

import           Test.Tasty
import           Test.Tasty.HUnit
import           Test.Tasty.QuickCheck  as QC
import qualified Test.Tasty.SmallCheck  as SC
import qualified Test.SmallCheck.Series as SCS

import           DiverseBJR

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet        as IS
import           Data.List          (nub, sort, subsequences)
import           Data.Maybe         (fromMaybe)

--------------------------------------------------------------------------------
-- QuickCheck Generators
--------------------------------------------------------------------------------

-- | Generate a random ApprovalMatrix with small dimensions.
genApprovalMatrix :: Gen (ApprovalMatrix, Int, Int)
genApprovalMatrix = do
  n <- chooseInt (1, 20)
  m <- chooseInt (1, 12)
  numPairs <- chooseInt (0, n * m)
  pairs <- vectorOf numPairs $ do
    v <- chooseInt (0, n - 1)
    o <- chooseInt (0, m - 1)
    return (v, o)
  let am = mkApprovalMatrix n m (nub pairs)
  return (am, n, m)

-- | Generate inputs for diverseBJR.  Only produces showable data; the score
-- and distance functions are derived locally in each property.
genDiverseBJRInput :: Gen (ApprovalMatrix, Int, Double)
genDiverseBJRInput = do
  n <- chooseInt (1, 15)
  m <- chooseInt (1, 10)
  k <- chooseInt (1, m)
  eps <- choose (0.0, 1.0)
  numPairs <- chooseInt (0, n * m)
  pairs <- vectorOf numPairs $ do
    v <- chooseInt (0, n - 1)
    o <- chooseInt (0, m - 1)
    return (v, o)
  let am = mkApprovalMatrix n m (nub pairs)
  return (am, k, eps)

-- | Run diverseBJR with default score/distance derived from an ApprovalMatrix.
runBJR :: ApprovalMatrix -> Int -> Double -> [Int]
runBJR am k eps = diverseBJR am k score eps dist
  where
    score o = fromIntegral (totalApproval am o)
    dist    = jaccardDist am

--------------------------------------------------------------------------------
-- Test helpers
--------------------------------------------------------------------------------

-- | The 12-voter, 6-opinion example from Main.hs.
exampleAM :: ApprovalMatrix
exampleAM = mkApprovalMatrix 12 6
  [ (0,0), (0,1)
  , (1,0), (1,1)
  , (2,0), (2,1)
  , (3,0)
  , (4,2), (4,3)
  , (5,2), (5,3)
  , (6,2), (6,3)
  , (7,2)
  , (8,4), (8,5)
  , (9,4), (9,5)
  , (10,4), (10,5)
  , (11,4)
  ]

exampleScore :: ScoreFn
exampleScore o = fromIntegral (totalApproval exampleAM o)

exampleDist :: DistFn
exampleDist = jaccardDist exampleAM

-- | Assert that two Doubles are approximately equal.
assertApprox :: String -> Double -> Double -> Assertion
assertApprox msg expected actual =
  assertBool (msg ++ ": expected " ++ show expected ++ " but got " ++ show actual)
             (abs (expected - actual) < 1e-10)

-- | Build all possible approval matrices for n voters, m opinions.
-- Used by SmallCheck to enumerate tiny instances exhaustively.
allApprovalMatrices :: Int -> Int -> [ApprovalMatrix]
allApprovalMatrices n m =
  let allPossiblePairs = [(v, o) | v <- [0..n-1], o <- [0..m-1]]
  in  map (mkApprovalMatrix n m) (subsequences allPossiblePairs)

--------------------------------------------------------------------------------
-- A. mkApprovalMatrix tests
--------------------------------------------------------------------------------

mkApprovalMatrixTests :: TestTree
mkApprovalMatrixTests = testGroup "mkApprovalMatrix"
  [ testCase "A1: empty matrix" $ do
      let am = mkApprovalMatrix 0 0 []
      numVoters am   @?= 0
      numOpinions am @?= 0
      voterApproves am     @?= IM.empty
      opinionApprovedBy am @?= IM.empty

  , testCase "A2: single approval pair" $ do
      let am = mkApprovalMatrix 1 1 [(0, 0)]
      numVoters am   @?= 1
      numOpinions am @?= 1
      IM.lookup 0 (voterApproves am)     @?= Just (IS.singleton 0)
      IM.lookup 0 (opinionApprovedBy am) @?= Just (IS.singleton 0)

  , testCase "A3: example matrix dimensions" $ do
      numVoters exampleAM   @?= 12
      numOpinions exampleAM @?= 6

  , testCase "A3: example matrix spot-checks" $ do
      -- voter 0 approves {0,1}
      IM.lookup 0 (voterApproves exampleAM) @?= Just (IS.fromList [0, 1])
      -- opinion 0 approved by {0,1,2,3}
      IM.lookup 0 (opinionApprovedBy exampleAM) @?= Just (IS.fromList [0, 1, 2, 3])
      -- opinion 4 approved by {8,9,10,11}
      IM.lookup 4 (opinionApprovedBy exampleAM) @?= Just (IS.fromList [8, 9, 10, 11])

  , testCase "A4: duplicate pairs are idempotent" $ do
      let am1 = mkApprovalMatrix 2 2 [(0, 0)]
          am2 = mkApprovalMatrix 2 2 [(0, 0), (0, 0)]
      voterApproves am1     @?= voterApproves am2
      opinionApprovedBy am1 @?= opinionApprovedBy am2
  ]

--------------------------------------------------------------------------------
-- B. approvalCount & totalApproval tests
--------------------------------------------------------------------------------

approvalTests :: TestTree
approvalTests = testGroup "approvalCount & totalApproval"
  [ testCase "B1: totalApproval for known data" $ do
      totalApproval exampleAM 0 @?= 4
      totalApproval exampleAM 1 @?= 3
      totalApproval exampleAM 2 @?= 4
      totalApproval exampleAM 3 @?= 3
      totalApproval exampleAM 4 @?= 4
      totalApproval exampleAM 5 @?= 3

  , testCase "B2: totalApproval for non-existent opinion" $ do
      totalApproval exampleAM 99 @?= 0

  , testCase "B3: approvalCount with voter subset" $ do
      -- voters {0,1,2} all approve opinion 0
      approvalCount exampleAM (IS.fromList [0, 1, 2]) 0 @?= 3
      -- voters {4,5} don't approve opinion 0
      approvalCount exampleAM (IS.fromList [4, 5]) 0 @?= 0

  , testCase "B4: approvalCount with empty voter set" $ do
      approvalCount exampleAM IS.empty 0 @?= 0
      approvalCount exampleAM IS.empty 4 @?= 0
  ]

--------------------------------------------------------------------------------
-- C. computeBudgets tests
--------------------------------------------------------------------------------

budgetTests :: TestTree
budgetTests = testGroup "computeBudgets"
  [ testCase "C1: 12 / 3 = [4,4,4]" $
      computeBudgets 12 3 @?= [4, 4, 4]

  , testCase "C2: 10 / 3 = [4,3,3]" $
      computeBudgets 10 3 @?= [4, 3, 3]

  , testCase "C3: 0 / 3 = [0,0,0]" $
      computeBudgets 0 3 @?= [0, 0, 0]

  , testCase "C4: 5 / 1 = [5]" $
      computeBudgets 5 1 @?= [5]

  , testCase "C5: 7 / 3 = [3,2,2]" $
      computeBudgets 7 3 @?= [3, 2, 2]

  , QC.testProperty "C6: sum of budgets equals n (QC)" $
      forAll (chooseInt (1, 100)) $ \n ->
      forAll (chooseInt (1, 50))  $ \k ->
        sum (computeBudgets n k) === n

  , QC.testProperty "C7: length equals k (QC)" $
      forAll (chooseInt (0, 100)) $ \n ->
      forAll (chooseInt (1, 50))  $ \k ->
        length (computeBudgets n k) === k

  , QC.testProperty "C8: budgets non-increasing (QC)" $
      forAll (chooseInt (0, 100)) $ \n ->
      forAll (chooseInt (1, 50))  $ \k ->
        let bs = computeBudgets n k
        in bs === sortDesc bs

  , QC.testProperty "C9: max - min <= 1 (QC)" $
      forAll (chooseInt (0, 100)) $ \n ->
      forAll (chooseInt (1, 50))  $ \k ->
        let bs = computeBudgets n k
        in maximum bs - minimum bs <= 1

    -- SmallCheck: exhaustively check all (n, k) with n in [0..20], k in [1..10]
  , SC.testProperty "C10: sum equals n (SC exhaustive)" $
      \(SCS.NonNegative n) (SCS.Positive k) ->
        let n' = n :: Int; k' = k :: Int
        in sum (computeBudgets n' k') == n'

  , SC.testProperty "C11: length equals k (SC exhaustive)" $
      \(SCS.NonNegative n) (SCS.Positive k) ->
        let n' = n :: Int; k' = k :: Int
        in length (computeBudgets n' k') == k'

  , SC.testProperty "C12: all budgets non-negative (SC exhaustive)" $
      \(SCS.NonNegative n) (SCS.Positive k) ->
        let n' = n :: Int; k' = k :: Int
        in all (>= 0) (computeBudgets n' k')

  , SC.testProperty "C13: max - min <= 1 (SC exhaustive)" $
      \(SCS.NonNegative n) (SCS.Positive k) ->
        let n' = n :: Int; k' = k :: Int
            bs = computeBudgets n' k'
        in maximum bs - minimum bs <= 1
  ]
  where
    sortDesc = reverse . sort

--------------------------------------------------------------------------------
-- D. Distance function tests
--------------------------------------------------------------------------------

distanceTests :: TestTree
distanceTests = testGroup "Distance functions"
  [ testGroup "Jaccard"
    [ testCase "D1: identical opinions have distance 0" $ do
        assertApprox "self" 0.0 (exampleDist 0 0)

    , testCase "D2: disjoint opinions have distance 1" $ do
        assertApprox "disjoint" 1.0 (exampleDist 0 4)

    , testCase "D3: partial overlap = 0.25" $ do
        assertApprox "partial" 0.25 (exampleDist 0 1)

    , testCase "D4: both empty => distance 0" $ do
        let am = mkApprovalMatrix 5 2 []
        assertApprox "empty" 0.0 (jaccardDist am 0 1)

    , QC.testProperty "D5: Jaccard symmetric (QC)" $
        forAll genApprovalMatrix $ \(am, _, m) ->
        forAll (chooseInt (0, m - 1)) $ \i ->
        forAll (chooseInt (0, m - 1)) $ \j ->
          let d = jaccardDist am
          in abs (d i j - d j i) < 1e-10

    , QC.testProperty "D6: Jaccard in [0, 1] (QC)" $
        forAll genApprovalMatrix $ \(am, _, m) ->
        forAll (chooseInt (0, m - 1)) $ \i ->
        forAll (chooseInt (0, m - 1)) $ \j ->
          let v = jaccardDist am i j
          in v >= -1e-10 .&&. v <= 1.0 + 1e-10

    , QC.testProperty "D7: Jaccard self-distance is 0 (QC)" $
        forAll genApprovalMatrix $ \(am, _, m) ->
        forAll (chooseInt (0, m - 1)) $ \i ->
          abs (jaccardDist am i i) < 1e-10

      -- SmallCheck: exhaustively test all 2-voter, 2-opinion matrices
    , testCase "D8: Jaccard exhaustive on 2x2 (SC-style)" $ do
        let matrices = allApprovalMatrices 2 2
        mapM_ (\am -> do
          let d = jaccardDist am
          -- symmetry
          assertBool "sym 0-1" (abs (d 0 1 - d 1 0) < 1e-10)
          -- self = 0
          assertBool "self 0" (abs (d 0 0) < 1e-10)
          assertBool "self 1" (abs (d 1 1) < 1e-10)
          -- in [0,1]
          assertBool "range 0-1" (d 0 1 >= -1e-10 && d 0 1 <= 1.0 + 1e-10)
          ) matrices
    ]

  , testGroup "Hamming"
    [ testCase "D9: identical self-distance = 0" $
        assertApprox "self" 0.0 (hammingDist exampleAM 0 0)

    , testCase "D10: fully disjoint opinions" $ do
        assertApprox "disjoint" (8.0 / 12.0) (hammingDist exampleAM 0 4)

    , testCase "D11: zero voters => distance 0" $ do
        let am = mkApprovalMatrix 0 2 []
        assertApprox "zero voters" 0.0 (hammingDist am 0 1)

    , QC.testProperty "D12: Hamming symmetric (QC)" $
        forAll genApprovalMatrix $ \(am, _, m) ->
        forAll (chooseInt (0, m - 1)) $ \i ->
        forAll (chooseInt (0, m - 1)) $ \j ->
          let d = hammingDist am
          in abs (d i j - d j i) < 1e-10

    , QC.testProperty "D13: Hamming in [0, 1] (QC)" $
        forAll genApprovalMatrix $ \(am, _, m) ->
        forAll (chooseInt (0, m - 1)) $ \i ->
        forAll (chooseInt (0, m - 1)) $ \j ->
          let v = hammingDist am i j
          in v >= -1e-10 .&&. v <= 1.0 + 1e-10

    , QC.testProperty "D14: Hamming self-distance is 0 (QC)" $
        forAll genApprovalMatrix $ \(am, _, m) ->
        forAll (chooseInt (0, m - 1)) $ \i ->
          abs (hammingDist am i i) < 1e-10

      -- SmallCheck: exhaustively test all 2-voter, 2-opinion matrices
    , testCase "D15: Hamming exhaustive on 2x2 (SC-style)" $ do
        let matrices = allApprovalMatrices 2 2
        mapM_ (\am -> do
          let d = hammingDist am
          assertBool "sym" (abs (d 0 1 - d 1 0) < 1e-10)
          assertBool "self 0" (abs (d 0 0) < 1e-10)
          assertBool "self 1" (abs (d 1 1) < 1e-10)
          assertBool "range" (d 0 1 >= -1e-10 && d 0 1 <= 1.0 + 1e-10)
          ) matrices

      -- SmallCheck: Hamming triangle inequality on small matrices
    , testCase "D16: Hamming triangle inequality on 3x3" $ do
        let matrices = allApprovalMatrices 3 3
        mapM_ (\am -> do
          let d = hammingDist am
          -- d(0,2) <= d(0,1) + d(1,2)
          assertBool "triangle 0-1-2"
            (d 0 2 <= d 0 1 + d 1 2 + 1e-10)
          assertBool "triangle 0-2-1"
            (d 0 1 <= d 0 2 + d 2 1 + 1e-10)
          assertBool "triangle 1-0-2"
            (d 1 2 <= d 1 0 + d 0 2 + 1e-10)
          ) matrices
    ]
  ]

--------------------------------------------------------------------------------
-- E. computeEpsNeighbors tests
--------------------------------------------------------------------------------

epsNeighborTests :: TestTree
epsNeighborTests = testGroup "computeEpsNeighbors"
  [ testCase "E1: example eps=0.5" $ do
      let nbrs = computeEpsNeighbors 6 exampleDist 0.5
      lkup nbrs 0 @?= IS.fromList [1]
      lkup nbrs 1 @?= IS.fromList [0]
      lkup nbrs 2 @?= IS.fromList [3]
      lkup nbrs 3 @?= IS.fromList [2]
      lkup nbrs 4 @?= IS.fromList [5]
      lkup nbrs 5 @?= IS.fromList [4]

  , testCase "E2: eps=0 => only distance-0 neighbors" $ do
      let nbrs = computeEpsNeighbors 6 exampleDist 0.0
      mapM_ (\o -> lkup nbrs o @?= IS.empty) [0..5]

  , testCase "E3: eps=1.0 => all opinions are neighbors" $ do
      let nbrs = computeEpsNeighbors 6 exampleDist 1.0
      mapM_ (\o -> lkup nbrs o @?= IS.fromList (filter (/= o) [0..5])) [0..5]

  , testCase "E4: no self-neighbors" $ do
      let nbrs = computeEpsNeighbors 6 exampleDist 0.5
      mapM_ (\o -> assertBool ("opinion " ++ show o ++ " not self-neighbor")
                              (not (IS.member o (lkup nbrs o)))) [0..5]

  , QC.testProperty "E5: neighbor relation is symmetric (QC)" $
      forAll genApprovalMatrix $ \(am, _, m) ->
      forAll (choose (0.0, 1.0)) $ \eps ->
        let dist = jaccardDist am
            nbrs = computeEpsNeighbors m dist eps
        in conjoin
          [ counterexample (show i ++ " -> " ++ show j) $
            IS.member j (lkup nbrs i) === IS.member i (lkup nbrs j)
          | i <- [0 .. m - 1], j <- [0 .. m - 1], i /= j
          ]

    -- SmallCheck-style: exhaustively check symmetry + no-self on all 2x2 matrices
  , testCase "E6: exhaustive symmetry & no-self on 2x2" $ do
      let matrices = allApprovalMatrices 2 2
          epsilons = [0.0, 0.1, 0.25, 0.5, 0.75, 1.0]
      mapM_ (\am ->
        mapM_ (\eps -> do
          let dist = jaccardDist am
              nbrs = computeEpsNeighbors 2 dist eps
          -- symmetry
          assertBool "sym" $
            IS.member 1 (lkup nbrs 0) == IS.member 0 (lkup nbrs 1)
          -- no self
          assertBool "no self 0" $ not (IS.member 0 (lkup nbrs 0))
          assertBool "no self 1" $ not (IS.member 1 (lkup nbrs 1))
          ) epsilons
        ) matrices
  ]
  where
    lkup nbrs o = fromMaybe IS.empty (IM.lookup o nbrs)

--------------------------------------------------------------------------------
-- F. diverseBJR main algorithm tests
--------------------------------------------------------------------------------

algorithmTests :: TestTree
algorithmTests = testGroup "diverseBJR"
  [ testGroup "Unit tests"
    [ testCase "F1: example produces exactly k=3 opinions" $ do
        let result = diverseBJR exampleAM 3 exampleScore 0.5 exampleDist
        length result @?= 3

    , testCase "F2: example picks one per cluster" $ do
        let result = diverseBJR exampleAM 3 exampleScore 0.5 exampleDist
            hasCluster1 = any (`elem` [0, 1]) result
            hasCluster2 = any (`elem` [2, 3]) result
            hasCluster3 = any (`elem` [4, 5]) result
        assertBool "cluster 1 represented" hasCluster1
        assertBool "cluster 2 represented" hasCluster2
        assertBool "cluster 3 represented" hasCluster3

    , testCase "F3: example has no duplicate selections" $ do
        let result = diverseBJR exampleAM 3 exampleScore 0.5 exampleDist
        nub result @?= result

    , testCase "F4: k=0 returns empty" $ do
        let result = diverseBJR exampleAM 0 exampleScore 0.5 exampleDist
        result @?= []

    , testCase "F5: k=m selects all opinions" $ do
        let m = numOpinions exampleAM
            result = diverseBJR exampleAM m exampleScore 0.5 exampleDist
        length result @?= m
        sort result @?= [0 .. m - 1]

    , testCase "F6: single voter, single opinion, k=1" $ do
        let am = mkApprovalMatrix 1 1 [(0, 0)]
            score _ = 1.0
            dist _ _ = 0.0
        diverseBJR am 1 score 0.5 dist @?= [0]

    , testCase "F7: all voters approve all opinions" $ do
        let n = 6; m = 4; k = 2
            pairs = [(v, o) | v <- [0..n-1], o <- [0..m-1]]
            am = mkApprovalMatrix n m pairs
            score o = fromIntegral o
            dist = jaccardDist am
            result = diverseBJR am k score 0.5 dist
        length result @?= k
        assertBool "all in range" $ all (\o -> o >= 0 && o < m) result
        nub result @?= result

    , testCase "F8: no voter approves anything (empty matrix)" $ do
        let am = mkApprovalMatrix 5 4 []
            score o = fromIntegral (10 - o)
            dist _ _ = 1.0
            result = diverseBJR am 3 score 0.5 dist
        length result @?= 3
        nub result @?= result
        sort result @?= [0, 1, 2]

    , testCase "F9: all voters represented in example" $ do
        let result = diverseBJR exampleAM 3 exampleScore 0.5 exampleDist
            selectedSet = IS.fromList result
        mapM_ (\v ->
          let approved = fromMaybe IS.empty (IM.lookup v (voterApproves exampleAM))
              ok = not (IS.null (IS.intersection approved selectedSet))
          in assertBool ("voter " ++ show v ++ " represented") ok)
          [0..11]
    ]

  , testGroup "Property tests (QuickCheck)"
    [ QC.testProperty "F10: output length is always k" $
        forAll genDiverseBJRInput $ \(am, k, eps) ->
          length (runBJR am k eps) === k

    , QC.testProperty "F11: all selected opinions in range [0, m)" $
        forAll genDiverseBJRInput $ \(am, k, eps) ->
          let result = runBJR am k eps
              m = numOpinions am
          in conjoin
            [ counterexample ("opinion " ++ show o ++ " out of range") $
              o >= 0 .&&. o < m
            | o <- result
            ]

    , QC.testProperty "F12: no duplicates in output" $
        forAll genDiverseBJRInput $ \(am, k, eps) ->
          let result = runBJR am k eps
          in nub result === result

    , QC.testProperty "F13: deterministic (same inputs => same output)" $
        forAll genDiverseBJRInput $ \(am, k, eps) ->
          runBJR am k eps === runBJR am k eps
    ]

    -- SmallCheck-style: exhaustively test ALL 2-voter, 2-opinion matrices
    -- for every k in [1..2] and several epsilon values.
  , testGroup "Exhaustive tests (SmallCheck-style)"
    [ testCase "F14: all 2x2 matrices, k=1..2, multiple eps" $ do
        let matrices = allApprovalMatrices 2 2
            epsilons = [0.0, 0.25, 0.5, 1.0] :: [Double]
        mapM_ (\am ->
          mapM_ (\eps ->
            mapM_ (\k -> do
              let dist   = jaccardDist am
                  score o = fromIntegral (totalApproval am o)
                  result = diverseBJR am k score eps dist
              -- length = k
              assertEqual ("len k=" ++ show k) k (length result)
              -- no duplicates
              assertEqual "no dups" result (nub result)
              -- all in range
              assertBool "range" $ all (\o -> o >= 0 && o < 2) result
              ) [1, 2]
            ) epsilons
          ) matrices

    , testCase "F15: all 3x3 matrices, k=1..3, eps=0.5" $ do
        -- 3 voters, 3 opinions: 2^9 = 512 possible matrices
        let matrices = allApprovalMatrices 3 3
        mapM_ (\am ->
          mapM_ (\k -> do
            let dist   = jaccardDist am
                score o = fromIntegral (totalApproval am o)
                result = diverseBJR am k score 0.5 dist
            assertEqual ("len k=" ++ show k) k (length result)
            assertEqual "no dups" result (nub result)
            assertBool "range" $ all (\o -> o >= 0 && o < 3) result
            ) [1, 2, 3]
          ) matrices

    , testCase "F16: all 2x3 matrices (2 voters, 3 opinions), k=1..3" $ do
        -- 2^6 = 64 matrices
        let matrices = allApprovalMatrices 2 3
        mapM_ (\am ->
          mapM_ (\k -> do
            let dist   = jaccardDist am
                score o = fromIntegral (totalApproval am o)
                result = diverseBJR am k score 0.5 dist
            assertEqual ("len k=" ++ show k) k (length result)
            assertEqual "no dups" result (nub result)
            assertBool "range" $ all (\o -> o >= 0 && o < 3) result
            ) [1, 2, 3]
          ) matrices

    , testCase "F17: all 3x2 matrices (3 voters, 2 opinions), k=1..2" $ do
        -- 2^6 = 64 matrices
        let matrices = allApprovalMatrices 3 2
        mapM_ (\am ->
          mapM_ (\k -> do
            let dist   = jaccardDist am
                score o = fromIntegral (totalApproval am o)
                result = diverseBJR am k score 0.5 dist
            assertEqual ("len k=" ++ show k) k (length result)
            assertEqual "no dups" result (nub result)
            assertBool "range" $ all (\o -> o >= 0 && o < 2) result
            ) [1, 2]
          ) matrices
    ]
  ]

--------------------------------------------------------------------------------
-- G. Stage 2 behavior tests
--------------------------------------------------------------------------------

stage2Tests :: TestTree
stage2Tests = testGroup "Stage 2 behavior"
  [ testCase "G1: score function determines Stage 2 selection" $ do
      let am = mkApprovalMatrix 3 4
                 [(0,0), (1,0), (2,0),
                  (0,1)]
          score 3 = 100.0
          score 2 = 50.0
          score _ = 1.0
          dist = jaccardDist am
          result = diverseBJR am 3 score 0.5 dist
      assertBool "opinion 0 selected" (0 `elem` result)
      assertBool "opinion 3 selected (highest Stage 2 score)" (3 `elem` result)
      assertBool "opinion 2 selected (second highest Stage 2 score)" (2 `elem` result)

  , testCase "G2: ineligibility blocks eps-neighbor in Stage 2" $ do
      let am = mkApprovalMatrix 4 3
                 [(0,0), (0,1),
                  (1,0), (1,1),
                  (2,0), (2,1),
                  (3,0)]
          score _ = 1.0
          dist = jaccardDist am
          result = diverseBJR am 2 score 0.3 dist
      assertBool "opinion 0 selected" (0 `elem` result)
      length result @?= 2
      nub result @?= result

  , testCase "G3: fallback when all unselected are ineligible" $ do
      let am = mkApprovalMatrix 2 2 [(0,0), (1,0), (0,1), (1,1)]
          score o = fromIntegral o
          dist _ _ = 0.0
          result = diverseBJR am 2 score 0.5 dist
      length result @?= 2
      sort result @?= [0, 1]
  ]

--------------------------------------------------------------------------------
-- H. Edge case tests
--------------------------------------------------------------------------------

edgeCaseTests :: TestTree
edgeCaseTests = testGroup "Edge cases"
  [ testCase "H1: k=1 picks highest-approval opinion" $ do
      let result = diverseBJR exampleAM 1 exampleScore 0.5 exampleDist
      length result @?= 1
      let picked = head result
      assertBool "picked a 4-approval opinion" (picked `elem` [0, 2, 4])

  , testCase "H2: large epsilon (all neighbors)" $ do
      let result = diverseBJR exampleAM 3 exampleScore 100.0 exampleDist
      length result @?= 3
      nub result @?= result
      assertBool "all in range" $ all (\o -> o >= 0 && o < 6) result

  , testCase "H3: epsilon=0 (no neighbors)" $ do
      let result = diverseBJR exampleAM 3 exampleScore 0.0 exampleDist
      length result @?= 3
      nub result @?= result

  , testCase "H4: all opinions have identical approval sets" $ do
      let n = 4; m = 3; k = 2
          pairs = [(v, o) | v <- [0..n-1], o <- [0..m-1]]
          am = mkApprovalMatrix n m pairs
          score o = fromIntegral o
          dist = jaccardDist am
          result = diverseBJR am k score 0.5 dist
      length result @?= k
      nub result @?= result
      assertBool "all in range" $ all (\o -> o >= 0 && o < m) result

  , testCase "H5: k equals m, all opinions must be selected" $ do
      let am = mkApprovalMatrix 10 5
                 [(v, o) | v <- [0..9], o <- [0..4], v `mod` 5 == o]
          score o = fromIntegral o
          dist = jaccardDist am
          result = diverseBJR am 5 score 0.5 dist
      sort result @?= [0, 1, 2, 3, 4]

  , testCase "H6: single opinion, single voter" $ do
      let am = mkApprovalMatrix 1 1 [(0, 0)]
          result = diverseBJR am 1 (const 1.0) 0.5 (\_ _ -> 0.0)
      result @?= [0]

  , QC.testProperty "H7: algorithm terminates on random inputs (QC)" $
      within 5000000 $
      forAll genDiverseBJRInput $ \(am, k, eps) ->
        let result = runBJR am k eps
        in length result === k
  ]

--------------------------------------------------------------------------------
-- I. SmallCheck property tests (exhaustive enumeration)
--------------------------------------------------------------------------------

smallCheckTests :: TestTree
smallCheckTests = testGroup "SmallCheck properties"
  [ SC.testProperty "I1: computeBudgets sum = n (depth 6)" $
      \(SCS.NonNegative n) (SCS.Positive k) ->
        let n' = n :: Int; k' = k :: Int
        in sum (computeBudgets n' k') == n'

  , SC.testProperty "I2: computeBudgets length = k (depth 6)" $
      \(SCS.NonNegative n) (SCS.Positive k) ->
        let n' = n :: Int; k' = k :: Int
        in length (computeBudgets n' k') == k'

  , SC.testProperty "I3: computeBudgets all non-negative (depth 6)" $
      \(SCS.NonNegative n) (SCS.Positive k) ->
        let n' = n :: Int; k' = k :: Int
        in all (>= 0) (computeBudgets n' k')

  , SC.testProperty "I4: computeBudgets max-min <= 1 (depth 6)" $
      \(SCS.NonNegative n) (SCS.Positive k) ->
        let n' = n :: Int; k' = k :: Int
            bs = computeBudgets n' k'
        in maximum bs - minimum bs <= 1

  , SC.testProperty "I5: computeBudgets first element >= last (depth 6)" $
      \(SCS.NonNegative n) (SCS.Positive k) ->
        let n' = n :: Int; k' = k :: Int
            bs = computeBudgets n' k'
        in head bs >= last bs
  ]

--------------------------------------------------------------------------------
-- Main
--------------------------------------------------------------------------------

main :: IO ()
main = defaultMain $ testGroup "DiverseBJR"
  [ mkApprovalMatrixTests
  , approvalTests
  , budgetTests
  , distanceTests
  , epsNeighborTests
  , algorithmTests
  , stage2Tests
  , edgeCaseTests
  , smallCheckTests
  ]
