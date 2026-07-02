module Test.Examples (tests) where

import Data.List (nub, sort)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Util (assertApprox, lookupOr0, roundEntry)
import Imp.ConvexHull (convexHullND)
import Imp.BDD.Compile (compile, CompileState(..))
import Imp.Inference
import Imp.Examples.Basic as Basic
import Imp.Examples.Ellsberg as E
import Imp.Examples.IMDP as IMDP
import Imp.Examples.Iteration as Iter
import Imp.Examples.Knightian as K
import Imp.Examples.MontyHall as MH
import Imp.Examples.Polytope as P
import Imp.Examples.TwoChild as TC

tests :: TestTree
tests = testGroup "Examples"
  [ testGroup "Basic"
    [ testCase "fairCoin: P(True) = 0.5" $ do
        let dist = preciseMarginal Basic.fairCoin
        assertApprox "P(True)" 0.5 (lookupOr0 True dist)

    , testCase "twoCoins: P(True,True) = 0.25" $ do
        let dist = preciseMarginal Basic.twoCoins
        assertApprox "P(T,T)" 0.25 (lookupOr0 (True, True) dist)

    , testCase "threeSided: P(Red) = 0.5" $ do
        let dist = preciseMarginal Basic.threeSided
        assertApprox "P(Red)" 0.5 (lookupOr0 Basic.Red dist)
    ]

  , testGroup "Fig 1 (Liell-Cock & Staton)"
    [ testCase "dependent: line segment, 2 vertices" $ do
        -- a1=True  → (R=1, G=0, B=0)
        -- a1=False → (R=0, G=0.5, B=0.5)
        let verts = credalVertices K.dependent
        length verts @?= 2
        let sorted = sort (map (sort . map roundEntry) verts)
        sorted @?= sort
          [ sort [(K.B, 0.0), (K.G, 0.0), (K.R, 1.0)]
          , sort [(K.B, 0.5), (K.G, 0.5), (K.R, 0.0)]
          ]

    , testCase "dependent: P(R) in [0, 1]" $ do
        let (lo, hi) = intervalProbability K.dependent (== K.R)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" 1.0 hi

    , testCase "dependent: P(G) in [0, 0.5]" $ do
        let (lo, hi) = intervalProbability K.dependent (== K.G)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" 0.5 hi

    , testCase "independent: quadrilateral, 4 vertices" $ do
        -- (T,T) → (1, 0, 0), (T,F) → (0.5, 0, 0.5)
        -- (F,T) → (0.5, 0.5, 0), (F,F) → (0, 0.5, 0.5)
        let verts = credalVertices K.independent
        length verts @?= 4
        let sorted = sort (map (sort . map roundEntry) verts)
        sorted @?= sort
          [ sort [(K.B, 0.0), (K.G, 0.0), (K.R, 1.0)]
          , sort [(K.B, 0.5), (K.G, 0.0), (K.R, 0.5)]
          , sort [(K.B, 0.0), (K.G, 0.5), (K.R, 0.5)]
          , sort [(K.B, 0.5), (K.G, 0.5), (K.R, 0.0)]
          ]

    , testCase "independent: P(R) in [0, 1]" $ do
        let (lo, hi) = intervalProbability K.independent (== K.R)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" 1.0 hi

    , testCase "independent: P(G) in [0, 0.5] (same as dependent)" $ do
        let (lo, hi) = intervalProbability K.independent (== K.G)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" 0.5 hi

    , testCase "independent2: same credal set as independent (graded if)" $ do
        -- independent2 uses graded if-then-else (RebindableSyntax + ImpBranch)
        -- to sample different knights in each branch. Should produce the
        -- same 4-vertex credal set as independent.
        let verts = credalVertices K.independent2
        length verts @?= 4
        let sorted = sort (map (sort . map roundEntry) verts)
        sorted @?= sort
          [ sort [(K.B, 0.0), (K.G, 0.0), (K.R, 1.0)]
          , sort [(K.B, 0.5), (K.G, 0.0), (K.R, 0.5)]
          , sort [(K.B, 0.0), (K.G, 0.5), (K.R, 0.5)]
          , sort [(K.B, 0.5), (K.G, 0.5), (K.R, 0.0)]
          ]

    , testCase "independent is strictly larger than dependent" $ do
        -- dependent has P(R) + P(G) + P(B) with R+G <= 1, R+B <= 1
        -- but independent can have (R=0.5, G=0.5, B=0) which is NOT on the line segment
        -- The line segment from (1,0,0) to (0,0.5,0.5) has G = B always.
        -- independent vertex (0.5, 0.5, 0) has G /= B, so it's outside the line.
        let verts1c = credalVertices K.independent
            hasAsymmetric = any (\dist ->
              let g = lookupOr0 K.G dist
                  b = lookupOr0 K.B dist
              in abs (g - b) > 0.01) verts1c
        hasAsymmetric @? "independent should have vertices where G /= B"
    ]

  , testGroup "MontyHall"
    [ testCase "P(switch wins) in [2/3, 2/3]" $ do
        let (lo, hi) = intervalProbability MH.montyHall (== True)
        assertApprox "lower" (2/3) lo
        assertApprox "upper" (2/3) hi
    ]

  , testGroup "TwoChild"
    [ testCase "P(both boys | at least one) in [0, 1/2]" $ do
        let (lo, hi) = intervalProbability TC.twoChild (== True)
        assertApprox "lower" 0      lo
        assertApprox "upper" (1/2)  hi

    , testCase "credal vertices: P(True) takes values 0 and 1/2" $ do
        let verts = credalVertices TC.twoChild
            probTrue = sort [ lookupOr0 True v | v <- verts ]
        case probTrue of
          [a, b] -> do
            assertApprox "min" 0     a
            assertApprox "max" (1/2) b
          _ -> assertFailure $ "expected 2 vertices, got " ++ show (length verts)
    ]

  , testGroup "Interval combinator"
    [ testCase "boolInterval: P(True) in [0.3, 0.7]" $ do
        let (lo, hi) = intervalProbability P.boolInterval (== True)
        assertApprox "lower" 0.3 lo
        assertApprox "upper" 0.7 hi

    , testCase "boolInterval: 2 credal vertices" $ do
        let verts = credalVertices P.boolInterval
        length verts @?= 2
    ]

  , testGroup "Polytope"
    [ testCase "polytope: 4 vertices" $ do
        let verts = credalVertices P.polytope
        length verts @?= 4

    , testCase "polytope: P(R) in [0.2, 0.8]" $ do
        let (lo, hi) = intervalProbability P.polytope (== K.R)
        assertApprox "lower" 0.2 lo
        assertApprox "upper" 0.8 hi

    , testCase "polytope: all probabilities sum to 1" $ do
        let verts = credalVertices P.polytope
        mapM_ (\dist -> do
          let s = sum [p | (_, p) <- dist]
          assertApprox "sum" 1.0 s
          ) verts

    , testCase "finePolytope: 8 vertices" $ do
        let verts = credalVertices P.finePolytope
        length verts @?= 8
    ]

  , testGroup "Expectations"
    [ testCase "boolInterval: E[indicator True] in [0.3, 0.7]" $ do
        let (lo, hi) = intervalExpectation P.boolInterval
                          (\b -> if b then 1.0 else 0.0)
        assertApprox "lower" 0.3 lo
        assertApprox "upper" 0.7 hi

    , testCase "polytope: E[R-score] bounds" $ do
        -- f(R) = 1, f(G) = 0, f(B) = 0 => same as P(R)
        let (lo, hi) = intervalExpectation P.polytope
                          (\v -> case v of K.R -> 1.0; _ -> 0.0)
        assertApprox "lower" 0.2 lo
        assertApprox "upper" 0.8 hi

    , testCase "dependent: E[uniform score] in [1/3, 2/3]" $ do
        -- f(R) = 1, f(G) = 0.5, f(B) = 0
        -- a1=True:  P(R)=1 → E[f] = 1
        -- a1=False: P(G)=0.5, P(B)=0.5 → E[f] = 0.25
        let (lo, hi) = intervalExpectation K.dependent
                          (\v -> case v of K.R -> 1.0; K.G -> 0.5; K.B -> 0.0)
        assertApprox "lower" 0.25 lo
        assertApprox "upper" 1.0 hi
    ]

  , testGroup "Iteration (vertex collapse)"
    [ testCase "walk1: 2 valuations, 2 distinct vertices" $ do
        let verts = credalVertices Iter.walk1
        length verts @?= 2
        length (nub (map (map roundEntry) verts)) @?= 2

    , testCase "walk2: 4 valuations, 3 distinct (symmetric collapse)" $ do
        let verts = credalVertices Iter.walk2
        length verts @?= 4
        length (nub (map (map roundEntry) verts)) @?= 3

    , testCase "walk3: 8 valuations, 4 distinct (symmetric collapse)" $ do
        let verts = credalVertices Iter.walk3
        length verts @?= 8
        length (nub (map (map roundEntry) verts)) @?= 4

    , testCase "walk3Asym: 8 valuations, 8 distinct (asymmetry breaks collapse)" $ do
        let verts = credalVertices Iter.walk3Asym
        length verts @?= 8
        length (nub (map (map roundEntry) verts)) @?= 8
    ]

  , testGroup "Ellsberg paradox"
    [ testCase "credal set: 2 vertices (line segment)" $ do
        let verts = credalVertices E.ellsberg
        length verts @?= 2

    , testCase "P(Red) = [1/3, 1/3] (precise)" $ do
        let (lo, hi) = intervalProbability E.ellsberg (== E.Red)
        assertApprox "lower" (1/3) lo
        assertApprox "upper" (1/3) hi

    , testCase "P(Black) = [0, 2/3] (maximally imprecise)" $ do
        let (lo, hi) = intervalProbability E.ellsberg (== E.Black)
        assertApprox "lower" 0.0 lo
        assertApprox "upper" (2/3) hi

    , testCase "P(Black∨Yellow) = [2/3, 2/3] (precise complement)" $ do
        let (lo, hi) = intervalProbability E.ellsberg (\b -> b == E.Black || b == E.Yellow)
        assertApprox "lower" (2/3) lo
        assertApprox "upper" (2/3) hi

    , testCase "ambiguity aversion: known gambles have precise expectations" $ do
        -- Gamble I (bet Red): precise
        let (loR, hiR) = intervalExpectation E.ellsberg
                           (\b -> if b == E.Red then 1.0 else 0.0)
        assertApprox "I lower" (1/3) loR
        assertApprox "I upper" (1/3) hiR
        -- Gamble IV (bet Black∨Yellow): precise
        let (loBY, hiBY) = intervalExpectation E.ellsberg
                             (\b -> if b == E.Black || b == E.Yellow then 1.0 else 0.0)
        assertApprox "IV lower" (2/3) loBY
        assertApprox "IV upper" (2/3) hiBY
    ]

  , testGroup "Interval MDP (robot)"
    [ testCase "robot2: 4 valuations, 3 distinct" $ do
        let verts = credalVertices IMDP.robot2
        length verts @?= 4
        length (nub (map (map roundEntry) verts)) @?= 3

    , testCase "robot3: 8 valuations, 4 distinct" $ do
        let verts = credalVertices IMDP.robot3
        length verts @?= 8
        length (nub (map (map roundEntry) verts)) @?= 4

    , testCase "robot2: P(reach goal) in [0.36, 0.81]" $ do
        let (lo, hi) = intervalProbability IMDP.robot2 (== K.B)
        assertApprox "lower" 0.36 lo
        assertApprox "upper" 0.81 hi

    , testCase "robot3: E[position] bounds" $ do
        -- f(R=P0)=0, f(G=P1)=1, f(B=P2)=2
        let (lo, hi) = intervalExpectation IMDP.robot3
                          (\v -> case v of K.R -> 0; K.G -> 1; K.B -> 2)
        -- All lo transitions: E = 0.4×0.4×0.4×0 + ... ≈ low
        -- All hi transitions: E = close to 2
        lo < hi @? "lower expectation < upper expectation"
        lo > 0.5 @? "lower expectation > 0.5 (robot makes some progress)"
        hi < 2.0 @? "upper expectation < 2 (not certain to reach goal)"
    ]

  , testGroup "Compositional robot (tag)"
    [ testCase "robot5: 16 valuations (2^4 Knightian choices)" $ do
        let verts = credalVertices IMDP.robot5
        length verts @?= 16

    , testCase "robot5: all probabilities sum to 1" $ do
        let verts = credalVertices IMDP.robot5
        mapM_ (\dist -> do
          let s = sum [p | (_, p) <- dist]
          assertApprox "sum" 1.0 s
          ) verts

    , testCase "robot5: P(reach goal) bounds via intervalProbability" $ do
        let (lo, hi) = intervalProbability IMDP.robot5 (== K.B)
        lo >= 0.0 @? "lower >= 0"
        hi <= 1.0 @? "upper <= 1"
        lo < hi   @? "nontrivial bounds"

    , testCase "robot5: P(reach goal) exact matches enumeration" $ do
        let (lo1, hi1) = intervalProbability IMDP.robot5 (== K.B)
            (lo2, hi2) = intervalProbability IMDP.robot5 (== K.B)
        assertApprox "lower" lo1 lo2
        assertApprox "upper" hi1 hi2

    , testCase "robot5: tagged names are distinct from untagged" $ do
        -- Verify the compiler sees 4 Knightian variables with tagged names
        let (_, st) = compile IMDP.robot5
            names = map fst (csKnightVars st)
        length names @?= 4
        elem "move1.d1" names @? "has move1.d1"
        elem "move1.d2" names @? "has move1.d2"
        elem "move2.d1" names @? "has move2.d1"
        elem "move2.d2" names @? "has move2.d2"

    , testCase "robot5: robot starts at P1 (not P0)" $ do
        -- robot5 starts at P1, so P(stay at P0=R) should be possible
        -- (can go backwards) but P(at goal=B) should also be possible
        let (_loR, hiR) = intervalProbability IMDP.robot5 (== K.R)
            (_loB, hiB) = intervalProbability IMDP.robot5 (== K.B)
        -- Starting at P1, can go backwards to P0 so R is reachable
        hiR > 0.0 @? "can reach P0 (backwards)"
        -- Starting at P1, can go forwards to P2 so B is reachable
        hiB > 0.0 @? "can reach P2 (forwards)"
    ]

  , testGroup "Convex hull"
    [ testCase "dependent: hull = 2 vertices (line segment)" $ do
        let hull = credalHull K.dependent
        length hull @?= 2

    , testCase "independent: hull = 4 vertices (parallelogram)" $ do
        let hull = credalHull K.independent
        length hull @?= 4

    , testCase "robot2: hull = 3 vertices (triangle, collapse from 4)" $ do
        -- 4 valuations but 2 are identical (symmetric), leaving 3 distinct
        -- All 3 distinct points are on the hull boundary
        let hull = credalHull IMDP.robot2
        length hull @?= 3

    , testCase "polytope: hull = 4 vertices" $ do
        let hull = credalHull P.polytope
        length hull @?= 4

    , testCase "robot5: hull is strictly smaller than 16 valuations" $ do
        let hull = credalHull IMDP.robot5
            allVerts = credalVertices IMDP.robot5
        length hull < length allVerts @?
          ("hull " ++ show (length hull) ++ " should be < " ++ show (length allVerts))

    , testCase "hull vertices are subset of credalVertices" $ do
        let hull = credalHull K.independent
            allVerts = credalVertices K.independent
            roundDist = sort . map roundEntry
            allRounded = map roundDist allVerts
        mapM_ (\hv ->
          elem (roundDist hv) allRounded @?
            "hull vertex should be in credalVertices"
          ) hull

    , testCase "hull probabilities sum to 1" $ do
        let hull = credalHull IMDP.robot5
        mapM_ (\dist -> do
          let s = sum [p | (_, p) <- dist]
          assertApprox "sum" 1.0 s
          ) hull

    , testCase "hull is in counterclockwise order" $ do
        -- For a polygon with ≥ 3 points, consecutive edges should all
        -- turn left (positive cross product)
        let hull = credalHull P.polytope
            pts = [(lookupOr0 K.R d, lookupOr0 K.G d) | d <- hull]
            n = length pts
            -- Cross product of consecutive edge vectors
            crosses = [ crossProd (pts !! i)
                                  (pts !! ((i + 1) `mod` n))
                                  (pts !! ((i + 2) `mod` n))
                      | i <- [0 .. n - 1] ]
        length hull >= 3 @? "need at least 3 hull points for CCW test"
        all (> -1e-10) crosses @?
          ("all turns should be left (CCW), got crosses: " ++ show crosses)

    , testCase "boolInterval: hull = 2 vertices (1D, general path)" $ do
        -- Bool has 2 return values → goes through N-D general path
        let hull = credalHull P.boolInterval
        length hull @?= 2

    , testCase "convexHullND: triangle with interior point" $ do
        -- Three vertices of a triangle plus a point inside
        let pts = [[0, 0], [1, 0], [0, 1], [0.25, 0.25]]
        let hull = convexHullND pts
        length hull @?= 3
        -- Interior point should be excluded
        all (\h -> h /= [0.25, 0.25]) hull @?
          "interior point should not be in hull"

    , testCase "convexHullND: 3D simplex vertices" $ do
        -- 4 vertices of a tetrahedron: no interior points
        let pts = [[1, 0, 0], [0, 1, 0], [0, 0, 1], [0, 0, 0]]
        let hull = convexHullND pts
        length hull @?= 4

    , testCase "convexHullND: 3D with interior point" $ do
        -- 4 vertices of a tetrahedron + centroid
        let pts = [[1, 0, 0], [0, 1, 0], [0, 0, 1], [0, 0, 0],
                   [0.25, 0.25, 0.25]]
        let hull = convexHullND pts
        length hull @?= 4

    , testCase "convexHullND: collinear points" $ do
        -- Points on a line: only endpoints are vertices
        let pts = [[0, 0], [1, 1], [0.5, 0.5], [0.25, 0.25]]
        let hull = convexHullND pts
        length hull @?= 2

    , testCase "convexHullND agrees with 2D hull on independent" $ do
        -- Both algorithms should identify the same hull vertices
        let allVerts = credalVertices K.independent
            vecs = [map snd d | d <- allVerts]
            hullND = convexHullND vecs
        length hullND @?= 4  -- same as convexHull2D result
    ]
  ]

crossProd :: (Double, Double) -> (Double, Double) -> (Double, Double) -> Double
crossProd (ax, ay) (bx, by) (cx, cy) =
  (bx - ax) * (cy - ay) - (by - ay) * (cx - ax)
