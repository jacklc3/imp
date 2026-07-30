module Main where

import Data.List (nub)
import qualified Data.Map.Strict as Map

import qualified Data.IntMap.Strict as IntMap

import Imp.BDD (VarLabel(..))
import Imp.DSL (Imp)
import Imp.BDD.Compile (compile)
import Imp.BDD.WMC (Weight(..))
import Imp.Inference (credalVertices, intervalProbability, intervalExpectation)
import Imp.Examples.Ellsberg as E
import Imp.Examples.IMDP as IMDP
import Imp.Examples.Iteration as Iter
import Imp.Examples.Knightian as K
import Imp.Examples.Polytope as P
import Viz

main :: IO ()
main = do
  let verts1b = credalVertices K.dependent
      verts1c = credalVertices K.independent
      vertsPoly = credalVertices P.polytope

      ---------------------------------------------------------------
      -- Simplex 1: Original examples (dependent, independent, polytope)
      ---------------------------------------------------------------
      simplex1 = simplexSVG ("R", "G", "B")
        [ CredalLayer "polytope (interval)" "#2E7D32" (map (toBary3 (P.Red, P.Green, P.Blue)) vertsPoly)
        , CredalLayer "independent (quadrilateral)" "#1565C0" (map (toBary3 (K.Red, K.Green, K.Blue)) verts1c)
        , CredalLayer "dependent (line segment)"  "#C62828" (map (toBary3 (K.Red, K.Green, K.Blue)) verts1b)
        ]

      -- Expectations demo
      (eLo, eHi) = intervalExpectation P.polytope
                      (\v -> case v of P.Red -> 1.0; P.Green -> 0.5; P.Blue -> 0.0)

      ---------------------------------------------------------------
      -- Simplex 2: Iteration (walk1, walk2, walk3)
      ---------------------------------------------------------------
      vertsW1 = credalVertices Iter.walk1
      vertsW2 = credalVertices Iter.walk2
      vertsW3 = credalVertices Iter.walk3

      simplex2 = simplexSVG ("0 (R)", "1 (G)", "\x2265 2 (B)")
        [ CredalLayer ("walk3: 8\x2192" ++ show (nDistinct vertsW3) ++ " distinct") "#6A1B9A" (map (toBary3 (0, 1, 2) . capAt2) vertsW3)
        , CredalLayer ("walk2: 4\x2192" ++ show (nDistinct vertsW2) ++ " distinct") "#1565C0" (map (toBary3 (0, 1, 2) . capAt2) vertsW2)
        , CredalLayer ("walk1: 2\x21922 distinct") "#C62828" (map (toBary3 (0, 1, 2) . capAt2) vertsW1)
        ]

      ---------------------------------------------------------------
      -- Simplex 3: Asymmetric iteration (interior points)
      ---------------------------------------------------------------
      vertsW3A = credalVertices Iter.walk3Asym
      simplex3 = simplexSVG ("0 (R)", "1 (G)", "\x2265 2 (B)")
        [ CredalLayer ("walk3Asym: " ++ show (length vertsW3A) ++ " vertices, "
                        ++ show (nDistinct vertsW3A) ++ " distinct")
                      "#E65100" (map (toBary3 (0, 1, 2) . capAt2) vertsW3A)
        ]

      ---------------------------------------------------------------
      -- Simplex 4: Ellsberg paradox
      ---------------------------------------------------------------
      vertsEll = credalVertices E.ellsberg
      simplex4 = simplexSVG ("Red", "Black", "Yellow")
        [ CredalLayer "ellsberg (line segment)" "#1565C0" (map (toBary3 (E.Red, E.Green, E.Blue)) vertsEll)
        ]

      ---------------------------------------------------------------
      -- Simplex 5: Interval MDP (robot)
      ---------------------------------------------------------------
      vertsR2 = credalVertices IMDP.robot2
      vertsR3 = credalVertices IMDP.robot3
      simplex5 = simplexSVG ("Start (0)", "Mid (1)", "Goal (2)")
        [ CredalLayer ("robot3: " ++ show (nDistinct vertsR3) ++ " distinct") "#2E7D32" (map (toBary3 (P0, P1, P2)) vertsR3)
        , CredalLayer ("robot2: " ++ show (nDistinct vertsR2) ++ " distinct") "#C62828" (map (toBary3 (P0, P1, P2)) vertsR2)
        ]

      ---------------------------------------------------------------
      -- Ellsberg gamble analysis
      ---------------------------------------------------------------
      (loR, hiR)   = intervalExpectation E.ellsberg (\b -> if b == E.Red then 1 else 0)
      (loB, hiB)   = intervalExpectation E.ellsberg (\b -> if b == E.Green then 1 else 0)
      (loRY, hiRY) = intervalExpectation E.ellsberg (\b -> if b == E.Red || b == E.Blue then 1 else 0)
      (loBY, hiBY) = intervalExpectation E.ellsberg (\b -> if b == E.Green || b == E.Blue then 1 else 0)

      ---------------------------------------------------------------
      -- Robot expectation analysis
      ---------------------------------------------------------------
      (loGoal2, hiGoal2) = intervalProbability IMDP.robot2 (== P2)
      (loGoal3, hiGoal3) = intervalProbability IMDP.robot3 (== P2)

      ---------------------------------------------------------------
      -- Build page
      ---------------------------------------------------------------
      page = htmlPage simplex1
        [ VizEntry
            "dependent — 1 Knightian choice (line segment)"
            src1b
            (mkBddSVG K.dependent)
        , VizEntry
            "independent — 2 Knightian choices (quadrilateral)"
            src1c
            (mkBddSVG K.independent)
        , VizEntry
            "polytope — composed intervals"
            (srcPoly ++ expectNote eLo eHi)
            (mkBddSVG P.polytope)
        ]
        [ iterSection simplex2 simplex3
        , ellsbergSection simplex4 (loR,hiR) (loB,hiB) (loRY,hiRY) (loBY,hiBY)
        , imdpSection simplex5 (loGoal2,hiGoal2) (loGoal3,hiGoal3)
        , apiSection
        ]

  writeFile "index.html" page
  putStrLn "Wrote index.html — open in a browser."

---------------------------------------------------------------
-- Extra page sections
---------------------------------------------------------------

iterSection :: String -> String -> String
iterSection simplexSym simplexAsym = unlines
  [ ""
  , "<h2>Iteration &mdash; building up Knightian choices</h2>"
  , "<p class=\"legend\">Random walk: at each step, move right with P &isin; [0.3, 0.7]."
  , "  Positions: 0 &rarr; R, 1 &rarr; G, &ge;2 &rarr; B."
  , "  Each iteration adds a fresh Knightian name to the grade."
  , "  <code>intervalMap</code> is the graded <code>mapM</code>: it traverses"
  , "  a type-level list of names, giving each an independent interval choice.</p>"
  , "<div class=\"row\">"
  , "<div class=\"card\">"
  , "  <h3>Symmetric intervals &mdash; vertex collapse</h3>"
  , "  <p class=\"legend\">With identical intervals, swapping valuations (hi,lo) &harr; (lo,hi)"
  , "    gives the same distribution. 2<sup>n</sup> valuations &rarr; (n+1) distinct vertices.</p>"
  , simplexSym
  , "  <pre class=\"src\">" ++ srcWalk ++ "</pre>"
  , "</div>"
  , "<div class=\"card\">"
  , "  <h3>Asymmetric intervals &mdash; no collapse</h3>"
  , "  <p class=\"legend\">Different interval widths break the symmetry."
  , "    All 8 valuations give distinct distributions."
  , "    Dots inside the shaded polygon are interior to the convex hull.</p>"
  , simplexAsym
  , "  <pre class=\"src\">" ++ srcWalkAsym ++ "</pre>"
  , "</div>"
  , "</div>"
  ]

ellsbergSection :: String -> (Double,Double) -> (Double,Double) -> (Double,Double) -> (Double,Double) -> String
ellsbergSection simplexSvg (loR,hiR) (loB,hiB) (loRY,hiRY) (loBY,hiBY) = unlines
  [ ""
  , "<h2>Textbook: Ellsberg paradox (1961)</h2>"
  , "<p class=\"legend\">Urn with 90 balls: 30 Red (known), 60 Black or Yellow (unknown split)."
  , "  P(Red) = &frac13; is precise; P(Black) + P(Yellow) = &frac23; is precise;"
  , "  but individually P(Black) &isin; [0, &frac23;] and P(Yellow) &isin; [0, &frac23;].</p>"
  , "<div class=\"row\">"
  , "<div class=\"card\">"
  , "  <h3>Credal set on the simplex</h3>"
  , simplexSvg
  , "  <pre class=\"src\">" ++ srcEllsberg ++ "</pre>"
  , "</div>"
  , "<div class=\"card\">"
  , "  <h3>Gamble analysis</h3>"
  , "  <p class=\"legend\">Lower/upper expectations of the four Ellsberg gambles."
  , "    People prefer gambles with <em>precise</em> expectations (ambiguity aversion).</p>"
  , "  <table class=\"api\">"
  , "    <tr><th>Gamble</th><th>Bet on</th><th>E[win]</th><th>Precise?</th></tr>"
  , "    <tr><td>I</td><td>Red</td><td>[" ++ showRound3 loR ++ ", " ++ showRound3 hiR ++ "]</td><td><strong>Yes</strong></td></tr>"
  , "    <tr><td>II</td><td>Black</td><td>[" ++ showRound3 loB ++ ", " ++ showRound3 hiB ++ "]</td><td>No</td></tr>"
  , "    <tr><td>III</td><td>Red &or; Yellow</td><td>[" ++ showRound3 loRY ++ ", " ++ showRound3 hiRY ++ "]</td><td>No</td></tr>"
  , "    <tr><td>IV</td><td>Black &or; Yellow</td><td>[" ++ showRound3 loBY ++ ", " ++ showRound3 hiBY ++ "]</td><td><strong>Yes</strong></td></tr>"
  , "  </table>"
  , "  <p class=\"legend\">Preferring I over II <em>and</em> IV over III is inconsistent"
  , "    with any single prior, but consistent with the credal set.</p>"
  , "</div>"
  , "</div>"
  ]

imdpSection :: String -> (Double,Double) -> (Double,Double) -> String
imdpSection simplexSvg (lo2,hi2) (lo3,hi3) = unlines
  [ ""
  , "<h2>Interval MDP &mdash; robot navigation</h2>"
  , "<p class=\"legend\">Robot at position 0 on {0, 1, 2}. At each step, moves right"
  , "  with P &isin; [0.6, 0.9]. Position 2 is absorbing (goal).</p>"
  , "<div class=\"row\">"
  , "<div class=\"card\">"
  , "  <h3>Credal sets (2 and 3 steps)</h3>"
  , simplexSvg
  , "  <pre class=\"src\">" ++ srcRobot ++ "</pre>"
  , "</div>"
  , "<div class=\"card\">"
  , "  <h3>Reachability analysis</h3>"
  , "  <p class=\"legend\">Lower/upper probability of reaching the goal (position 2).</p>"
  , "  <table class=\"api\">"
  , "    <tr><th>Steps</th><th>P(reach goal)</th><th>Knightian choices</th></tr>"
  , "    <tr><td>2</td><td>[" ++ showRound3 lo2 ++ ", " ++ showRound3 hi2 ++ "]</td><td>t\x2081, t\x2082</td></tr>"
  , "    <tr><td>3</td><td>[" ++ showRound3 lo3 ++ ", " ++ showRound3 hi3 ++ "]</td><td>t\x2081, t\x2082, t\x2083</td></tr>"
  , "  </table>"
  , "  <p class=\"legend\">Symmetric intervals cause vertex collapse:"
  , "    with identical step intervals, (hi,lo) and (lo,hi) give the same distribution.</p>"
  , "</div>"
  , "</div>"
  ]

expectNote :: Double -> Double -> String
expectNote lo hi =
  "\n" ++ cm "-- Lower/upper expectation of" ++ "\n"
  ++ cm ("-- f(R)=1, f(G)=0.5, f(B)=0:") ++ "\n"
  ++ cm ("-- E[f] \x2208 [" ++ showRound3 lo ++ ", " ++ showRound3 hi ++ "]")

apiSection :: String
apiSection = unlines
  [ ""
  , "<h2>Core API</h2>"
  , "<h3 style=\"color:#555; font-size:1rem;\">Imp.DSL &mdash; Graded monad DSL</h3>"
  , "<p class=\"legend\">Programs have type <code>Imp (g :: [Symbol]) a</code> where"
  , "  <code>g</code> is a type-level list of Knightian choice names (the grade)."
  , "  Use <code>{-# LANGUAGE QualifiedDo #-}</code> with <code>import qualified Imp.DSL as Imp</code>"
  , "  for ergonomic do-notation with the graded bind.</p>"
  , "<table class=\"api\">"
  , "  <tr><th>Function</th><th>Type</th><th>Description</th></tr>"
  , apiRow "flip" "Double &rarr; Imp '[] Bool"
      "Bernoulli coin with probability <em>p</em> of True. No Knightian uncertainty (grade = [])."
  , apiRow "knight" "Imp '[n] Bool"
      "Named Knightian (adversarial) binary choice. Usage: <code>knight @\"x\"</code>. Grade = [n]."
  , apiRow "interval" "Double &rarr; Double &rarr; Imp '[n] Bool"
      "Interval probability: <code>P(True) &isin; [lo, hi]</code>. Defined as <code>knight</code> choosing the Bernoulli parameter. Usage: <code>interval @\"n\" lo hi</code>."
  , apiRow "mapName" "(&forall; n. KnownSymbol n &rArr; Imp '[n] a) &rarr; Imp names [a]"
      "Graded <code>mapM</code>: traverse a type-level list of names, applying a single-name computation to each. Usage: <code>mapName @'[\"x\",\"y\"] knight</code>."
  , apiRow "intervalMap" "Double &rarr; Double &rarr; Imp names [Bool]"
      "Convenience: <code>intervalMap lo hi = mapName (interval lo hi)</code>."
  , apiRow "observe" "Bool &rarr; Imp '[] ()"
      "Condition on a Boolean predicate being True."
  , apiRow "return" "a &rarr; Imp '[] a"
      "Graded monad return (grade = empty)."
  , apiRow "(&gt;&gt;=)" "Imp g\x2081 a &rarr; (a &rarr; Imp g\x2082 b) &rarr; Imp (g\x2081++g\x2082) b"
      "Graded monad bind. Grades compose via disjoint union."
  , "</table>"
  , ""
  , "<h3 style=\"color:#555; font-size:1rem;\">Imp.Inference &mdash; BDD-based inference</h3>"
  , "<p class=\"legend\">Compile <code>Imp</code> programs to BDDs, then compute exact marginals,"
  , "  interval-valued probabilities, lower/upper expectations, or credal set vertices.</p>"
  , "<table class=\"api\">"
  , "  <tr><th>Function</th><th>Type</th><th>Description</th></tr>"
  , apiRow "preciseMarginal" "Imp '[] a &rarr; Map a Double"
      "Exact marginal distribution. Requires empty grade (no Knightian choices)."
  , apiRow "intervalProbability" "Imp g a &rarr; (a &rarr; Bool) &rarr; (Double, Double)"
      "Lower and upper probability of an event. Enumerates 2<sup>|g|</sup> Knightian valuations."
  , apiRow "intervalExpectation" "Imp g a &rarr; (a &rarr; Double) &rarr; (Double, Double)"
      "Lower and upper expectation of a real-valued function <em>f</em>. The function can take any real values, not just [0,1]."
  , apiRow "marginal" "Imp g a &rarr; Map a (Double, Double)"
      "Per-value probability bounds: each value with its lower and upper probability."
  , apiRow "credalVertices" "Imp g a &rarr; [Map a Double]"
      "Extreme points of the credal set: one distribution per Knightian valuation."
  , apiRow "compile" "Imp g a &rarr; Compiled a"
      "Compile to one event BDD per return value plus the BDD manager. Exposes everything needed for custom analysis."
  , "</table>"
  ]

apiRow :: String -> String -> String -> String
apiRow name sig desc =
  "  <tr><td><code>" ++ name ++ "</code></td>"
  ++ "<td><code>" ++ sig ++ "</code></td>"
  ++ "<td>" ++ desc ++ "</td></tr>"

showRound3 :: Double -> String
showRound3 x = show (fromIntegral (round (x * 1000) :: Int) / 1000 :: Double)

-- | Compile to one event BDD per value, render as SVG.
mkBddSVG :: (Ord a, Show a) => Imp g a -> String
mkBddSVG prog =
  let (mgr, weights, knights, events) = compile prog
      knightName = IntMap.fromList [ (i, name) | (name, i) <- Map.toList knights ]
      names = Map.fromList $
        [ (VarLabel k, knightName IntMap.! i) | (k, Knight i) <- IntMap.toList weights ] ++
        [ (VarLabel k, "flip") | (k, Prob _) <- IntMap.toList weights ]
  in bddSVG mgr names [ (show v, bdd) | (v, bdd) <- Map.toList events ]

-- | Project a distribution onto barycentric coordinates for the
--   three given outcomes (missing outcomes get probability 0).
toBary3 :: Ord a => (a, a, a) -> Map.Map a Double -> (Double, Double, Double)
toBary3 (k1, k2, k3) dist =
  ( Map.findWithDefault 0 k1 dist
  , Map.findWithDefault 0 k2 dist
  , Map.findWithDefault 0 k3 dist )

-- | Merge all walk positions >= 2 so the distribution fits a 2-simplex.
capAt2 :: Map.Map Int Double -> Map.Map Int Double
capAt2 = Map.mapKeysWith (+) (min 2)

-- | Round a distribution's probabilities to 3 decimal places for comparison.
roundDist :: Map.Map a Double -> Map.Map a Double
roundDist = fmap (\v -> fromIntegral (round (v * 1000) :: Int) / 1000)

-- | Number of distinct distributions, up to rounding.
nDistinct :: Ord a => [Map.Map a Double] -> Int
nDistinct = length . nub . map roundDist

--------------------------------------------------------------
-- Syntax-highlighted source snippets (Catppuccin Mocha theme)
--------------------------------------------------------------

-- Helpers for HTML spans
kw, ty, str, num, op, cm :: String -> String
kw  = spanC "kw"
ty  = spanC "ty"
str = spanC "str"
num = spanC "num"
op  = spanC "op"
cm  = spanC "cm"

-- | Wrap text in a @<span>@ with the given CSS class.
spanC :: String -> String -> String
spanC cls s = "<span class=\"" ++ cls ++ "\">" ++ s ++ "</span>"

-- NOTE: keep these snippets in sync with the definitions in Imp.Examples.*
src1b :: String
src1b = unlines
  [ cm "-- Figure 1(b): one Knightian choice, one Bernoulli"
  , ty "dependent" ++ " " ++ op "::" ++ " " ++ ty "Imp" ++ " '[" ++ str "\"a1\"" ++ "] " ++ ty "Three"
  , ty "dependent" ++ " " ++ op "=" ++ " Imp." ++ kw "do"
  , "  x " ++ op "&lt;-" ++ " knight " ++ str "@\"a1\""
  , "  z " ++ op "&lt;-" ++ " flip " ++ num "0.5"
  , "  Imp.return " ++ op "$"
  , "    " ++ kw "if" ++ " z " ++ kw "then" ++ " (" ++ kw "if" ++ " x " ++ kw "then" ++ " R " ++ kw "else" ++ " G)"
  , "         " ++ kw "else" ++ " (" ++ kw "if" ++ " x " ++ kw "then" ++ " R " ++ kw "else" ++ " B)"
  ]

srcPoly :: String
srcPoly = unlines
  [ cm "-- Composed intervals \x2192 convex polytope"
  , ty "polytope" ++ " " ++ op "::" ++ " " ++ ty "Imp" ++ " '[" ++ str "\"p\"" ++ ", " ++ str "\"q\"" ++ "] " ++ ty "Three"
  , ty "polytope" ++ " " ++ op "=" ++ " Imp." ++ kw "do"
  , "  p " ++ op "&lt;-" ++ " interval " ++ str "@\"p\"" ++ " " ++ num "0.2" ++ " " ++ num "0.8"
  , "  q " ++ op "&lt;-" ++ " interval " ++ str "@\"q\"" ++ " " ++ num "0.3" ++ " " ++ num "0.7"
  , "  Imp.return " ++ op "$"
  , "    " ++ kw "if" ++ " p " ++ kw "then" ++ " R"
  , "         " ++ kw "else" ++ " (" ++ kw "if" ++ " q " ++ kw "then" ++ " G " ++ kw "else" ++ " B)"
  ]

src1c :: String
src1c = unlines
  [ cm "-- Figure 1(c): two independent Knightian choices"
  , ty "independent" ++ " " ++ op "::" ++ " " ++ ty "Imp" ++ " '[" ++ str "\"a1\"" ++ ", " ++ str "\"a2\"" ++ "] " ++ ty "Three"
  , ty "independent" ++ " " ++ op "=" ++ " Imp." ++ kw "do"
  , "  x " ++ op "&lt;-" ++ " knight " ++ str "@\"a1\""
  , "  y " ++ op "&lt;-" ++ " knight " ++ str "@\"a2\""
  , "  z " ++ op "&lt;-" ++ " flip " ++ num "0.5"
  , "  Imp.return " ++ op "$"
  , "    " ++ kw "if" ++ " z " ++ kw "then" ++ " (" ++ kw "if" ++ " x " ++ kw "then" ++ " R " ++ kw "else" ++ " G)"
  , "         " ++ kw "else" ++ " (" ++ kw "if" ++ " y " ++ kw "then" ++ " R " ++ kw "else" ++ " B)"
  ]

srcWalk :: String
srcWalk = unlines
  [ cm "-- mapName: graded mapM over type-level names"
  , cm "-- intervalMap lo hi = mapName (interval lo hi)"
  , ty "walk3" ++ " " ++ op "::" ++ " " ++ ty "Imp" ++ " '[" ++ str "\"s1\"" ++ "," ++ str "\"s2\"" ++ "," ++ str "\"s3\"" ++ "] " ++ ty "Three"
  , ty "walk3" ++ " " ++ op "=" ++ " Imp." ++ kw "do"
  , "  steps " ++ op "&lt;-" ++ " intervalMap " ++ str "@'[\"s1\",\"s2\",\"s3\"]" ++ " " ++ num "0.3" ++ " " ++ num "0.7"
  , "  Imp.return (countToThree steps)"
  ]

srcWalkAsym :: String
srcWalkAsym = unlines
  [ cm "-- Asymmetric: different interval widths"
  , ty "walk3Asym" ++ " " ++ op "::" ++ " " ++ ty "Imp" ++ " '[" ++ str "\"s1\"" ++ "," ++ str "\"s2\"" ++ "," ++ str "\"s3\"" ++ "] " ++ ty "Three"
  , ty "walk3Asym" ++ " " ++ op "=" ++ " Imp." ++ kw "do"
  , "  s1 " ++ op "&lt;-" ++ " interval " ++ str "@\"s1\"" ++ " " ++ num "0.1" ++ " " ++ num "0.9"
  , "  s2 " ++ op "&lt;-" ++ " interval " ++ str "@\"s2\"" ++ " " ++ num "0.3" ++ " " ++ num "0.7"
  , "  s3 " ++ op "&lt;-" ++ " interval " ++ str "@\"s3\"" ++ " " ++ num "0.45" ++ " " ++ num "0.55"
  , "  " ++ cm "-- 8 distinct distributions, some interior"
  ]

srcEllsberg :: String
srcEllsberg = unlines
  [ cm "-- Ellsberg: 30 Red, 60 Black/Yellow"
  , ty "ellsberg" ++ " " ++ op "::" ++ " " ++ ty "Imp" ++ " '[" ++ str "\"split\"" ++ "] " ++ ty "Ball"
  , ty "ellsberg" ++ " " ++ op "=" ++ " Imp." ++ kw "do"
  , "  isRed " ++ op "&lt;-" ++ " flip " ++ num "(1/3)"
  , "  isBlack " ++ op "&lt;-" ++ " interval " ++ str "@\"split\"" ++ " " ++ num "0.0" ++ " " ++ num "1.0"
  , "  Imp.return " ++ op "$"
  , "    " ++ kw "if" ++ " isRed " ++ kw "then" ++ " Red"
  , "    " ++ kw "else" ++ " (" ++ kw "if" ++ " isBlack " ++ kw "then" ++ " Black " ++ kw "else" ++ " Yellow)"
  ]

srcRobot :: String
srcRobot = unlines
  [ cm "-- Robot: P(move right) \x2208 [0.6, 0.9]"
  , ty "robot2" ++ " " ++ op "::" ++ " " ++ ty "Imp" ++ " '[" ++ str "\"t1\"" ++ "," ++ str "\"t2\"" ++ "] " ++ ty "Three"
  , ty "robot2" ++ " " ++ op "=" ++ " Imp." ++ kw "do"
  , "  move1 " ++ op "&lt;-" ++ " interval " ++ str "@\"t1\"" ++ " " ++ num "0.6" ++ " " ++ num "0.9"
  , "  " ++ kw "let" ++ " pos1 " ++ op "=" ++ " step P0 move1"
  , "  move2 " ++ op "&lt;-" ++ " interval " ++ str "@\"t2\"" ++ " " ++ num "0.6" ++ " " ++ num "0.9"
  , "  Imp.return (toThree (step pos1 move2))"
  ]
