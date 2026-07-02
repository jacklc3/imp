-- | Convex hull algorithms for credal set analysis.
--
--   * 'convexHull2D': fast O(n log n) algorithm for 2D points via
--     Andrew's monotone chain.  Returns vertices in counterclockwise order.
--
--   * 'convexHullND': general-dimension vertex enumeration via LP-based
--     convex combination test.  For each candidate point, checks whether
--     it can be expressed as a convex combination of the others; if not,
--     the point is a vertex of the convex hull.
module Imp.ConvexHull
  ( convexHull2D
  , convexHullND
  ) where

import Data.List (sort, nubBy, foldl')
import qualified Data.Map.Strict as Map

-- =========================================================================
-- 2D convex hull (Andrew's monotone chain)
-- =========================================================================

-- | Compute the convex hull of a set of 2D points.
--   Returns the hull vertices in counterclockwise order.
--
--   Uses Andrew's monotone chain algorithm: O(n log n).
--
--   * Collinear points on the hull boundary are excluded
--     (only true vertices are kept).
--   * Near-duplicate points (within ε = 1e-10) are collapsed.
--   * For 0 points, returns @[]@.
--   * For 1 point, returns that single point.
--   * For 2 non-coincident points, returns both points.
convexHull2D :: [(Double, Double)] -> [(Double, Double)]
convexHull2D pts
  | length unique <= 1 = unique
  | length unique == 2 = unique
  | otherwise =
      -- Andrew's monotone chain: build lower and upper hulls.
      -- buildHull returns points in stack order (reversed), so we
      -- reverse each half to get left-to-right / right-to-left order.
      let sorted = sort unique
          lower = reverse (buildHull sorted)
          upper = reverse (buildHull (reverse sorted))
      -- Concatenate, removing the duplicate endpoints.
      -- lower goes left→right, upper goes right→left: together = CCW.
      in  init lower ++ init upper
  where
    unique = dedup2D pts

    -- Build one half of the hull (lower or upper).
    -- Maintains a stack; pops when the last three points make a
    -- non-left (clockwise or collinear) turn.
    buildHull :: [(Double, Double)] -> [(Double, Double)]
    buildHull = foldl' addPoint []

    addPoint :: [(Double, Double)] -> (Double, Double) -> [(Double, Double)]
    addPoint stack p = push (dropRightTurns stack p) p

    dropRightTurns :: [(Double, Double)] -> (Double, Double) -> [(Double, Double)]
    dropRightTurns (b:a:rest) p
      | cross2D a b p <= 0 = dropRightTurns (a:rest) p
    dropRightTurns stack _ = stack

    push :: [(Double, Double)] -> (Double, Double) -> [(Double, Double)]
    push stack p = p : stack

-- | Cross product of vectors (b - a) and (c - a).
--   Positive ⇒ left turn (counterclockwise),
--   zero ⇒ collinear,
--   negative ⇒ right turn (clockwise).
cross2D :: (Double, Double) -> (Double, Double) -> (Double, Double) -> Double
cross2D (ax, ay) (bx, by) (cx, cy) =
  (bx - ax) * (cy - ay) - (by - ay) * (cx - ax)

-- | Remove near-duplicate 2D points (within ε = 1e-10).
dedup2D :: [(Double, Double)] -> [(Double, Double)]
dedup2D = nubBy (\(x1, y1) (x2, y2) -> abs (x1 - x2) < 1e-10 && abs (y1 - y2) < 1e-10)

-- =========================================================================
-- N-dimensional convex hull (LP-based vertex test)
-- =========================================================================

-- | Compute the vertices of the convex hull of a set of points in ℝ^d.
--
--   A point p is a vertex of the convex hull iff it cannot be expressed
--   as a convex combination of the other points.  For each candidate,
--   we solve the LP feasibility problem:
--
--   @
--   Find  λ_1, ..., λ_m ≥ 0
--   s.t.  Σ λ_i = 1
--         Σ λ_i q_i = p
--   @
--
--   where q_i are the other points.  If infeasible, p is a hull vertex.
--
--   Complexity: O(m² × d) per point, O(m³ × d) total, where m is the
--   number of input points and d is the dimension.  Fine for the small
--   problem sizes arising from credal sets (m = 2^k, d = n-1).
--
--   Near-duplicate points are collapsed before testing.
--   The order of returned vertices matches their first occurrence in the
--   input list.
convexHullND :: [[Double]] -> [[Double]]
convexHullND pts =
  let unique = dedupND pts
  in filter (isVertex unique) unique

-- | Check whether a point is a vertex of conv(pts).
--   A point p is a vertex iff it cannot be written as a convex combination
--   of the OTHER points in the set.
isVertex :: [[Double]] -> [Double] -> Bool
isVertex allPts p =
  let others = filter (not . nearND p) allPts
  in case others of
    [] -> True   -- p is the only point
    _  -> not (isInConvexHull others p)

-- | Check whether point p lies in conv(q_1, ..., q_m).
--
--   We solve the Phase-1 LP:
--
--   @
--   minimize  Σ a_i
--   s.t.  Q λ + I a = p       (d equality constraints)
--         1ᵀ λ + 1ᵀ a = 1    (convexity constraint)
--         λ, a ≥ 0
--   @
--
--   where Q is the d × m matrix whose columns are q_1, ..., q_m,
--   and a_1, ..., a_{d+1} are artificial variables.
--
--   Starting BFS: λ = 0, a_i = p_i (for rows 1..d), a_{d+1} = 1.
--   If the optimal objective is 0 (within tolerance), then p ∈ conv(Q).
isInConvexHull :: [[Double]] -> [Double] -> Bool
isInConvexHull others p =
  let m  = length others       -- number of "real" variables (λ's)
      d  = length p            -- dimension
      nR = d + 1               -- number of rows (constraints)
      nA = nR                  -- number of artificial variables
      -- Total columns: m (λ's) + nA (artificials) + 1 (RHS)
      nC = m + nA + 1

      -- Build the constraint rows (before adding artificials).
      -- Row i (i < d):  Σ_j Q_{i,j} λ_j = p_i
      -- Row d:          Σ_j λ_j          = 1
      mkRawRow i =
        let qCoeffs | i < d     = [others !! j !! i | j <- [0..m-1]]
                    | otherwise = replicate m 1.0
            rhs = if i < d then p !! i else 1.0
        in (qCoeffs, rhs)

      rawRows = [mkRawRow i | i <- [0..nR-1]]

      -- Ensure all RHS values are non-negative by negating rows as needed.
      -- This is required for the initial BFS (a_i = b_i ≥ 0).
      fixSign (coeffs, rhs)
        | rhs < 0   = (map negate coeffs, negate rhs)
        | otherwise  = (coeffs, rhs)

      fixedRows = map fixSign rawRows

      -- Now add artificial variable columns (identity matrix) and RHS.
      mkRow i =
        let (coeffs, rhs) = fixedRows !! i
            aCoeffs = [if j == i then 1.0 else 0.0 | j <- [0..nA-1]]
        in coeffs ++ aCoeffs ++ [rhs]

      rows0 = [mkRow i | i <- [0..nR-1]]

      -- Initial basis: artificial variables (columns m, m+1, ..., m+nA-1)
      basis0 = [m + i | i <- [0..nA-1]]

      -- Phase-1 objective: minimize Σ a_i.
      --
      -- We maximise z = -Σ a_i.  The objective-row stores reduced costs
      -- and an RHS equal to -z = Σ a_i (the current sum of artificials).
      --
      -- To eliminate the basic artificial columns from the objective row,
      -- we sum the constraint rows:
      --   objRow[j] = Σ_i rows0[i][j]   for each λ-column j
      --   objRow[m+i] = 0                for artificial columns (by construction)
      --   objRow[RHS] = Σ_i b_i          (initial Σ a_i, all non-negative)
      colSum j = sum [rows0 !! i !! j | i <- [0..nR-1]]
      objRow0 = [colSum j | j <- [0..m-1]]
             ++ replicate nA 0.0
             ++ [sum [last r | r <- rows0]]

      -- Run the simplex method; returns the final Σ a_i.
      result = simplex nR nC rows0 objRow0 basis0

  -- If Phase-1 optimal Σ a_i ≈ 0, the original system is feasible.
  in result < 1e-8

-- | Run the simplex method on a Phase-1 tableau.
--
--   Returns the final objective-row RHS, which equals the sum of the
--   artificial variables at optimality.  If this is 0 (within tolerance),
--   the original equality system is feasible.
--
--   We use the standard tableau simplex with Bland's rule (smallest
--   index) for anti-cycling.
simplex :: Int          -- ^ number of rows (constraints)
        -> Int          -- ^ total number of columns (including RHS)
        -> [[Double]]   -- ^ initial constraint rows
        -> [Double]     -- ^ initial objective row
        -> [Int]        -- ^ initial basis variable indices
        -> Double       -- ^ final sum of artificial variables
simplex nR nC rows0 objRow0 basis0 =
  let -- Convert to a Map-based mutable tableau for pivoting
      initTab = Tableau
        { tabRows = Map.fromList (zip [0..] (map (Map.fromList . zip [0..]) rows0))
        , tabObj  = Map.fromList (zip [0..] objRow0)
        , tabBasis = Map.fromList (zip [0..] basis0)
        , tabNR = nR
        , tabNC = nC
        }
      finalTab = pivotLoop initTab
      -- The objective-row RHS stores -z = Σ a_i (since z = -Σ a_i).
      -- At optimality this is the minimum sum of artificials.
  in tabGet (tabObj finalTab) (nC - 1)

data Tableau = Tableau
  { tabRows  :: !(Map.Map Int (Map.Map Int Double))
  , tabObj   :: !(Map.Map Int Double)
  , tabBasis :: !(Map.Map Int Int)  -- row -> basis column
  , tabNR    :: !Int
  , tabNC    :: !Int
  }

tabGet :: Map.Map Int Double -> Int -> Double
tabGet m k = Map.findWithDefault 0.0 k m

pivotLoop :: Tableau -> Tableau
pivotLoop tab =
  -- Find entering variable: first column with positive obj coefficient
  -- (we are maximizing, so positive = can improve).
  -- Only consider columns 0..nC-2 (not the RHS column).
  let obj = tabObj tab
      nC  = tabNC tab
      -- Bland's rule: pick smallest index with positive coefficient
      entering = findEntering obj (nC - 1)
  in case entering of
    Nothing -> tab  -- optimal
    Just eCol ->
      -- Find leaving variable: minimum ratio test
      case findLeaving tab eCol of
        Nothing -> tab  -- unbounded (shouldn't happen for Phase-1)
        Just lRow ->
          -- Pivot on (lRow, eCol)
          pivotLoop (pivot tab lRow eCol)

findEntering :: Map.Map Int Double -> Int -> Maybe Int
findEntering obj nCols =
  let candidates = [(j, tabGet obj j) | j <- [0..nCols-1], tabGet obj j > 1e-10]
  in case candidates of
    []        -> Nothing
    ((j,_):_) -> Just j

findLeaving :: Tableau -> Int -> Maybe Int
findLeaving tab eCol =
  let nR = tabNR tab
      rows = tabRows tab
      nC = tabNC tab
      -- For each row, compute ratio RHS / coefficient (if coeff > 0)
      ratios = [ (i, tabGet row (nC - 1) / coeff)
               | i <- [0..nR-1]
               , let row = Map.findWithDefault Map.empty i rows
               , let coeff = tabGet row eCol
               , coeff > 1e-10
               ]
  in case ratios of
    [] -> Nothing
    _  -> Just (fst (minimumByRatio ratios))

minimumByRatio :: [(Int, Double)] -> (Int, Double)
minimumByRatio [x] = x
minimumByRatio ((i1,r1):(i2,r2):rest)
  | r1 <= r2  = minimumByRatio ((i1,r1):rest)
  | otherwise  = minimumByRatio ((i2,r2):rest)
minimumByRatio [] = error "minimumByRatio: empty list"

pivot :: Tableau -> Int -> Int -> Tableau
pivot tab lRow eCol =
  let rows = tabRows tab
      obj  = tabObj tab
      nR   = tabNR tab

      -- Get the pivot row and normalize by pivot element
      pivotRow = Map.findWithDefault Map.empty lRow rows
      pivotElem = tabGet pivotRow eCol
      normalizedPivot = Map.map (/ pivotElem) pivotRow

      -- Update all other constraint rows
      rows' = Map.fromList
        [ (i, if i == lRow
              then normalizedPivot
              else subtractScaled
                     (Map.findWithDefault Map.empty i rows)
                     normalizedPivot
                     (tabGet (Map.findWithDefault Map.empty i rows) eCol))
        | i <- [0..nR-1]
        ]

      -- Update objective row
      obj' = subtractScaled obj normalizedPivot (tabGet obj eCol)

      -- Update basis
      basis' = Map.insert lRow eCol (tabBasis tab)

  in tab { tabRows = rows', tabObj = obj', tabBasis = basis' }

-- | row - scale * pivotRow
subtractScaled :: Map.Map Int Double -> Map.Map Int Double -> Double -> Map.Map Int Double
subtractScaled row pivotRow scale =
  if abs scale < 1e-15
  then row
  else Map.unionWith (+) row (Map.map (* (-scale)) pivotRow)

-- =========================================================================
-- Shared helpers
-- =========================================================================

-- | Remove near-duplicate N-D points (within ε = 1e-10 per coordinate).
dedupND :: [[Double]] -> [[Double]]
dedupND = nubBy nearND

nearND :: [Double] -> [Double] -> Bool
nearND xs ys = all (< 1e-10) (zipWith (\a b -> abs (a - b)) xs ys)
