-- | Convex hull algorithm for credal set analysis.
--
--   'convexHull2D' computes the hull of a set of 2D points in O(n log n)
--   via Andrew's monotone chain, returning vertices in counterclockwise
--   order.
--
--   General-dimension hull reduction is deliberately out of scope here;
--   use a dedicated computational-geometry library (e.g. the qhull
--   bindings on Hackage) if you need it.
module Viz.ConvexHull
  ( convexHull2D
  ) where

import Data.List (sort, nubBy)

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
--   * Near-duplicate points (within ε = 'epsSamePoint') are collapsed.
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

-- | Remove near-duplicate 2D points.
dedup2D :: [(Double, Double)] -> [(Double, Double)]
dedup2D = nubBy (\(x1, y1) (x2, y2) -> abs (x1 - x2) < epsSamePoint && abs (y1 - y2) < epsSamePoint)

-- | Tolerance below which two points are considered the same point.
epsSamePoint :: Double
epsSamePoint = 1e-10
