# Revision history for imp-ppl

## Unreleased

* Rename `Imp.BDD.*` to `Imp.Diagram.*`: the compiled structure is a
  multi-terminal decision diagram, not a BDD.
* Compile to a single multi-terminal decision diagram: `compile` now returns
  a `Compiled` record with one diagram over all worlds, outcome terminals,
  and an explicit `Reject` terminal for evidence violation, so a Knightian
  variable is decided once per path rather than once per world.  Boolean
  guard BDDs and complemented edges are gone; `substitute` and `collapse`
  replace the ITE machinery, and compilation is one to two orders of
  magnitude faster on chained models.
* All five inference backends run on the joint diagram through `wmc` and
  `wmcMarginal`.  Interval WMC collapses the diagram per event first, so its
  published bounds are unchanged; the other backends are unchanged up to
  floating-point association.  `cornerMarginal` is new in
  `Imp.Inference.Enumerate`.
* Add `Imp.Inference.Sweep`, a fifth inference backend computing exact credal
  expectation bounds by a bottom-up sweep of the joint diagram: one
  `O(|diagram|)` pass when every Knightian variable has width 1, depth-first
  corner enumeration with relaxation pruning otherwise, and Dinkelbach
  iteration for conditioning.  Exact in all cases, and reports the achieving
  valuations alongside the bounds.  Results are computed in `Rational`;
  branch-and-bound pruning runs in double precision with a certified error
  radius, and the evidence analysis is shared between the two bounds.
* Add `knightWidths`, which reports the certificate the sweep branches on.
* Add differential tests generating small programs and checking every backend
  against enumeration, and the `bench-width` and `bench-observe` benchmark
  families.  Benchmark CSV now carries the bounds and an accuracy column
  alongside the timings.

No changes to inference results (beyond float association) or to the
surface language.

## 0.1.0.1 — 2026-08-07

* Lower the `base` bound to 4.18, supporting GHC 9.6 onwards.
* Relax the benchmark `time` bound to allow 1.15.

No functional changes.

## 0.1.0.0 — 2026-08-06

* First release: the graded monad DSL, BDD compilation, and four credal
  inference backends (enumeration, interval, gradient, symbolic).
