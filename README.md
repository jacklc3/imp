# Imp

Imprecise probabilistic programming via decision diagrams in Haskell.

**Imp** is a domain-specific language for discrete probabilistic programs with *Knightian uncertainty*, where some probabilities are not precisely known.
Programs compile to a multi-terminal decision diagram (an ADD) for inference via weighted model counting.

Unlike standard probabilistic programming, **Imp** computes *credal sets*.
These are convex sets of distributions that capture all possibilities consistent with the specified uncertainty,
enabling reasoning under ambiguity in settings like decision-making, planning, and robust inference.

## Key ideas

| Concept | Description |
|---------|-------------|
| **Graded Monad DSL** | Programs have type `Imp (g :: [Symbol]) a`, where `g` is a type-level set of *Knightian names* tracking sources of adversarial uncertainty. Uses `QualifiedDo` for ergonomic do-notation. |
| **Diagram Compilation** | Both probabilistic flips and Knightian choices compile to diagram variables. Probabilistic variables get weights for WMC whereas Knightian variables are left free. |
| **Semiring-parametric Inference** | Inference is performed via semiring-parametric WMC enabling different inference methods based on the instantiation. |
| **Enumeration via Probabilities** | Computes the full credal set by enumerating Knightian valuations, giving exact lower and upper probabilities. |
| **Optimization via Dual Numbers** | Performs gradient ascent over the Knightian weights to search for probability bounds. |
| **Approximation via Intervals** | Uses interval arithmetic to give a sound outer approximation of interval bounds in one WMC pass. |
| **Symbolic via Polynomials** | Recovers polynomial representation of the credal set for later optimization (i.e. by a corner search). |

## Quick start

```haskell
{-# LANGUAGE DataKinds, QualifiedDo, RebindableSyntax, TypeApplications #-}
import Imp

data Ball = Red | Black | Yellow deriving (Eq, Ord, Show)

-- Ellsberg's urn: 30 red, 60 either black or yellow
ellsberg :: Imp '["split"] Ball
ellsberg = Imp.do
  isRed   <- flip (1/3)
  isBlack <- interval @"split" 0.0 1.0
  Imp.return $ if isRed then Red
               else if isBlack then Black
               else Yellow
```

### Running inference

```haskell
-- Per-value marginal bounds (exact enumeration)
marginal ellsberg
-- fromList [(Red,(0.333,0.333)),(Black,(0.0,0.667)),(Yellow,(0.0,0.667))]

-- Lower/upper probability of an event
intervalProbability ellsberg (== Red)
-- (0.333, 0.333)

intervalProbability ellsberg (\b -> b == Red || b == Yellow)
-- (0.333, 1.0)
```

Precise marginals can be calculated for programs with no Knightian uncertainty:

```haskell
fairCoin :: Imp '[] Bool
fairCoin = flip 0.5

preciseMarginal fairCoin
-- fromList [(False,0.5),(True,0.5)]
```

## Building and running

Requires GHC 9.10+ and Cabal. Add `imp-ppl` to build-depends, then `import Imp`.

```bash
# Build the library
cabal build

# Run the test suite
cabal test

# Dev tooling below (requires the `dev` flag)

# Benchmarks (each emits CSV to stdout: N,method,time_s,lo,hi,abs_err,ref):
cabal run -f dev bench-ellsberg  # n-way Ellsberg, N = 2..32
cabal run -f dev bench-robot     # n-step robot IMDP, N = 1..8
cabal run -f dev bench-width     # all-wide chain, the branch-and-bound regime
cabal run -f dev bench-observe   # conditioning-heavy chain, the Dinkelbach regime

# Visualization tool (generates index.html with credal set plots and diagrams)
cabal run -f dev viz
open index.html
```

## Modules

| Module | Description |
|--------|-------------|
| `Imp` | Single-import entry point: custom prelude, DSL combinators, and the inference API |
| `Imp.Prelude` | The standard `Prelude` minus the six names the DSL replaces |
| `Imp.DSL` | Graded monad GADT, `flip`, `knight`, `interval`, `observe`, `tag` |
| `Imp.DSL.Grade` | Type-level grade algebra: `Merge`, `Union`, `TagAll` |
| `Imp.DSL.Combinators` | Iteration combinators: `mapName`, `intervalMap`, `foldN`, `scanN`, `foldMN` |
| `Imp.Semiring` | `Semiring` class, `ProbS`, `DualS`, `IntervalS`, `PolyS` |
| `Imp.Diagram` | Core decision-diagram types |
| `Imp.Diagram.Builder` | Hash-consed diagram manager, substitution and collapse |
| `Imp.Diagram.Compile` | Compilation from `Imp` programs to one joint diagram, `knightWidths` |
| `Imp.Diagram.WMC` | Semiring-parametric weighted model counting |
| `Imp.Inference` | Re-exports the five inference backends |
| `Imp.Inference.Enumerate` | Exact inference by Knightian valuation enumeration |
| `Imp.Inference.Approx` | Sound outer bounds via interval WMC |
| `Imp.Inference.Optimize` | Gradient ascent via dual number WMC |
| `Imp.Inference.Symbolic` | Exact inference via polynomial WMC and corner search |
| `Imp.Inference.Sweep` | Exact bounds via the joint sweep, branch and bound, and Dinkelbach |
| `Imp.Examples.Basic` | Simple coin-flip programs with no Knightian uncertainty |
| `Imp.Examples.Ellsberg` | The Ellsberg paradox: 30 Red balls, 60 Black or Yellow in unknown proportion |
| `Imp.Examples.IMDP` | Interval MDP: robot navigation on a line |
| `Imp.Examples.Iteration` | Random walks with imprecise step probability |
| `Imp.Examples.Knightian` | Knightian names controlling correlation between choices |
| `Imp.Examples.MontyHall` | Monty Hall problem with imprecise host behavior |
| `Imp.Examples.Polytope` | Polytope credal sets from composed intervals |
| `Imp.Examples.TwoChild` | The imprecise two-child problem |

## GHC extensions

Users need only four pragmas plus one import:

```haskell
{-# LANGUAGE DataKinds, QualifiedDo, RebindableSyntax, TypeApplications #-}
import Imp
```

The single import provides both unqualified access (DSL combinators, `ifThenElse` for `RebindableSyntax`, and the inference API) and the `Imp.` qualifier that `QualifiedDo` desugaring uses (`Imp.do`, `Imp.return`).
`RebindableSyntax` also rebinds ordinary monadic do, so put driver code in a separate module importing `Imp.Inference` (not `Imp`, which shadows `return`, `flip`, and `fmap`), or keep one module and use `import qualified Prelude as P` with `P.do` for `IO`.

Internally, the library uses `DataKinds`, `DerivingStrategies`, `GADTs`, and `TypeFamilies` as cabal default-extensions, plus per-file `UndecidableInstances` and `AllowAmbiguousTypes` where needed.

## Main features

### Probabilistic and Knightian choices

`flip p` creates a coin flip that returns `True` with probability `p`.
`knight @"name"` creates a Knightian binary choice returning `True` with unknown probability.
`interval @"name" lo hi` is shorthand for a Bernoulli with unknown probability in `[lo, hi]`.

### Conditioning

`observe` conditions on a Boolean being `True`:

```haskell
conditioned :: Imp '["bias"] Bool
conditioned = Imp.do
  biased <- interval @"bias" 0.3 0.7
  observe biased
  Imp.return biased
```

### Tagging and iteration

`tag @"name"` scopes all Knightian choices in a subprogram under a tag, enabling reuse.
Combinators like `foldN`, `scanN`, and `foldMN` iterate over numbered tags for multi-step models:

```haskell
-- Robot taking 5 steps with interval transition probabilities
trajectory :: Imp '["step1.d", "step2.d", "step3.d", "step4.d", "step5.d"] [Position]
trajectory = scanN @5 @"step" dynamics startPos step
```

### Inference modes

| Function | Description | Complexity |
|----------|-------------|------------|
| `preciseMarginal` | Exact marginals for programs with no Knightian uncertainty | O(\|ADD\|) |
| `marginal` | Exact per-value lower/upper bounds via enumeration | O(2^k x \|ADD\|) |
| `intervalProbability` | Exact lower/upper P(event) via enumeration | O(2^k x \|ADD\|) |
| `intervalExpectation` | Exact lower/upper E[f] via enumeration | O(2^k x \|ADD\|) |
| `marginalApprox` | Sound outer approximation via interval WMC | O(\|ADD\|) |
| `intervalProbabilityApprox` | Sound outer approximation of P(event) | O(\|ADD\|) |
| `intervalExpectationApprox` | Sound outer approximation of E[f] | O(\|ADD\|) |
| `marginalSymbolic` | Exact per-value bounds via symbolic WMC | O(2^k x \|ADD\|) |
| `intervalProbabilitySymbolic` | Exact lower/upper P(event) via symbolic WMC | O(2^k x \|ADD\|) |
| `intervalExpectationSymbolic` | Exact lower/upper E[f] via symbolic WMC | O(2^k x \|ADD\|) |
| `intervalProbabilitySweep` | Exact lower/upper P(event) via the joint sweep | O(2^m x \|ADD\|) |
| `intervalExpectationSweep` | Exact lower/upper E[f] via the joint sweep | O(2^m x \|ADD\|) |
| `sweepExpectation` | As above, plus achieving corners and diagram statistics | O(2^m x \|ADD\|) |
| `credalVertices` | The distributions per feasible Knightian valuation | O(2^k x \|ADD\|) |
| `optimizeProbability` | Gradient-based optimization over the credal set | O(steps x k x \|ADD\|) |
| `optimizeExpectation` | Gradient-based optimization of expectations | O(steps x k x \|ADD\|) |

Where *k* = number of Knightian variables and *m* = number of them with width above 1 (see below).

### The joint sweep

`Imp.Inference.Sweep` optimizes over the credal set jointly rather than per world.
`compileJoint` merges the per-world guards into a single multi-terminal diagram, so each
Knightian variable is decided once per path rather than once per world, and a bottom-up
pass can pick each parameter's extreme locally.

The pass is exact when every Knightian variable has **width 1**, meaning it is carried by a
single node of the joint diagram; `knightWidths` reports the widths and `sweepStats` records
which variables exceed 1. For those, the sweep enumerates corners depth-first and prunes
with the relaxed pass, which is exponential only in *m*. Maximizing a multilinear function
over a box is NP-hard, so the exponent cannot be removed, only kept small. Conditioning is
handled by Dinkelbach iteration over the same pass. Everything that reaches the result is
computed in `Rational`, so near-ties cannot pick a suboptimal corner; branch-and-bound
pruning runs in double precision with a certified error radius, so the exact arithmetic is
only paid where it decides the answer.

Width 1 holds when each name is read in one context (`ellsberg`, `independent`, `polytope`),
and fails when a name is shared across branches (`dependent`, `twoChild`) or read after the
diagram has already split, as in chained models where a later step is carried by one node
per prefix history it still matters under (`simpleRobot3`, `complexRobot`, `walk3`).
`intervalExpectationApprox` is also a single pass, and stays a sound outer approximation
rather than an exact one.

## Examples

See `Imp.Examples.*` for worked examples:

- **Basic:** simple coin flips
- **Ellsberg:** the classic ambiguity-aversion paradox (30 red, 60 black/yellow unknown split)
- **Knightian:** `dependent`/`independent` showing how Knightian names control correlation
- **IMDP:** robot navigation on a line with interval transition probabilities, including compositional reuse via `tag`
- **Iteration:** random walks using `intervalMap`
- **MontyHall:** Monty Hall problem with Knightian host bias
- **Polytope:** composed interval choices forming higher-dimensional credal sets
- **TwoChild:** an imprecise variant of the two-child problem, demonstrating `observe`

## Accompanying paper

The library accompanies the paper [Imprecise Probabilistic Programming, Precisely (Functional Pearl)](https://doi.org/10.1145/3828698) (to appear).
The corresponding code is tagged [`icfp2026`](https://github.com/jacklc3/imp/tree/icfp2026).
The current version differs from the paper as follows.

| Name | Change |
|------|--------|
| `Imp.BDD.*` | Renamed to `Imp.Diagram.*`: the compiled structure is a multi-terminal diagram, not a BDD |
| `compile` | Compiles to a single multi-terminal diagram over all worlds (a `Compiled` record) rather than one BDD guard per value; evidence violation is an explicit `Reject` terminal |
| `wmc`, `wmcBatch`, `wmcMarginal` | Take a `Weight -> (s, s)` interpretation of the weights and a `Terminal -> s` interpretation of the outcomes, rather than `WMCParams`; `wmcMarginal` counts every outcome in one pass |
| `ProbS` | Renamed from `RealS` |
| `foldMN` | Renamed from `foldmN` |
| `preciseMarginal`, `credalVertices` | Return maps instead of association lists |
| `marginal`, `marginalApprox`, `marginalSymbolic` | Return maps of lower/upper pairs instead of lists of triples |
| `optimizeExpectation`, `optimizeProbability` | Renamed from `credalOptimize*`, take the program as the first argument, and return maps of Knightian weights rather than association lists |
| `(>>=)`, `(>>)` | Carry an `Ord` constraint, permitting intermediate grouping of worlds in `compile`, which reduces the branching factor |
| `Imp.Inference.Symbolic` | Implemented the polynomial semiring and corner search that the paper left for future work |
| `Imp.Inference.Sweep` | New: joint-diagram optimization, exact under a width certificate and by branch and bound otherwise |
| Empty credal set | Now uniformly throws an error when inferring bounds |
