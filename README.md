# Imp

Imprecise probabilistic programming via BDDs in Haskell.

**Imp** is a domain-specific language for discrete probabilistic programs with *Knightian uncertainty* — where some probabilities are not known precisely but lie in intervals. Programs compile to binary decision diagrams (BDDs) for exact inference via weighted model counting.

Unlike standard probabilistic programming, which assumes a single known prior, **Imp** computes *credal sets*: convex sets of distributions that capture all possibilities consistent with the specified uncertainty. This enables reasoning under ambiguity in settings like decision-making, planning, and robust inference.

## Key ideas

| Concept | Description |
|---------|-------------|
| **Graded monad DSL** | Programs have type `Imp (g :: [Symbol]) a`, where `g` is a type-level set of *Knightian names* tracking sources of adversarial uncertainty. Uses `QualifiedDo` for ergonomic do-notation. |
| **BDD compilation** | Both probabilistic flips and Knightian choices compile to BDD variables. Probabilistic variables get weights for WMC; Knightian variables are enumerated to compute lower/upper bounds. |
| **Credal sets** | Inference computes the full credal set by enumerating Knightian valuations, giving exact lower and upper probabilities for any event. |
| **AD via semirings** | WMC is parameterised over a semiring. Instantiating with dual numbers gives gradients through the inference algorithm. |
| **Approximate inference** | Interval-valued WMC provides sound outer approximations, avoiding the exponential enumeration of exact inference. |

## Quick start

```haskell
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RebindableSyntax #-}
import Imp.Prelude as Imp
import Imp.Inference (marginal, intervalProbability, preciseMarginal)

data Ball = Red | Black | Yellow deriving (Eq, Ord, Show)

-- Ellsberg's urn: 30 red, 60 black/yellow (unknown split)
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
-- [(Red, 0.333, 0.333), (Black, 0.0, 0.667), (Yellow, 0.0, 0.667)]

-- Lower/upper probability of an event
intervalProbability ellsberg (== Red)
-- (0.333, 0.333)

intervalProbability ellsberg (\b -> b == Red || b == Yellow)
-- (0.333, 1.0)
```

For programs with no Knightian uncertainty, use `preciseMarginal`:

```haskell
fairCoin :: Imp '[] Bool
fairCoin = flip 0.5

preciseMarginal fairCoin
-- [(False, 0.5), (True, 0.5)]
```

## Building and running

Requires GHC 9.4+ and Cabal. No FFI dependencies — pure Haskell.

```bash
# Build the library
cabal build

# Run the test suite
cabal test

# Run the visualization tool (generates index.html with credal set plots and BDD diagrams)
cabal run imp-viz
open index.html

# Run benchmarks (each emits CSV to stdout: N,method,time_s)
cabal run imp-bench-robot     # n-step robot IMDP, N = 1..8
cabal run imp-bench-ellsberg  # n-way Ellsberg stick-break, N = 2..15
```

## Modules

| Module | Description |
|--------|-------------|
| `Imp.DSL` | Graded monad GADT, `flip`, `knight`, `interval`, `observe`, `tag`, `mapName` |
| `Imp.DSL.Grade` | Type-level machinery: `Merge`, `TagAll`, `GenNames` |
| `Imp.Prelude` | Custom prelude for DSL programs: re-exports `Prelude` + `Imp.DSL` combinators |
| `Imp.Semiring` | `Semiring` class, `RealS` (doubles), `DualS` (forward-mode AD), `IntervalS` |
| `Imp.BDD` | Core BDD types with complemented edges |
| `Imp.BDD.Builder` | Hash-consed BDD manager, ITE/And/Or operations |
| `Imp.BDD.Compile` | Compilation from `Imp` programs to (value, BDD) worlds |
| `Imp.BDD.WMC` | Weighted model counting, parameterised over any `Semiring` |
| `Imp.Inference` | `preciseMarginal`, `marginal`, `intervalProbability`, `credalVertices`, `credalHull` |
| `Imp.Inference.Optimize` | Gradient ascent via dual numbers through WMC |
| `Imp.ConvexHull` | 2D (Andrew's monotone chain) and N-D (LP-based) convex hull |
| `Imp.Viz` | HTML/SVG visualization of credal sets and BDD diagrams |

## GHC extensions

Users need only two pragmas plus one import:

```haskell
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RebindableSyntax #-}
import Imp.Prelude as Imp
```

The `as Imp` alias serves double duty: unqualified access to all DSL combinators (including `ifThenElse` for `RebindableSyntax`), and the `Imp.` qualifier for `QualifiedDo` desugaring.

Internally, the library uses `DataKinds`, `DerivingStrategies`, `GADTs`, and `TypeFamilies` as cabal default-extensions, plus per-file `UndecidableInstances` and `AllowAmbiguousTypes` where needed.

## Main features

### Probabilistic flips

`flip p` creates a coin flip that returns `True` with probability `p`. These introduce no Knightian uncertainty (grade = `'[]`).

### Knightian choices and intervals

`knight @"name"` creates a binary adversarial choice. `interval @"name" lo hi` is shorthand for a Bernoulli with unknown probability in `[lo, hi]`. Both are tracked at the type level via the grade.

### Conditioning

`observe` conditions on a Boolean being `True`, analogous to `observe` in other PPLs:

```haskell
conditioned :: Imp '["bias"] Bool
conditioned = Imp.do
  biased <- interval @"bias" 0.3 0.7
  observe (Imp.return biased)
  Imp.return biased
```

### Tagging and iteration

`tag @"name"` scopes all Knightian choices in a subprogram under a tag, enabling reuse. Combinators like `foldN`, `scanN`, and `foldmN` iterate over numbered tags for multi-step models:

```haskell
-- Robot taking 5 steps with interval transition probabilities
trajectory :: Imp '["step1.d", "step2.d", "step3.d", "step4.d", "step5.d"] [Pos]
trajectory = scanN @5 @"step" dynamics startPos step
```

### Graded if-then-else

With `RebindableSyntax`, standard `if-then-else` works with `Imp` branches that have different grades. The grades are automatically unified via `Union`:

```haskell
independent2 :: Imp '["a1", "a2"] Three
independent2 = Imp.do
  x <- flip 0.5
  if x then Imp.do
    y <- knight @"a1"
    Imp.return (if y then R else G)
  else Imp.do
    y <- knight @"a2"
    Imp.return (if y then R else B)
```

### Inference modes

| Function | Description | Complexity |
|----------|-------------|------------|
| `preciseMarginal` | Exact marginals for programs with no Knightian uncertainty | O(\|BDD\|) |
| `marginal` | Exact per-value lower/upper bounds via enumeration | O(2^k x \|BDD\|) |
| `intervalProbability` | Exact lower/upper P(event) via enumeration | O(2^k x \|BDD\|) |
| `intervalExpectation` | Exact lower/upper E[f] via enumeration | O(2^k x \|BDD\|) |
| `marginalApprox` | Sound outer approximation via interval WMC | O(\|BDD\|) |
| `intervalProbabilityApprox` | Sound outer approximation of P(event) | O(\|BDD\|) |
| `intervalExpectationApprox` | Sound outer approximation of E[f] | O(\|BDD\|) |
| `credalVertices` | All extreme distributions in the credal set | O(2^k x \|BDD\|) |
| `credalHull` | Convex hull of the credal set | O(2^k x \|BDD\|) |
| `credalOptimizeProbability` | Gradient-based optimization over the credal set | iterative |
| `credalOptimizeExpectation` | Gradient-based optimization of expectations | iterative |

Where *k* = number of Knightian variables.

### Visualization

`cabal run imp-viz` generates an `index.html` file with interactive simplex plots of credal sets and BDD diagrams for each example.

## Examples

See `Imp.Examples.*` for worked examples:

- **Ellsberg** — the classic ambiguity-aversion paradox (30 red, 60 black/yellow unknown split)
- **Knightian** — `dependent`/`independent`/`independent2` showing how Knightian names control correlation, including graded `if-then-else`
- **IMDP** — robot navigation on a grid with interval transition probabilities, including compositional reuse via `tag`
- **Iteration** — random walks using `mapName` (graded `mapM`), demonstrating vertex collapse
- **MontyHall** — Monty Hall problem with Knightian host bias
- **Polytope** — composed interval choices forming higher-dimensional credal sets
- **Basic** — simple coin flips and a three-sided die
