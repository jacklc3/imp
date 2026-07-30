# Imp

Imprecise probabilistic programming via BDDs in Haskell.

**Imp** is a domain-specific language for discrete probabilistic programs with *Knightian uncertainty*, where some probabilities are not precisely known.
Programs compile to binary decision diagrams (BDDs) for exact inference via weighted model counting.

Unlike standard probabilistic programming, **Imp** computes *credal sets*.
These are convex sets of distributions that capture all possibilities consistent with the specified uncertainty,
enabling reasoning under ambiguity in settings like decision-making, planning, and robust inference.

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
import Imp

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

Precise marginals can be calculated for programs with no Knightian uncertainty:

```haskell
fairCoin :: Imp '[] Bool
fairCoin = flip 0.5

preciseMarginal fairCoin
-- [(False, 0.5), (True, 0.5)]
```

## Building and running

Requires GHC 9.10+ and Cabal.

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
| `Imp` | Single-import entry point: custom prelude, DSL combinators, and the inference API |
| `Imp.DSL` | Graded monad GADT, `flip`, `knight`, `interval`, `observe`, `tag` |
| `Imp.DSL.Grade` | Type-level grade algebra: `Merge`, `Union`, `TagAll` |
| `Imp.DSL.Combinators` | Iteration combinators: `mapName`, `intervalMap`, `foldN`, `scanN`, `foldmN` |
| `Imp.Semiring` | `Semiring` class, `RealS`, `DualS`, `IntervalS` |
| `Imp.BDD` | Core BDD types |
| `Imp.BDD.Builder` | Hash-consed BDD manager, ITE/And/Or operations |
| `Imp.BDD.Compile` | Compilation from `Imp` programs to BDDs |
| `Imp.BDD.WMC` | Semiring-parametric weighted model counting |
| `Imp.Inference` | `preciseMarginal`, `marginal`, `intervalProbability`, `credalVertices` |
| `Imp.Inference.Optimize` | Gradient ascent via dual number WMC |
| `Imp.Inference.Symbolic` | Symbolic WMC |

## GHC extensions

Users need only two pragmas plus one import:

```haskell
{-# LANGUAGE QualifiedDo #-}
{-# LANGUAGE RebindableSyntax #-}
import Imp
```

The single import provides both unqualified access to everything (DSL combinators, `ifThenElse` for `RebindableSyntax`, and the inference API) and the `Imp.` qualifier that `QualifiedDo` desugaring uses (`Imp.do`, `Imp.return`).

Internally, the library uses `DataKinds`, `DerivingStrategies`, `GADTs`, and `TypeFamilies` as cabal default-extensions, plus per-file `UndecidableInstances` and `AllowAmbiguousTypes` where needed.

## Main features

### Probabilistic flips

`flip p` creates a coin flip that returns `True` with probability `p`.

### Knightian choices and intervals

`knight @"name"` creates a binary adversarial choice. `interval @"name" lo hi` is shorthand for a Bernoulli with unknown probability in `[lo, hi]`.

### Conditioning

`observe` conditions on a Boolean being `True`, analogous to `observe` in other PPLs:

```haskell
conditioned :: Imp '["bias"] Bool
conditioned = Imp.do
  biased <- interval @"bias" 0.3 0.7
  observe biased
  Imp.return biased
```

### Tagging and iteration

`tag @"name"` scopes all Knightian choices in a subprogram under a tag, enabling reuse. Combinators like `foldN`, `scanN`, and `foldmN` iterate over numbered tags for multi-step models:

```haskell
-- Robot taking 5 steps with interval transition probabilities
trajectory :: Imp '["step1.d", "step2.d", "step3.d", "step4.d", "step5.d"] [Pos]
trajectory = scanN @5 @"step" dynamics startPos step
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
| `marginalSymbolic` | Exact per-value bounds via symbolic WMC (single BDD pass) | O(\|BDD\|) + pruned corner search |
| `intervalProbabilitySymbolic` | Exact lower/upper P(event) via symbolic WMC | O(\|BDD\|) + pruned corner search |
| `intervalExpectationSymbolic` | Exact lower/upper E[f] via symbolic WMC | O(\|BDD\|) + pruned corner search |
| `credalVertices` | All extreme distributions in the credal set | O(2^k x \|BDD\|) |
| `credalHull` | Extreme points of the credal set (3 outcomes); deduplicated vertices otherwise | O(2^k x \|BDD\|) |
| `credalOptimizeProbability` | Gradient-based optimization over the credal set | iterative |
| `credalOptimizeExpectation` | Gradient-based optimization of expectations | iterative |

Where *k* = number of Knightian variables.

## Examples

See `Imp.Examples.*` for worked examples:

- **Basic:** simple coin flips and a three-sided die
- **Ellsberg:** the classic ambiguity-aversion paradox (30 red, 60 black/yellow unknown split)
- **Knightian:** `dependent`/`independent`/`independent2` showing how Knightian names control correlation, including graded `if-then-else`
- **IMDP:** robot navigation on a grid with interval transition probabilities, including compositional reuse via `tag`
- **Iteration:** random walks using `mapName` (graded `mapM`), demonstrating vertex collapse
- **MontyHall:** Monty Hall problem with Knightian host bias
- **Polytope:** composed interval choices forming higher-dimensional credal sets
