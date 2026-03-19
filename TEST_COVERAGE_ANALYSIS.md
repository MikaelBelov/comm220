# Test Coverage Analysis — COMM220

## Current State: Zero Test Coverage

The codebase had **no tests, no test framework, and no CI pipeline**. All code lived in a single script (`labscomm220misha.R`) mixing function definitions with interactive analysis.

## Codebase Summary

| Component | File | Lines | Testable? |
|-----------|------|-------|-----------|
| Lab 1 — Data cleaning & analysis | `labscomm220misha.R:1-48` | 48 | Partially (procedural/interactive) |
| Lab 2 — Feature engineering | `labscomm220misha.R:50-91` | 41 | Partially (procedural/interactive) |
| Lab 3 — Network simulation | `labscomm220misha.R:94-216` | 122 | **Yes — 4 functions** |

### Testable Functions

| Function | Purpose | Complexity | Test Priority |
|----------|---------|------------|---------------|
| `make_connections()` | Creates agent connection matrices (random/ones/circle) | Medium | **High** |
| `run_model()` | Runs agent interaction simulation | High | **High** |
| `plot_history()` | Plots agent state history over time | Low | Medium |
| `plot_graph()` | Visualizes network as graph | Low | Medium |

## What We Added

### Test Suite (`tests/`)

- **`test_make_connections.R`** — 7 tests covering:
  - Matrix dimensions
  - `'ones'` type correctness (with and without self-connections)
  - `'circle'` ring topology verification
  - `n_delete` connection removal
  - `'random'` value range [0,1]
  - Diagonal zeroing (`del_self` flag)

- **`test_run_model.R`** — 6 tests covering:
  - Output dimensions (rounds × agents)
  - State capping at 1 (never exceeds max)
  - Zero influence rate (no state change)
  - Information diffusion (spread from informed agents)
  - All-zero initial states (remain zero)
  - History preserves state correctly

- **`test_plot_functions.R`** — 4 smoke tests covering:
  - `plot_history()` with default and custom colors
  - Single-agent edge case
  - `plot_graph()` basic execution

- **`run_tests.R`** — Test runner script

### Refactored Source (`R/functions.R`)

Extracted the 4 functions into a standalone, sourceable module for testability.

## Areas That Still Need Test Coverage

### 1. **Bug in `run_model()` — uses global `connection_matrix`** (Critical)
The original `run_model()` at line 102 references `connection_matrix` as a global variable instead of using a parameter. This is a latent bug — the function works only because `connection_matrix` exists in the global environment. The refactored version in `R/functions.R` fixes this by adding it as an explicit parameter. The original script should be updated to match.

### 2. **Edge Cases in `make_connections()`** (High Priority)
- What happens with `n_agents = 1`? The circle type will fail.
- What happens with `n_agents = 0`? No guard clause exists.
- What if `n_delete` exceeds total cells? `sample()` will error.
- No validation for unknown `type` values — silently returns an undefined variable.

### 3. **Lab 1 & 2 Data Processing** (Medium Priority)
The data cleaning and feature engineering code (lines 1–91) is entirely procedural with no functions. To test it:
- Extract URL decoding logic into a function
- Extract feature engineering (`num_words`, `puncs`, `money_ref`) into testable functions
- Test with known input/output pairs

Specific untested behaviors:
- `url_decode()` on edge cases (empty strings, already-decoded text, special characters)
- Word count calculation via space-counting trick (fails on multiple consecutive spaces)
- Punctuation counting regex correctness
- Money reference regex (`\$` pattern matching)

### 4. **Model Behavior Properties** (Medium Priority)
- Convergence: does the model converge to stable states?
- Symmetry: does a fully-connected network with uniform initial states stay uniform?
- Circle topology: does information propagate in one direction only?
- Determinism: with `set.seed()`, are results reproducible?

### 5. **Input Validation** (Medium Priority)
None of the functions validate their inputs:
- Negative `n_agents`, `rounds_of_interaction`, or `influence_rate`
- Non-numeric inputs
- Mismatched dimensions between `agent_states` and `connection_matrix`

### 6. **Integration Tests** (Lower Priority)
- Full pipeline: create connections → initialize agents → run model → verify output
- Reproducibility: same seed → same results across runs
- Parameter sensitivity: varying `influence_rate` and `connectedness`

## Recommended Next Steps

1. **Fix the `connection_matrix` global variable bug** in `labscomm220misha.R`
2. **Add input validation** to `make_connections()` and `run_model()`
3. **Extract Lab 1/2 logic into functions** for testability
4. **Add edge-case tests** for boundary conditions
5. **Set up CI** (GitHub Actions) to run `Rscript tests/run_tests.R` on push
