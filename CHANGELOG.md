# Changes from the original submission to the revised manuscript

## GitHub review snapshot

- `MGSEMalloc/` contains the package source. The four scripts in `working/`
  and the seven analyses in `reproduction/` use the installed package.
- The original submission is available at the commit linked in the project
  README. References to the earlier `original_submission/` and root `R/`
  directories below describe the working archive used during revision.
- The Figure 3 script focuses the display on the selected designs and uses
  a shared legend. The Figure 4 script draws both power and allocation ratios.
- The Table 4 script uses a budget of 3,000, a common minimum of 200 per group,
  and a Group 2 latent mean of .066 in the near-boundary condition.

## Preservation policy

The original submission is preserved as an independent source tree under `original_submission/`. Its 18 R scripts, original README and `.here` are byte-identical (MD5 comparison) to the source accompanying the original submission. No original source file was moved, deleted or rewritten. Local interactive history (`.Rhistory`) is excluded from the frozen copy because it is not a source file. The current computational scripts and previously generated results were not rewritten during this final organization.

The revised top-level implementation retains all 18 original R filenames: eight scripts remain byte-identical and ten were changed during the substantive revision. Fourteen R scripts had already been added to implement and validate the revised methods. Two new stand-alone working examples have now been added without modifying those 32 existing scripts. The top-level README is updated for reviewer navigation.

## Original files modified during the substantive revision

| Path | Reason for change |
|---|---|
| R/00_validation.R | Validate group-specific inputs and positive sizes for G >= 2; retain the two-group planning interface. |
| R/01_power_engine.R | Separate population discrepancy, NCP and power conversion; use the submitted normal-ML covariance rescaling. |
| R/02_constraint_solvers.R | Enforce the budget upper bound and power lower bound on actual feasible integer allocations; handle invalid evaluations. |
| R/03_optimization.R | Apply the hard feasibility conditions in existing integer search. |
| R/04_planning.R | Extend the two-group planning dispatch to population methods and ratio options; retain old defaults. |
| R/05_visualization.R | Preserve the old diagnostic plotting interface and distinguish evaluated points from separately computed population/ratio profiles. |
| R/99_run_all.R | Load the new computational modules in dependency order. |
| reproduction/Demo1_factor_means.R | Recompute Example 1 with revised population planning; preserve model and conditions; produce revised table and grayscale figure. |
| reproduction/Demo2_path_coefficients.R | Recompute Example 2 with revised population planning; preserve model/conditions and regenerate table and grayscale figure. |
| reproduction/Demo3_factor_loadings.R | Recompute Example 3; distinguish continuous reference ratio and integer allocation; preserve original models. |

## Original files unchanged in the revised root

- `working/run_once.R`
- `working/Example1_factor_means.R`
- `working/Example2_path_coefficients.R`
- `working/Example3_factor_loadings.R`
- `reproduction/run_once_reproduction.R`
- `R/reproduction/archive/Validation1_simulation.R`
- `R/reproduction/archive/Validation2_classical.R`
- `R/reproduction/archive/Validation3_mlpwr.R`

The original `.here` is also unchanged. Unchanged scripts are not necessarily numerically identical if run against the revised engine. To run the original combination of scripts and engine, use the separate original source tree. Original validation scripts are retained but do not supply the revised validation results.

## Added during the substantive revision

| Path | Purpose |
|---|---|
| R/03_ratio_optimization.R | Grid-initialized continuous ratio search, continuous scaling and local integer refinement. |
| R/03_population_search.R | Integer frontiers for adaptive/exhaustive search. |
| R/03_fast_ratio.R | Faster one-dimensional proportion optimization, with integer refinement and fallback. |
| R/03_multigroup_ratio.R | Multi-group continuous cost-share search and local integer refinement with minimum sample sizes. |
| R/reproduction/checks/Validation0_ncp_scaling.R | Verify the NCP against the submitted lavaan calculation. |
| R/reproduction/checks/Validation_ratio_2group.R | Verify two-group ratio optimization. |
| R/reproduction/checks/Validation_planning_comparison.R | Compare planning strategies and constraint handling. |
| R/reproduction/checks/Validation_fast_ratio.R | Compare fast ratio with grid ratio and other search strategies. |
| R/reproduction/checks/Validation_multigroup.R | Check multi-group planning on known analytical and numerical cases. |
| reproduction/Demo4_multigroup.R | Interior, near-boundary and boundary-seeking three-group SEM examples. |
| R/reproduction/Validation_manuscript.R | Authoritative revised manuscript validation (analytical, classical, planning, Monte Carlo and mlpwr). |
| R/reproduction/checks/Validation_constraints.R | Regression checks for hard cost and power inequalities. |
| R/reproduction/examples/Demo_helpers.R | Shared revised model evaluation, planning and grayscale plotting utilities. |
| R/reproduction/Run_Examples_1_3.R | Authoritative revised Examples 1–3 runner, with regression checks and separate output folders. |

## Added or updated in the source organization

| Path | Purpose |
|---|---|
| original_submission/ | Frozen original source tree; no dependence on revised engine. |
| working/Example1_ratio_based.R | Single-condition two-group usage example derived from the revised Demo 1; selection among three principal methods. |
| working/Example4_multigroup.R | Single-condition three-group working example derived from the interior case in Demo 4. |
| README.md | Reviewer-oriented installation, method selection, old/new isolation and reproduction instructions. |
| CHANGELOG.md | This file-level change guide. |
| VERSION_CHECKSUMS.csv (internal archive) | File-level MD5 audit; a blank checksum means the file does not belong to that version. |

The two new working examples use the model specifications and planning calls from the already executed demos. Both new entry points were smoke-tested successfully during revision. This is an execution check of the working examples, not an additional global optimality validation. The original frozen tree was verified by MD5; it was not re-executed in this round.

| Working example | Planning problem | Integer allocation | Cost | Power | Total NCP evaluations |
|---|---|---|---:|---:|---:|
| Example1_ratio_based.R | Budget 2000 | 423:731 | 2000 | .7335872 | 22 |
| Example1_ratio_based.R | Target power .80 | 498:858 | 2352 | .8000623 | 33 |
| Example4_multigroup.R | Budget 300 | 100:100:100 | 300 | .8384306 | 80 |
| Example4_multigroup.R | Target power .80 | 91:92:92 | 275 | .8008634 | 130 |

All four returned `local_solution`, zero failed fits, feasible integer allocations and no artificial search-window edge. No global integer optimality is claimed. No R source file was changed as a result of these checks.

## Scope of the revised statistical and numerical methods

The manuscript discusses three principal two-group search methods: Ratio-based (`ratio_fast`), Adaptive and Exhaustive. They use the original normal-ML covariance rescaling. The grid-based `ratio` remains available for diagnostic/fallback use. The multi-group extension uses the omnibus LRT and a separate `plan_multigroup()` interface. It does not implement a multiple-pairwise-power objective or promise global integer optimality. The hard requirements are cost <= budget and power >= target, assessed without rounding.

See the top-level README for reproduction commands. The internal archive contains ENGINE_INTEGRATION.md, which documents the subsequent power-engine interface. No software has been publicly released.


## Reviewer-facing source layout

The original submission source directory is now named `original_submission/`. The complete source tree was independently checked against the original submission: all 20 source and documentation files match by MD5. This is a directory rename only; no original or revised R source is changed.


The reviewer-facing `reproduction/` directory uses the submitted file names for Validation 1–3 and Examples 1–3 and adds `Demo4_multigroup.R`. The three numbered validations are standalone scripts based on the submitted analyses. Validation 1 adds weighted semPower. Validation 3 times the three analytical searches and mlpwr in one run. The earlier extended validation script remains in `R/reproduction/Validation_manuscript.R`. Batch runners, plotting helpers, software checks, and copies of the earlier validation scripts are kept under `R/reproduction/`. Existing results remain under `reproduction/output/`.
