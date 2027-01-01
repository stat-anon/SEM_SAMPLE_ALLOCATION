# MGSEMalloc 0.1.0

- Initial anonymous review-package source.
- Separates analytical power engines from allocation search procedures.
- Uses the installed package namespace rather than the source-project working
  directory.
- Uses the original normal-ML covariance rescaling for power evaluation and
  allocation planning. Ratio search checks power at the actual integer sizes.
- Includes a compact installation smoke test and a separate full engine-interface
  regression. Installation equivalence must be checked before distribution.
- Explicit two-group guards for diagnostic plots, including results from older
  and lower-level planning interfaces. Added diagnostic regression tests.

- Optional two-group ratio reference grid and reusable continuous power/cost
  profiles; diagnostic evaluations remain separate from optimization.


- Ratio-Based Search now uses sample proportions directly in both two-group and multigroup planning. Historical cost-share constraints and result fields are retained for compatibility. Numerical profile diagnostics do not certify global optimality.
