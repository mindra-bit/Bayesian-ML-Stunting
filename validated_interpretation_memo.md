# Validated Interpretation Memo

Validation source:
- `/Users/mindra/@HIBAHLPDP/Olah/outputs/inla_fixed_effects.csv`

Final current-year terms from the refitted Bayesian model:
- Negative associations:
  - `Mother Education`: OR `0.5892` (`0.5758` to `0.6029`)
  - `Maternal IFA Coverage`: OR `0.9680` (`0.9649` to `0.9710`)
  - `Exclusive Breastfeeding`: OR `0.9479` (`0.9446` to `0.9512`)
  - `Growth Monitoring`: OR `0.9486` (`0.9461` to `0.9511`)
- Positive associations:
  - `Poverty Rate`: OR `1.2525` (`1.2035` to `1.3035`)
  - `Complementary Feeding Coverage`: OR `1.0187` (`1.0162` to `1.0212`)
  - `Basic Immunization`: OR `1.0530` (`1.0502` to `1.0559`)
  - `Safe Drinking Water`: OR `1.0526` (`1.0497` to `1.0555`)
  - `Proper Sanitation`: OR `1.1712` (`1.1362` to `1.2073`)

Additional structural points:
- `Poverty Rate Spatial Lag` remains strongly positive: OR `2.2081` (`2.1508` to `2.2669`).
- `Poverty Rate`, `Mother Education`, and `Proper Sanitation` also retain nonlinear `RW2` components, so their reported linear odds ratios should be interpreted as average conditional slopes rather than full-gradient summaries.

Narrative corrections applied:
- Poverty is now treated consistently as a risk-increasing factor in the `Abstract`, `Results`, `Discussion`, and `Conclusion`.
- `Table 34` no longer lists poverty as a counter-directional current-year coefficient.
- `Table 34` now focuses on the final adjusted current-year terms that remain non-protective despite an a priori protective expectation: `Complementary Feeding Coverage`, `Basic Immunization`, `Safe Drinking Water`, and `Proper Sanitation`.
- `Maternal IFA Coverage` is now treated consistently as a small but negative current-year association, not as a misaligned-sign case.


Audit scope completed:
- All poverty-related wording in the manuscript was checked against the final refitted coefficients.
- All explicit sign-related sentences in the `Discussion` were checked against the current-year terms reported in `Table 16`.
- `Abstract`, `Results`, `Discussion`, and `Conclusion` were aligned to the final refitted model rather than to intermediate screening output.

Interpretation rule used for the final manuscript:
- `Table 13` documents screening results from the pre-refit posterior screening model.
- `Table 16` documents the final refitted structural model.
- `Discussion` and `Conclusion` are aligned to `Table 16`, not to intermediate screening output.
