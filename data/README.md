# Lifetime data and fit provenance

The source study is Tarvirdizade, B., and Ahmadpour, M. (2021), *A New Extension of Chen Distribution with Applications to Lifetime Data*, **Communications in Mathematics and Statistics**, 9, 23–38. [DOI 10.1007/s40304-019-00185-4](https://doi.org/10.1007/s40304-019-00185-4)

| File | Contents |
| :--- | :--- |
| [lifetimes.csv](lifetimes.csv) | 50 Aarset component lifetimes and 30 Sylwia device lifetimes, extracted from the `x` vectors in the repository’s CDF and PDF scripts. The vectors were identical within each example. |
| [reference_parameters.json](reference_parameters.json) | Archived hazard presets from `Hazard rate funtion.R`, the four model parameter sets and K–S distances from the paper’s Tables 4 and 6, and the three simulation scenarios. |

The public explorer evaluates the empirical CDF and four fitted CDFs at the selected data points. It labels computed and paper K–S distances separately because the rounded parameters can give different values. The paper also compares two additional models and reports their results in Tables 4 and 6.

Weibull Chen parameters are ordered as α, β, λ, θ. α and λ are the rate coefficients and β and θ are the shapes. Setting a rate to zero leaves the other component. The Additive Weibull parameter list is ordered as a, b, c, d for the cumulative hazard `a*t**b + c*t**d`.

The files in this directory preserve the benchmarks used by the notebook and dashboard. The bounded optimizer and inverse cumulative hazard sampler produce fresh results.
