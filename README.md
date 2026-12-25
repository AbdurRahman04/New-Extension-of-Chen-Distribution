# Weibull Chen Distribution

A reproducible companion to **A New Extension of Chen Distribution with Applications to Lifetime Data** by Bahman Tarvirdizade and Mohammad Ahmadpour. The repository explores the Weibull Chen lifetime model, its hazard shapes, and its fit to the Aarset and Sylwia datasets.

[![Open in Google Colab](https://colab.research.google.com/assets/colab-badge.svg)](https://colab.research.google.com/github/AbdurRahman04/New-Extension-of-Chen-Distribution/blob/main/Weibull_Chen.ipynb)

**[Open the interactive lifetime explorer](https://abdurrahman04.github.io/New-Extension-of-Chen-Distribution/)**

[![Animated replay of the Weibull Chen hazard and survival curves](docs/weibull-chen-preview.gif)](https://abdurrahman04.github.io/New-Extension-of-Chen-Distribution/)

| Resource | What you can do |
| :--- | :--- |
| [Original research paper](https://doi.org/10.1007/s40304-019-00185-4) | Read the model definition, simulations, and two lifetime data examples. |
| [Colab notebook](Weibull_Chen.ipynb) | Explore hazard and survival, compare fits, and run a seeded Monte Carlo study. |
| [Data and provenance](data/README.md) | Inspect the 50 Aarset and 30 Sylwia observations and compare archived parameters with the published fit statistics. |
| [Python functions](weibull_chen.py) | Evaluate the model, generate lifetimes, and fit observations by numerical likelihood optimization. |

## Explore and reproduce

**Play time** moves the cursor on the hazard and survival plots together. Choose an increasing, decreasing, or bathtub shaped example, then adjust the four parameters. In the lifetime section, switch datasets and highlight a fitted curve against the empirical CDF.

The notebook uses the archive data and the published parameter values. It reports the K–S distances computed from the rounded parameters alongside the paper’s values, then fits the Weibull Chen model afresh. The abbreviated Monte Carlo run can be expanded to the three reference scenarios and 5,000 replications per sample size. Optimization bounds and convergence are recorded in the output.

Open Colab and select **Runtime → Run all**. To run locally, open the notebook in Jupyter with NumPy, SciPy, pandas, and Matplotlib installed. The self contained presentation also opens from `docs/index.html`.

The root R scripts are the original project files. Use the Colab notebook for reruns of the likelihood and random number simulation. It uses the analytical CDF and the negative log likelihood.
