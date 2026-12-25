"""Numerical functions for the additive Weibull Chen lifetime distribution."""

import numpy as np
from scipy.optimize import minimize
from scipy.stats import weibull_min


def cumulative_hazard(t, alpha, beta, lam, theta):
    """Return H(t) for nonnegative t and positive shape parameters."""
    t = np.asarray(t, dtype=float)
    with np.errstate(over="ignore", invalid="ignore"):
        chen = alpha * np.expm1(t ** beta) if alpha else 0.0
        weibull = lam * t ** theta if lam else 0.0
        return chen + weibull


def hazard(t, alpha, beta, lam, theta):
    """Return h(t) for positive t."""
    t = np.asarray(t, dtype=float)
    with np.errstate(over="ignore", divide="ignore", invalid="ignore"):
        chen = alpha * beta * t ** (beta - 1) * np.exp(t ** beta) if alpha else 0.0
        weibull = lam * theta * t ** (theta - 1) if lam else 0.0
        return chen + weibull


def cdf(t, *params):
    """Return the lower-tail probability; the distribution has support t > 0."""
    return -np.expm1(-cumulative_hazard(np.maximum(t, 0), *params))


def survival(t, *params):
    return np.exp(-cumulative_hazard(np.maximum(t, 0), *params))


def _log_density(log_t, alpha, beta, lam, theta):
    chen_power = np.exp(beta * log_t)
    chen_log = np.log(alpha * beta) + (beta - 1) * log_t + chen_power if alpha else -np.inf
    weibull_log = np.log(lam * theta) + (theta - 1) * log_t if lam else -np.inf
    with np.errstate(over="ignore", invalid="ignore"):
        chen_cum = alpha * np.expm1(chen_power) if alpha else 0.0
        weibull_cum = lam * np.exp(theta * log_t) if lam else 0.0
        return np.logaddexp(chen_log, weibull_log) - chen_cum - weibull_cum


def pdf(t, *params):
    t = np.asarray(t, dtype=float)
    with np.errstate(divide="ignore", over="ignore", invalid="ignore"):
        positive_log = np.log(np.where(np.isfinite(t) & (t > 0), t, 1.0))
        return np.where(np.isfinite(t) & (t > 0), np.exp(_log_density(positive_log, *params)), 0.0)


def sample(size, params, rng):
    """Simulate lifetimes by solving H(t) = −log(1 − U) by bisection."""
    alpha, beta, lam, theta = params
    if not np.isfinite(params).all() or min(alpha, lam) < 0 or max(alpha, lam) <= 0 or min(beta, theta) <= 0:
        raise ValueError("Use nonnegative rates with at least one positive rate, and positive shapes.")
    target = rng.standard_exponential(size)
    lower = np.zeros(size)
    upper = np.ones(size)
    for _ in range(192):
        expand = cumulative_hazard(upper, *params) < target
        if not expand.any():
            break
        upper[expand] *= 2
    else:
        raise RuntimeError("Could not bracket the requested lifetime quantiles.")
    for _ in range(95):
        middle = lower + (upper - lower) / 2
        above = cumulative_hazard(middle, *params) >= target
        upper = np.where(above, middle, upper)
        lower = np.where(above, lower, middle)
    return lower + (upper - lower) / 2


def fit_wc(observations, archived_start=None):
    """Return a bounded, multistart numerical maximum-likelihood fit."""
    x = np.asarray(observations, dtype=float)
    if x.ndim != 1 or len(x) < 4 or not np.isfinite(x).all() or (x <= 0).any():
        raise ValueError("Provide at least four complete, positive lifetimes.")
    log_t = np.log(x)
    base_shape, _, base_scale = weibull_min.fit(x, floc=0)
    base_rate = base_scale ** (-base_shape)
    anchors = [
        (0.001, 0.7, base_rate, base_shape),
        (0.25, 1.0, base_rate, 0.5),
        (0.01, 0.4, base_rate / 2, 0.8),
    ]
    if archived_start is not None:
        anchors.insert(0, archived_start)
    bound = np.log([(1e-14, 1000), (0.04, 8), (1e-9, 1e5), (0.04, 8)])
    seeded = np.clip(np.log(anchors), bound[:, 0], bound[:, 1])

    def loss(a):
        values = _log_density(log_t, *np.exp(a))
        return -values.sum() if np.isfinite(values).all() else 1e200

    fits = [
        minimize(loss, point, method="L-BFGS-B", bounds=bound, options={"maxiter": 350, "ftol": 1e-10})
        for point in seeded
    ]
    valid = [fit for fit in fits if fit.success and np.isfinite(fit.fun) and fit.fun < 1e190]
    if not valid:
        raise RuntimeError("No optimizer start reported convergence.")
    best = min(valid, key=lambda fit: fit.fun)
    return {
        "params": np.exp(best.x), "log_likelihood": -best.fun,
        "at_bound": bool((np.abs(bound - best.x[:, None]) < 1e-4).any()),
    }


def ks_distance(observations, model_cdf):
    """Compute the maximum empirical CDF discrepancy, including both sides of jumps."""
    x = np.sort(observations)
    u = np.asarray(model_cdf(x))
    ranks = np.arange(len(x)) / len(x)
    return float(np.max(np.maximum(ranks + 1 / len(x) - u, u - ranks)))
