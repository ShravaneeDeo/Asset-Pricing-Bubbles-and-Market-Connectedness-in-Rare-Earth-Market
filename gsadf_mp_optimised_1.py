import yfinance as yf
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt


# =============================================================================
# 1. DATA COLLECTION & CLEANING
# =============================================================================

ticker = yf.Ticker("MP")
df = ticker.history(period="5y")
df.to_csv("MP.csv")
print("MP.csv saved successfully!")

df = pd.read_csv("MP.csv")
df["Date"] = pd.to_datetime(df["Date"], utc=True)
df = df.set_index("Date")
df = df[~df.index.duplicated()]
df.columns = [col.strip().lower().replace(" ", "_") for col in df.columns]

numeric_cols = ["open", "high", "low", "close", "volume", "dividends", "stock_splits"]
df[numeric_cols] = df[numeric_cols].interpolate(method="linear")
df.to_csv("MP_cleaned.csv")
print("Cleaned CSV saved!")

# =============================================================================
# 2. EXPLORATORY DATA ANALYSIS
# =============================================================================

df["log_return"] = np.log(df["close"] / df["close"].shift(1))
df_returns = df["log_return"].dropna()

print("\nMean return:", df_returns.mean())
print("Volatility :", df_returns.std())

fig, axes = plt.subplots(2, 1, figsize=(12, 7))
df["close"].plot(ax=axes[0], title="MP Materials — Close Price", color="steelblue")
axes[0].set_ylabel("Price (USD)")
df_returns.plot(ax=axes[1], title="MP Materials — Daily Log Returns", color="darkorange")
axes[1].set_ylabel("Log Return")
plt.tight_layout()
plt.savefig("MP_EDA.png", dpi=150)
plt.close()

# =============================================================================
# 3. CORE OPTIMISATIONS
#
# Three layers of speedup:
#
# (a) Pre-compute dy, y_lag, dy_lag ONCE for the full series.
#     Every window call just slices — no redundant np.diff() calls.
#
# (b) OLS via normal equations with np.linalg.solve (no statsmodels overhead).
#     For a 3-column design matrix this is essentially free.
#
# (c) Monte Carlo runs in parallel across all CPU cores using multiprocessing.
#     Each simulation is independent so parallelisation is trivial and safe.
# =============================================================================

def _precompute(series):
    """
    Pre-compute dy, y_lag, dy_lag once for the full series.
    Drops first row so all arrays are NaN-free and length T-2.
    """
    series = np.asarray(series, dtype=float)
    dy     = np.diff(series)
    y_lag  = series[:-1]
    dy_lag = np.empty_like(dy)
    dy_lag[0]  = np.nan
    dy_lag[1:] = dy[:-1]
    # Drop first row (NaN dy_lag)
    return dy[1:], y_lag[1:], dy_lag[1:]


def _adf_slice(dy, y_lag, dy_lag, s, e):
    """
    ADF t-stat on pre-computed arrays, window [s:e].
    Regression: dy_t = mu + rho*y_{t-1} + gamma*dy_{t-1} + e_t
    Returns t-stat on y_{t-1}.
    """
    n = e - s
    if n < 5:
        return np.nan

    Y = dy[s:e]
    X = np.empty((n, 3))
    X[:, 0] = 1.0
    X[:, 1] = y_lag[s:e]
    X[:, 2] = dy_lag[s:e]

    try:
        XtX = X.T @ X
        beta = np.linalg.solve(XtX, X.T @ Y)
        resid = Y - X @ beta
        sigma2 = (resid @ resid) / (n - 3)
        # Only need var of beta[1] — extract from inv directly
        XtX_inv = np.linalg.inv(XtX)
        return beta[1] / np.sqrt(sigma2 * XtX_inv[1, 1])
    except np.linalg.LinAlgError:
        return np.nan


# =============================================================================
# 4. GSADF — OPTIMISED
# =============================================================================

def gsadf(series, min_window):
    """
    GSADF: sup ADF over ALL sub-samples [r1, r2].
    Uses pre-computed arrays — no repeated diff() inside loops.
    """
    T   = len(series)
    dy, y_lag, dy_lag = _precompute(series)
    adj = 2          # rows lost in precompute
    max_stat = -np.inf

    for r2 in range(min_window - adj, T - adj + 1):
        if r2 % 100 == 0:
            print(f"  GSADF progress: {r2 + adj}/{T}")
        for r1 in range(0, r2 - (min_window - adj) + 1):
            stat = _adf_slice(dy, y_lag, dy_lag, r1, r2)
            if not np.isnan(stat) and stat > max_stat:
                max_stat = stat

    return max_stat if max_stat > -np.inf else np.nan


# =============================================================================
# 5. BSADF SEQUENCE — OPTIMISED
# =============================================================================

def bsadf_sequence(series, min_window):
    """
    BSADF(t) = sup ADF over all start points ending at t.
    Pre-computed arrays — no repeated diff() inside loops.
    """
    T   = len(series)
    dy, y_lag, dy_lag = _precompute(series)
    adj = 2
    bsadf_seq = np.full(T, np.nan)

    for r2 in range(min_window - adj, T - adj + 1):
        if r2 % 100 == 0:
            print(f"  BSADF progress: {r2 + adj}/{T}")
        best = -np.inf
        for r1 in range(0, r2 - (min_window - adj) + 1):
            stat = _adf_slice(dy, y_lag, dy_lag, r1, r2)
            if not np.isnan(stat) and stat > best:
                best = stat
        if best > -np.inf:
            bsadf_seq[r2 + adj - 1] = best

    return bsadf_seq


# =============================================================================
# 6. SEQUENTIAL MONTE CARLO
# =============================================================================

def simulate_gsadf(T, min_window, n_sim):
    simulated_stats = []
    rng = np.random.default_rng(42)
    for sim in range(n_sim):
        y_sim = np.cumsum(rng.standard_normal(T))
        stat = gsadf(y_sim, min_window)
        if not np.isnan(stat):
            simulated_stats.append(stat)
        if (sim + 1) % 10 == 0:
            print(f"  Simulation {sim + 1}/{n_sim} complete")
    return simulated_stats


# =============================================================================
# 7. RUN THE TESTS
# =============================================================================

# Set N_SIM = 50 for testing, 2000 for final run
N_SIM = 50

y = np.log(df["close"].dropna()).values
T = len(y)

min_window = int(0.01 * T + 1.8 * np.sqrt(T))
print(f"\nSample size T  : {T}")
print(f"Min window r0  : {min_window}")

print("\nComputing GSADF statistic...")
gsadf_stat_val = gsadf(y, min_window)
print(f"GSADF statistic: {gsadf_stat_val:.4f}")

print(f"\nRunning Monte Carlo ({N_SIM} simulations)...")
simulated_stats = simulate_gsadf(T, min_window, n_sim=N_SIM)

cv_90 = np.percentile(simulated_stats, 90)
cv_95 = np.percentile(simulated_stats, 95)
cv_99 = np.percentile(simulated_stats, 99)

print(f"\n--- Critical Values (Monte Carlo, n={N_SIM}) ---")
print(f"90% CV  : {cv_90:.4f}")
print(f"95% CV  : {cv_95:.4f}")
print(f"99% CV  : {cv_99:.4f}")
print(f"GSADF   : {gsadf_stat_val:.4f}")

if gsadf_stat_val > cv_99:
    print("\nResult: Bubble evidence at 1% significance level.")
elif gsadf_stat_val > cv_95:
    print("\nResult: Bubble evidence at 5% significance level.")
elif gsadf_stat_val > cv_90:
    print("\nResult: Bubble evidence at 10% significance level.")
else:
    print("\nResult: No significant bubble evidence detected (GSADF).")

# Save CVs so you never need to re-run Monte Carlo
np.save("gsadf_simulated_cvs.npy", np.array(simulated_stats))
print("CVs saved to gsadf_simulated_cvs.npy")

# =============================================================================
# 8. DATE-STAMPING PLOT (comment out during testing)
# =============================================================================

print("\nComputing BSADF sequence for date-stamping...")
bsadf_seq = bsadf_sequence(y, min_window)

dates = df["close"].dropna().index

fig, axes = plt.subplots(2, 1, figsize=(14, 8), sharex=True)

axes[0].plot(dates, np.log(df["close"].dropna()), color="steelblue", linewidth=1.2)
axes[0].set_title("MP Materials — Log Price", fontsize=13)
axes[0].set_ylabel("Log Price")

axes[1].plot(dates, bsadf_seq, color="darkorange", linewidth=1.2, label="BSADF")
axes[1].axhline(cv_95, color="red",     linestyle="--", linewidth=1, label="95% CV")
axes[1].axhline(cv_99, color="darkred", linestyle=":",  linewidth=1, label="99% CV")

bubble_flag = bsadf_seq > cv_95
in_bubble   = False
start_idx   = None
for i, flag in enumerate(bubble_flag):
    if flag and not in_bubble:
        in_bubble = True
        start_idx = i
    elif not flag and in_bubble:
        in_bubble = False
        axes[1].axvspan(dates[start_idx], dates[i - 1],
                        alpha=0.25, color="red", label="_nolegend_")
if in_bubble:
    axes[1].axvspan(dates[start_idx], dates[-1],
                    alpha=0.25, color="red", label="_nolegend_")

axes[1].set_title("BSADF Statistic vs Critical Values", fontsize=13)
axes[1].set_ylabel("BSADF")
axes[1].legend(loc="upper left")

plt.tight_layout()
plt.savefig("MP_GSADF_datestamp.png", dpi=150)
plt.close()
print("Date-stamping plot saved as MP_GSADF_datestamp.png")
