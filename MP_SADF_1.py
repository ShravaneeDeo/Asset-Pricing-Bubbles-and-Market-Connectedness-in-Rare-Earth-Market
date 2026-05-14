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
plt.show()

# =============================================================================
# 3. OPTIMISED ADF STATISTIC
# Key optimisation: pre-compute dy and dy_lag ONCE outside the loop.
# adf_stat_fast accepts pre-computed arrays and index slices
# instead of re-computing differences on every call.
# =============================================================================

def adf_stat_precomputed(dy, y_lag, dy_lag, start, end):
    """
    ADF t-statistic using pre-computed arrays.
    Slices [start:end] are passed in — no recomputation inside.
    Regression: dy_t = mu + rho*y_{t-1} + gamma*dy_{t-1} + e_t
    Returns t-stat on y_{t-1} (column 1).
    """
    # Slice pre-computed arrays
    dy_s    = dy[start:end]
    y_lag_s = y_lag[start:end]
    dy_lag_s = dy_lag[start:end]

    n = len(dy_s)
    if n < 5:
        return np.nan

    # Design matrix: [constant, y_{t-1}, dy_{t-1}]
    X = np.column_stack((np.ones(n), y_lag_s, dy_lag_s))

    try:
        XtX = X.T @ X
        Xty = X.T @ dy_s
        beta = np.linalg.solve(XtX, Xty)
        resid = dy_s - X @ beta
        sigma2 = (resid @ resid) / (n - 3)
        var_beta = sigma2 * np.linalg.inv(XtX)
        return beta[1] / np.sqrt(var_beta[1, 1])
    except np.linalg.LinAlgError:
        return np.nan


def _precompute(series):
    """
    Pre-compute dy, y_lag, dy_lag once for the full series.
    All subsequent window calls just slice these arrays.
    """
    series = np.asarray(series, dtype=float)
    dy     = np.diff(series)        # length T-1
    y_lag  = series[:-1]            # length T-1, aligned with dy
    dy_lag = np.empty_like(dy)
    dy_lag[0]  = np.nan
    dy_lag[1:] = dy[:-1]            # dy_{t-1}, aligned with dy[1:]
    # Drop first row (NaN from dy_lag) — all arrays now length T-2
    return dy[1:], y_lag[1:], dy_lag[1:]

# =============================================================================
# 4. SADF — OPTIMISED
# =============================================================================

def sadf(series, min_window):
    """
    SADF with pre-computed arrays.
    Expanding window: always starts at 0, end grows from min_window to T.
    """
    T = len(series)
    dy, y_lag, dy_lag = _precompute(series)
    stats = []

    for end in range(min_window - 2, T - 1):   # adjusted for lost rows in precompute
        stat = adf_stat_precomputed(dy, y_lag, dy_lag, 0, end)
        if not np.isnan(stat):
            stats.append(stat)

    return max(stats) if stats else np.nan

# =============================================================================
# 5. BSADF SEQUENCE — OPTIMISED
# =============================================================================

def bsadf_sequence(series, min_window):
    """
    BSADF with pre-computed arrays.
    For each end-point, sup over all start points.
    Pre-computing dy/y_lag/dy_lag once saves ~T^2 redundant diff() calls.
    """
    T = len(series)
    dy, y_lag, dy_lag = _precompute(series)
    bsadf_seq = np.full(T, np.nan)
    adj = 2  # rows lost in precompute

    for end in range(min_window - adj, T - adj + 1):
        if end % 100 == 0:
            print(f"  BSADF progress: {end + adj}/{T}")
        window_stats = []
        for start in range(0, end - (min_window - adj) + 1):
            stat = adf_stat_precomputed(dy, y_lag, dy_lag, start, end)
            if not np.isnan(stat):
                window_stats.append(stat)
        if window_stats:
            bsadf_seq[end + adj - 1] = max(window_stats)

    return bsadf_seq

# =============================================================================
# 6. MONTE CARLO CRITICAL VALUES
# =============================================================================

# Set N_SIM = 50 for testing, 2000 for final run
N_SIM = 2000

def simulate_sadf(T, min_window, n_sim=N_SIM):
    simulated_stats = []
    for sim in range(n_sim):
        y_sim = np.cumsum(np.random.normal(0, 1, T))
        stat = sadf(y_sim, min_window)
        if not np.isnan(stat):
            simulated_stats.append(stat)
        if (sim + 1) % 10 == 0:
            print(f"  Simulation {sim + 1}/{n_sim} complete")
    return simulated_stats

# =============================================================================
# 7. RUN THE TESTS
# =============================================================================

y = np.log(df["close"].dropna()).values
T = len(y)

min_window = int(0.01 * T + 1.8 * np.sqrt(T))
print(f"\nSample size T  : {T}")
print(f"Min window r0  : {min_window}")

print("\nComputing SADF statistic...")
sadf_stat_val = sadf(y, min_window)
print(f"SADF statistic : {sadf_stat_val:.4f}")

print(f"\nRunning Monte Carlo ({N_SIM} simulations)...")
np.random.seed(42)
simulated_stats = simulate_sadf(T, min_window, n_sim=N_SIM)

cv_90 = np.percentile(simulated_stats, 90)
cv_95 = np.percentile(simulated_stats, 95)
cv_99 = np.percentile(simulated_stats, 99)

print(f"\n--- Critical Values (Monte Carlo, n={N_SIM}) ---")
print(f"90% CV : {cv_90:.4f}")
print(f"95% CV : {cv_95:.4f}")
print(f"99% CV : {cv_99:.4f}")
print(f"SADF   : {sadf_stat_val:.4f}")

if sadf_stat_val > cv_99:
    print("\nResult: Bubble evidence at 1% significance level.")
elif sadf_stat_val > cv_95:
    print("\nResult: Bubble evidence at 5% significance level.")
elif sadf_stat_val > cv_90:
    print("\nResult: Bubble evidence at 10% significance level.")
else:
    print("\nResult: No significant bubble evidence detected (SADF).")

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
axes[1].axhline(cv_95, color="red", linestyle="--", linewidth=1, label="95% CV")
axes[1].axhline(cv_99, color="darkred", linestyle=":", linewidth=1, label="99% CV")

bubble_flag = bsadf_seq > cv_95
in_bubble = False
start_idx = None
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
plt.savefig("MP_SADF_datestamp.png", dpi=150)
plt.show()
print("Date-stamping plot saved as MP_SADF_datestamp.png")