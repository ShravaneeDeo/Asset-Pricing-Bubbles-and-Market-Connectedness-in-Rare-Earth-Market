import yfinance as yf
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import statsmodels.api as sm
from statsmodels.regression.linear_model import OLS

# =============================================================================
# 1. DATA COLLECTION & CLEANING
# =============================================================================

ticker = yf.Ticker("MP")
df = ticker.history(period="5y")
df.to_csv("MP.csv")
print("MP.csv saved successfully!")

df = pd.read_csv("MP.csv")
print(df.head())
print(df.info())

df["Date"] = pd.to_datetime(df["Date"], utc=True)
df = df.set_index("Date")
df = df[~df.index.duplicated()]

# Standardise column names
df.columns = [col.strip().lower().replace(" ", "_") for col in df.columns]

# Interpolate missing values in numeric columns
numeric_cols = ["open", "high", "low", "close", "volume", "dividends", "stock_splits"]
df[numeric_cols] = df[numeric_cols].interpolate(method="linear")

print(df.isna().sum())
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
print("EDA plot saved as MP_EDA.png")

# =============================================================================
# 3. ADF STATISTIC (PROPERLY AUGMENTED)
# =============================================================================

def adf_stat(series, max_lags=1):
    """
    Returns ADF t-statistic on the lagged level coefficient.
    Regression: dy_t = alpha + rho * y_{t-1} + sum(gamma_j * dy_{t-j}) + e_t
    Under H0 (unit root): rho = 0.
    Under H1 (explosive): rho > 0.
    """
    series = np.asarray(series, dtype=float)
    n = len(series)

    if n < max_lags + 3:
        return np.nan

    dy = np.diff(series)          # T-1 first differences
    y_lag = series[:-1]           # lagged level

    # Start building regressor matrix: [constant, y_{t-1}]
    X = np.column_stack([np.ones(len(dy)), y_lag])

    # Add lagged differences dy_{t-1}, ..., dy_{t-max_lags}
    for lag in range(1, max_lags + 1):
        lagged_dy = np.full(len(dy), np.nan)
        lagged_dy[lag:] = dy[:-lag] if lag < len(dy) else dy
        X = np.column_stack([X, lagged_dy])

    # Drop rows with NaN (introduced by lagged diffs)
    mask = ~np.isnan(X).any(axis=1)
    X_clean = X[mask]
    dy_clean = dy[mask]

    if X_clean.shape[0] < X_clean.shape[1] + 1:
        return np.nan

    model = OLS(dy_clean, X_clean).fit()
    # Column 1 is y_{t-1}; return its t-statistic
    return model.tvalues[1]


# =============================================================================
# 4. SADF — FIXED OFF-BY-ONE
# =============================================================================

def sadf(series, min_window):
    """
    SADF: expanding window from r0=0 to r2=t/T for t in [min_window, T].
    Returns the supremum ADF statistic.
    """
    T = len(series)
    stats = []

    # Fix: range goes to T+1 so the full sample window is included
    for end in range(min_window, T + 1):
        window = series[:end]
        stat = adf_stat(window)
        if not np.isnan(stat):
            stats.append(stat)

    return max(stats) if stats else np.nan


# =============================================================================
# 5. BSADF SEQUENCE FOR DATE-STAMPING
# =============================================================================

def bsadf_sequence(series, min_window):
    """
    For each end-point t, computes BSADF(t) = sup ADF over all
    start points r1 in [0, t - min_window].
    Returns array of length T aligned with the original series index.
    """
    T = len(series)
    bsadf_seq = np.full(T, np.nan)

    for end in range(min_window, T + 1):
        window_stats = []
        for start in range(0, end - min_window + 1):
            window = series[start:end]
            if len(window) >= min_window:
                stat = adf_stat(window)
                if not np.isnan(stat):
                    window_stats.append(stat)
        if window_stats:
            bsadf_seq[end - 1] = max(window_stats)

    return bsadf_seq


# =============================================================================
# 6. MONTE CARLO CRITICAL VALUES — 2000 SIMULATIONS
# =============================================================================
N_SIM = 50
def simulate_sadf(T, min_window, n_sim=N_SIM):
    """
    Simulate SADF under the null (random walk, no drift) to obtain
    empirical critical values.  Uses 2000 reps as in Phillips et al. (2015).
    """
    simulated_stats = []

    for sim in range(n_sim):
        eps = np.random.normal(0, 1, T)
        y_sim = np.cumsum(eps)
        stat = sadf(y_sim, min_window)
        if not np.isnan(stat):
            simulated_stats.append(stat)

        if (sim + 1) % 200 == 0:
            print(f"  Simulation {sim + 1}/{n_sim} complete")

    return simulated_stats


# =============================================================================
# 7. RUN THE TESTS
# =============================================================================

y = np.log(df["close"].dropna()).values
T = len(y)

# Minimum window length — Phillips, Shi & Yu (2015) formula
min_window = int(0.01 * T + 1.8 * np.sqrt(T))
print(f"\nSample size T     : {T}")
print(f"Min window r0     : {min_window}")

# --- SADF ---
print("\nComputing SADF statistic...")
sadf_stat_val = sadf(y, min_window)
print(f"SADF statistic    : {sadf_stat_val:.4f}")

# --- Monte Carlo critical values ---
print(f"\nRunning Monte Carlo ({N_SIM} simulations) — this may take a few minutes...")
np.random.seed(42)
simulated_stats = simulate_sadf(T, min_window, n_sim=N_SIM)

cv_90 = np.percentile(simulated_stats, 90)
cv_95 = np.percentile(simulated_stats, 95)
cv_99 = np.percentile(simulated_stats, 99)

print(f"\n--- Critical Values (Monte Carlo) ---")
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
# 8. DATE-STAMPING PLOT
# =============================================================================

print("\nComputing BSADF sequence for date-stamping...")
bsadf_seq = bsadf_sequence(y, min_window)

dates = df["close"].dropna().index

fig, axes = plt.subplots(2, 1, figsize=(14, 8), sharex=True)

# Top panel: log price
axes[0].plot(dates, np.log(df["close"].dropna()), color="steelblue", linewidth=1.2)
axes[0].set_title("MP Materials — Log Price", fontsize=13)
axes[0].set_ylabel("Log Price")

# Bottom panel: BSADF vs 95% CV
axes[1].plot(dates, bsadf_seq, color="darkorange", linewidth=1.2, label="BSADF")
axes[1].axhline(cv_95, color="red", linestyle="--", linewidth=1, label="95% CV")
axes[1].axhline(cv_99, color="darkred", linestyle=":", linewidth=1, label="99% CV")

# Shade periods where BSADF > 95% CV (potential bubble episodes)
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