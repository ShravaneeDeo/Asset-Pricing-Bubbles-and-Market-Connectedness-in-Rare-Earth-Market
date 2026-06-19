import yfinance as yf
import pandas as pd 
import numpy as np
import matplotlib.pyplot as plt 
import statsmodels.api as sm


# Data Cleaning 
# Create a ticker object for MP Materials 
ticker = yf.Ticker("MP")

# Download 5 years of historical data
df = ticker.history(period="5y")

# Save as CSV
df.to_csv("MP.csv")

# Print confirmation
print("MP.csv saved successfully!")

# Load the CSV
df = pd.read_csv("MP.csv")

# Inspect the first few rows
print(df.head())

# Check column types and missing values
print(df.info())

df["Date"] = pd.to_datetime(df["Date"], utc=True)
df = df.set_index("Date")
df = df[~df.index.duplicated()]
#print(df.info()) #To check if changes have been made

#To standardize column names
df.columns = [col.strip().lower().replace(" ", "_") for col in df.columns]
#print(df.isna().sum())

#To check numeric columns
numeric_cols = ["open", "high", "low", "close", "volume", "dividends", "stock_splits"]
df[numeric_cols] = df[numeric_cols].interpolate(method="linear")

#To check missing values
print(df.isna().sum())

df.to_csv("MP_cleaned.csv")
print("Cleaned CSV saved!")
print(df)

#Exploratory Data Analysis

#Calculate Returns
df['log_return'] = np.log(df['close']/df['close'].shift(1))
df_returns = df['log_return'].dropna()
print(df_returns.head())
print("Mean return:", df_returns.mean())
print("Volatility:", df_returns.std())

#Plot
df['close'].plot(title="MP Close Price")
plt.show()

df_returns.plot(title="MP Daily Log Returns")
plt.show()

# =========================
# SADF INPUT SERIES
# =========================

y = np.log(df["close"]).dropna().values


# =========================
# FAST ADF FUNCTION
# =========================

def adf_stat(series):

    series = np.asarray(series) 

    # avoid tiny windows
    if len(series) < 10:
        return np.nan

    # first difference
    dy = np.diff(series)

    # lagged level
    y_lag = series[:-1]

    # align lengths
    dy = dy[1:]
    y_lag = y_lag[1:]

    # design matrix with intercept
    X = np.column_stack((np.ones(len(y_lag)), y_lag))

    try:

        # OLS estimation
        beta = np.linalg.inv(X.T @ X) @ (X.T @ dy)

        # residuals
        residuals = dy - X @ beta

        # variance estimate
        sigma2 = np.sum(residuals**2) / (len(dy) - X.shape[1])

        # covariance matrix
        var_beta = sigma2 * np.linalg.inv(X.T @ X)

        # standard errors
        se_beta = np.sqrt(np.diag(var_beta))

        # t-statistic for lagged level coefficient
        t_stat = beta[1] / se_beta[1]

        return t_stat

    except:
        return np.nan


# =========================
# GSADF FUNCTION
# =========================

def gsadf(series, min_window):

    T = len(series)

    max_stat = -np.inf

    for r2 in range(min_window, T):

        # progress tracker
        if r2 % 50 == 0:
           print(f"Processing r2 = {r2}/{T}")

        # step size = 2 for speed optimization
        for r1 in range(0, r2 - min_window, 2):

            window = series[r1:r2]

            stat = adf_stat(window)

            if not np.isnan(stat) and stat > max_stat:
                max_stat = stat

    return max_stat


# =========================
# MINIMUM WINDOW
# =========================

T = len(y)

min_window = int(0.01 * T + 1.8 * np.sqrt(T))

print("Min window:", min_window)


# =========================
# RUN GSADF
# =========================

gsadf_stat = gsadf(y, min_window)

print("GSADF statistic:", gsadf_stat)

# =========================
# MONTE CARLO CRITICAL VALUES
# =========================

def simulate_gsadf(T, min_window, n_sim=20):

    simulated_stats = []

    for sim in range(n_sim):

        # random walk under null
        eps = np.random.normal(0, 1, T)

        y_sim = np.cumsum(eps)

        stat = gsadf(y_sim, min_window)

        simulated_stats.append(stat)

        print(f"Simulation {sim+1}/{n_sim}")

    return simulated_stats

simulated_stats = simulate_gsadf(T, min_window, n_sim=20)

cv_90 = np.percentile(simulated_stats, 90)
cv_95 = np.percentile(simulated_stats, 95)
cv_99 = np.percentile(simulated_stats, 99)

print("90% CV:", cv_90)
print("95% CV:", cv_95)
print("99% CV:", cv_99)

if gsadf_stat > cv_95:
    print("Evidence of bubble behavior detected.")
else:
    print("No significant bubble evidence.")