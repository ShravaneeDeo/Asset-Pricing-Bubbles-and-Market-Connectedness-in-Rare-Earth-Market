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

y = np.log(df["close"]).dropna()
y = y.values

def adf_stat(series):
    """
    Returns ADF t-statistic for lagged level
    """

    series = np.asarray(series)

    dy = np.diff(series)
    y_lag = series[:-1]

    X = sm.add_constant(y_lag)

    model = sm.OLS(dy, X).fit()

    return model.tvalues[1]

def sadf(series, min_window):
    T = len(series)
    stats = []

    for end in range(min_window, T):
        window = series[:end]
        stats.append(adf_stat(window))

    return max(stats)

T = len(y)

min_window = int(0.01 * T + 1.8 * np.sqrt(T))
print("Min window:", min_window)

sadf_stat = sadf(y, min_window)
#gsadf_stat = gsadf(y, min_window)

print("SADF statistic:", sadf_stat)
#print("GSADF statistic:", gsadf_stat)