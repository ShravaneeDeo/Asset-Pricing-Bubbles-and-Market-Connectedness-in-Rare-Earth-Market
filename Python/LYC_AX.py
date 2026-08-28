# ============================================================
# LYNAS RARE EARTHS (LYC.AX)
# ============================================================

import yfinance as yf
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import os

# Directories
data_dir = "Python/Data/LYC"
fig_dir = "Python/Figures/LYC"

os.makedirs(data_dir, exist_ok=True)
os.makedirs(fig_dir, exist_ok=True)

# ============================================================
# DOWNLOAD DATA
# ============================================================

ticker = yf.Ticker("LYC.AX")

# Download 10 years of historical data
df = ticker.history(period="10y")

# Save raw data
df.to_csv(os.path.join(data_dir, "LYC.csv"))

print("LYC.csv saved successfully!")

# ============================================================
# LOAD DATA
# ============================================================

df = pd.read_csv(os.path.join(data_dir, "LYC.csv"))

# Inspect data
print(df.head())
print(df.info())

# ============================================================
# DATA CLEANING
# ============================================================

df["Date"] = pd.to_datetime(df["Date"], utc=True)

df = df.set_index("Date")

# Remove duplicate dates
df = df[~df.index.duplicated()]

# Standardize column names
df.columns = [
    col.strip().lower().replace(" ", "_")
    for col in df.columns
]

# Numeric columns
numeric_cols = [
    "open",
    "high",
    "low",
    "close",
    "volume",
    "dividends",
    "stock_splits"
]

# Interpolate missing values
df[numeric_cols] = df[numeric_cols].interpolate(
    method="linear"
)

# Check missing values
print(df.isna().sum())

# ============================================================
# CALCULATE LOG RETURNS
# ============================================================

df["log_return"] = np.log(
    df["close"] / df["close"].shift(1)
)

df_returns = df["log_return"].dropna()

print(df_returns.head())

print("Mean return:", df_returns.mean())
print("Volatility:", df_returns.std())

# ============================================================
# SAVE CLEANED DATA
# ============================================================

df.to_csv(
    os.path.join(data_dir, "LYC_cleaned.csv")
)

print("Cleaned LYC CSV saved!")

# ============================================================
# PLOT: LYC CLOSE PRICE
# ============================================================

plt.figure(figsize=(10, 5))

df["close"].plot()

plt.title("LYC Close Price")
plt.xlabel("Date")
plt.ylabel("Price")

plt.tight_layout()

plt.savefig(
    os.path.join(
        fig_dir,
        "LYC_close_price.png"
    ),
    dpi=300
)

plt.show()

# ============================================================
# PLOT: LYC DAILY LOG RETURNS
# ============================================================

plt.figure(figsize=(10, 5))

df_returns.plot()

plt.title("LYC Daily Log Returns")
plt.xlabel("Date")
plt.ylabel("Log Return")

plt.tight_layout()

plt.savefig(
    os.path.join(
        fig_dir,
        "LYC_daily_log_returns.png"
    ),
    dpi=300
)

plt.show()

print("LYC figures saved to:", fig_dir)