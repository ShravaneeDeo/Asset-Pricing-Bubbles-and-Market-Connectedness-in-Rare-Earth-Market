
# ============================================================
# ILUKA RESOURCES (ILU.AX)
# Sample period: July 2016 – July 2026
# ============================================================

import yfinance as yf
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import os

# ============================================================
# DIRECTORIES
# ============================================================

data_dir = "Python/Data/ILU"
fig_dir = "Python/Figures/ILU"

os.makedirs(data_dir, exist_ok=True)
os.makedirs(fig_dir, exist_ok=True)

# ============================================================
# DOWNLOAD DATA
# ============================================================

ticker = yf.Ticker("ILU.AX")

df = ticker.history(
    start="2016-07-01",
    end="2026-08-01",
    auto_adjust=False
)

if df.empty:
    raise ValueError("No ILU data downloaded.")

# Save raw data
df.to_csv(os.path.join(data_dir, "ILU.csv"))

print("ILU raw data downloaded successfully.")

# ============================================================
# LOAD DATA
# ============================================================

df = pd.read_csv(os.path.join(data_dir, "ILU.csv"))

print(df.head())
print(df.info())

# ============================================================
# DATA CLEANING
# ============================================================

df["Date"] = pd.to_datetime(df["Date"], utc=True)

df = df.set_index("Date")

# Remove duplicate dates
df = df[~df.index.duplicated(keep="first")]

# Standardize column names
df.columns = [
    col.strip().lower().replace(" ", "_")
    for col in df.columns
]

# Convert numeric columns
numeric_cols = [
    "open", "high", "low", "close", "volume",
    "dividends", "stock_splits"
]

for col in numeric_cols:
    if col in df.columns:
        df[col] = pd.to_numeric(df[col], errors="coerce")

# Do not interpolate missing closing prices.
# Retain observed market prices.

print("\nMissing values:")
print(df.isna().sum())

# Remove observations without a closing price
df = df.dropna(subset=["close"])

# ============================================================
# SAMPLE PERIOD CHECK
# ============================================================

print("\nActual sample period:")
print("Start:", df.index.min())
print("End:", df.index.max())
print("Observations:", len(df))

# ============================================================
# CALCULATE DAILY LOG RETURNS
# ============================================================

df["log_return"] = np.log(
    df["close"] / df["close"].shift(1)
)

df_returns = df["log_return"].dropna()

print("\nDaily log-return statistics:")
print("Observations:", len(df_returns))
print("Mean return:", df_returns.mean())
print("Volatility:", df_returns.std())

# ============================================================
# SAVE CLEANED DATA
# ============================================================

df.to_csv(
    os.path.join(data_dir, "ILU_cleaned.csv")
)

print("\nCleaned ILU data saved.")

# ============================================================
# PLOT: ILU CLOSE PRICE
# ============================================================

plt.figure(figsize=(10, 5))

df["close"].plot()

plt.title("ILU Close Price")
plt.xlabel("Date")
plt.ylabel("Price (AUD)")

plt.tight_layout()

plt.savefig(
    os.path.join(fig_dir, "ILU_close_price.png"),
    dpi=300
)

plt.show()
plt.close()

# ============================================================
# PLOT: ILU DAILY LOG RETURNS
# ============================================================

plt.figure(figsize=(10, 5))

df_returns.plot()

plt.title("ILU Daily Log Returns")
plt.xlabel("Date")
plt.ylabel("Log Return")

plt.tight_layout()

plt.savefig(
    os.path.join(fig_dir, "ILU_daily_log_returns.png"),
    dpi=300
)

plt.show()
plt.close()

print("\nILU figures saved to:", fig_dir)
