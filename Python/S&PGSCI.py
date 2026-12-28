
# ============================================================
# S&P GSCI (^SPGSCI)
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

data_dir = "Python/Data/GSCI"
fig_dir = "Python/Figures/GSCI"

os.makedirs(data_dir, exist_ok=True)
os.makedirs(fig_dir, exist_ok=True)

# ============================================================
# DOWNLOAD DATA
# ============================================================

ticker = yf.Ticker("^SPGSCI")

df = ticker.history(
    start="2016-07-01",
    end="2026-08-01",
    auto_adjust=False
)

if df.empty:
    raise ValueError("No S&P GSCI data downloaded.")

df.to_csv(os.path.join(data_dir, "GSCI.csv"))

print("S&P GSCI raw data downloaded successfully.")

# ============================================================
# LOAD DATA
# ============================================================

df = pd.read_csv(os.path.join(data_dir, "GSCI.csv"))

print(df.head())
print(df.info())

# ============================================================
# DATA CLEANING
# ============================================================

df["Date"] = pd.to_datetime(df["Date"], utc=True)

df = df.set_index("Date")

df = df[~df.index.duplicated(keep="first")]

df.columns = [
    col.strip().lower().replace(" ", "_")
    for col in df.columns
]

numeric_cols = [
    "open", "high", "low", "close", "volume",
    "dividends", "stock_splits"
]

for col in numeric_cols:
    if col in df.columns:
        df[col] = pd.to_numeric(df[col], errors="coerce")

print("\nMissing values:")
print(df.isna().sum())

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
    os.path.join(data_dir, "GSCI_cleaned.csv")
)

print("\nCleaned S&P GSCI data saved.")

# ============================================================
# PLOT: S&P GSCI CLOSE PRICE
# ============================================================

plt.figure(figsize=(10, 5))

df["close"].plot()

plt.title("S&P GSCI Close Price")
plt.xlabel("Date")
plt.ylabel("Index Level")

plt.tight_layout()

plt.savefig(
    os.path.join(fig_dir, "GSCI_close_price.png"),
    dpi=300
)

plt.show()
plt.close()

# ============================================================
# PLOT: S&P GSCI DAILY LOG RETURNS
# ============================================================

plt.figure(figsize=(10, 5))

df_returns.plot()

plt.title("S&P GSCI Daily Log Returns")
plt.xlabel("Date")
plt.ylabel("Log Return")

plt.tight_layout()

plt.savefig(
    os.path.join(fig_dir, "GSCI_daily_log_returns.png"),
    dpi=300
)

plt.show()
plt.close()

print("\nS&P GSCI figures saved to:", fig_dir)
