# ============================================================
# ILUKA RESOURCES (ILU.AX)
# ============================================================

import yfinance as yf
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import os

# Directories
data_dir = "Python/Data/ILU"
fig_dir = "Python/Figures/ILU"

os.makedirs(data_dir, exist_ok=True)
os.makedirs(fig_dir, exist_ok=True)

# Download data
ticker = yf.Ticker("ILU.AX")
df = ticker.history(period="10y")

# Save raw data
df.to_csv(os.path.join(data_dir, "ILU.csv"))

# Load data
df = pd.read_csv(os.path.join(data_dir, "ILU.csv"))

# Inspect
print(df.head())
print(df.info())

# Clean dates
df["Date"] = pd.to_datetime(df["Date"], utc=True)
df = df.set_index("Date")
df = df[~df.index.duplicated()]

# Standardize column names
df.columns = [col.strip().lower().replace(" ", "_") for col in df.columns]

# Interpolate numeric columns
numeric_cols = ["open", "high", "low", "close", "volume",
                "dividends", "stock_splits"]

df[numeric_cols] = df[numeric_cols].interpolate(method="linear")

print(df.isna().sum())

# Calculate log returns
df["log_return"] = np.log(df["close"] / df["close"].shift(1))
df_returns = df["log_return"].dropna()

print("Mean return:", df_returns.mean())
print("Volatility:", df_returns.std())

# Save cleaned data
df.to_csv(os.path.join(data_dir, "ILU_cleaned.csv"))

# Price plot
plt.figure(figsize=(10, 5))
df["close"].plot()
plt.title("ILU Close Price")
plt.xlabel("Date")
plt.ylabel("Price")
plt.tight_layout()
plt.savefig(os.path.join(fig_dir, "ILU_close_price.png"), dpi=300)
plt.show()

# Return plot
plt.figure(figsize=(10, 5))
df_returns.plot()
plt.title("ILU Daily Log Returns")
plt.xlabel("Date")
plt.ylabel("Log Return")
plt.tight_layout()
plt.savefig(os.path.join(fig_dir, "ILU_daily_log_returns.png"), dpi=300)
plt.show()