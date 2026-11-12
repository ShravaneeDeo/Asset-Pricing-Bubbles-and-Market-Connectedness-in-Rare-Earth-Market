# ============================================================
# REMX MATERIALS (REMX)
# ============================================================

import yfinance as yf
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import os

data_dir = "Python/Data/REMX"
fig_dir = "Python/Figures/REMX"

os.makedirs(data_dir, exist_ok=True)
os.makedirs(fig_dir, exist_ok=True)

ticker = yf.Ticker("REMX")
df = ticker.history(period="5y")

df.to_csv(os.path.join(data_dir, "REMX.csv"))

df = pd.read_csv(os.path.join(data_dir, "REMX.csv"))

print(df.head())
print(df.info())

df["Date"] = pd.to_datetime(df["Date"], utc=True)
df = df.set_index("Date")
df = df[~df.index.duplicated()]

df.columns = [col.strip().lower().replace(" ", "_") for col in df.columns]

numeric_cols = ["open", "high", "low", "close", "volume",
                "dividends", "stock_splits"]

df[numeric_cols] = df[numeric_cols].interpolate(method="linear")

print(df.isna().sum())

df["log_return"] = np.log(df["close"] / df["close"].shift(1))
df_returns = df["log_return"].dropna()

print("Mean return:", df_returns.mean())
print("Volatility:", df_returns.std())

df.to_csv(os.path.join(data_dir, "REMX_cleaned.csv"))

# Price plot
plt.figure(figsize=(10, 5))
df["close"].plot()
plt.title("REMX Close Price")
plt.xlabel("Date")
plt.ylabel("Price")
plt.tight_layout()
plt.savefig(os.path.join(fig_dir, "REMX_close_price.png"), dpi=300)
plt.show()

# Return plot
plt.figure(figsize=(10, 5))
df_returns.plot()
plt.title("REMX Daily Log Returns")
plt.xlabel("Date")
plt.ylabel("Log Return")
plt.tight_layout()
plt.savefig(os.path.join(fig_dir, "REMX_daily_log_returns.png"), dpi=300)
plt.show()