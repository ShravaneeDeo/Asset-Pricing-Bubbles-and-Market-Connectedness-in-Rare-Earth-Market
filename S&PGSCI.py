import yfinance as yf
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns
import numpy as np

# Data Cleaning 
# Create a ticker object for S&P GSCI
ticker = yf.Ticker("^SPGSCI")

# Download 5 years of historical data
df = ticker.history(period="5y")

# Save as CSV
df.to_csv("Com.csv")

# Print confirmation
print("Com.csv saved successfully!")

# Load the CSV
df = pd.read_csv("Com.csv")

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

df.to_csv("Com_cleaned.csv")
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
df['close'].plot(title="S&PGSCI Close Price")
plt.show()

df_returns.plot(title="S&PGSCI Daily Log Returns")
plt.show()