import yfinance as yf
import pandas as pd 
import numpy as np
import matplotlib.pyplot as plt 

# Data Cleaning 
# Create a ticker object for USA Rare Earth
ticker = "USAR"

# Download 5 years of historical data
df = yf.download(ticker, period="5y", auto_adjust =True)

# Save as CSV
df.to_csv("USAR.csv")

# Print confirmation
print("USAR.csv saved successfully!")

# Load the CSV 
df = pd.read_csv("USAR.csv", index_col=0, parse_dates=True) 

# Inspect the first few rows 
print(df.head()) # first 5 rows 
print(df.shape) # number of rows and columns 
print(df.columns) # see the column names 

# Check column types and missing values 
print(df.info())

df = df[~df.index.duplicated()]  # remove duplicate dates

df.columns = [col.strip().lower().replace(" ", "_") for col in df.columns]
print("Columns after standardization:", df.columns)

# Identify numeric columns
numeric_cols = ["open", "high", "low", "close", "volume"]
existing_numeric_cols = [col for col in numeric_cols if col in df.columns]

# Convert to numeric first
for col in existing_numeric_cols:
    df[col] = pd.to_numeric(df[col], errors='coerce')

# Interpolate missing numeric values
df[existing_numeric_cols] = df[existing_numeric_cols].interpolate(method="linear")

#To check missing values
print(df.isna().sum())

df.to_csv("USAR_cleaned.csv")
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
df['close'].plot(title="USAR Close Price")
plt.show()

df_returns.plot(title="USAR Daily Log Returns")
plt.show()