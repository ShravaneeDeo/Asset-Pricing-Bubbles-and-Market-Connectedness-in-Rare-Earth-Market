import yfinance as yf
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns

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