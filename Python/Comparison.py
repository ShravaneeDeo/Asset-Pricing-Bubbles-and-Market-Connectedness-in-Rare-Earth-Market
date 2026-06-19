import yfinance as yf
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns

tickers = ["MP", "LYC.AX", "ILU.AX", "^GSPC", "^SPGSCI"]

# Download 5 years of historical close prices
data = yf.download(tickers, period="5y", auto_adjust=True)['Close']

# Drop rows with any missing values
data = data.dropna()

# Ensure all data is numeric
data = data.apply(pd.to_numeric, errors='coerce')

# Calculate daily log returns
returns = np.log(data / data.shift(1)).dropna()
print("Log returns:")
print(returns.head())

# Correlation matrix
corr_matrix = returns.corr()
print("Correlation matrix:")
print(corr_matrix)

# Plot heatmap
plt.figure(figsize=(8,6))
sns.heatmap(corr_matrix, annot=True, cmap="coolwarm")
plt.title("Correlation Matrix of Returns")
plt.show()

# -------------------------
# Plot Closing Prices
# -------------------------
plt.figure(figsize=(10,6))
for col in data.columns:
    plt.plot(data.index, data[col], label=col)

plt.title("Closing Prices")
plt.xlabel("Date")
plt.ylabel("Price")
plt.legend()
plt.show()

# -------------------------
# Plot Log Returns
# -------------------------
plt.figure(figsize=(10,6))
for col in returns.columns:
    plt.plot(returns.index, returns[col], label=col)

plt.title("Log Returns")
plt.xlabel("Date")
plt.ylabel("Log Return")
plt.legend()
plt.show()

# -------------------------
# Subplots (cleaner view)
# -------------------------
data.plot(subplots=True, figsize=(10,8), title="Closing Prices")
plt.tight_layout()
plt.show()

returns.plot(subplots=True, figsize=(10,8), title="Log Returns")
plt.tight_layout()
plt.show()

# -------------------------
# Normalized Prices
# -------------------------
normalized = data / data.iloc[0]

plt.figure(figsize=(10,6))
for col in normalized.columns:
    plt.plot(normalized.index, normalized[col], label=col)

plt.title("Normalized Prices (Base = 1)")
plt.legend()
plt.show()