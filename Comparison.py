import yfinance as yf
import pandas as pd
import numpy as np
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