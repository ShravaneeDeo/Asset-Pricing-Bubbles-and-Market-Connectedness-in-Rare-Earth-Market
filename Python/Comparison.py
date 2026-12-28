
# ============================================================
# COMPARISON ANALYSIS
# Monthly prices, returns, correlations and normalized prices
# Sample period: July 2016 – July 2026
# ============================================================

import os
import yfinance as yf
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns

# ============================================================
# DIRECTORIES AND SAMPLE PERIOD
# ============================================================

data_dir = "Python/Data/Comparison"
fig_dir = "Python/Figures/Comparison"

os.makedirs(data_dir, exist_ok=True)
os.makedirs(fig_dir, exist_ok=True)

analysis_start = "2020-11-19"
analysis_end = "2026-08-01"  # Exclusive

# ============================================================
# DOWNLOAD FINANCIAL ASSET DATA
# ============================================================

tickers = [
    "MP",
    "LYC.AX",
    "ILU.AX",
    "REMX",
    "^GSPC",
    "^SPGSCI"
]

print("yfinance version:", yf.__version__)

data_raw = yf.download(
    tickers,
    start=analysis_start,
    end=analysis_end,
    auto_adjust=True,
    progress=True
)

if data_raw.empty:
    raise ValueError("No financial asset data downloaded.")

# Extract adjusted closing prices
if isinstance(data_raw.columns, pd.MultiIndex):
    if "Close" in data_raw.columns.get_level_values(0):
        data = data_raw["Close"]
    elif "Close" in data_raw.columns.get_level_values(1):
        data = data_raw.xs("Close", axis=1, level=1)
    else:
        raise ValueError("Close prices not found in downloaded data.")
else:
    data = data_raw[["Close"]]
    data.columns = [tickers[0]]

data = data.apply(pd.to_numeric, errors="coerce")

# Monthly prices: last available observation of each month
data_monthly = data.resample("ME").last()

# Remove timezone information
data_monthly.index = data_monthly.index.tz_localize(None)

# Rename columns
data_monthly = data_monthly.rename(
    columns={
        "LYC.AX": "LYC",
        "ILU.AX": "ILU",
        "^GSPC": "SPX",
        "^SPGSCI": "GSCI"
    }
)

print("\nFinancial asset monthly prices:")
print(data_monthly.head())

# ============================================================
# LOAD CHINA RARE EARTH PRICE INDEX
# ============================================================

china = pd.read_csv("Rare Earth Price Index.csv")

date_col = next(
    (
        c for c in china.columns
        if c.lower() in ["date", "month"]
    ),
    None
)

price_col = next(
    (
        c for c in china.columns
        if c.lower() in [
            "price",
            "value",
            "rare.earth.price.index"
        ]
    ),
    None
)

if date_col is None:
    raise ValueError("Could not find date column in China Rare Earth CSV.")

if price_col is None:
    numeric_cols = china.select_dtypes(
        include=np.number
    ).columns

    if len(numeric_cols) == 0:
        raise ValueError("Could not find price column in China Rare Earth CSV.")

    price_col = numeric_cols[0]

china[date_col] = pd.to_datetime(
    china[date_col],
    errors="coerce",
    utc=True
).dt.tz_localize(None)

china[price_col] = pd.to_numeric(
    china[price_col],
    errors="coerce"
)

print("\nChina CSV parsing checks:")
print("Unparseable dates:", china[date_col].isna().sum())
print("Unparseable prices:", china[price_col].isna().sum())

china = china.dropna(
    subset=[date_col, price_col]
).set_index(date_col)

china = china.loc[
    (china.index >= analysis_start) &
    (china.index < analysis_end)
]

china = china[[price_col]].rename(
    columns={price_col: "REI"}
)

china = china.resample("ME").last()

print("\nChina Rare Earth Index:")
print(china.head())
print("Observations:", len(china))

# ============================================================
# LOAD INDUSTRIAL METALS INDEX FROM FRED
# ============================================================

metals_url = (
    "https://fred.stlouisfed.org/graph/"
    "fredgraph.csv?id=PMETAINDEXM"
)

metals = pd.read_csv(metals_url)

metals_date = metals.columns[0]
metals_value_col = metals.columns[1]

metals[metals_date] = pd.to_datetime(
    metals[metals_date],
    errors="coerce",
    utc=True
).dt.tz_localize(None)

metals[metals_value_col] = pd.to_numeric(
    metals[metals_value_col],
    errors="coerce"
)

metals = metals.dropna(
    subset=[metals_date, metals_value_col]
).set_index(metals_date)

metals = metals.loc[
    (metals.index >= analysis_start) &
    (metals.index < analysis_end)
]

metals = metals[[metals_value_col]].rename(
    columns={metals_value_col: "METL"}
)

metals = metals.resample("ME").last()

print("\nIndustrial Metals Index:")
print(metals.describe())
print("Observations:", len(metals))

# ============================================================
# MERGE ALL EIGHT SERIES
# ============================================================

data_monthly = (
    data_monthly
    .join(china, how="inner")
    .join(metals, how="inner")
)

# Require complete observations across all eight series
data_monthly = data_monthly.dropna()

expected_columns = [
    "MP",
    "LYC",
    "ILU",
    "REMX",
    "SPX",
    "GSCI",
    "REI",
    "METL"
]

missing_columns = [
    col for col in expected_columns
    if col not in data_monthly.columns
]

if missing_columns:
    raise ValueError(
        f"Missing expected series: {missing_columns}"
    )

data_monthly = data_monthly[expected_columns]

if data_monthly.empty:
    raise ValueError(
        "The common monthly dataset is empty. "
        "Check the date ranges and source data."
    )

# ============================================================
# FINAL DATASET CHECK
# ============================================================

print("\n========================================")
print("FINAL COMMON MONTHLY PRICE DATASET")
print("========================================")

print("Start:", data_monthly.index.min())
print("End:", data_monthly.index.max())
print("Price observations:", len(data_monthly))
print("Assets:", data_monthly.columns.tolist())

print("\nMissing values:")
print(data_monthly.isna().sum())

print("\nFirst observations:")
print(data_monthly.head())

print("\nLast observations:")
print(data_monthly.tail())

data_monthly.to_csv(
    os.path.join(
        data_dir,
        "comparison_monthly_prices.csv"
    )
)

# ============================================================
# CALCULATE MONTHLY LOG RETURNS
# ============================================================

returns = np.log(
    data_monthly / data_monthly.shift(1)
).dropna()

print("\n========================================")
print("MONTHLY LOG RETURNS")
print("========================================")

print("Start:", returns.index.min())
print("End:", returns.index.max())
print("Observations:", len(returns))

print(returns.head())

returns.to_csv(
    os.path.join(
        data_dir,
        "comparison_monthly_log_returns.csv"
    )
)

# ============================================================
# CORRELATION MATRIX
# ============================================================

corr_matrix = returns.corr()

print("\n========================================")
print("CORRELATION MATRIX")
print("========================================")

print(corr_matrix.round(4))

corr_matrix.to_csv(
    os.path.join(
        data_dir,
        "comparison_monthly_correlation_matrix.csv"
    )
)

# ============================================================
# PAIRWISE CORRELATIONS
# ============================================================

correlation_text = []

for i, asset_1 in enumerate(corr_matrix.columns):

    for asset_2 in corr_matrix.columns[i + 1:]:

        correlation = corr_matrix.loc[
            asset_1,
            asset_2
        ]

        print(
            f"{asset_1} and {asset_2}: "
            f"{correlation:.3f}"
        )

        correlation_text.append({
            "Asset 1": asset_1,
            "Asset 2": asset_2,
            "Correlation": correlation
        })

pd.DataFrame(correlation_text).to_csv(
    os.path.join(
        data_dir,
        "pairwise_correlations.csv"
    ),
    index=False
)

# ============================================================
# CORRELATION HEATMAP
# ============================================================

heatmap_labels = {
    "ILU": "ILU",
    "LYC": "LYC",
    "MP": "MP",
    "REMX": "REMX",
    "SPX": "SPX",
    "GSCI": "GSCI",
    "REI": "China REE",
    "METL": "Industrial Metals"
}

corr_plot = corr_matrix.rename(
    index=heatmap_labels,
    columns=heatmap_labels
)

plt.figure(figsize=(9, 8))

sns.heatmap(
    corr_plot,
    annot=True,
    cmap="coolwarm",
    fmt=".2f",
    square=True
)

plt.title("Monthly Return Correlations")
plt.xticks(rotation=45, ha="right")
plt.yticks(rotation=0)

plt.tight_layout()

plt.savefig(
    os.path.join(
        fig_dir,
        "correlation_matrix.png"
    ),
    dpi=300,
    bbox_inches="tight"
)

plt.show()
plt.close()

# ============================================================
# NORMALIZED PRICE SERIES
# Base = 1 at the first common monthly observation
# ============================================================

normalized = (
    data_monthly / data_monthly.iloc[0]
)

normalized.to_csv(
    os.path.join(
        data_dir,
        "comparison_normalized_prices.csv"
    )
)

plt.figure(figsize=(11, 6))

for col in normalized.columns:

    plt.plot(
        normalized.index,
        normalized[col],
        label=col
    )

plt.title("Normalized Prices (Base = 1)")
plt.xlabel("Date")
plt.ylabel("Normalized Price")
plt.legend()

plt.tight_layout()

plt.savefig(
    os.path.join(
        fig_dir,
        "normalized_prices.png"
    ),
    dpi=300,
    bbox_inches="tight"
)

plt.show()
plt.close()

# ============================================================
# MONTHLY DESCRIPTIVE STATISTICS
# ============================================================

summary = pd.DataFrame({
    "Mean Return": returns.mean(),
    "Volatility": returns.std(),
    "Observations": returns.count()
})

print("\n========================================")
print("MONTHLY SUMMARY STATISTICS")
print("========================================")

print(summary)

summary.to_csv(
    os.path.join(
        data_dir,
        "comparison_summary_statistics.csv"
    )
)

# ============================================================
# FINAL REPORT
# ============================================================

print("\n========================================")
print("COMPARISON ANALYSIS COMPLETE")
print("========================================")

print(
    "Price sample:",
    data_monthly.index.min(),
    "to",
    data_monthly.index.max()
)

print(
    "Return sample:",
    returns.index.min(),
    "to",
    returns.index.max()
)

print("Price observations:", len(data_monthly))
print("Return observations:", len(returns))

print("\nFigures saved to:")
print(fig_dir)

print("\nDatasets saved to:")
print(data_dir)

