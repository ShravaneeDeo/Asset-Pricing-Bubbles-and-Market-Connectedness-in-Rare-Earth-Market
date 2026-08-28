import os
import yfinance as yf
import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns

data_dir = "Python/Data/Comparison"
fig_dir = "Python/Figures/Comparison"

os.makedirs(data_dir, exist_ok=True)
os.makedirs(fig_dir, exist_ok=True)

# NOTE: Sample period is deliberately restricted to 2021-2026, rather than
# each asset's full available history (as used in the R GSADF/DY pipeline),
# because MP Materials' trading history begins in 2020/2021. This ensures
# all pairwise correlations below are computed over a COMMON sample across
# all six series -- correlation over mismatched windows is not meaningful.
# This differs intentionally from the bubble-detection and spillover
# analyses (R pipeline), which use each asset's full available history.
analysis_start = "2021-01-01"
analysis_end = "2026-08-01"

tickers = ["MP", "LYC.AX", "ILU.AX", "REMX", "^GSPC", "^SPGSCI"]

print(f"yfinance version: {yf.__version__}")

data_raw = yf.download(
    tickers,
    start=analysis_start,
    end=analysis_end,
    auto_adjust=True
)

# ---- SANITY CHECK: confirm column structure before selecting "Close" ----
# yfinance's multi-ticker download returns MultiIndex columns whose level
# order has changed across versions. Fail loudly and early rather than
# silently producing an empty/malformed DataFrame.
print("Downloaded column structure (first 10):", data_raw.columns[:10].tolist())
assert "Close" in data_raw.columns.get_level_values(0), (
    f"Unexpected column structure from yf.download -- 'Close' not found at "
    f"top level. Got: {data_raw.columns.tolist()[:5]}. "
    f"You may need data_raw.xs('Close', axis=1, level=1) instead."
)

data = data_raw["Close"]

data = data.apply(pd.to_numeric, errors="coerce")
data_monthly = data.resample("ME").last()
data_monthly.index = data_monthly.index.tz_localize(None)

data_monthly = data_monthly.rename(columns={
    "LYC.AX": "LYC",
    "ILU.AX": "ILU",
    "^GSPC": "SPX",
    "^SPGSCI": "GSCI"
})
print("COLUMNS RIGHT AFTER RENAME:", data_monthly.columns.tolist())  # ADD THIS

print("\nYahoo Finance data loaded.")
print(data_monthly.head())

china = pd.read_csv("Rare Earth Price Index.csv")

date_col = next(
    (c for c in china.columns if c.lower() in ["date", "month"]),
    None
)

price_col = next(
    (c for c in china.columns
     if c.lower() in ["price", "value", "rare.earth.price.index"]),
    None
)

if date_col is None:
    raise ValueError("Could not find date column in China Rare Earth CSV.")

if price_col is None:
    numeric_cols = china.select_dtypes(include=np.number).columns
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

# ---- SANITY CHECK: confirm parsing didn't silently drop/corrupt rows ----
# This CSV was already validated against the R pipeline (no parse failures,
# no truncation artifacts). This check just confirms Python's parsing
# logic agrees with R's -- i.e. it isn't silently dropping rows R kept.
n_bad_dates = china[date_col].isna().sum()
n_bad_prices = china[price_col].isna().sum()
print(f"\nChina CSV: rows with unparseable dates: {n_bad_dates}, "
      f"unparseable prices: {n_bad_prices} (out of {len(china)} total rows)")

china = china.dropna(
    subset=[date_col, price_col]
).set_index(date_col)

china = china.loc[
    (china.index >= analysis_start) &
    (china.index < analysis_end)
]

china = china[[price_col]].rename(
    columns={price_col: "REI"}   # Rare Earth Index
)
china = china.resample("ME").last()

print(f"China rows after cleaning and date-range filter: {len(china)}")
print(f"Remaining NaN in price column: {china['REI'].isna().sum()}")
print("\nChina Rare Earth Index loaded.")

metals_url = "https://fred.stlouisfed.org/graph/fredgraph.csv?id=PMETAINDEXM"

metals = pd.read_csv(metals_url)

metals_date = metals.columns[0]
metals_value_col = metals.columns[1]  # don't assume it's literally "PMETAINDEXM"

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

# ---- SANITY CHECK: confirm FRED pull returned sensible, current data ----
print("\nIndustrial Metals Index (FRED) sanity check:")
print(metals[["METL"]].describe())
print(f"NaN count: {metals['METL'].isna().sum()}")
print("Head:\n", metals.head())
print("Tail:\n", metals.tail())

print("\nIndustrial Metals Index loaded.")

data_monthly = (
    data_monthly
    .join(china, how="inner")
    .join(metals, how="inner")
    .dropna()
)

print("\n========================================")
print("FINAL ANALYSIS DATASET")
print("========================================")
print("Start:", data_monthly.index.min())
print("End:", data_monthly.index.max())
print("Observations:", len(data_monthly))
print(data_monthly.columns.tolist())
print(data_monthly.head())

data_monthly.to_csv(
    os.path.join(data_dir, "comparison_monthly_prices.csv")
)

returns = np.log(
    data_monthly / data_monthly.shift(1)
).dropna()

returns.to_csv(
    os.path.join(data_dir, "comparison_monthly_log_returns.csv")
)

print("\nMonthly log returns:")
print(returns.head())

corr_matrix = returns.corr()

print("\n========================================")
print("CORRELATION MATRIX")
print("========================================")
print(corr_matrix)

corr_matrix.to_csv(
    os.path.join(
        data_dir,
        "comparison_monthly_correlation_matrix.csv"
    )
)

correlation_text = []

for i, asset_1 in enumerate(corr_matrix.columns):
    for asset_2 in corr_matrix.columns[i + 1:]:
        correlation = corr_matrix.loc[asset_1, asset_2]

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

heatmap_labels = {
    "ILU": "ILU",
    "LYC": "LYC",
    "MP": "MP",
    "REMX": "REMX",
    "SPX": "SPX",
    "GSCI": "GSCI",
    "REI": "REI",
    "METL": "METL"
}

corr_plot = corr_matrix.rename(
    index=heatmap_labels,
    columns=heatmap_labels
)

plt.figure(figsize=(8, 7))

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

normalized = data_monthly / data_monthly.iloc[0]

normalized.to_csv(
    os.path.join(
        data_dir,
        "comparison_normalized_prices.csv"
    )
)

plt.figure(figsize=(10, 6))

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

summary = pd.DataFrame({
    "Mean Return": returns.mean(),
    "Volatility": returns.std(),
    "Observations": returns.count()
})

print("\n========================================")
print("SUMMARY STATISTICS")
print("========================================")
print(summary)

summary.to_csv(
    os.path.join(
        data_dir,
        "comparison_summary_statistics.csv"
    )
)

print("\nComparison analysis complete.")
print(
    "\nAnalysis period:",
    data_monthly.index.min(),
    "to",
    data_monthly.index.max()
)

print("\nFigures saved to:")
print(fig_dir)

print("\nDatasets saved to:")
print(data_dir)
