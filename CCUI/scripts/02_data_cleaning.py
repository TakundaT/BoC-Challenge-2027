import pandas as pd


def clean_data(df: pd.DataFrame) -> pd.DataFrame:
    df = df.copy().sort_values("date").reset_index(drop=True)
    df = df.dropna(subset=["date"]).copy()

    numeric_columns = [
        "inflation_uncertainty",
        "job_loss_expectations",
        "consumer_confidence",
        "forecast_disagreement",
        "anxiety",
    ]

    for col in numeric_columns:
        df[col] = pd.to_numeric(df[col], errors="coerce")

    df = df.dropna(subset=numeric_columns, how="all").reset_index(drop=True)

    print(f"Rows in cleaned data: {len(df)}")
    print(df.isna().sum())

    return df


if __name__ == "__main__":
    from 01_data_import import load_data

    df = load_data()
    cleaned = clean_data(df)
    print(cleaned.head())
