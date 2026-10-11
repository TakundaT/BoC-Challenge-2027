import pandas as pd


def extract_aggregate_variables(df: pd.DataFrame) -> pd.DataFrame:
    """
    Extract only the aggregate (non-demographic) BoC survey variables.
    
    Maps BoC columns to CCUI components:
    - CES_C2_UNCERTAINTY_SHORT_TERM → inflation_uncertainty
    - CES_C4_LOSE_JOB → job_loss_expectation
    - CES_C5_INCOME → income_expectation
    - CES_C15_FUTURE → financial_outlook
    """
    mapping = {
        'date': 'date',
        'CES_C2_UNCERTAINTY_SHORT_TERM': 'inflation_uncertainty',
        'CES_C4_LOSE_JOB': 'job_loss_expectation',
        'CES_C5_INCOME': 'income_expectation',
        'CES_C15_FUTURE': 'financial_outlook',
    }
    
    # Keep only columns that exist
    cols_to_use = [c for c in mapping.keys() if c in df.columns]
    result = df[cols_to_use].copy()
    
    # Rename to clean names
    rename_map = {c: mapping[c] for c in cols_to_use}
    result.rename(columns=rename_map, inplace=True)
    
    return result


def clean_data(df: pd.DataFrame) -> pd.DataFrame:
    """Clean and prepare the extracted survey data."""
    df = df.copy().sort_values("date").reset_index(drop=True)
    df = df.dropna(subset=["date"]).copy()

    numeric_columns = [col for col in df.columns if col != "date"]
    for col in numeric_columns:
        df[col] = pd.to_numeric(df[col], errors="coerce")

    df = df.dropna(subset=numeric_columns, how="all").reset_index(drop=True)

    print(f"\nCleaned data: {len(df)} rows, {len(df.columns)} columns")
    print(f"Date range: {df['date'].min().date()} to {df['date'].max().date()}")
    print(f"\nFirst 5 rows:")
    print(df.head())
    print(f"\nMissing values per column:")
    print(df.isna().sum())
    
    return df


if __name__ == "__main__":
    from data_import import load_data

    print("Loading raw BoC survey...")
    raw = load_data()
    print(f"Raw data: {raw.shape}")

    print("\nExtracting aggregate variables...")
    selected = extract_aggregate_variables(raw)
    print(f"Selected columns: {selected.columns.tolist()}")
    print(f"Selected data: {selected.shape}")

    print("\nCleaning data...")
    cleaned = clean_data(selected)
    
    print(f"\nLast 5 rows:")
    print(cleaned.tail())