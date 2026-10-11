import pandas as pd
from pathlib import Path
import urllib.request
import io


def fetch_epu_from_fred() -> pd.DataFrame:
    """
    Fetch the Economic Policy Uncertainty Index for Canada from FRED.
    
    Source: https://fred.stlouisfed.org/series/CANEPUINDXM
    Returns monthly data.
    """
    url = "https://fred.stlouisfed.org/data/CANEPUINDXM.csv"
    
    try:
        with urllib.request.urlopen(url) as response:
            data = response.read().decode('utf-8')
        df = pd.read_csv(io.StringIO(data))
        df.columns = ['date', 'epu_index']
        df['date'] = pd.to_datetime(df['date'])
        df = df.sort_values('date').reset_index(drop=True)
        print(f"Fetched EPU data: {len(df)} rows from {df['date'].min().date()} to {df['date'].max().date()}")
        return df
    except Exception as e:
        print(f"Error fetching EPU from FRED: {e}")
        return None


def resample_to_quarterly(df: pd.DataFrame, value_col: str = 'epu_index') -> pd.DataFrame:
    """
    Resample monthly data to quarterly averages, aligned to quarter-start dates.
    
    Args:
        df: DataFrame with 'date' and value_col
        value_col: name of the column to aggregate
    
    Returns:
        DataFrame with quarterly data at the start of each quarter (e.g., 2014-10-01)
    """
    df = df.copy()
    df.set_index('date', inplace=True)
    
    # Resample to quarter starts (QS) and take the mean
    quarterly = df[[value_col]].resample('QS').mean()
    quarterly.reset_index(inplace=True)
    quarterly.columns = ['date', value_col]
    
    return quarterly


def save_epu(df: pd.DataFrame, output_dir: str = "CCUI/data/processed") -> None:
    """Save EPU data to CSV."""
    output_path = Path(output_dir) / "epu_index.csv"
    output_path.parent.mkdir(parents=True, exist_ok=True)
    df.to_csv(output_path, index=False)
    print(f"EPU data saved to {output_path}")


if __name__ == "__main__":
    print("Fetching EPU Index from FRED...")
    epu_monthly = fetch_epu_from_fred()
    
    if epu_monthly is not None:
        print("\nResampling to quarterly...")
        epu_quarterly = resample_to_quarterly(epu_monthly)
        print(epu_quarterly)
        
        print("\nSaving EPU data...")
        save_epu(epu_quarterly)
    else:
        print("Failed to fetch EPU data.")
