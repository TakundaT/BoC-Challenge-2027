import io
import ssl
import urllib.request
from pathlib import Path

import pandas as pd

try:
    import certifi

    SSL_CONTEXT = ssl.create_default_context(cafile=certifi.where())
except ImportError:  # certifi not installed; fall back to system certs
    SSL_CONTEXT = ssl.create_default_context()

FRED_URL = "https://fred.stlouisfed.org/graph/fredgraph.csv?id=CANEPUINDXM"


def fetch_epu_from_fred() -> pd.DataFrame | None:
    """
    Fetch the Economic Policy Uncertainty Index for Canada from FRED.

    Source: https://fred.stlouisfed.org/series/CANEPUINDXM
    Returns monthly data.
    """
    try:
        with urllib.request.urlopen(FRED_URL, context=SSL_CONTEXT, timeout=30) as response:
            data = response.read().decode("utf-8")
        df = pd.read_csv(io.StringIO(data))
        # FRED names the columns observation_date / CANEPUINDXM; rename by position
        df.columns = ["date", "epu_index"]
        df["date"] = pd.to_datetime(df["date"])
        df["epu_index"] = pd.to_numeric(df["epu_index"], errors="coerce")
        df = df.dropna(subset=["epu_index"]).sort_values("date").reset_index(drop=True)
        print(
            f"Fetched EPU data: {len(df)} rows from "
            f"{df['date'].min().date()} to {df['date'].max().date()}"
        )
        return df
    except Exception as e:
        print(f"Error fetching EPU from FRED: {e}")
        return None


def resample_to_quarterly(df: pd.DataFrame, value_col: str = "epu_index") -> pd.DataFrame:
    """
    Resample monthly data to quarterly averages, aligned to quarter-start dates
    (e.g., 2014-10-01), matching the survey dates.

    Only quarters with all 3 monthly observations are kept, so a partial
    quarter (e.g., October alone) is never reported as a quarterly value.
    """
    df = df.copy().set_index("date")
    resampled = df[value_col].resample("QS")
    quarterly = pd.DataFrame({value_col: resampled.mean(), "n_months": resampled.count()})

    incomplete = quarterly[quarterly["n_months"] < 3]
    if not incomplete.empty:
        print(
            "Dropping incomplete quarters (fewer than 3 months): "
            + ", ".join(f"{d.date()} ({n} month(s))" for d, n in incomplete["n_months"].items())
        )
    quarterly = quarterly[quarterly["n_months"] == 3].drop(columns="n_months")
    quarterly = quarterly.reset_index()
    quarterly.columns = ["date", value_col]
    return quarterly


def save_epu(df: pd.DataFrame, output_dir: str = "CCUI/data/raw") -> None:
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
