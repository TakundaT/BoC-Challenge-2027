from pathlib import Path

import pandas as pd


def load_data(file_name: str = "CES_DEMOGRAPHICS.csv") -> pd.DataFrame:
    """Load BoC survey data, skipping metadata rows."""
    base = Path(__file__).resolve().parents[1]
    file_path = base / "data" / "raw" / file_name

    if not file_path.exists():
        raise FileNotFoundError(
            f"Data file not found: {file_path}. "
            "Place your dataset in CCUI/data/raw/ and update the filename."
        )

    # For BoC survey files: skip metadata rows and read the observations table.
    if "CES" in file_name or "demographics" in file_name.lower():
        with open(file_path, encoding="utf-8-sig", errors="replace") as f:
            lines = f.readlines()

        header_index = None
        for i, line in enumerate(lines):
            if '"date"' in line.lower() and 'CES_' in line:
                header_index = i
                break

        if header_index is None:
            raise ValueError(f"Could not find BoC survey data header in {file_path}")

        df = pd.read_csv(file_path, skiprows=header_index, on_bad_lines="skip")
        if "date" in df.columns:
            df["date"] = pd.to_datetime(df["date"], errors="coerce")
    elif "Business_Outlook" in file_name:
        with open(file_path, encoding="utf-8-sig", errors="replace") as f:
            lines = f.readlines()

        header_index = None
        for i, line in enumerate(lines):
            if '"date"' in line.lower() and "INVESTMACHEQUIPHIGHER" in line:
                header_index = i
                break

        if header_index is None:
            raise ValueError(f"Could not find BOS data header in {file_path}")

        df = pd.read_csv(file_path, skiprows=header_index, on_bad_lines="skip")
        if "date" in df.columns:
            df["date"] = pd.PeriodIndex(df["date"], freq="Q").to_timestamp()
    else:
        df = pd.read_csv(file_path, parse_dates=["date"])

    return df


if __name__ == "__main__":
    df = load_data()
    print(df.head())
    print(df.columns[:10].tolist())