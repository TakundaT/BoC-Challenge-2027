from pathlib import Path

import pandas as pd


def load_data(file_name: str = "sample_ccui_data.csv") -> pd.DataFrame:
    base = Path(__file__).resolve().parents[1]
    file_path = base / "data" / "raw" / file_name

    if not file_path.exists():
        raise FileNotFoundError(
            f"Data file not found: {file_path}. "
            "Place your dataset in CCUI/data/raw/ and update the filename."
        )

    df = pd.read_csv(file_path, parse_dates=["date"])

    required_columns = [
        "date",
        "inflation_uncertainty",
        "job_loss_expectations",
        "consumer_confidence",
        "forecast_disagreement",
        "anxiety",
    ]

    missing = [col for col in required_columns if col not in df.columns]
    if missing:
        raise ValueError(f"Missing required columns: {missing}")

    return df


if __name__ == "__main__":
    df = load_data()
    print(df.head())
