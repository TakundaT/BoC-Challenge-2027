import pandas as pd
from pathlib import Path
from pytrends.request import TrendReq
import time


def fetch_google_trends(keywords: list, country: str = "CA", timeframe: str = "2014-10-01 2026-04-30") -> pd.DataFrame:
    """
    Fetch Google Trends data for a list of keywords.
    
    Args:
        keywords: list of search terms (e.g., ["recession", "layoffs", "inflation"])
        country: two-letter country code (CA for Canada)
        timeframe: date range as "YYYY-MM-DD YYYY-MM-DD"
    
    Returns:
        DataFrame with date and interest index for each keyword
    """
    pytrends = TrendReq(hl="en-US", tz=360)
    
    try:
        print(f"Fetching Google Trends for: {keywords}")
        pytrends.build_request(kw_list=keywords, cat=0, timeframe=timeframe, geo=country)
        df = pytrends.interest_over_time()
        
        if df.empty:
            print("No data returned from Google Trends.")
            return None
        
        df = df.drop(columns=['isPartial'], errors='ignore')
        df.reset_index(inplace=True)
        df.columns = ['date'] + keywords
        
        print(f"Fetched Google Trends data: {len(df)} rows from {df['date'].min().date()} to {df['date'].max().date()}")
        return df
    except Exception as e:
        print(f"Error fetching Google Trends: {e}")
        return None


def resample_to_quarterly(df: pd.DataFrame, value_cols: list) -> pd.DataFrame:
    """
    Resample weekly/daily data to quarterly averages, aligned to quarter-start dates.
    
    Args:
        df: DataFrame with 'date' and value columns
        value_cols: list of columns to aggregate
    
    Returns:
        DataFrame with quarterly data at the start of each quarter
    """
    df = df.copy()
    df.set_index('date', inplace=True)
    
    # Resample to quarter starts (QS) and take the mean
    quarterly = df[value_cols].resample('QS').mean()
    quarterly.reset_index(inplace=True)
    
    return quarterly


def save_trends(df: pd.DataFrame, keywords: list, output_dir: str = "CCUI/data/processed") -> None:
    """Save Google Trends data to CSV."""
    filename = f"google_trends_{'_'.join([k.replace(' ', '_') for k in keywords])}.csv"
    output_path = Path(output_dir) / filename
    output_path.parent.mkdir(parents=True, exist_ok=True)
    df.to_csv(output_path, index=False)
    print(f"Google Trends data saved to {output_path}")


if __name__ == "__main__":
    # Keywords to track Canadian consumer anxiety
    keywords = ["recession", "inflation", "layoffs", "mortgage rates", "cost of living"]
    
    print("Fetching Google Trends for Canada...")
    trends_weekly = fetch_google_trends(keywords, country="CA")
    
    if trends_weekly is not None:
        print("\nResampling to quarterly...")
        trends_quarterly = resample_to_quarterly(trends_weekly, keywords)
        print(trends_quarterly)
        
        print("\nSaving Google Trends data...")
        save_trends(trends_quarterly, keywords)
    else:
        print("Failed to fetch Google Trends data.")
