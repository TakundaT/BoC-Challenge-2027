"""
CSV Structure Explorer
Purpose: Load the BoC survey CSV and display key information about its structure,
columns, and sample data in a digestible format.

Handles various CSV formats and encoding issues.

Usage:
    python CCUI/scripts/explore_csv.py <path_to_csv>

Example:
    python CCUI/scripts/explore_csv.py CCUI/data/raw/boc_survey_data.csv
"""

import sys
from pathlib import Path
import pandas as pd


def explore_csv(file_path: str) -> None:
    """Load and summarize CSV structure with error handling for messy CSVs."""
    
    file_path = Path(file_path)
    
    if not file_path.exists():
        print(f"Error: File not found: {file_path}")
        sys.exit(1)
    
    print(f"\n{'='*80}")
    print(f"CSV STRUCTURE EXPLORER")
    print(f"{'='*80}\n")
    
    print(f"File: {file_path}")
    print(f"Size: {file_path.stat().st_size / 1024:.1f} KB\n")
    
    # Try different encoding and parsing strategies
    encodings = ['utf-8', 'latin-1', 'iso-8859-1', 'cp1252']
    df = None
    
    for encoding in encodings:
        try:
            print(f"Trying encoding: {encoding}...")
            # Try with error_bad_lines=False to skip problematic rows
            df = pd.read_csv(file_path, encoding=encoding, on_bad_lines='skip')
            print(f"✓ Successfully loaded with {encoding} encoding\n")
            break
        except Exception as e:
            print(f"✗ Failed with {encoding}: {str(e)[:50]}...\n")
            continue
    
    if df is None:
        print("\nError: Could not parse the CSV with standard methods.")
        print("The file may have formatting issues. Try:")
        print("1. Open the file in VS Code as text (right-click → Open With → Text Editor)")
        print("2. Check the first 10 lines to see the structure")
        print("3. Look for headers, delimiters (comma vs semicolon), and encoding issues")
        sys.exit(1)
    
    # Basic info
    print(f"Rows: {len(df)}")
    print(f"Columns: {len(df.columns)}\n")
    
    # Column names and data types
    print(f"{'='*80}")
    print("COLUMN NAMES AND DATA TYPES")
    print(f"{'='*80}\n")
    for i, col in enumerate(df.columns, 1):
        dtype = df[col].dtype
        non_null = df[col].notna().sum()
        print(f"{i:2d}. {col:50s} | {str(dtype):15s} | {non_null:5d} non-null")
    
    # Sample data
    print(f"\n{'='*80}")
    print("FIRST 3 ROWS")
    print(f"{'='*80}\n")
    print(df.head(3).to_string())
    
    # Check for date/time column
    print(f"\n{'='*80}")
    print("DATE/TIME INFORMATION")
    print(f"{'='*80}\n")
    date_cols = [col for col in df.columns if 'date' in col.lower() or 'quarter' in col.lower() or 'time' in col.lower() or 'period' in col.lower()]
    if date_cols:
        print(f"Potential date columns: {date_cols}")
        for col in date_cols:
            print(f"\n  {col}:")
            print(f"    Sample values: {df[col].head(3).tolist()}")
            print(f"    Unique values: {df[col].nunique()}")
    else:
        print("No obvious date/time columns detected.")
    
    # Numeric columns summary
    print(f"\n{'='*80}")
    print("NUMERIC COLUMNS SUMMARY")
    print(f"{'='*80}\n")
    numeric_df = df.select_dtypes(include=['number'])
    if len(numeric_df.columns) > 0:
        print(numeric_df.describe().to_string())
    else:
        print("No numeric columns found.")
    
    # Check for keywords
    print(f"\n{'='*80}")
    print("SEARCH FOR KEY VARIABLES")
    print(f"{'='*80}\n")
    keywords = ['inflation', 'uncertainty', 'wage', 'labour', 'labor', 'turnover', 
                'household', 'finance', 'credit', 'house', 'price', 'income',
                'job', 'employment', 'confidence', 'spending', 'expect']
    
    matching_cols = {}
    for keyword in keywords:
        matches = [col for col in df.columns if keyword.lower() in col.lower()]
        if matches:
            matching_cols[keyword] = matches
    
    if matching_cols:
        for keyword, cols in matching_cols.items():
            print(f"\n  {keyword.upper()}:")
            for col in cols:
                print(f"    - {col}")
    else:
        print("No matching columns found for common keywords.")
    
    # Save summary to file
    output_path = Path(__file__).resolve().parents[1] / "output" / "csv_structure_summary.txt"
    output_path.parent.mkdir(parents=True, exist_ok=True)
    
    with open(output_path, 'w') as f:
        f.write(f"CSV STRUCTURE SUMMARY\n")
        f.write(f"File: {file_path}\n")
        f.write(f"Rows: {len(df)}, Columns: {len(df.columns)}\n\n")
        f.write("ALL COLUMNS:\n")
        for i, col in enumerate(df.columns, 1):
            f.write(f"{i:2d}. {col}\n")
    
    print(f"\n✓ Summary saved to: {output_path}\n")


if __name__ == "__main__":
    if len(sys.argv) < 2:
        print("Usage: python explore_csv.py <path_to_csv>")
        print("Example: python explore_csv.py CCUI/data/raw/boc_survey_data.csv")
        sys.exit(1)
    
    explore_csv(sys.argv[1])
