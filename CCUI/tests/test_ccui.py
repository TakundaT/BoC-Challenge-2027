import pandas as pd

from 01_data_import import load_data
from 02_data_cleaning import clean_data
from 03_ccui_calculation import compute_ccui
from 04_visualization import plot_ccui


if __name__ == "__main__":
    df = load_data()
    df_clean = clean_data(df)
    df_ccui = compute_ccui(df_clean)
    plot_ccui(df_ccui)

    print(df_ccui[["date", "ccui_index"]].head())
    print("Pipeline complete.")
