import pandas as pd

from data_import import load_data
from data_cleaning import clean_data
from ccui_calculation import compute_ccui
from visualization import plot_ccui


if __name__ == "__main__":
    df = load_data()
    df_clean = clean_data(df)
    df_ccui = compute_ccui(df_clean)
    plot_ccui(df_ccui)

    print(df_ccui[["date", "ccui_index"]].head())
    print("Pipeline complete.")
