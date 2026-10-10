from pathlib import Path


def setup_project() -> None:
    base = Path(__file__).resolve().parents[1]
    folders = [
        base / "data" / "raw",
        base / "data" / "processed",
        base / "output" / "figures",
        base / "output" / "tables",
        base / "tests",
    ]

    for folder in folders:
        folder.mkdir(parents=True, exist_ok=True)

    print(f"CCUI project folders created under: {base}")


if __name__ == "__main__":
    setup_project()
