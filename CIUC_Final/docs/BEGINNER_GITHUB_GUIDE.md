> **Updated first run:** Open `CIUI.Rproj`, run `source("run_all.R")` (staged source refresh + pipeline) or `source("run_pipeline.R")` (offline), followed by `source("tests/test_ciui_full.R")`. Keep CIUI changes in a new branch for team review.

# First-time CIUI / GitHub walkthrough (no command line required)

You have a TEAM REPOSITORY with `CCUI/` inside it. **Don't make an entirely separate repository** unless the team decides to split the work. Add `CIUI/` beside `CCUI/`, on a new branch, then let your teammates review a pull request.

## A. First make sure CIUI runs in RStudio

1. Install R and RStudio Desktop.
2. Open `CIUI/CIUI.Rproj` by double-clicking it.
3. Find the **Console** panel, type `source("run_pipeline.R")`, and press Enter.
4. Look for `CIUI RESEARCH RUN COMPLETE`. Read `output/tables/run_summary.txt` and view the plots.
5. Run `source("tests/test_ciui.R")`. Look for `PASS`.
6. If a red error appears, copy its **full error text** into your discussion with your coding teammates (or ask ChatGPT).

This first version needs no extra R packages, no API key and no internet.

## B. Add CIUI to the existing team's GitHub safely (GitHub Desktop)

1. Install GitHub Desktop from https://desktop.github.com/ and sign into the GitHub account your team added to the repository.
2. Choose **File → Clone Repository**, select your team repository (`BoC-Challenge-2027`), and clone it to your computer. This gives you an editable local copy linked to the real GitHub repository.
3. In GitHub Desktop, create a new branch: **Current Branch → New Branch**. Name it `feature/ciui-r-pipeline`. This protects `main` while you work.
4. In Finder or File Explorer, open the downloaded CIUI project ZIP and locate the `CIUI` folder. Copy the **whole `CIUI/` folder** into your newly cloned repository, beside the `CCUI/` folder. Do **not** delete or rename `CCUI/`.
5. Open `CIUI/CIUI.Rproj` in the cloned folder and run the two commands in section A again. (The CCUI side-by-side comparison works once the sibling folder is present.)
6. In GitHub Desktop, open **Changes**. Check that the changes are new files under `CIUI/` only. You should not be modifying the team's `CCUI/` code.
7. Enter a commit summary such as `Add initial R-based CIUI research pipeline`. Select **Commit to feature/ciui-r-pipeline**.
8. Click **Publish Branch** or **Push Origin**. Then select **Create Pull Request**.
9. In your pull request description, write what works, what is still missing (official VIXI/BLP), and ask a teammate to test it in R and review source/data licensing. Do not merge it into `main` until reviewed.

**If you don't have write access:** request collaborator access or ask a team maintainer about contributing through a fork. Keep any research files on a private branch until permissions are sorted out.

## C. Using Copilot without getting lost

GitHub = shared version history; RStudio / VS Code = where code executes; Copilot = optional coding assistant. It cannot validate economic theory by itself.

Useful Copilot Chat prompt (Ask or Plan first, not Agent editing everything):

> Please read the CIUI/README.md, CIUI/docs/METHODOLOGY.md, CIUI/run_pipeline.R and CIUI/scripts directory. Explain, for someone new to R, the order in which the scripts execute, which files are inputs vs outputs, and how to run the unit tests. Do not edit any files.

Next prompt for a safe, limited code review:

> Please review only CIUI/scripts/02_process_data.R and CIUI/tests/test_ciui.R. Look for missing-data mistakes, duplicated periods, incomplete quarters and risk of silently replacing Canadian VIXI with US VIX. Suggest changes first; do not modify files.

**Rule:** Ask Copilot to explain the proposed edits, run the tests yourself, review the `Changes` tab, then commit. Don't accept auto-generated numbers or sources without checking them.

## D. Common vocabulary

- **Repository (repo):** the team's shared code folder on GitHub.
- **Clone:** a linked copy on your own computer.
- **Branch:** your separate working track, not `main`.
- **Commit:** a saved snapshot with an explanation.
- **Push / Publish:** upload your branch commits to GitHub.
- **Pull request (PR):** ask the team to inspect and merge your changes.

## E. Pull request copy/paste template

**Title:** Add CIUI R research pipeline (EPU prototype + validation)

**Summary:** Adds a new `CIUI/` project beside `CCUI/`. All CIUI scripts are R. Implements quarterly EPU processing, US VIX external comparison, workbook-replication checks, BOS and investment outcome diagnostics, preliminary correlations/break candidate, CCUI comparison, and optional staged source collection.

**How to test:** Open `CIUI/CIUI.Rproj`; run `source("run_pipeline.R")` and `source("tests/test_ciui.R")`.

**Not yet completed:** Official Canadian VIXI input, BLP within-firm uncertainty input, approved common calibration, historical release-vintage checks, and true full CIUI. The composite columns are `NA` intentionally.

**Review requests:** Please check formulas/source provenance; confirm academic redistribution permissions; run in your R environment; advise on acquiring VIXI/BLP histories.
