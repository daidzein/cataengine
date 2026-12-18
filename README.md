# cataengine — CATA Sensory Analysis Tool (v1.0.0)

Windows desktop application for Check-All-That-Apply (CATA) sensory analysis.
All statistics run in R using peer-reviewed CRAN packages; the Python/pywebview front-end only handles Excel/CSV reshaping and interactive Plotly.js charts.

## Included v1 Analyses
1. **Contingency table** (attribute × product citation counts)
2. **Cochran's Q test** per attribute (`DescTools::CochranQTest` when installed, or `coin::symmetry_test`)
3. **Pairwise comparisons & letter groupings** — Sheskin critical difference procedure (matches XLSTAT) or exact pairwise McNemar tests, with `multcompView::multcompLetters`
4. **Chi-square test of independence** (`stats::chisq.test`, `correct = FALSE`)
5. **Correspondence Analysis (CA)** (`FactoMineR::CA`) with interactive biplot
6. **Principal Component Analysis (PCA)** (`FactoMineR::PCA`) on citation proportions with interactive biplot
7. **Ideal difference analysis** (proportion differences, exact paired McNemar tests, and Euclidean profile distances)
8. **Excel report (`out/report.xlsx`)** and CSV tables (`out/tables/*.csv`) via `openxlsx`

## Setup on Windows 11

### 1. Install required R packages (R console)
```r
install.packages(c("coin", "FactoMineR", "multcompView", "openxlsx", "jsonlite", "testthat", "devtools"))
```

### 2. Install `cataengine` and run tests (R console, inside the repo folder)
```r
devtools::load_all()
devtools::test()
devtools::install()
```

### 3. Install Python dependencies (Terminal)
```powershell
python -m pip install pywebview openpyxl
```
(`frontend/plotly.min.js` is already bundled inside `frontend/`.)

### 4. Launch the desktop app (Terminal)
```powershell
python frontend/app.py
```

## CLI Usage (Terminal)
```powershell
& "C:\Program Files\R\R-4.6.2\bin\Rscript.exe" inst/run.R --input validation/data_long.csv --settings validation/settings.json --out out
```
