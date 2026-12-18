# Third-Party Licenses

`cataengine` is licensed under **GPL (>= 3)**. The R statistical back-end runs as a separate subprocess (`Rscript`) and exchanges JSON/CSV/XLSX files with the Python front-end.

## R Runtime & CRAN Packages
| Component | Purpose | License |
|---|---|---|
| R (R Foundation) | Statistical runtime | GPL-2 \| GPL-3 |
| `coin` | Asymptotic Cochran's Q (`symmetry_test`) | GPL-2 |
| `DescTools` (optional) | Cochran's Q (`CochranQTest`) | GPL (>= 2) |
| `FactoMineR` | Correspondence Analysis (`CA`) & PCA (`PCA`) | GPL (>= 2) |
| `multcompView` | Compact letter display (`multcompLetters`) | GPL |
| `openxlsx` | Excel report generation (`report.xlsx`) | MIT |
| `jsonlite` | JSON serialization (`results.json`, `error.json`) | MIT |
| `testthat` (dev/test) | Automated test suite | MIT |

## Python & Front-End Libraries
| Component | Purpose | License |
|---|---|---|
| Python | Front-end runtime | PSF License |
| `pywebview` | Native desktop HTML window | BSD-3-Clause |
| `openpyxl` | Excel `.xlsx` wide-to-long import | MIT |
| `Plotly.js` (`frontend/plotly.min.js`) | Interactive offline charts | MIT |

*Note: Verify exact package license versions at packaging time (especially before shipping a bundled installer).*
