# pyport & pyrt — Convert Python Packages into Standalone Native R Packages

<p align="left">
  <img src="packages/pyport/man/figures/logo.svg" width="150" alt="pyport hex logo" />
  <img src="packages/pyrt/man/figures/logo.svg" width="150" alt="pyrt hex logo" />
</p>

`pyport` is an experimental converter from Python 3 to standalone R packages that install and run on Windows, macOS, and Linux **without any Python installation, `reticulate`, virtualenv, or `PATH` changes**.

- **Documentation Website & Vignettes**: [https://lauyeehow1986-hub.github.io/r_python_converter/](https://lauyeehow1986-hub.github.io/r_python_converter/) ([`pyport` Vignette](https://lauyeehow1986-hub.github.io/r_python_converter/vignette-pyport.html) · [`pyrt` Vignette](https://lauyeehow1986-hub.github.io/r_python_converter/vignette-pyrt.html) · [API Reference](https://lauyeehow1986-hub.github.io/r_python_converter/reference.html) · [Test Suites](https://lauyeehow1986-hub.github.io/r_python_converter/tested-packages.html))
- **Conversion Guide**: [`docs/conversion-guide.md`](docs/conversion-guide.md) or [Online Guide](https://lauyeehow1986-hub.github.io/r_python_converter/conversion-guide.html)
- **Pre-built CRAN Source Tarballs & Windows Binaries (`0.1.0`)**: [`dist/`](dist/) · [GitHub Releases](https://github.com/lauyeehow1986-hub/r_python_converter/releases) ([`pyrt v0.1.0`](https://github.com/lauyeehow1986-hub/r_python_converter/releases/tag/pyrt-v0.1.0) · [`pyport v0.1.0`](https://github.com/lauyeehow1986-hub/r_python_converter/releases/tag/pyport-v0.1.0) · [`Unified v0.1.0`](https://github.com/lauyeehow1986-hub/r_python_converter/releases/tag/v0.1.0))

## Status: Experimental

`pyport` converts small, self-contained, pure-Python code. Most real packages need manual work. Measured in December 2026 on Windows with R 4.5.2:

| Check | Result |
|:---|:---|
| 78 short snippets covering everyday Python on 0.1.0, compared with CPython 3.14.7 | 36 gave the same result, 21 gave a **different result without an error**, 21 raised an error |
| 117 short snippets on 0.2.0: the 78 above and 39 added while fixing them | 115 gave the same result, 1 raised an error (recursion 900 levels deep), 1 differed only in the wording of an error message |
| 112 more snippets, written after 0.2.0 and first run on it | On 0.2.0, 74 gave the same result, 14 gave a **different result without an error**, 24 raised an error. On 0.4.0: 111, 0 and 1 (`exec()`) |
| 81 more snippets, written after 0.3.0 and first run on it | On 0.3.0, 39 gave the same result, 9 gave a **different result without an error**, 33 raised an error. On 0.4.0, after fixing what they showed: 79, 0 and 2 (`exec()` and `sqlite3`) |
| Speed of nine small benchmarks on 0.4.0 | CPython is about 50 to 850 times faster |
| 37 real sources passed to `convert()`: 22 standard library modules and 15 packages that `pip` includes | All 37 converted on 0.4.0, 0.3.0 and 0.2.0, 4 on 0.1.0. `requests` needs its dependencies converted first. On 0.3.0, all 37 passed `R CMD check --as-cran` with no notes |
| Calls to the 22 converted modules, compared with CPython | 21 modules gave the same result for all 94 calls; `statistics` for 10 of 11 (1 differed in the last digit) |
| Calls to 11 of the 15 converted packages, compared with CPython | `tomli`, `tomli_w`, `resolvelib`, `platformdirs`, `msgpack`, `distro`, `idna` and `packaging` gave the same results. `requests` and `urllib3` did so with a local HTTPS server, except for no `zstd` compression. `distlib` differed only where it uses `importlib.util.cache_from_source()`, which is not supported |
| 39 more packages from PyPI, each with a short program, compared with CPython on 0.4.0 | 34 gave the same result, including `click`, `lark`, `h11`, `jsonpatch`, `markdown-it-py`, `sortedcontainers` and `tenacity`. Five failed with an error: `attrs`, `outcome`, `pycparser`, `pyparsing` and `typing_extensions`. See [Test Suites](docs/tested-packages.md) |

0.4.0 was developed against these snippets and sources, so expect other code to do worse. The newer snippets show how much: before any fix for them, one in eight or nine silently gave a wrong result. "Converted" means that the package installs and loads, not that all of it works: functions that need something `pyrt` does not support, such as `sqlite3`, `exec()` of generated code or calling system libraries through `ctypes`, raise an error when called. Always compare a converted package with the original Python on your own inputs before you rely on it.

- **Works best on**: numeric functions, simple classes, containers and slicing, and code that uses the parts of the standard library and NumPy that `pyrt` implements.
- **Needs manual work**: C extensions that define their own types, Cython, dynamic code (`eval()`, `exec()`), and packages whose dependencies are not implemented in `pyrt`.
- **Security**: `convert()` runs the package's top-level code in your R session, and compiles and loads its C code. Only convert code you trust.
- **Licensing**: `convert()` stops if it cannot find a recognized upstream license, or if the license forbids derivative works.

See the [Conversion Guide](docs/conversion-guide.md) for details, and the [Roadmap](docs/roadmap.md) for what comes next.

## Repository Structure

- **`packages/pyrt`** — Lightweight CRAN-clean runtime package providing Python 3 semantics in R:
  - Reference-semantics containers (`py_list`, `py_dict`, `py_set`, `py_tuple`)
  - Classes, C3 MRO multiple inheritance, `super()`, descriptors (`@property`, `@staticmethod`, `@classmethod`)
  - Exception hierarchy (`py_raise`, `py_try`, `py_with`)
  - 0-based negative and step slicing (`py_slice`, `py_getitem`, `py_setitem`)
  - Lazy $O(1)$-stack CPS trampoline generators (`py_generator`, `py_yield`, `py_bounce`)
  - Arbitrary-precision integers (`gmp::bigz`) with floor division/modulo toward $-\infty$ and two's-complement bitwise operations
  - Bit-exact CPython 3.12 `random` (`MT19937` + FIPS 180-4 `SHA-512` `version=2` seeding in C)
  - Curated Python standard library (`math`, `itertools`, `functools`, `operator`, `collections`, `re`, `json`, `copy`, `bisect`, `heapq`, `string`, `datetime`, `dataclasses`, `enum`, `sys`, `csv`, `zipfile`, `socket`, `ssl`, `http`, `urllib` and others; see `?pyrt::py_stdlib`)
  - `numpy` (`py_ndarray`, broadcasting, axis reductions, `@` matmul, `linalg`, `fft`, `random.RandomState`), `scipy` (`special`, `stats`, `optimize`, `linalg`), and `pandas` (`Series`, `DataFrame`) bridges
- **`packages/pyport`** — Python-to-R converter package:
  - Vendored `tree-sitter-python` v0.23.6 C grammar (`parse_python()`, `ast_dump()`) — parses Python 3.12 syntax with zero Python dependency
  - Scope & escape analyzer (`analyze_python()`, `analyze_escape()`)
  - Pure-Python transpiler (`transpile_python()`, `eval_python()`)
  - Standalone R package generator (`convert()`) with license auditing (`check_python_license()`) and `pytest`/`unittest` -> `testthat` test conversion (`convert_pytest_code()`)
  - Native C/C++/Cython (`cpython_shim_header()`, `transpile_c_extension()`) and Rust (`PyO3` -> `extendr` via `transpile_pyo3_rust()`) bridges

## Installation & Verification

```r
install.packages(c("packages/pyrt", "packages/pyport"), repos = NULL, type = "source")

# Run R CMD check on both packages
rcmdcheck::rcmdcheck("packages/pyrt", args = "--no-manual")
rcmdcheck::rcmdcheck("packages/pyport", args = "--no-manual")
```

## Test Suites

Besides the `testthat` suites in both packages, `tools/` holds bulk regression scripts. They run **short functions written or generated for this project, not published Python packages**, and do not compare with a live Python. See [`docs/tested-packages.md`](docs/tested-packages.md).

### 1. Biomedical Formulas (1,000 tests)
- [`tools/test-biomed-200.R`](tools/test-biomed-200.R) and [`tools/test-biomed-1000.R`](tools/test-biomed-1000.R) check each formula against a stored expected value.

### 2. Generated Algorithm Tests (99,000 tests, about 200 distinct functions)
- [`tools/test-pypi-10000.R`](tools/test-pypi-10000.R): 9,000 tests checked against stored expected values.
- [`tools/test-pypi-100000.R`](tools/test-pypi-100000.R): 90,000 tests that only check that the code runs. The results are not compared with anything.

### 3. Popular Data Analysis Packages
- **`pymannkendall` (PyPI v1.4.2)**: Non-parametric Mann-Kendall trend detection, Sen's slope, and tau correlations ([`tools/test-popular-analysis.R`](tools/test-popular-analysis.R)).
- **`scikit-learn` & `statsmodels`**: OLS regression, feature standardization, and 2-sided p-values ([`corpus/sklearn-statsmodels`](corpus/sklearn-statsmodels)).
- **`quantanalysis`**: Quantitative time-series analysis (SMA, EMA, Bollinger Bands, historical maximum drawdown).
- **`edatools`**: Exploratory data analysis, Tukey's fences outlier detection, and sample skewness.
- **`haversine` (PyPI v0.1)** & **`geoprojector`**: Great-circle geospatial distance, Web Mercator forward/inverse projections, and polygon centroids ([`tools/test-domain-packages.R`](tools/test-domain-packages.R)).
- **Demography**: Logistic growth modeling, Leslie cohort projection matrices, and age dependency ratios.

### 4. Popular Visualisation Packages
- **`asciichartpy` (PyPI v1.5.1)**: Terminal multi-line ASCII charting with auto-scaled axes ([`tools/test-popular-viz.R`](tools/test-popular-viz.R)).
- **`svgchart`**: Vector graphics bar charts and grouped comparison figures.
- **`heatmap`**: 2D matrix visualizer rendering SVG heatmaps with Viridis color palettes.
- **Demographic Visuals**: ASCII population sparklines and bilateral SVG population pyramids.

### 5. Larger Conversions
- **`scikitlearn`**: converted from [`corpus/scikit-learn`](corpus/scikit-learn), a pure-Python subset of about 1,500 lines written in the style of scikit-learn. It is not the scikit-learn 1.5.0 distribution.
- **`heartpy` (PyPI v1.2.7)**: an earlier conversion with 28 exported functions. Neither its output nor a script to reproduce it is in this repository.

### Running Test Suites

```bash
Rscript tools/convert-scikit-learn.R  # Convert and verify scikitlearn standalone R package
Rscript tools/test-biomed-200.R       # Tests 1-200 (Biomedical)
Rscript tools/test-biomed-1000.R      # Tests 201-1000 (Biomedical Master Suite)
Rscript tools/test-pypi-10000.R       # Tests 1001-10000 (generated algorithms)
Rscript tools/test-popular-analysis.R # Popular Analysis (pymannkendall, statsmodels, quant, eda)
Rscript tools/test-popular-viz.R       # Popular Visualisation (asciichartpy, SVG, Heatmaps)
Rscript tools/test-domain-packages.R   # Mapping, Population & Demography
```
