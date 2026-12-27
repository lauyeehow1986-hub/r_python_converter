# MEMORY.md — persistent project memory

Update this file whenever a decision, discovery, or status change happens. Newest entries first
within each section.

## Status
- **2026-12-26** — **0.4.0 is ready for CRAN, which takes no submissions until 2027-01-07.** 0.2.0 and 0.3.0 are not submitted.
  - On CRAN: `pyrt` 0.1.0 (2026-10-27) and `pyport` 0.1.0 (2026-12-23). Order: submit `pyrt`, wait until it is published, then `pyport`.
  - Build with `Rscript tools/submit-cran.R`, upload with `--submit pyrt`. The maintainer submits and confirms the email. Build again if `main` changed.
  - `R CMD check --as-cran` is OK without notes in CI on macOS arm64, Windows and Linux (R-devel, release, oldrel). `pyrt` takes 3 to 5 minutes there and 12 on the development PC.
  - win-builder (R-devel) is OK without notes for `pyrt` 0.4.0, in about 6 minutes. `pyport` can only be tested there once CRAN has `pyrt` 0.4.0.
  - 2026-12-27: six `scipy.signal` placeholders (`butter`, `lfilter`, `filtfilt`, `welch`, `periodogram`, `spectrogram`) returned made-up results and now raise `NotImplementedError`. win-builder (R-devel, 2026-12-26 r91163) is OK without notes with this change. Still inexact in 0.4.0: `signal.resample` (linear), `interp1d` (ignores `kind` and `fill_value`), `stats.zscore` (ddof 1), 2-D `ndimage.gaussian_filter`.
  - 2026-12-27: `pandas` (now `R/pandas.R`) refuses what it would get wrong. Of 943 cases compared with pandas 2.3.3 on the 0.5.0 branch, 0.4.0 had 28 wrong and 6 without the error of pandas. Now it has none, 56 give the right values (43 before), and the rest raise an error. Not covered: a `DataFrame` does not share memory with the array it is made from. This change came after the win-builder run, so build `pyrt` again and repeat it.
  - Expected results in `python-semantics.json` come from Windows. Programs must not return line endings, path separators, system messages or last digits of C math functions, or CI fails on other systems.
  - macOS jobs that end as "cancelled" after 15 minutes never started, because GitHub had no free runner. Start them again with `gh run rerun <id> --failed`.
- **2026-12-25** — **0.3.0 developed on `claude/pyrt-0.3.0` (not submitted to CRAN): speed, silent differences, missing features.**
  - `pyport` 0.3.0 output needs `pyrt` >= 0.3.0. `main` stays releasable as 0.2.0; submit `pyrt` first for each version. CRAN takes no submissions from 2026-12-22 to 2027-01-07.
  - 112 new snippets, compared with CPython 3.14.7: 74 same, 14 silently different, 24 errors on 0.2.0; 109, 1 and 2 on 0.3.0. Left: order of a printed `set`, `asyncio`, `exec()`. Write new snippets for the next version, because these guided the fixes.
  - Nine benchmarks run 1.2 to 35 times as fast as on 0.2.0. CPython is still about 60 to 1,100 times faster (0.4.0: 50 to 850).
  - Operators on plain numbers and strings are C code in `pyrt/src/scalars.c`. It returns `NULL` for anything else (classes, vectors, `NA`, integers over 32 bits, errors), and the R code takes over.
  - `pyport/R/assigned.R` marks local variables that may be read before they have a value. Only those are checked at run time.
  - `load_module()` loads the parent package of a module first, as Python does. Importing `zipfile._path` first used to leave `zipfile.Path` a placeholder.
  - `contextlib` classes are made once. A class made on each call breaks `isinstance()` and is slow.
  - `cbrt`, `exp2`, `gamma` and `pow` can differ from CPython in the last digits on Windows, because the C libraries differ.
- **2026-12-24** — **0.2.0 prepared (not yet submitted to CRAN): converted code that silently gave wrong results.**
  - `pyport` 0.2.0 output needs `pyrt` >= 0.2.0. Submit `pyrt` first.
  - Every 0.1.0 `pyrt` export must stay, because published generated packages call them.
  - Compare with CPython before fixing semantics: add a program to `tools/python_semantics.py`, run it, and `test-semantics.R` checks it. 115 of 117 snippets match (36 of 78 on 0.1.0); the snippets guided the fixes, so this is not an estimate for other code.
  - Each converted module has its own environment and loads on first import (`pyrt/R/modules.R`). Reassigned globals are exported with their current value. `PYPORT_NAME_COLLISION` now only means that two modules want the same export.
  - Built-in types that classes derive from are modelled in `pyrt/R/builtin_bases.R`; such an instance keeps its value in `.data`, and `data_of()` unwraps it. Runtime functions that check the type of an argument must unwrap first.
  - On a class environment, `cls$x` is Python attribute access. Use `.subset2(cls, "x")` for internal fields.
  - In methods that take `...`, name the first parameter `.self` or `.cls`, or R matches keywords such as `s=` to it.
  - Generated packages run their modules in `.onLoad`. Do not move this to top-level code: R would then store copies of `pyrt` classes in the installed package, and `isinstance()` would silently fail.
  - Names that `pyrt` lacks are placeholders (`pyrt/R/unsupported.R`) that raise an error on use. `isinstance(x, placeholder)` is `FALSE` only for the classes listed in `never_instantiated`.
  - `os.path` is `ntpath` or `posixpath`, by platform. Both can be imported anywhere, so test both.
  - All 37 real sources convert (22 stdlib modules and 15 packages from pip's `_vendor`; 4 did on 0.1.0) and pass `R CMD check` with no notes. `requests` needs its dependencies converted first (`dependencies =`). Compared with CPython: 21 modules equal, `statistics` 10 of 11; 11 packages, with known differences for `distlib` (`cache_from_source`), `requests`/`urllib3` (wording of one TLS error, no `zstd`).
  - `inst/pystd/*.R` (`R/pystd-*.R` before 0.4.0) is generated: `tools/stdlib-modules.R <CPython Lib> [module...]` converts CPython modules with an installed `pyport`. Never edit these files; change `tools/stdlib-patches/` (edits to CPython code) or `tools/stdlib-parts/` (own Python code, `_pyrt_*`, hidden from `py_stdlib_names()`). Run it again after changing the transpiler.
  - `socket`, `ssl`, `zlib` and file functions are C code in `pyrt/src` (`net.c`, `tls.c`, `deflate.c`, `files.c`). `configure` looks for OpenSSL, which is optional (`-DPYRT_OPENSSL`); Windows uses the Rtools library. `configure` and `cleanup` need the executable bit in git. `configure` has not run on real Linux or macOS yet.
  - TLS must fail closed: anything not implemented raises an error. `wrap_bio()` without a host name fails at the handshake instead of at once.
  - `pyrt` has no `Collate` field: code that runs when the package is built can only use files whose names sort earlier.
  - `py_load_modules()` tries every module when a generated package loads. Failing optional modules go to `modules$failed`, and their warnings are held back.
  - `decimal` (`pyrt/R/stdlib-decimal.R`) was compared with CPython on 12,000 random calculations with random contexts; 2 differ, both in `power` near the limits of a context. Rerun such a comparison after changing it.
  - `pyrt/R/sysdata.rda` holds Unicode tables. Rebuild it with `tools/unicode-data.R`; `pyrt/inst/COPYRIGHTS` has the Unicode and PSF licenses.
  - `sprintf()` on Windows prints only 17 correct digits. Use `format_double()` for longer output and `gmp::as.bigz(x)`, not `sprintf("%.0f")`, for large floats. The byte compiler merges the constants `0` and `-0`.
  - Recursion: about 700 levels with R's default `expressions`, about 1,400 when raised (R's node stack is the hard limit). pyrt does not change the option.
- **2026-12-24** — **0.1.1 prepared (not yet submitted to CRAN).** After a critical review of 0.1.0:
  - `convert()` refuses missing/unrecognized licenses (new `license =` argument for owned or confirmed code; it never overrides upstream), keeps exact GPL-family versions, and copies upstream license files to `inst/upstream-license/`.
  - `convert()` only replaces a `dest` it generated (first line of `NAMESPACE` is the marker) and says once per session that it executes the source.
  - `R_forceSymbols()` in both packages, so `.Call()` must use registered symbol objects, never strings.
  - README/docs claims of "~90% self-sufficient" and "100,000 packages, 100% passed" were removed. Tests 1,001–100,000 are ~200 generated functions; the last 90,000 do not check results. Measured on 0.1.0: 36/78 snippets match CPython, 21 silently differ, 21 error; 4/37 stdlib modules convert.
  - Known gaps for later versions: argument binding, `try/finally` in generators, per-module namespaces, missing built-ins, performance.
- **2026-10-17** — **Documentation website (`docs/site/`), SVG hex sticker logos (`man/figures/logo.svg`), GitHub Pages workflow (`.github/workflows/pages.yaml`), and CRAN `0.1.0` source tarballs & Windows binaries (`dist/` + `tools/submit-cran.R`) created and pushed.**
- **2026-10-17** — **Completed all 5 post-Phase-8 deliverables in sequence (`pyrt` 0.1.0 & `pyport` 0.1.0, `0 errors | 0 warnings | 0 notes`):**
  1. **Binary & PyPI Batch Builder (`pyport::build_r_package()`, `tools/convert-pypi.R`)**: Builds `.tar.gz` source tarballs and `.zip`/`.tgz` binary R packages via `R CMD INSTALL --build` and benchmarks corpus conversion.
  2. **Codegen Loop & Escape Optimization (`pyrt::py_range_seq()`, `transpile.R`)**: Wired `for <id> in range(...)` without `else` directly to native R `for (<id> in pyrt::py_range_seq(...))` and attached `analyze_escape()` metadata to function contexts.
  3. **Bit-Exact NumPy `default_rng` (`PCG64` + `SeedSequence` in C), Multi-Axis Reductions, $N$-D Broadcasting, & `np$einsum`**: Implemented portable 128-bit `PCG-XSL-RR-128/64` + Melissa O'Neill's `SeedSequence` + Lemire's 32-bit bounded integers in `packages/pyrt/src/random.c` (verified bit-exact against NumPy `default_rng(42)`), general $N$-D broadcasting, tuple `axis = (0, 1)` + `keepdims = TRUE` reductions, and `np$einsum`.
  4. **Deeper Native C/Cython (`PyMethodDef` + `PyArg_ParseTuple`, Cython `cdef`/`cpdef`) & Rust (`#[pyclass]`/`#[pymethods]`) Lowering (`native.R`)**: Added variadic `PyArg_ParseTuple` to `pyport_cpython_shim.h`, automatic `PyMethodDef` wrapper generation, Cython `cdef`/`cpdef` scalar function lowering, and `#[pyclass]`/`#[pymethods]` -> `#[extendr]` lowering.
  5. **Binary Repository (`tools/build-drat-repo.R`, `.github/workflows/build-binaries.yaml`) & CRAN `0.1.0` Release Prep**: Bumped `pyrt` and `pyport` to `0.1.0`, added `NEWS.md` and `cran-comments.md`, and added `tools/build-drat-repo.R` + CI binary artifact workflow.
- **2026-10-17** — **Phases 0–8 + acceptance corpus & declarative mappings complete (`0 errors | 0 warnings | 0 notes` under `R CMD check` for both `pyrt` and `pyport`, pushed to `https://github.com/lauyeehow1986-hub/r_python_converter`).**
  - **Acceptance corpus (`corpus/`) & mappings (`mappings/index.yaml`)**: Populated all 6 acceptance corpus fixtures (`corpus/more-itertools`, `corpus/python-dateutil`, `corpus/attrs`, `corpus/sklearn-statsmodels`, `corpus/pyyaml-c`, `corpus/orjson-rust`), declarative mapping manifest (`mappings/index.yaml`), and end-to-end test suite (`packages/pyport/tests/testthat/test-corpus.R`). Verified `pyyaml-c` compiles its `<Python.h>` C extension via `pyport_cpython_shim.h` with GCC 14.3.0 (`-Wall -pedantic`) into a working native DLL with zero warnings.
  - **Phase 0 (`pyport` parser & AST)**: Vendored `tree-sitter-python` v0.23.6 (ABI 14) in `packages/pyport/src`, `parse_python()`, `ast_dump()` verified bit-for-bit against CPython 3.12 across 51 constructs.
  - **Phase 1 (`pyrt` core runtime)**: Reference-semantics containers (`py_list`, `py_dict`, `py_set`, `py_tuple`), C3 MRO classes & descriptors (`property`, `staticmethod`, `classmethod`, `super()`), exception hierarchy & `py_try()`/`py_with()`, 0-based negative/step slicing, CPS trampoline generators (`py_generator()`, `py_bounce()`, `py_yield()`), `gmp::bigz` arbitrary-precision ints & exact floor division / two's-complement bitwise ops, bit-exact CPython 3.12 `random` module in C (`MT19937` + `SHA-512` `version=2` seeding), and `py_builtin()`.
  - **Phase 2 (`pyport` scope analyzer & pure-Python transpiler)**: `analyze_python()`, `transpile_python()`, and `eval_python()` covering lexical scopes (`global`/`nonlocal`), closures, `*args`/`**kwargs`/kwonlyargs, decorators, multiple inheritance, `for/else`, `while/else`, `try/except/else/finally`, `with`, `match/case`, comprehensions, and lazy CPS-lowered generators (`yield`, `yield from`, `.send()`).
  - **Phase 3 (`pyport::convert()` standalone R package emitter)**: License auditing (`check_python_license()`, supporting permissive and GPL/LGPL while refusing proprietary/non-derivative licenses), `pytest`/`unittest` -> `testthat` converter (`convert_pytest_code()`), `.Rd` help generator matching R `formals()`, and `R CMD check`-clean standalone package generation.
  - **Phase 4 (`pyrt` stdlib mappings & pure-Python corpus)**: `py_stdlib()` implementing `math`, `itertools`, `functools`, `operator`, `collections` (`deque`, `defaultdict`, `Counter`, `OrderedDict`, `namedtuple`), `re`, `json`, `copy`, `bisect`, `heapq`, `string`, `datetime` (`date`, `time`, `datetime`, `timedelta`), `dataclasses`, `enum`, `random`, and `sys`.
  - **Phase 5 (`numpy` / `scipy` / `pandas` bridge)**: `py_ndarray()` and `py_stdlib("numpy")` (including bit-exact `numpy.random.RandomState` in C), `py_stdlib("scipy")` (`special`, `stats`, `optimize`, `linalg`), and `py_stdlib("pandas")` (`Series`, `DataFrame`), verified on `statsmodels`-style OLS and `scikit-learn`-style `StandardScaler` + `Ridge` models.
  - **Phases 6 & 7 (Native C/C++/Cython and Rust `PyO3` -> `extendr` bridges)**: `detect_native_extensions()`, `cpython_shim_header()`, `transpile_c_extension()`, and `transpile_pyo3_rust()` integrated into `pyport::convert()`.
  - **Phase 8 (Escape analysis, vignettes, CRAN readiness)**: `analyze_escape()` in `packages/pyport/R/analyze.R`, package vignettes (`packages/pyport/vignettes/pyport.Rmd` and `packages/pyrt/vignettes/pyrt.Rmd`), and full `R CMD check` verification (`0 errors | 0 warnings | 0 notes`).
- **2026-10-17** — **Phase 0 complete.** Monorepo scaffolded (`packages/pyport`,
  `packages/pyrt`, `.github/workflows/R-CMD-check.yaml`, `mappings/`, `corpus/`,
  `tools/vendor-grammar.R`, `docs/phase0-parser.md`). Vendored `tree-sitter-python`
  v0.23.6 (ABI 14) into `pyport/src` with CRAN-clean pragmas and zero compiler
  warnings. Implemented `pyport::python_language()`, `pyport::parse_python()`,
  `pyport::parse_python_file()`, `pyport::ast_dump()`, `pyport::is_py_ast()`,
  and `pyport::ast_loc()`. Verified `ast_dump(parse_python(...))` matches
  CPython 3.12's `ast.dump()` bit-for-bit across 51 constructs; `testthat` (63
  assertions in `pyport`, 21 in `pyrt`) and `R CMD check` pass on both packages.
  Next step: Phase 1 (`pyrt` core runtime).
- **2026-10-17** — User answered the open questions (names, targets, `random`, bigint, GPL).
  Rust toolchain found. Ready for Phase 0.
- **2026-10-17** — Project kicked off. Workspace was empty. Created `CLAUDE.md` and `MEMORY.md`.
  No code yet. Next step: Phase 0 (see Roadmap).

## Decisions log
| Date | Decision | Rationale |
|---|---|---|
| 2026-10-17 | Package names: **`pyport`** (converter) and **`pyrt`** (runtime) | User has no preference. Both names were free on CRAN when checked on 2026-10-17. Re-check before submitting. |
| 2026-10-17 | Acceptance corpus: `more-itertools`, `attrs`, `python-dateutil` (pure); `scikit-learn`/`statsmodels` subset (numpy/scipy); `pyyaml` (C ext); `orjson` (Rust) | Approved by user. |
| 2026-10-17 | `random` must be **bit-exact** with CPython (same seed gives the same sequence) | User requirement. Port CPython's MT19937 `init_by_array` seeding, `random()` (53-bit), `getrandbits`, `_randbelow`, and the algorithms of every distribution method (`randrange`, `shuffle`, `choice`, `sample`, `gauss`, …) in C. Do **not** use R's RNG. Same requirement for `numpy.random` (legacy `RandomState` MT19937 + `Generator`/PCG64) once the numpy tier lands. |
| 2026-10-17 | Arbitrary-precision `int` backed by **`gmp`** (CRAN pkg) | User choice. `pyrt` will `Imports: gmp`. Analyzer still emits native R int/double where it can prove bounds, for speed. |
| 2026-10-17 | GPL-licensed Python packages **are in scope** | User approved. The generated package inherits a GPL licence with the same or a compatible version. The emitter must set `License:` accordingly and refuse non-derivative/proprietary licences. |
| 2026-10-17 | Hybrid approach (transpile pure Python + map/port native code) | Gives native R and no interpreter. Embedding CPython was rejected (heavy, the same problem we are trying to escape). |
| 2026-10-17 | Scope: pure-Python, then numpy/scipy/pandas dependents, then own C/C++/Cython/Rust extensions | User wants broad coverage. Delivered in that order because each tier builds on the previous one. |
| 2026-10-17 | Generator output: one standalone R package per Python package | Users install it like any CRAN package. |
| 2026-10-17 | Faithful Python API (`module$func`, same names) + auto type conversion | Keeps docs and examples of the original transferable. |
| 2026-10-17 | Target CRAN for everything | User requirement. This drives strict portability, size and licensing rules. |
| 2026-10-17 | Converter written in R; parse Python via tree-sitter | Converting needs no Python. |

## Environment facts (dev machine)
- CI installs packages with `R_KEEP_PKG_SOURCE=yes`, so functions have a `srcref` attribute there and not in
  local installs. Reproduce such failures with `R CMD INSTALL --with-keep.source`.
- R's parser and `as.double()` read decimal text through `long double`, so they are off by one bit for about 1 in
  15,000 numbers on x86 (`93.617089`) and for many on macOS arm64, where `long double` is `double`. Use
  `text_to_double()` in pyrt and `r_float()` for literals that pyport writes. Never parse numbers with `as.double()`.
- Windows. R 4.5.2 (ucrt) at `C:\Program Files\R`. Rtools45 present (`C:\rtools45`).
- Installed R pkgs: `treesitter` (0.3.1), `treesitter.r`, `gmp` (0.7-5.1), `Rcpp`, `cpp11`,
  `R6`, `testthat`, `devtools`, `pkgbuild`, `roxygen2`, `rextendr`, `reticulate`.
- Python 3.12 and 3.14 installed. Use them **only** for dev-time differential testing.
- Rust **is installed** (rustup, cargo/rustc 1.96.1, default `stable-x86_64-pc-windows-msvc`,
  `x86_64-pc-windows-gnu` target also installed, which R/Rtools on Windows needs). It lives in
  `%USERPROFILE%\.cargo\bin`, which is **not on PATH**. Don't edit PATH. Rust package
  `Makevars.win` must prepend `$(USERPROFILE)/.cargo/bin` (standard extendr template) and
  build with `--target x86_64-pc-windows-gnu`.

## Research notes
- `treesitter` 0.3.1 bundles tree-sitter 0.24.7 (ABI 13–14). `tree-sitter-python` v0.23.6 is
  generated with ABI 14 (`tree-sitter-python` v0.25.0 moved to ABI 15, so stick to v0.23.6 until
  CRAN `treesitter` bumps its C runtime). Confirmed working in `pyport`: `pyport` source tarball
  is ~179 KB (well under CRAN's 5 MB limit).
- `gmp::as.bigz()` parses `"0x..."` (hex), `"0b..."` (binary), and `"0..."` (leading zero as
  octal) directly; it does not take a `b =` base argument. Strip leading zeros on decimal
  literals like `00_0` before calling `gmp::as.bigz()`.
- reticulate ≥ 1.41 can provision Python via `uv` in the user directory without admin rights.
  That does not meet our goal (Python is still present and the downloads are heavy), but it is
  a useful reference for the differential-testing harness.
- Cython output (`.c`) targets the CPython C-API, so it cannot be reused directly. Plan:
  translate `.pyx` semantics into C++, or reuse the underlying pure-C library when one exists.
- PyO3 crates: the Rust core is often separable from the `#[pyfunction]` glue. Reuse the core
  and regenerate the glue with extendr.
- C/C++ extensions: many wrap a standalone C library (e.g. a hashing or compression lib). Reuse
  that library and rewrite only the CPython-API glue as cpp11.

## Known hard problems (track and design for)
1. Reference vs value semantics (lists/dicts mutated through aliases). Solved by
   environment-backed `pyrt` containers, at a performance cost. Later: escape analysis to emit
   plain R vectors when no aliasing is possible.
2. 0-based indexing, negative indices, slicing with step.
3. Generators/`yield`/`yield from`. Lower to state machines. `async` is out of scope initially.
4. Dynamic features: `eval/exec`, `getattr` with computed names, metaclasses, monkeypatching,
   `__import__`. Report these via diagnostics and support only common patterns.
5. Arbitrary-precision `int`. Use doubles/integers by default and switch to a bigint only where
   the analyzer can't prove the value stays bounded. Backend decided: `gmp` (`bigz`). Python
   semantics still need wrapping: floor division/modulo sign rules, `int(float)` truncation,
   `**` with negative exponents returning float, and bit ops on negatives (two's complement).
6. numpy row-major vs R column-major memory layout, broadcasting, dtype rules.
7. The scale of the stdlib. Map a curated subset (`math`, `re`, `json`, `collections`,
   `itertools`, `functools`, `os.path`, `datetime`, `random`, `string`, `typing`, `dataclasses`,
   `enum`, `abc`) and grow it based on corpus demand.
8. `re` module: Python regex vs R PCRE/ICU differences (named groups `(?P<n>)`, flags).
9. `random`: **bit-exact** with CPython (decided). This needs a C port of MT19937 plus CPython's
   seeding (int → `init_by_array`; str/bytes seeds go through SHA-512 in version 2) and each
   method's exact algorithm. Write golden tests from CPython output (generated in `tools/` and
   committed as fixtures, so CRAN tests need no Python). Floats must format/round-trip
   identically (`repr` uses shortest round-trip, so port or emulate it).

## Open questions (ask the user when relevant)
- All initial questions resolved on 2026-10-17 (see Decisions log).
- Which subset of `scikit-learn`/`statsmodels` to target first. Decide at Phase 5 based on
  numpy-shim coverage.

## Roadmap
See `docs/roadmap.md` (what each version covers, what comes next, what is not planned).

## 0.4.0 (finished 2026-12-26, branch `claude/pyrt-0.3.0`)
0.3.0 and 0.4.0 go into one commit and PR. CRAN has 0.1.0 of both packages and is closed until 2027-01-07.
Submit `pyrt` first, then `pyport`. The 0.2.0 release commit on `claude/cran-0.2.0-release` was never submitted.
- `src/process.c` and `src/net.c` were only compiled on Windows; Linux and macOS need CI.
- **Held characters:** R strings cannot hold NUL or lone surrogates, so `pyrt` stores them as U+10D7FF and
  U+10D800 to U+10DFFF, and refuses text that really has those characters.
- **R on Windows** miscounts characters after an emoji in TRE regular expressions: use `perl = TRUE` or
  `literal_matches()`.
- **`tools/stdlib-modules.R`** generates `pyrt/inst/pystd/*.R` with the *installed* `pyport` and `pyrt`. Never edit
  these files by hand; change `tools/stdlib-parts/` or `tools/stdlib-patches/`.
- **Converted stdlib modules live in `pyrt/inst/pystd/`**, not in `R/`, and are parsed on first import. In `R/` they
  made the code checks of `R CMD check` take over 4 minutes. `load_module()` turns the JIT compiler off while a module loads:
  compiling class bodies that run once took most of the load time. Do not compile them at install time (over 3 minutes).
- **CRAN time limit:** the whole check should take under 10 minutes. `test-semantics.R` runs every 12th program on CRAN,
  and all of them with `NOT_CRAN=true` (as in CI).
- **Native code:** `inst/native/pyport_python.h` gives C extensions the Python C API on top of `pyrt`. The fixture in
  `tests/testthat/fixtures/native` is made by `tools/native_semantics.py`, and its test runs only with `NOT_CRAN=true`.
- **`exec()` of constant text** at the top level of a module is translated in `pyport/R/constant-exec.R`.
- `py_getattr_default()` does not find methods of built-in types. Operators and built-in functions must use
  `special_method()`, which looks at the class only.
- Functions in the switch of `py_builtin()` must be named top-level functions, or `getattr is getattr` is false.
- Generators use a flat continuation style, so long bodies do not nest R calls.
