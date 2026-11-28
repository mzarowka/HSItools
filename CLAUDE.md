# HSItools development conventions (CLAUDE.md)

> **Version 1.13.0 — 2026-09-24.** Conventions for working on the HSItools package: style,
> function structure, documentation, testing, and the physical constraints the code must
> respect. They apply to anyone working on the package. Personal workflow preferences
> (review cadence, who commits) belong in each developer's own Claude Code configuration,
> not here. History of this file: `git log`.
>
> These rules are non-negotiable house style; do not improvise alternatives.

---

## 1. Scope and design philosophy

HSItools processes, analyses and visualizes hyperspectral raster data. It is a stable, CRAN-quality surface.

**Sensor-, manufacturer-, and MATERIAL-agnostic (imperative):** HSItools must work with hyperspectral data regardless of material provenance and nature — sediment cores, outcrops, mineral matter, biological specimens, art conservation — and regardless of which sensor or vendor produced it. Never bake material-, vendor- (e.g. Specim, Lumo), or wavelength-range-specific assumptions into function contracts. Domain and instrument specificity belongs outside the analysis functions — in workflow templates, thin ingest adapters, or the applications that use HSItools. When a proposed contract only makes sense for one material or one vendor's output, redesign it.

**Open design questions (§10) are not settled.** Several designs are deliberately unresolved; ask before locking any of them.

**Design philosophy (non-negotiable):**
- **Design-first.** Discuss function contracts and key decisions before writing any code. When talking code, talk approach first — never code immediately.
- **Always atomic, single-responsibility functions with the simplest possible input and output.** As few assumptions and decisions per function as possible. One clear input shape in, one clear output shape out. No convenience branches embedded inside functions. Generalization is deferred until reuse is confirmed.
- **Lean signatures.** Every parameter must earn its place.
- **Loud failure.** Invalid input fails immediately via `cli::cli_abort()`, never silently coerces.
- **Assume data is too big for memory.** Default to lazy, file-backed, terra-native processing. `in_memory = TRUE` is an opt-in for small data, never the default code path.
- Do not hardcode values unless absolutely necessary; strive for simple reusable code.

---

## Repo map and mechanics (HSItools repo)

> Machine-discoverable orientation for the HSItools repository. Initially auto-generated
> by Claude Code (2026-07-13), then corrected and merged by hand. This section describes
> the repo *as built*; the numbered sections are normative — on any conflict, they win.

### What this is

HSItools is an R package for processing, analyzing, and visualizing hyperspectral imagery — sensor-, manufacturer-, and material-agnostic by design (§1 is imperative). It takes raw digital-number captures through radiometric calibration to reflectance, then spectral smoothing, continuum removal, spectral indices (RABD, RABA, NDI, ratio, difference), spatial co-registration, and profile/spectrum extraction. Built on `terra` for file-backed raster processing so datasets larger than memory are supported.

### Commands

All commands run from the package root in R (this is a standard R package, not a script project).

```r
devtools::load_all()          # load package for interactive dev
devtools::test()              # run full test suite (testthat edition 3)
devtools::test(filter = "hsi_calc_rabd")                   # test files matching a regex ("hsi_calc_ra" hits raba/rabd/ratio)
devtools::test_active_file("R/hsi_calc_rabd.R")            # tests for one source file (R/x.R -> tests/testthat/test-x.R)
devtools::test_active_file("R/hsi_calc_rabd.R", desc = "hsi_calc_rabd returns a SpatRaster")  # one test, exact name, no regex
devtools::test_coverage_active_file("R/hsi_calc_rabd.R")   # line coverage of R/x.R from its own test file
devtools::check()             # full R CMD check
devtools::document()          # regenerate NAMESPACE and man/*.Rd — required after touching any roxygen block
pkgdown::check_pkgdown()      # every exported topic is listed in _pkgdown.yml
```

Always pass an explicit path to `test_active_file()` / `test_coverage_active_file()`: without one they target the file open in the IDE editor, which an agent session does not have.

From a shell, run these via `Rscript -e "..."`. On Windows, `Rscript -e` can segfault on multiline or complex code; in that case write the code to a temporary `.R` file outside the repo and run `Rscript path/to/file.R`.

Formatting is owned by **air** (see §2): run `air format` on any file you edit before handing work back; `air.toml` at the repo root marks the project and pins settings. Never hand-format.

Vignettes are Quarto (`.qmd`) documents built via `quarto`, listed under `VignetteBuilder` in `DESCRIPTION`. Windows CI skips vignette building/checking (`--ignore-vignettes`) due to an upstream quarto knitr-engine limitation losing the temp package library on Windows runners — see the comment block in `.github/workflows/R-CMD-check.yaml`. Vignette builds are still verified locally on Windows and in CI on macOS/Linux.

`Suggests` packages (`mirai`, `carrier`, `sf`, `spacetime`, etc.) are optional; tests that need them guard with `testthat::skip_if_not_installed()` rather than relying on `_R_CHECK_FORCE_SUGGESTS_`, which CI disables intentionally.

Test fixture data lives under `inst/testdata/` (`capture/` for raw captures plus white/dark refs, `products/` for precomputed reflectance/continuum-removed/median/savgol outputs) and is referenced in tests via `system.file(package = "HSItools", "testdata/...")`. Fixture chain and wavelength constraint: §5.2.

### Architecture

**One exported function per file in `R/`**, named `hsi_<verb>_<noun>.R` matching the function it defines (e.g. `hsi_calc_rabd.R` defines `hsi_calc_rabd()`). Shared internals live in `utils.R` (wavelength lookup, unit conversion, the `hsi_metadata` constructor/validator) and `utils-checks.R` (the `check_*` family of input validators — all `@noRd`, not exported). Functions are grouped via roxygen `@family` tags — check the `@family` tag on a function to find its siblings rather than guessing from filenames.

**Processing pipeline** (each stage a `hsi_calc_*`/`hsi_smooth_*` function taking and returning a `SpatRaster`, chainable with `|>`):

1. `hsi_calc_reflectance()` — raw DN → reflectance from white/dark references. Three calibration paths depending on `darkspec`/`tint` (single-session, matched-darks (recommended), scaled-dark fallback); exact formulas in the roxygen `@details` and §6.1.
2. `hsi_smooth_median()` / `hsi_smooth_savgol()` — spectral smoothing.
3. `hsi_remove_continuum()` — continuum removal.
4. `hsi_calc_rabd()` / `hsi_calc_raba()` / `hsi_calc_ndi()` / `hsi_calc_ratio()` / `hsi_calc_difference()` / `hsi_calc_remp()` — spectral indices. The `spectral_indices` data object (`R/data.R`) is a lookup table of literature-defined index presets; its columns map directly to the argument names of the corresponding `hsi_calc_*` function, so a row can be spread directly into a call.
5. `hsi_extract_profile()` / `hsi_extract_spectrum()` — pull spatial profiles or per-pixel spectra out of a processed raster.

**Wavelength addressing**: band names on a `SpatRaster` are the canonical wavelength labels (numeric strings in nm). `wavelength_position()` (in `utils.R`) resolves requested wavelengths to band indices by nearest match and is the shared primitive underneath `hsi_subset()`, `hsi_subset_range()`, and the index functions — read it first when working on anything wavelength-related.

**Spatial calibration / co-registration toolchain** (`@family HSI Co-registration`): `hsi_calibration_from_scale()` / `hsi_calibration_from_dims()` / `hsi_calibration_direct()` establish pixel-to-unit scaling; `hsi_set_extent()` / `hsi_find_extent()` / `hsi_pixels_to_units()` / `hsi_drop_crs()` manipulate georeferencing; `hsi_check_gcp()` → `hsi_match_gcp()` → `hsi_coregister()` is the ground-control-point workflow for aligning one sensor's raster to another's grid (GCPs embedded into a GDAL VRT, then warped via `sf::gdal_utils()`). **`hsi_coregister()` requires `x` to have a file source on disk — GDAL warps files, not in-memory rasters.**

**Capture metadata sidecars** (`@family HSI Metadata`): `hsi_create_metadata()` builds an unvalidated `hsi_metadata` list (`new_hsi_metadata()` + `validate_hsi_metadata()` in `utils.R`); `hsi_write_metadata()` / `hsi_read_metadata()` round-trip it to a flat YAML file (32-field schema, only `name` required). `hsi_read_metadata()` checks `schema_version` on read and aborts on an unsupported version — bump the schema version and the check together if the field set changes. Interop rules: §8.

**Parallel/tiled processing** (`hsi_tiled.R`): splits a `SpatRaster` into tiles via `terra::makeTiles()`, processes each tile in a separate `mirai` daemon, then reassembles via a GDAL VRT mosaic. The caller must initialize daemons first (`mirai::daemons(n)`); the function never spins them up or down. `fun` must be a fully self-contained anonymous function with explicit `HSItools::` namespacing and only literal argument values — variables from the calling environment are **not** visible inside `mirai` workers. This is the pattern to reach for whenever data won't fit in memory; every other `hsi_calc_*`/`hsi_smooth_*` function processes the whole raster in one shot (in-memory or file-backed via `terra`, but not chunked). Implementation conventions: §3.10.

### File-backing conventions

Most transformation functions share this signature tail: `filename = ""` (write to disk only if a path is given; otherwise stay in-memory or file-backed by a temp file), `overwrite = FALSE`, `...` passed to `terra::writeRaster()`. Some (`hsi_calc_reflectance`) additionally expose `in_memory` to force full in-RAM processing.

Two temp-file lifetimes coexist in `R/`, and the choice is **deliberate, not accidental** — read the inline comments before changing either pattern:

- `withr::local_tempdir()` / `withr::local_tempfile()` for temp files whose lifetime must not outlive the current call.
- Plain `tempfile()` (session-scoped, not cleaned on function exit) when the temp file **is** the backing store of the returned `SpatRaster` (`hsi_tiled()`, the no-`in_memory`/no-`filename` branch of `hsi_calc_reflectance()`), or when a `mirai` daemon may still hold an open GDAL handle to it after the function returns.

The normative rule and its documented exceptions live in §3.6; this paragraph is the as-built view of the same policy.

### Error/warning conventions (pointer)

All package-raised conditions use `cli::cli_abort()` / `cli::cli_warn()` with `class = "hsitools_error"` / `"hsitools_warning"` so callers can distinguish them programmatically from terra/GDAL or base-R conditions. Validate inputs at the top of exported functions with the `check_*` helpers in `utils-checks.R` — current inventory: `check_spatraster`, `check_spatvector`, `check_numeric`, `check_wavelengths`, `check_geom_type`, `check_one_of`, `check_has_cols`, `check_crs_null`, `check_list_has`, `check_data_frame`, `check_spatraster_list`, `check_dots_write` — never ad hoc checks. They auto-detect argument name and call site via `rlang::caller_arg()` / `rlang::caller_env()`, and list-input checkers report *all* offending elements in one error rather than failing on the first. Normative rules, carve-outs, and call-attribution: §3.2–§3.3a.

---

## 2. Language and style baseline

### 2.0 Anti-pattern table — scan before writing any code

| Never write | Always write |
|---|---|
| `x %>% f()` | `x |> f()` |
| `function(i) i + 1` | `\(i) i + 1` |
| `for (i in seq_along(x)) ...` / `lapply()`, `sapply()`, `vapply()` | `purrr::map()` / `purrr::map_*()` / `purrr::pmap()` |
| `stop()`, `rlang::abort()`, `rlang::warn()`, `rlang::inform()` | `cli::cli_abort()`, `cli::cli_warn()`, `cli::cli_inform()` |
| `library(pkg)` in package code; bare `rast()` | `terra::rast()` — explicit `::` everywhere |
| `dplyr::tibble()` | `tibble::tibble()` (canonical home package) |
| `terra::names(x) <- ...` | `names(x) <- ...` (base replacement form) |
| `terra::extract(...)[[2]]` | `terra::extract(...)[["col_name"]]` |
| `tempfile()` / `tempdir()` bare | `withr::local_tempdir()` (exceptions in §3.6 only) |
| `HSItools:::helper()` inside `R/` | bare `helper()` |
| `return(result)` at function end | bare `result` as final expression |
| Loading whole raster into memory by default | Lazy, file-backed terra pipeline; `in_memory = TRUE` is opt-in |
| `cli::cli_abort()` inside a purrr lambda | Collect offenders first (`purrr::map_lgl()`), then **one** abort after the loop listing all offending indices — lambda-frame aborts blame purrr internals and force whack-a-mole fixes |
| `match.arg()` | `check_one_of()` — cli-consistent errors, same semantics |
| `terra::app(x, fun = <inline lambda>, cores = cores)` | rebind the closure to a minimal environment first (§3.10) — the inline lambda drags the SpatRaster to every worker, measured 5.5× slower than serial |
| `cores` on a built-in fun (`terra::app(fun = "mean")`, `terra::focal(fun = "median")`) | no `cores` — built-ins are C++/TBB and ignore it; size them with `terraOptions(threads = )` |
| `raw$schema` on deserialized/external data | Spell the full name — `raw$schema_version` or `raw[["schema_version"]]` — `$` partial matching silently returns the wrong element on raw external data |
| `rlang::list2(...)` into `wopt` with no dots check (guarded-write functions) | `wopt_user <- rlang::list2(...)` then `check_dots_write(wopt_user, filename)` in the validation block — a silent `...` sink hides typos and removed arguments (§3.2 has the exemption for direct-to-terra functions) |
| `terra::crop()` on a raw integer capture | `terra::window()` — lazy ROI, reads and writes nothing, so it cannot relabel a saturated reading as NoData |
| `expect_true(all(x))` / `expect_true(is.numeric(x))` in tests | the specific expectation — `expect_all_true(x)`, `expect_all_equal(x, y)`, `expect_type(x, "double")` — its failure message says what went wrong (§5.3) |

Applies to all source, test, template, and example code in every package:

- **Native pipe `|>` only.** Never `%>%`.
- **Anonymous functions as `\(i)`**, never `function(i)`.
- **No `for` loops, no apply family.** Use `purrr::map*()` / `purrr::pmap()` etc. for iteration.
- **tidyverse first**: prefer `tibble`, `dplyr`, `purrr` where applicable; tidyverse style guide throughout.
- **terra for all raster operations.** `sf` is allowed for vector/GDAL work.
- **Explicit `package::function()` double-colon calls everywhere**, always from the canonical home package (`tibble::tibble()`, not `dplyr::tibble()`).
- **Exception — bare internal calls**: within a package's own `R/` files, call internal functions bare (no `HSItools:::`). Self-referential `:::` raises an R CMD check NOTE.
- **Migrate `rlang::` alert calls to `cli::` wherever possible.** `rlang::abort()`, `rlang::warn()`, `rlang::inform()` are never used for messaging.
- **Formatter: air** (Posit R formatter). Do not manually align after `<-`, `=`, or roxygen tags. air is the single source of truth for formatting — do not fight it. `air.toml` at the repo root marks the project and pins settings; sessions that can execute commands run `air format` on files they edit before handing work back. Never conclude from a missing config that hand-formatting is expected.
- **Windows-aware paths**: development happens on Windows/PowerShell. Use `normalizePath(..., mustWork = FALSE)`; be alert to cross-drive path issues.

### terra gotchas (memorize)

- Read layer names with `terra::names(x)`; **assign with base `names(x) <-`** — the terra replacement form is not exported and errors at runtime.
- `terra::extract()`: always use named column access (`[["col_name"]]`), never positional (`[[2]]`); return shape varies by input type (matrix vs SpatVector).
- `terra::writeRaster()` errors on `filename = ""` — always guard with `if (filename != "")`.
- `terra::rast()` is lazy (stores paths, not data). Any SpatRaster backed by a temp file must be re-backed (reassigned from `terra::writeRaster()` return) before that temp file is cleaned up.
- `terra::subset()` and `terra::mask()` can force per-scene materialization — see §7 "Bind first, trim later".
- **Never `terra::crop()` a raw integer capture — use `terra::window()`.** Before terra 1.9-59, a crop that materialised wrote the copy in the source datatype and reserved the datatype maximum as NoData, so genuine saturated readings read back as `NA`, and whether it materialised depended on terra's memory budget. terra 1.9-59 fixed this for file sources that declare no NoData (rspatial/terra#2207), but in-memory sources written with an integer datatype still lose the maximum, and older terra installs remain in the wild. `terra::window()` is correct on every version: it sets a lazy region of interest, downstream functions read it straight from the source, and nothing is written. This covers inspection too — read rows with `terra::values(x, row =, nrows =)`. A physical subset, if genuinely needed, is written with `NAflag = NA` (verified on 1.9-50 and 1.9-60, keeps `INT2U`); never combine that with `extend = TRUE`, whose padding then reads back as `0` instead of `NA` on 1.9-60. The older float fallback (`datatype = "FLT4S"`) is also correct but measured 25× slower than windowing, dominated by the serial read-back of terra's default block layout. (Cost several debugging passes on a saturated uint16 ENVI cube, 2026-08-18; a VNIR capture, 2026-09-09: 24,816 saturated cells silently lost to a materialised crop.)
- **`cores` and `threads` are different mechanisms.** `cores` (in `terra::app()`, `focal()`, `predict()`) spawns PSOCK worker processes and only does anything when `fun` is a **user-supplied R function**; built-in character funs (`"mean"`, `"median"`, `"sd"`, …) run in C++ and ignore it silently. Those built-ins are threaded internally via TBB, sized by `terra::terraOptions(threads = )`, which defaults to 16 regardless of machine size. Never add a `cores` argument to a function whose `fun` is a built-in name — it is a silent no-op (removed from `hsi_smooth_median()` for exactly this reason, 2026-08-19).

---

## 3. Function structure

### 3.1 Canonical argument order

Every signature follows this exact left-to-right sequence; inapplicable arguments are simply omitted, relative order preserved:

```r
function(
  x,            # 1. Primary raster input (always first)
  y,            # 2. Secondary raster input
  whiteref,     # 3. Named reference rasters,
  darkref,      #    in logical pipeline order
  tint,         # 4. Acquisition metadata coupled to references
  <processing>, # 5. Substantive algorithm arguments, logical order
  index_name,   # 6. Output layer naming
  na.rm,        # 7. NA handling
  in_memory,    # 8. Memory control
  cores,        # 9. Parallelism
  filename,     # 10. Output path (write args last)
  overwrite,    # 11. Overwrite flag
  ...           # 12. Pass-through to terra::writeRaster()
)
```

- Never reorder to group optional vs required — position encodes meaning.
- `filename` defaults to `""` (in-memory); `overwrite` defaults to `FALSE`.
- `...` exists only when the function can write via `terra::writeRaster()`.

### 3.2 Validation block

Every exported function opens with a self-contained validation block before any computation, using early exits so the happy path is never nested:

- All `check_*` calls first, in argument-order sequence. `check_spatraster()` is the canonical raster validator (do not mix with plain `inherits()` checks — reconcile toward `check_spatraster`).
- `check_one_of()` is the canonical validator for enumerated strings. `match.arg()` is not used anywhere in the codebase (audited 2026-07-06) — its base-R errors break cli consistency.
- **Guarded-write Shape A functions end the validation block with the dots check** (decided 2026-07-14, swept same day): `wopt_user <- rlang::list2(...)` immediately followed by `check_dots_write(wopt_user, filename)`. With no `filename`, nothing in `...` can take effect, so a non-empty `...` is a misspelled or removed argument and must abort *before* computation. **Exemption (do not "fix"):** functions that pass `filename`/`wopt` directly into a terra primitive (`terra::app()`, `terra::focal()`, `terra::predict()` — e.g. the smoothers, per-pixel statistics, `hsi_remove_continuum`, `hsi_tiled`) never get this check. terra validates `wopt` names unconditionally and honours valid options even in-memory (probed 2026-07-14, terra 1.9.34: `names = "custom"` sticks at `filename = ""`), so their `...` is a live interface and adding the check would reject working calls.
- **`cli::cli_abort()` is the only permitted validation error** — never `stop()`, never `rlang::abort()`.

```r
cli::cli_abort(
  c("{.arg x} must be a {.cls SpatRaster}.",
    "i" = "Got a {.cls {class(x)}} instead."),
  call = call
)
```

### 3.3 Condition classes and call attribution (decided 2026-07-06)

**Umbrella class only.** Every authored `cli::cli_abort()` in the `check_*` helpers carries `class = "hsitools_error"`, **hardwired inside the helper** — do not add a `class` parameter to helpers (speculative generalization). Rationale: the sole concrete need is CRAN-safe test assertions (`expect_error(class = "hsitools_error")`); snapshots don't run on CRAN and message matching is brittle. There is **no category-level taxonomy** (`_input`, `_wavelength`, …). A more specific class may be added later, individually, only when a test genuinely needs to distinguish two failure modes from the same call — and it must then be supplied *alongside* the umbrella (`class = c("hsitools_error_x", "hsitools_error")`). A parallel **`hsitools_warning` umbrella is settled convention** (confirmed 2026-07-09, swept 2026-07-10): every authored `cli::cli_warn()` site carries `class = "hsitools_warning"`, same single-umbrella logic — no category taxonomy, hardwired at the site.

**rlang type-check carve-out (decided 2026-07-08).** rlang's exported type-check helpers (`rlang::check_string()` and siblings) are sanctioned for validating simple scalar types where no house `check_*` helper exists. Their errors stay rlang-classed — they do **not** carry `hsitools_error`, and this is accepted. Never wrap them, never write house duplicates (no house `check_string()`). Test consequence in §5.6.

**lifecycle carve-out.** Deprecation warnings from `lifecycle::deprecate_warn()` (§3.12) stay lifecycle-classed — they do **not** carry `hsitools_warning`, and this is accepted, on the same logic as the rlang carve-out. Never wrap them in `cli::cli_warn()`.

**Call attribution rule.** Truly *internal* helpers (called by exported functions; e.g. `wavelength_sub`, `to_um`, `from_um`, the `check_*` family) take the standard tail `arg = rlang::caller_arg(x), call = rlang::caller_env()` and pass `call = call` into every abort, so errors blame the function the user actually called. Helpers calling helpers thread `call = call` explicitly down the chain. **Exported** functions abort under their own name — never add `call` threading to them; an exported function blaming its caller is wrong.

### 3.3a Messaging — always cli

| Situation | Function |
|---|---|
| Validation failure, bad input | `cli::cli_abort()` |
| Recoverable issue, continues | `cli::cli_warn()` |
| Progress / informational | `cli::cli_inform()` |
| Bullet lists in messages | `c("!" = ..., "i" = ...)` style |

### 3.4 Return values — exactly two shapes

**Shape A — compute functions (default).** Computes a SpatRaster; writing is optional via `filename`. Result returned as the final bare expression — no `return()`, no `invisible()`:

```r
  # Validate inputs
  check_spatraster(x)
  # ...other check_* calls...
  wopt_user <- rlang::list2(...)
  check_dots_write(wopt_user, filename)

  # ...computation...

  # Build write options
  wopt_default <- list(names = index_name)
  wopt <- purrr::list_modify(wopt_default, !!!wopt_user)

  # Write to file
  if (filename != "") {
    result <- terra::writeRaster(result, filename = filename, overwrite = overwrite, wopt = wopt)
  }

  # Return result
  result
```

`wopt_user` is captured in the **validation block** (so `check_dots_write()` fires before any computation); the `# Build write options` block keeps `wopt_default` and the merge. Functions that hand `filename`/`wopt` directly to a terra primitive skip the check entirely — see the exemption in §3.2.

The `result <-` reassignment in the guard is **required** whenever `withr::local_tempdir()` manages intermediates — it re-backs the lazy SpatRaster to the permanent file before withr cleanup orphans the pointer.

**Shape B — write-primary functions** (e.g. `hsi_write_scaled`): sole purpose is encoding/writing an existing raster; return `invisible(x)` so it sits quietly in a pipeline.

`return()` is permitted **only** for early exits inside the validation block.

**Before creating a new file under `R/` or `tests/`, read an existing file in the same directory first.** The rules in `.claude/rules/` load when Claude *reads* a matching file, not when it creates one; without that read, a new function or test would be written without them.

### 3.5–3.12 — in `.claude/rules/function-structure.md`

wopt construction, temp files, comments, file layout, `tryCatch` policy, parallelism, S3 serialization and deprecation. Claude Code loads that file when it reads a file under `R/`.

---

## 4. Roxygen documentation rules — in `.claude/rules/roxygen.md`

Tag order, `@param` format, the standard parameter catalogue, `@returns`, examples, the `@family` catalogue, internal helpers and the pkgdown reference index. Loaded when Claude reads a file under `R/` or `_pkgdown.yml`.

---

## 5. Testing standards (testthat 3e) — in `.claude/rules/testing.md`

Structure, fixtures and the wavelength constraint, property-based thinking, windowed-function tests, tolerance, file-writing tests, error and message testing, S3 class testing, scope and counts. Loaded when Claude reads anything under `tests/`.

---

## 6. Calibration and acquisition constraints (physics you must not violate)

### 6.1 Reflectance formula and matched darks

Dual-exposure protocol: white reference (ET_white) and target (ET_target) scanned at different integration times; the acquisition software's built-in corrections (e.g. Lumo's) are never applied. One formula for both sensors:

```
numerator   = specimen - dark × (ET_target / ET_dark)
denominator = white    - dark × (ET_white  / ET_dark)
R = numerator / denominator × (ET_white / ET_target)
```

- Dark current scales linearly with integration time — the `tint_dark` scaling is essential. Unsubtracted SWIR dark (~3000–9000 DN) was the dominant historical calibration error; VNIR (~100 DN) barely affected but corrected anyway.
- **Prefer matched dark references**: when the acquisition records a dark reference at the specimen's integration time (e.g. Lumo's in-capture DARKREF), subtract that; the scaled-dark approximation was a workaround for a non-existent problem. Matched darks eliminate striping and negative-reflectance artifacts, critical for SWIR.
- When the protocol sets ET_dark = ET_white, the denominator scaling is 1.0.

### 6.2 References and panels

- **BaSO₄ white reference is contaminated for SWIR**: OH absorption at ~1450, ~1950, ~2500 nm corrupts the denominator at scientifically important wavelengths. Spectralon/PTFE is correct for SWIR work.
- **Grey panel / relative reflectance** is analytically sufficient for shape-based analyses (RABD, continuum removal, CR-based SAM) — these are invariant to smooth multiplicative panel factors. The cost is SNR degradation in SWIR water windows (~1400, ~1900 nm).

### 6.3 SWIR encoding

Write SWIR as **float32, never uint16** — quantization zeros corrupt column medians and break destriping.

### 6.4 Destriping

Column-wise **multiplicative** correction (Gadallah et al. 2000; Rogaß et al. 2011), gain-only (offset already removed by matched dark subtraction). Replace zero/NA column medians with the global band median so the correction factor becomes 1.0. Pipeline order: reflectance → **destripe** → median smooth → savgol (destripe while stripes are crisp single-column features). Crop to specimen extent first — background/tape columns contaminate medians (user responsibility; keep the signature minimal).

### 6.5 Sensor fusion (VNIR–SWIR)

- Trim edge bands aggressively by SNR (VNIR to ~950 nm, SWIR from ~1100 nm); the ~950–1100 nm dead zone is honestly unmeasured.
- `hsi_bind_sensors()` (in design): hard cut at a `cut` wavelength (default overlap midpoint), gain correction via per-band median ratio across the full overlap window, **no blending**.
- Co-registration is GCP-based (steel pins, ≥10 per section, digitised in GIS) via affine transform + GDAL warp.
- Vendor-agnostic ingest: treat cross-vendor spectral tilt as a non-problem at the analysis layer by defaulting to continuum-removal-first methods; localize vendor differences in a thin ingest adapter keyed on processing stage.

### 6.6 Saturation

**A clipped reading carries no information about the specimen.** The digital number is pinned at the ceiling, so what survives calibration is the shape of the white reference: a smooth, plausible-looking curve that is pure instrument response. Measured on a VNIR transect (2026-09-09), a sixty-band clipped run sat flat at 65535 in raw DN and climbed from 0.2565 to 0.3259 in reflectance, and a linear chord across the gap reproduced those values within 0.002. Passing clipped cells through and interpolating across them are therefore the same fiction, and neither recovers anything.

**The clipping threshold is instrument knowledge, is never inferred from the data, and normally sits below the datatype ceiling.** Detector response compresses before it clips: immediately outside that run, unflagged bands read 64824 and 64450 rather than returning to a normal level, so an exact-ceiling test understates the damaged region. Inferring the threshold from the data maximum would make a clean capture flag its own brightest pixel; hardcoding a bit depth would tie the check to one sensor. `hsi_check_saturation()` takes it as a required argument for exactly this reason.

**Masking is whole-pixel, via the collapsed screen.** A pixel that clipped anywhere is suspect everywhere — charge spill into neighbouring bands, plus that compressed shoulder — and no line can be drawn between contaminated and clean. Per-band masking would assert a distinction the data does not support. A consequence worth stating: whole-pixel masking makes `hsi_smooth_savgol()`'s all-or-nothing `NA` rule *correct* rather than an amplifier, since it only propagates a decision already taken upstream.

**Mask while the product is still on the raw pixel grid**, i.e. after calibration and before any flip or co-registration. The screen is written full-frame and the product is usually windowed, so narrowing the screen to the product's extent is the alignment step; both share the raw index space only until the product's geometry changes.

**`hsi_calc_reflectance()` never adjudicates saturation.** It marks calibration failures (a zero or negative denominator) and nothing else. Detection is a separate primitive on raw digital numbers, and masking is the caller's deliberate step — the same composition rule as §7's masking-precedes-unmixing.

---

## 7. Unmixing and big-raster restraints (hard-won — do not relearn)

- **Bind first, trim later.** Applying `terra::subset()` (trim_edges) per scene *before* `hsi_bind_rows` forces per-scene materialization and can cause hours-long non-convergence. Bind untouched file-backed pointers (GDAL VRT stays lazy), then trim, deferring pixel reads to a single extraction pass. `terra::mask()` may similarly materialize — same caution.
- **Search once, select by subsetting.** N-FINDR re-optimizes simplex volume on every run and sheds low-abundance but spectrally distinct vertices when `n` is reduced (a rare phase present at n=15 vanished at n=5). Correct workflow: over-specify endmembers, then subset columns (`em$spectra[, keep]`). Never re-search at lower `n`.
- **PCA over MNF for pooled unmixing.** MNF's lag-1 row-difference noise estimate is corrupted by seam-crossing pixel pairs in a bound multi-scene raster. Pooled `stats::prcomp` is the reduction front-end.
- **Masking before MNF is safe** (probed 2026-07-18): `spacetime::mnf` differences neighbours *before* dropping NA pairs, so mask holes shrink the noise-estimate sample without biasing it. Caveat: dilating crack masks by 1–2 px to exclude smeared edge pixels is sensible practice, but is domain judgment, not a probe result.
- **Cumulative explained variance undercounts endmembers** — it buries low-abundance, spectrally distinct phases. Use over-specify-then-prune-on-SAM.
- **SAM angle interpretation** (verify degrees vs radians in `hsi_calc_sam` first): <3–5° collapsed/redundant; ~5.7° classic match tolerance; 6–17° distinguishable/keep; 17–40° clearly different; 40–90° unrelated.
- Endmember convention: `list($spectra, $locations)` where `$locations` is a named integer vector of terra cell numbers. This is being formalized as an **S3 class** (constructor, validator, `[` semantics, print method) — S3, not S4/S7. A spectral-metadata sidecar (wavelengths, FWHM, sensor identity) travels *alongside* the SpatRaster, never wrapping it; the transformation pipeline itself is never wrapped in a custom class.
- Abundance estimation is nnls-only (`nnls`).
- **unmixR is never a dependency of HSItools** (decided 2026-07-06). It is GitHub-only (no CRAN release) and endmember *search* is not core functionality. Search (N-FINDR/VCA via unmixR) lives outside the package, in workflow code, which may use `Remotes:` freely. The `hsi_endmembers` class is a **pure container** — spectra + locations, no opinion on origin; any producer (unmixR output, manual ROI picks, spectral library) feeds the same constructor. If search ever enters core, it is a clean-room implementation, never an import; see §10 for its unresolved naming.
- **Masking precedes unmixing — always.** Background/tray pixels silently corrupt indices, stats, and especially endmember search (N-FINDR will pick the tray as a vertex). Masking is material-agnostic by construction: the user supplies the rule (band/index threshold) or a SpatVector; the function only applies it. Mind that `terra::mask()` can materialize (see bind-first caution above).

---

## 8. Metadata sidecar

**HSItools owns the metadata sidecar schema.** Flat YAML (no nested groups), 32 keys, `schema_version` 1.1.0, only `name` required. The normative definition is `hsi_create_metadata()` / `validate_hsi_metadata()`, and `hsi_write_metadata()` / `hsi_read_metadata()` are the only serialization path. Code that uses the sidecar calls these functions and adapts to the schema; it never carries its own field list or YAML handling. One sidecar per capture, beside the data. Any schema change bumps `schema_version` (§9).

---

## 9. Project and release conventions

- **pkgdown dev/stable split**: dev branch publishes to `/dev/` via `development: mode: auto` + `.9000` version suffix; drop the suffix on release merge to main.
- **References**: Kruse 1993 (SAM), Nascimento & Bioucas-Dias 2005 (VCA), Winter 1999 (N-FINDR), Gadallah 2000 & Rogaß 2011 (destriping), Butz 2015 (RABA workflow). Verify any DOI before adding to `references.bib`.
- Verify version-dependent behaviour (e.g. `terra::spatSample(cells = TRUE)` column name) against the installed package version before writing test assertions.
- **CI must stay green per iteration**: r-lib `check-standard` matrix (Ubuntu devel/release/oldrel-1, Windows release, macOS release) on push/PR, `upload-snapshots: true`. New workflows (coverage, pkgdown) are added one at a time, never batched.
- **NEWS.md** (in packages that keep one): every user-facing change gets a bullet under `# <pkg> (development version)`, in the same change. No bullet for internal refactors, small documentation edits, or fixes to bugs introduced in the current dev version. Name the function early (`` `hsi_calc_rabd()` now ... ``); breaking changes lead with `Breaking:`; add a GitHub issue number in parentheses when one exists. One bullet may be several sentences but is never line-wrapped. Order: `Breaking:` bullets first, then bullets that name no function, then the rest alphabetically by function name.
- **Metadata sidecars must carry a `schema_version` field** from the first sidecar written in the wild.
- **File/roadmap decoupling (rule):** this file carries only durable conventions and constraints. Milestone numbers, sequencing, feature backlogs and session state live in dated planning documents outside the package repository, never here; never write a version-number milestone into this file, and never treat a handoff as a source of durable convention.

---

## 10. Open design questions — DO NOT treat as settled

These are deliberately unresolved. Ask before implementing; never lock them unilaterally:

- **`hsi_bind_sensors()`** — four open decisions: final function name, default `cut` behaviour, whether to offer an offset option, wavelength source. The hard-cut + median-ratio-gain + no-blending approach *is* agreed; the four details are not.
- **splib07 spectral library resampling** — method choice between `approx()` and Gaussian SRF convolution weighted by FWHM; input model (folder glob vs chapter directory query).
- **`hsi_calc_sam` units** — verify whether it returns degrees or radians before writing any threshold logic or tests.
- **`terra::spatSample(cells = TRUE)` column name** — verify against the installed terra version before writing test assertions. (terra 1.9-25/34/46 all changed `spatSample` behaviour — re-verify, do not assume the 2026-07 answer holds.)
- **`hsi_tiled()` fate** — measurement left it without a use case (2–5× slower than direct on both narrow and wide rasters; ~99 % of its cost is the serial VRT→TIFF mosaic read-back). Retire it, or keep it documented as legacy? Related: terra 1.9-25 added its own `tile_apply()` for parallelization, which may cover any remaining need; and whether a shipped product may be a VRT at all is unresolved (if the mosaic cost is read-side, a VRT defers rather than removes it — a ~2 h probe would settle it, and is moot if the function is retired).
- **terra native GCP support** — terra 1.9-46 added `has.geoloc`/`geoloc` and better GCP handling in `rast()`. The co-registration toolchain currently embeds GCPs into a VRT by hand and warps via `sf::gdal_utils()`; whether to migrate is unexamined.
- **`terra::terraOptions(memmax = )`** — on the windowed reflectance step, raising it from the 16 GB default to 64 GB measured 5.8× (647 → 112 s, on a VNIR capture), and flat from there: 336 GB on a 383 GB machine changed nothing, because peak working set was 19 GB. Thread count did not order the results at 16, 32 or 64. On the postprocess chain the same change measured ~13 % (bigger blocks, fewer per-block closure ships). Earlier it also masked a correctness bug by keeping crops in memory; with `terra::window()` that path is gone and this is purely a speed knob. Still unadopted: machine-specific, and untested for interaction with concurrent `terra::app()` workers.
- **Lawson & Hanson 1974 DOI** — verify before adding to `references.bib`.
- **S3 endmember class** — S3 (not S4/S7) is decided; the concrete constructor/validator/`[`/print design is in progress, endmember class first, metadata sidecar second.
- **`wavelength_position` `arg`/`call` threading** — it is exported *and* the internal workhorse behind every `hsi_calc_*` index; its abort names `{.arg wavelength}`, which callers of `hsi_calc_*` never typed. Recommendation: thread. Not confirmed.
- **`cli_alert_info()` at `hsi_check_gcp.R:100`** — migrate to `cli::cli_inform()` or bless `cli_alert_*` in §3.3a. One line either way; undecided.
- **Wavelength units on ingest** — ENVI headers are often µm; house convention is nm. Normalize-on-ingest vs. explicit units field in the metadata sidecar.
- **In-core search function naming/signature** (if/when search ever enters core) — `hsi_find_endmembers()` vs `hsi_search_endmembers()` vs method-as-argument vs one-function-per-algorithm. Must not be grandfathered in from a workflow template's name. Scheduling lives in the roadmap, not here.

---

## 11. Quick pre-flight checklist

Before proposing any code, confirm:

1. Approach discussed first? (No code before design agreement.)
2. Function atomic, simplest possible IO, lean signature — and sensor-, manufacturer-, and material-agnostic (no Specim/Lumo/sediment/wavelength-range assumptions)?
3. Argument order matches §3.1; validation block with `check_*` + `cli::cli_abort()` only, umbrella `hsitools_error` class per §3.3, correct call attribution (internal helpers thread `call`, exported functions don't)?
4. Return Shape A or B; `# Validate inputs` / `# Build write options` / `# Write to file` / `# Return result` verbatim?
5. `|>`, `\(i)`, `purrr` (no loops/apply), `::` everywhere, no `rlang::` messaging?
6. Works lazily on larger-than-memory data; no premature `terra::subset`/`mask` materialization?
7. Roxygen matches §4 verbatim strings and tag order; `@export` last? New exported topic added to `_pkgdown.yml` (§4.8)?
8. Tests follow §5: sections, naming, fixtures in helper files (no code outside `test_that()`), fixture chain, 517.58–772.19 nm constraint, withr tempfiles, one behaviour per test, specific expectations, snapshot layer for cli errors?
9. User-facing change → NEWS bullet (§9)? Removing or renaming an exported function/argument → deprecation workflow (§3.12)?
10. Touching anything in §10? Stop and ask before deciding.

