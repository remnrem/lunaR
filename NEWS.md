# luna (development version)

* `i$epochs()` and `i$stages()` now both return a zero-row data frame, with
  their usual columns, when masks leave no epochs (e.g. `MASK ifnot=R & RE`
  on a recording without REM). Previously `stages()` returned `NULL` and
  `epochs()` raised a "no output tables" error.
* README: the example now runs on the Luna tutorial data (channels `EEG`
  and `EEG_sec`), installs with pak, and links to the /R/epeat tutorial.
* New R-only plotting helpers, ported from the pre-1.8 package:
  `lp$turbo()` (was `lturbo()`), `lp$outliers()` (was `outliers()` and
  `outliers.inc()`), `lp$heatmap()` (was `lheatmap()`) and `lp$topo_xy()`
  (was `ltopo.xy()`). `lp$heatmap()` no longer requires a complete grid;
  missing cells are left blank.

# luna 1.9.0

* Requires lunapi 1.9.0 or later, which uses the new typed DuckDB result
  format.
* `p$procn(out_db = )` and `p$proc_parallel(out_db = )` now write typed DuckDB
  result databases, one per worker (`prefix-1.db`, `prefix-2.db`, ...).
* `p$import_db()` reads DuckDB result databases as well as older SQLite
  ones; the format is detected from the file, not its name.
* Luna's `-o` now writes DuckDB by default too (`luna -o out.db --sqlite`
  keeps the older SQLite format), so `import_db()` reads either.

# luna 1.8.0

* Added `p$procn()` and `p$proc_parallel()`: lunapi worker processes with
  R `ProcResult` tables, per-record errors and metadata, explicit worker
  parameters, row/ID selection, and database or text output. Strict
  failures carry the partial result in the R condition's `result` field.
* Complete rewrite as a pure-R package on top of the lunapi Python package
  (via reticulate), replacing the compiled `luna` package. No compiler or
  system libraries are needed to install.
* The API now mirrors lunapi: one exported object, `lp`, with `lp$proj()`,
  `p$inst()`, `i$eval()`, `i$table()`, `i$data()`, `p$proc()` and so on.
  The old `l*` functions (`lattach()`, `leval()`, `lx()`, `ldata()`, ...)
  are gone. See README for the differences from lunapi.
* Plots use lunapi's names: `lp$hypno()`, `lp$hypno_density()`,
  `lp$psd()`, `lp$spec()`, `lp$topo_heat()`, plus `i$hypno()`, `i$psd()`
  and `i$spec()`.
* Setup: `lunapi_available()` never starts Python unless asked;
  `options(luna.auto_install = FALSE)` / `LUNA_AUTO_INSTALL=false` turns
  off automatic installation; unsupported platforms are reported before
  any download.
* `moonlight()` removed (superseded by Lunascope).
