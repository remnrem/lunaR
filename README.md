# luna

R interface to [Luna](https://zzz-luna.org/luna/), the toolset for sleep
and physiological signal analysis. It mirrors the API of the
[lunapi](https://pypi.org/project/lunapi/) Python package, which it uses
via [reticulate](https://rstudio.github.io/reticulate/).

**Pure R: no compiler, FFTW or system libraries needed.** The Luna engine
ships inside the lunapi wheel, which reticulate installs into an isolated
environment the first time you use luna.

```r
install.packages("pak")
pak::pak("remnrem/lunaR")            # latest
pak::pak("remnrem/lunaR@v1.9.0")     # or a fixed release
```

`remotes::install_github("remnrem/lunaR")` also works.

New to luna? The [/R/epeat tutorial](https://zzz-luna.org/luna/tut/tut4/)
walks through a full analysis of the Luna
[tutorial data](https://zzz-luna.org/luna/download/data/), and the
[R overview](https://zzz-luna.org/luna/ext/R/) summarizes the workflow.

## Same API as lunapi

The package exports one object, `lp`, standing in for `import lunapi as lp`.
Translating Python is mechanical: `.` becomes `$`, `True`/`None` become
`TRUE`/`NULL`, and argument names stay the same.

```r
library(luna)

# run from the extracted tutorial folder (s.lst, edfs/, annots/);
# its EEG channels are EEG and EEG_sec: see i$chs() for any recording
p <- lp$proj()                        # p = lp.proj()
p$sample_list("s.lst")                # p.sample_list('s.lst')
i <- p$inst(1)                        # i = p.inst(1)

i$eval("EPOCH & MASK ifnot=N2 & RE & PSD sig=EEG spectrum")
i$strata()
psd <- i$table("PSD", "CH_F")         # a typed R data frame

d <- i$data(c("EEG", "EEG_sec"), annots = "Arousal", time = TRUE)
i$insert_signal("X", 2 * d$EEG, 125)

r <- p$proc("HEADERS & STAGE")        # whole sample list -> ProcResult
r[["HEADERS: CH"]]
r$table("STAGE", "E")

r <- p$procn("PSD sig=EEG spectrum", workers = 4)  # parallel sample-list processing
r$table("PSD", "CH_F")

i$hypno(); i$psd("EEG")
```

See `?lp`, `?proj`, `?inst` and `?ProcResult` for every method. Luna
commands and their options are documented in the
[command reference](https://zzz-luna.org/luna/ref/), and the methods
themselves in the [lunapi reference](https://zzz-luna.org/luna/lunapi/ref/);
the [lunapi tutorial](https://zzz-luna.org/luna/lunapi/) translates line by
line.

Everything else in lunapi (`moonbeam`, `destrat`, `pops()`, ...)
is reachable as `lp$py` (the Python module) and `i$edf`.

`p$procn()` (also `p$proc_parallel()`) uses lunapi worker processes and
returns the same R `ProcResult` interface as `p$proc()`. Workers receive
variables through `params = list(...)` or `param_file`, rather than
inheriting the parent's variables. Failed records are collected in
`r$errors`; `r$ok` reports success. With `strict = TRUE`, failures raise
a `luna_proc_error` condition with the partial result in `e$result`.
Row/ID selection and `out_db`/`out_text` file output are also supported;
see `?proj`.

### Differences from lunapi

* Tables are R data frames with typed columns; signals are data frames;
  intervals from `e2i()`/`s2i()` are two-column matrices of time-points.
* Errors are R conditions of class `luna_error`, and Luna recovers so the
  next command works. Asking for a table that doesn't exist is an error
  naming the tables that do (lunapi returns an empty table). Commands may
  be written with `-` or `_` (`DUMP-MASK`, `DUMP_MASK`).
* A `ProcResult` keeps its own copy of the tables, so later commands don't
  change it.
* `get_n()`, `get_id()`, `get_edf()` and `get_annots()` are 1-based, like
  `inst(n)` (lunapi's are 0-based).
* Plots use base R graphics; `xsize`/`ysize` are ignored.
* Methods that in lunapi turn console output back on as a side effect
  (`refresh()`, `headers()`, `has_staging()`, `silent_proc()`) don't.

## Installing Python and lunapi

By default, loading luna declares the requirement with
`reticulate::py_require()`; nothing is downloaded until Luna is first
used. `luna_config()` shows what is in use. lunapi has wheels for macOS
(x86_64, arm64), Linux x86_64 (glibc >= 2.28) and Windows x86_64; on other
platforms luna stops with a message saying so.

To use a Python that already has lunapi (e.g. your own virtualenv), choose
it before anything starts Python:

```r
# this session only (in a fresh R session, before library(luna)):
reticulate::use_python("/path/to/venv/bin/python", required = TRUE)
library(luna)
```

or, for every session, add `RETICULATE_PYTHON=/path/to/venv/bin/python` to
`~/.Renviron` and restart R. R can use only one Python per session, so
switching always needs a restart.

To manage Python yourself without luna installing anything, set
`options(luna.auto_install = FALSE)` or `LUNA_AUTO_INSTALL=false` before
loading luna, and run `install_lunapi()` to add lunapi to your environment.
