# dftracer for R

Trace R code and the I/O under it in one DFTracer trace.

Status: experimental.
The API can change before the first release.

## Install

DFTracer runs on Linux only.
You need R 4.0 or later.

```r
install.packages("remotes")
remotes::install_github("llnl-asr/r-dftracer")
```

The install uses an installed DFTracer when it finds one.
Set `DFTRACER_ROOT` to its install prefix, or put it on `pkg-config` or in the Python `dftracer` package.
When it finds none, it builds DFTracer from source into the package, which needs `cmake`, `patchelf`, a C++ compiler and the Python headers (`python3-dev`) and takes a few minutes.
When that build cannot run (no `cmake` or `patchelf`, `DFTRACER_R_BUILD=0` or a build error), on other Unix systems such as macOS and with `DFTRACER_R_STUB=1`, it installs a stub that writes no trace.
The package does not install on Windows.
`dftracer::dft_available()` returns `FALSE` for the stub.

## Quickstart

Save this as `quick.R`:

```r
library(dftracer)
dft_start(.log_file = "trace", .data_dirs = getwd())

load_data <- dft_fn(readRDS, .cat = "IO")
saveRDS(mtcars, "mtcars.rds")
for (i in dft_along(1:3, "epoch")) {
  dft_region("step", x <- load_data("mtcars.rds"))
}
dft_stop()
```

Run it, then read the trace with `dftracer_stats` from the prebuilt [dftracer-utils](https://github.com/llnl-asr/dftracer-utils/releases) release:

```bash
DFTRACER_ENABLE_AGGREGATION=0 Rscript quick.R
VERSION=0.0.14.post35.dev0  # an asset name on the release page
curl -sSL "https://github.com/llnl-asr/dftracer-utils/releases/download/develop-latest/dftracer-utils-${VERSION}-linux-x86_64.tar.gz" | tar xz
bin/dftracer_stats . --log-level off --group-by name --report detailed \
  -q 'cat == "R_APP" or cat == "IO"'
```

The trace holds one `epoch` event per pass, the `step` and `readRDS` events in each pass and the POSIX and STDIO calls that `readRDS` made.
The report shows the R events (more columns follow on the right):

```
  Duration [R_APP] (2):
    Name                                Count         Sum us    Mean us
    step                                    3          259.0       86.3
    epoch                                   3          349.0      116.3

  Duration [IO] (1):
    Name                                Count         Sum us    Mean us
    readRDS                                 3          239.0       79.7
```

`DFTRACER_ENABLE_AGGREGATION=0` keeps each event.
Without it, DFTracer folds repeated events into one record with a count.
Code that prints a lot makes many STDIO events; `DFTRACER_DISABLE_STDIO=1` turns them off.

To trace the functions of a script or the exported functions of a package with no change to their code, use `dft_trace(environment())` or `dft_trace("pkg")`.
See `?dft_trace`, `?dft_fn`, `?dft_region` and `?dft_along`.

## Help

Report a bug or ask a question in the [issue tracker](https://github.com/llnl-asr/r-dftracer/issues).

## License

dftracer for R is distributed under the terms of the MIT license.
All new contributions must be made under this license.

See [LICENSE.md](LICENSE.md) and [NOTICE](NOTICE) for details.

SPDX-License-Identifier: MIT

LLNL-CODE-2024514, Applied Storage Research (ASR)
