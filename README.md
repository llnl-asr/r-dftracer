# dftracer for R

Record R code and its underlying I/O in the same DFTracer trace.

Status: experimental.
The API may change before the first release.

## Install

DFTracer runs only on Linux.
R 4.0 or later is required.

```r
install.packages("remotes")
remotes::install_github("llnl-asr/r-dftracer")
```

Installation uses an existing DFTracer installation if available.
Set `DFTRACER_ROOT` to its installation prefix.
DFTracer can also be found through `pkg-config` or the Python `dftracer` package.
If none is found, installation builds DFTracer from source into the package.
It builds the DFTracer `develop` branch by default; set `DFTRACER_R_REF` to another branch or commit to change it.
The build requires CMake 3.24 or later, `patchelf` and a C++ compiler.
It also requires the Python headers (`python3-dev`) and takes a few minutes.
The build is skipped if `cmake`, `patchelf`, `readelf` or `ldd` is missing.
Setting `DFTRACER_R_BUILD=0` also skips the build.
If the build is skipped or fails, installation uses a stub that writes no trace.
The stub is also installed on other Unix systems such as macOS.
Setting `DFTRACER_R_STUB=1` installs the stub.
The package cannot be installed on Windows.
`dftracer::dft_available()` returns `FALSE` for the stub.

## Quickstart

Save the following code as `quick.R`:

```r
library(dftracer)
dft_initialize(.log_file = "trace", .data_dirs = getwd())

load_data <- dft_fn(readRDS, .cat = "IO")
saveRDS(mtcars, "mtcars.rds")
for (i in dft_along(1:3, "epoch")) {
  dft_region("step", x <- load_data("mtcars.rds"))
}
dft_finalize()
```

Run the script, then read the trace with `dftracer_stats` from the prebuilt [dftracer-utils](https://github.com/llnl-asr/dftracer-utils/releases) release:

```bash
DFTRACER_ENABLE_AGGREGATION=0 Rscript quick.R
VERSION=0.0.14.post35.dev0  # an asset name on the release page
curl -sSL "https://github.com/llnl-asr/dftracer-utils/releases/download/develop-latest/dftracer-utils-${VERSION}-linux-x86_64.tar.gz" | tar xz
bin/dftracer_stats . --log-level off --group-by name --report detailed \
  -q 'cat == "R_APP" or cat == "IO"'
```

The trace contains one `epoch` event per iteration.
Each iteration contains the `step` and `readRDS` events.
The trace also records the POSIX and STDIO calls made by `readRDS`.
The report lists the R events (additional columns appear on the right):

```
  Duration [R_APP] (2):
    Name                                Count         Sum us    Mean us
    step                                    3          259.0       86.3
    epoch                                   3          349.0      116.3

  Duration [IO] (1):
    Name                                Count         Sum us    Mean us
    readRDS                                 3          239.0       79.7
```

`DFTRACER_ENABLE_AGGREGATION=0` preserves individual events.
Otherwise, DFTracer combines repeated events into a single record with a count.
Code that prints a lot produces many STDIO events.
Set `DFTRACER_DISABLE_STDIO=1` to disable these events.

Use `dft_trace(environment())` to trace functions in a script.
Use `dft_trace("pkg")` to trace exported functions in a package.
Neither requires changes to the function code.
See `?dft_trace`, `?dft_fn`, `?dft_region` and `?dft_along`.

## Help

Report bugs or ask questions in the [issue tracker](https://github.com/llnl-asr/r-dftracer/issues).

## License

dftracer for R is distributed under the MIT license.
All new contributions must use this license.

See [LICENSE.md](LICENSE.md) and [NOTICE](NOTICE) for details.

SPDX-License-Identifier: MIT

LLNL-CODE-2024514, Applied Storage Research (ASR)
