# DRP Explorer

Shiny app to explore ex vivo drug response profiles (DRP).

## Run

```r
renv::restore()          # install the locked package versions
pkgload::load_all()
run_app()
```

or with Docker:

```sh
docker build -t drp-explorer .
docker run -p 3838:3838 drp-explorer   # http://localhost:3838
```

or in the browser (WebAssembly, no R server) with
[shinylive](https://posit-dev.github.io/r-shinylive/):

```sh
Rscript tools/build-shinylive.R _site   # verifies checksums, exports _site/
Rscript -e 'httpuv::runStaticServer("_site")'
```

The [shinylive workflow](.github/workflows/shinylive.yaml) publishes this
build to GitHub Pages on every push to `master`. Set *Settings → Pages →
Source* to *GitHub Actions* once. The whole board, every dataset version,
is part of the published site.

## Views

All views use the selected cohort and dataset version.

| View | Function | What it shows |
|---|---|---|
| Distribution | `plot_distribution()` | Distribution of drug activity across the cohort |
| Volcano | `plot_volcano()` | Per-drug differential response between two groups (`differential_response()`). |
| Rank scatter | `plot_scatter()` | Percentile ranks for one sample across drugs or one drug across samples. |

## Data versioning

The data are stored as a [pins](https://pins.rstudio.com) board in
`inst/board` with semantic versioning

To release a new version, run from the package root

```r
pkgload::load_all()
board <- board_features("inst/board")
import_features(
  "path/to/features.csv",
  version = "1.2.0",
  notes = "Added new drugs and samples",
  board = board
)
list_feature_versions(board)
```

Major versions for breaking changes to the schema, minor versions for non-breaking changes and addition of samples or drugs, and patch versions for corrections.