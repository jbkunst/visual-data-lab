# Visual Data Lab

[Explore the gallery](https://jkunst.com/visual-data-lab/)

I build these Shiny experiments to understand how statistical models and machine learning algorithms work. Try moving a point, fitting another tree or changing the number of clusters and watch what happens.

## Run an app

With R and the app's dependencies installed, run this from the repository root.

```r
shiny::runApp("kmeans")
```

To try an app without cloning the repository, use the [local helper](R/run_app.R). It downloads a fresh copy of the repository.

```r
source("https://raw.githubusercontent.com/jbkunst/visual-data-lab/main/R/run_app.R")
run_app("kmeans")
```

Most apps use [vdltheme](vdltheme) for Bootstrap, bundled IBM Plex Sans fonts and Highcharts. Install the release used by [Pages](.github/workflows/pages.yml). For Shinylive, install highcharter from R-universe so the exporter can locate its WebAssembly build.

```r
remotes::install_github(
  "jbkunst/visual-data-lab",
  subdir = "vdltheme",
  ref = "vdltheme-v0.0.6",
  upgrade = "never"
)
# Install dependencies first, then use only the repository with the webR build.
install.packages(c("htmlwidgets", "purrr", "zoo", "dplyr", "stringr", "yyjsonr", "yaml"))
install.packages("highcharter", repos = "https://jbkunst.r-universe.dev", type = "source")
```

## Add an experiment

1. Copy [app-template](app-template) into a top-level folder. The folder name becomes the URL slug. Use `Status: draft` in `DESCRIPTION` while developing. The build checks this field, regardless of the folder name.
2. Keep the app, data and runtime assets together. Follow the [layout and sidebar conventions](AGENTS.md#layout-defaults). See [Variable Effects](variable-effects/app.R) for a multi-panel comparison.
3. Write the explanation in `readme.md`, optional references in `resources.md` and the visible signature in `credits.md`. See the [copy limits](AGENTS.md#sidebar-help-and-credits). Double backslashes in Markdown for MathJax, for example `\\(k\\)`.
4. Check the controls and plots in a browser. Capture the default view and check that the description and image text match it.
5. Set the runtime fields below and remove `Status: draft` when the app is ready for the gallery.

### Gallery metadata

Each app has a `DESCRIPTION` file in R's DCF format. Use the sidebar title, describe an interaction, and write image text that describes what the preview shows. Reuse relevant categories from the gallery.

```text
Title: ARMA Process Simulation
Description: See how AR and MA settings change a simulated time series and its autocorrelation patterns.
ImageAlt: A simulated ARMA time series with autocorrelation and partial autocorrelation charts.
Categories: statistics, simulation, time series
ShinylivePool: standard
```

**Shinylive** is the default. Choose a [dependency pool](AGENTS.md#verification-and-publishing) to share cached packages. The build generates `live/<pool>/<slug>/`.

**Posit Connect Cloud** apps use these fields in place of `ShinylivePool`.

```text
Runtime: server
AppURL: https://jbkunst-kmeans-images.share.connect.posit.cloud
```

Deploy server apps separately. When dependencies change, install the matching tagged theme and run `rsconnect::writeManifest(appDir = "kmeans-images")` for the relevant app.

### Gallery screenshots

```r
app <- "kmeans"
webshot2::appshot(
  app,
  file = file.path(app, "screenshot.png"),
  delay = 10,
  vwidth = 1440,
  vheight = 900
)
```

Wait longer for slow models or WebGL. Check the PNG for empty cards, loading indicators and clipped labels. Commit the updated image with changes to the visible UI. Pages reuses existing screenshots.

### Chart and input help

```r
library(vdltheme)
apptheme <- theme_vdl()
options(highcharter.theme = highcharter_theme_vdl())

input_label_vdl("Learning rate", "Controls how much each new tree changes the prediction.")
```

Use the Highcharts option only in apps that need it. Prefer `highchartProxy()` for data or selection changes. Pass widgets directly to the template's `card()` so its wrapper can apply zero padding.

Reserve input help for unfamiliar concepts or scales. Aim for one idea in under 25 words, with at most two to four tooltips per app. The helper supports hover, focus and touch. Avoid a second native `title` tooltip. Check narrow screens too.

## Test a single Shinylive export

Use a temporary directory and a fresh port to avoid stale service workers. The full [site build](R/build_site.R) runs only in GitHub Actions.

```r
app <- "underfitting-overfitting"
pool <- read.dcf(file.path(app, "DESCRIPTION"))[1, "ShinylivePool"]
dest <- tempfile("vdl-")
dir.create(dest)
shinylive::export(
  appdir = app,
  destdir = file.path(dest, pool),
  subdir = app,
  package_cache = FALSE
)

port <- httpuv::randomPort()
server <- httpuv::runStaticServer(
  dir = dest, host = "127.0.0.1", port = port,
  background = TRUE, browse = FALSE
)
browseURL(sprintf("http://127.0.0.1:%s/%s/%s/", port, pool, app))
# When finished, run server$stop()
```

## Build and publish

Run `Rscript --vanilla R/check_apps.R` from the root. This is the first check after checkout and R setup in the Pages job, before Quarto or package installation. It uses base R to parse app code and check metadata, sidebar titles, literal file references, copy limits and public PNGs. Drafts can omit screenshots and deployment settings. Check dynamic paths, external URLs and the rendered UI separately.

[Pages](.github/workflows/pages.yml) checks metadata, skips drafts, exports Shinylive apps and renders [the Quarto gallery](index.qmd). An export failure stops the build. Pull requests build for verification. Pushes to `main` also deploy GitHub Pages. Keep `apps.yml` and `docs/` out of version control.

### Release vdltheme

1. Bump the version in [vdltheme/DESCRIPTION](vdltheme/DESCRIPTION), update `VDLTHEME_TAG` in [Pages](.github/workflows/pages.yml) and the install example above, check the package and affected apps, and commit locally. Push only the new `vdltheme-v<version>` tag and publish the matching release from that commit; do not push `main` yet.
2. Check the [WebAssembly workflow](.github/workflows/release-vdltheme-wasm.yml). It builds the tagged package on Ubuntu 24.04 using `r-wasm/actions@v3` and the local composite action. Verify that `library.data.gz` and `library.js.metadata` are attached to the release. To rebuild an existing tag, run `gh workflow run release-vdltheme-wasm.yml -f tag=vdltheme-v0.0.6` with the appropriate tag.
3. Verify the assets are downloadable from that exact published release. Install the GitHub tag locally to preserve the remote metadata Shinylive needs, refresh affected Connect manifests and check a Shinylive export. Keep fonts bundled and dependencies available to webR. Only then push `main` and verify the Pages build and deploy. App-only changes reuse the existing release.
