# Deployment notes

Nothing in this repository deploys automatically. These notes describe how to
publish the app once you have chosen a host and created an account there.

## What every deployment needs

The app reads precomputed artefacts and never trains a model, so run the
pipeline first:

```r
renv::restore()
targets::tar_make()
```

This creates the files the app serves. They are gitignored, so they must be
shipped with the deployment bundle or the image:

| Path | Contents |
|---|---|
| `models/` | pinned vetiver model and calibrator (pins `board_folder`) |
| `data/train.parquet` | training split (Explore tab, base rate) |
| `data/oof_predictions.parquet`, `data/test_predictions.parquet` | predictions for the Model performance tab |
| `data/explain_importance.parquet`, `data/explain_pdp.parquet` | precomputed explanations |
| `reports/eda.html`, `reports/data_validation.html`, `MODEL_CARD.md` | linked from the About tab |

Environment variables the app understands:

| Variable | Purpose | Default |
|---|---|---|
| `CREDITRISK_ROOT` | folder that contains `data/`, `models/`, `reports/` | project root found by `here` |
| `GOLEM_CONFIG_ACTIVE` | config section in `inst/golem-config.yml` | `default` |

No secrets are needed. If you later move the model to a remote pins board
(S3, Azure, Posit Connect), keep the credentials in `.Renviron` or in the
host's secret settings, never in git.

## Option 1: Docker (any container host)

The `Dockerfile` uses the pinned `rocker/shiny:4.6.2` image, restores the
locked package versions from `renv.lock`, installs the app package and copies
the artefacts listed above (`.dockerignore` keeps everything else out).

```bash
# after targets::tar_make()
docker build --platform linux/amd64 -t creditriskshiny:0.1.0 .
docker run --rm -p 3838:3838 creditriskshiny:0.1.0
# open http://localhost:3838
```

The base image is published for `linux/amd64` only. On Apple silicon the
build runs under emulation, which is slower but produces the image cloud hosts
expect.

The container runs as the unprivileged `shiny` user, listens on port 3838 and
has a `HEALTHCHECK` on `/`. To run it on a host:

1. Push the image to a registry you control, for example
   `docker tag creditriskshiny:0.1.0 <registry>/<user>/creditriskshiny:0.1.0`
   then `docker push ...`.
2. Create a service on the host (Google Cloud Run, AWS App Runner or ECS,
   Azure Container Apps, Fly.io, a VM with Docker, and so on) from that image.
3. Set the container port to 3838. Give it at least 1 GB of memory; the app
   uses about 700 MB once loaded.
4. Shiny needs sticky sessions (session affinity) and WebSocket support if you
   run more than one instance behind a load balancer. With a single instance
   this does not matter.

The image is self-contained, so redeploying a new model means rerunning the
pipeline and rebuilding the image.

## Option 2: shinyapps.io

`app.R` at the project root loads the package from source and starts the app,
which is the layout shinyapps.io expects for golem apps. `rsconnect` is not
part of the project stack; install it in your own session.

```r
install.packages("rsconnect")
rsconnect::setAccountInfo(name = "<account>", token = "<token>", secret = "<secret>")

rsconnect::deployApp(
  appDir = ".",
  appName = "credit-default-risk",
  appFiles = c(
    "app.R", "DESCRIPTION", "NAMESPACE", "R", "inst", "MODEL_CARD.md",
    "models", "data/train.parquet", "data/oof_predictions.parquet",
    "data/test_predictions.parquet", "data/explain_importance.parquet",
    "data/explain_pdp.parquet", "reports/eda.html", "reports/data_validation.html"
  ),
  envVars = c("GOLEM_CONFIG_ACTIVE")
)
```

Notes:

- Run `setAccountInfo()` interactively, or put the token in `.Renviron` and
  read it with `Sys.getenv()`. Do not commit it.
- `appFiles` keeps the raw data, the `_targets` store and the tests out of the
  bundle.
- The free tier has 1 GB of memory, which is enough for this app.
- Without `CREDITRISK_ROOT` set, `here::here()` finds the bundle root from the
  `DESCRIPTION` file, so the artefact paths resolve on the server.

## Option 3: Posit Connect Cloud

Connect Cloud deploys from a GitHub repository and installs packages from a
`manifest.json`. Because the artefacts are gitignored, use a separate deploy
branch that contains them:

```bash
git switch -c deploy
git add -f models data/train.parquet data/oof_predictions.parquet \
  data/test_predictions.parquet data/explain_importance.parquet data/explain_pdp.parquet
Rscript -e 'rsconnect::writeManifest(appPrimaryDoc = "app.R")'
git add manifest.json
git commit -m "deploy: model artefacts and manifest"
git push -u origin deploy
```

Then in Connect Cloud, choose **Publish > Shiny**, pick the repository, the
`deploy` branch and `app.R` as the primary file.

The alternative, which keeps model files out of git, is to pin the model to a
remote board (`pins::board_connect()` or `pins::board_s3()`) and change
`model_board()` to read from it. That requires credentials stored as
Connect Cloud secrets.

## Before you publish

- Run the tests: `testthat::test_dir("tests/testthat")` and, with the
  artefacts present, `testthat::test_dir("tests/shinytest2/testthat")`.
- Check that `MODEL_CARD.md` matches the pinned model version.
- The app is a portfolio demonstration on public data from 2005. Do not use
  it for real credit decisions (see the model card).
