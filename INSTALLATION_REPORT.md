# COMPEAT Installation and Deployment Report

**Document date:** 2026-11-25  
**Application:** OSPAR Common Procedure Eutrophication Assessment Tool (COMPEAT)  
**Recommended deployment:** Docker multistage image  
**Pinned R version:** 4.6.1 (`rocker/r-ver:4.6.1` and `renv.lock`)  
**Application port:** 3838

## 1. Installation Summary

COMPEAT is a Shiny application that calculates and displays OSPAR eutrophication
assessment results. Docker is the recommended installation method because the
provided image contains the operating-system libraries required by packages such
as GDAL, GEOS, PROJ, NetCDF and UDUNITS.

The repository provides:

- `Dockerfile-multistage`: recommended optimized build
- `Dockerfile`: original single-stage build
- `renv.lock`: pinned R and R package versions
- `tests/`: regression and storage test scripts
- local and S3 storage implementations in `app_storage.R`

## 2. Host Prerequisites

### Docker deployment

The installation host requires:

- Docker Engine or Docker Desktop
- Docker BuildKit support
- Outbound HTTPS access to CRAN and the base-container registries during build
- Sufficient disk capacity for R packages, downloaded assessment inputs and
  assessment output data
- A network route to the application port

Optional S3 deployment requires:

- An existing bucket
- A permitted object prefix
- An S3-compatible endpoint
- AWS-compatible access key and secret key
- Read and write permission for the configured prefix

### Native R development

A native installation requires R 4.6.1 and the system development libraries used
by the Docker images. RStudio or Positron is optional. Docker remains preferable
for matching the tested runtime environment.

## 3. Docker Installation

Run these commands from the repository root.

### Build the recommended image

```powershell
docker build -f Dockerfile-multistage -t compeat .
```

The multistage build separates dependency restoration from runtime packaging.
This allows application-only source changes to reuse dependency layers. A change
to `renv.lock` invalidates the package-restoration stage.

### Start with local storage

```powershell
docker run --detach --name compeat `
  --publish 3838:3838 `
  --env COMPEAT_STORAGE=local `
  --env COMPEAT_DATA_DIR=/srv/shiny-server/data `
  compeat
```

For persistent local results and downloads, attach a Docker volume or bind mount:

```powershell
docker run --detach --name compeat `
  --publish 3838:3838 `
  --env COMPEAT_STORAGE=local `
  --env COMPEAT_DATA_DIR=/data/compeat `
  --volume compeat-data:/data/compeat `
  compeat
```

Open `http://localhost:3838`.

### Start using the single-stage image

```powershell
docker build -t compeat-single .
docker run --rm --publish 3838:3838 compeat-single
```

The single-stage image is retained for compatibility and is not the recommended
default.

### Deploying on EDITO DataLab

The Docker build and `docker run` commands above are for a Docker host you
control. They are not the deployment procedure for EDITO DataLab. EDITO
applications are launched through the DataLab service configuration using either
a Dockerfile from a remote Git repository or a container image already published
to a registry.

For COMPEAT, the Dockerfile route is recommended because the application needs
geospatial and scientific system libraries as well as the R packages in
`renv.lock`:

1. Push the application source, `renv.lock` and `Dockerfile-multistage` to a
   remote Git repository accessible to EDITO. Configure repository access in the
   DataLab launch form if the repository is private.
2. In EDITO's `add-your-service` deployment configuration, select deployment
   from a Dockerfile and set its path to `Dockerfile-multistage` (relative to
   the repository root). Alternatively, build the image elsewhere, publish it
   to an accessible container registry and select the prebuilt-image option.
3. Set the application network port to `3838`, matching the image's `EXPOSE`
   directive and Shiny startup command.
4. Configure suitable CPU and memory resources for assessment calculations.
   Actual requirements depend on the selected assessment and available inputs.
5. Configure the environment variables described in the storage section below.
   For EDITO S3, use the bucket, endpoint and prefix granted to the service, and
   let EDITO inject its access key, secret key and session token through the
   platform's S3 configuration. Do not copy credentials into Git or the image.
6. Save the DataLab service configuration so it can be restored if the service
   is removed during platform maintenance.

EDITO documents `add-your-service` as an early-access feature that may require
authorization from platform support. Its built-in R Shiny App is an alternative
for deploying an R project from remote Git, but that route uses its own package
and initialization configuration. Confirm that it can install the system
libraries required by COMPEAT before using it instead of the Dockerfile route.

Treat the application filesystem on EDITO as temporary unless the service
configuration explicitly provides persistent storage. The Docker named-volume
example above demonstrates persistence on a self-managed Docker host; it is not
a guarantee of a persistent volume on EDITO. Use S3 publication for results that
must survive container replacement or loss of temporary disk.

EDITO's temporary S3 credentials typically expire after 24 hours. COMPEAT does
not renew credentials automatically; restart the service or renew credentials
using an EDITO-supported mechanism before they expire, especially for long-lived
deployments. The application requires valid credentials for S3 operations.

See EDITO's current [application deployment guide](https://help.edito.eu/en/articles/13727846-add-your-own-application-on-edito)
and [S3 access guide](https://help.edito.eu/en/articles/16641035-access-edito-storage-from-code-applications-and-processes)
for platform-specific launch steps and credential handling.

## 4. Storage Configuration

COMPEAT always calculates and reads results from its local working data directory.
S3 mode additionally publishes completed results for restoration by a replacement
container.

| Variable | Default | Purpose |
| --- | --- | --- |
| `COMPEAT_STORAGE` | `auto` | `auto`, `local`, or `s3` |
| `COMPEAT_DATA_DIR` | `<application root>/data` | Writable local working cache |
| `COMPEAT_S3_BUCKET` | None | Required bucket in S3 mode |
| `COMPEAT_S3_PREFIX` | `compeat` | Relative object prefix |
| `COMPEAT_S3_URL_STYLE` | `path` | `path` or `virtual` |
| `AWS_S3_ENDPOINT` | None | S3-compatible endpoint hostname |
| `AWS_ACCESS_KEY_ID` | None | Injected S3 access key |
| `AWS_SECRET_ACCESS_KEY` | None | Injected S3 secret key |
| `AWS_SESSION_TOKEN` | None | Optional temporary-session token |
| `AWS_DEFAULT_REGION` | `us-east-1` for AWS | S3 region setting |

Automatic storage selects S3 only when `AWS_S3_ENDPOINT` is nonempty. Otherwise,
it selects local storage. Set `COMPEAT_STORAGE=local` to explicitly disable S3
when AWS environment variables are present.

### S3 container example

Use environment variables supplied by the deployment platform where possible.
Do not commit credentials or create an image containing secrets.

```powershell
docker run --detach --name compeat `
  --publish 3838:3838 `
  --env COMPEAT_STORAGE=auto `
  --env COMPEAT_DATA_DIR=/data/compeat `
  --env COMPEAT_S3_BUCKET=<bucket-name> `
  --env COMPEAT_S3_PREFIX=<permitted-prefix>/compeat `
  --env COMPEAT_S3_URL_STYLE=path `
  --env AWS_S3_ENDPOINT=<endpoint-hostname> `
  --env AWS_ACCESS_KEY_ID=<access-key> `
  --env AWS_SECRET_ACCESS_KEY=<secret-key> `
  --env AWS_DEFAULT_REGION=us-east-1 `
  --volume compeat-data:/data/compeat `
  compeat
```

The endpoint must contain only an HTTP(S) hostname and optional port; do not
include a bucket, path, credentials or pre-encoded object names.

## 5. Native R Installation

From the repository root:

```powershell
Rscript -e "install.packages('renv')"
Rscript -e "renv::restore(prompt = FALSE)"
Rscript -e "shiny::runApp('.', host='0.0.0.0', port=3838)"
```

Native setup may require matching operating-system libraries for GDAL, GEOS,
PROJ, NetCDF, UDUNITS and other geospatial dependencies. Docker installation is
strongly preferred unless the host is already configured for R geospatial
development.

## 6. Verification

### Application health

1. Start the container.
2. Open `http://localhost:3838`.
3. Confirm that the storage status identifies local or S3 storage.
4. Select an assessment period.
5. Confirm that required assessment results and station/indicator views load.

Inspect container logs:

```powershell
docker logs compeat
docker ps
```

### Automated tests

Run the application test suite with R available in the container or host:

```powershell
Rscript tests/test-assessment-storage.R
Rscript tests/test-shared-assessments.R
Rscript tests/test-assessment-downloads.R
Rscript tests/test-cphl-daily-workflow.R
```

The storage test is the primary configuration and S3 lifecycle check. It uses a
loopback S3 fixture and does not require live credentials or external network
access. The assessment download test verifies cached downloads and failure
recovery without network access.

## 7. S3 Publication Layout

Published objects follow this layout:

```text
<prefix>/<assessment>/runs/<run-id>/output/<result files>
<prefix>/<assessment>/runs/<run-id>/manifest.json
<prefix>/<assessment>/current.json
```

The application validates uploaded files by size and checksum and updates
`current.json` only after successful publication. An interrupted upload leaves
the previously published run available.

S3 credentials require read/write access to the configured prefix. If the
deployment cannot list objects, it may also need sufficient bucket-list permission
to distinguish a missing `current.json` from an access-denied response.

## 8. Operational Limits

- Supported deployment model: one Shiny R process/one replica.
- The writable local cache must not be shared by multiple independent app
  processes.
- Browser disconnection does not stop a background assessment, but pod or process
  shutdown can.
- Only successfully published S3 results survive loss of ephemeral local disk.
- Temporary credentials must remain valid for the duration of an assessment job.
- There is no automatic credential renewal.
- Deployment access controls should restrict forced recalculation because there
  are no built-in operator roles.
- Cached completed results are reused until deliberately invalidated; input,
  configuration or application changes do not automatically change cache identity.

## 9. Troubleshooting

| Symptom | Check |
| --- | --- |
| App starts in local mode unexpectedly | Verify `AWS_S3_ENDPOINT`; auto mode switches to S3 only when it is set |
| Startup fails with missing S3 variables | Set bucket, endpoint, access key and secret key |
| Startup rejects the endpoint | Remove paths, credentials and bucket names from `AWS_S3_ENDPOINT` |
| Startup rejects the bucket or prefix | Use a valid lowercase bucket name and a relative, slash-separated prefix |
| HTTP 403 or `AccessDenied` | Check credentials and read/write permission for bucket/prefix; verify endpoint and proxy routing |
| `ExpiredToken` | Refresh temporary credentials and restart or retry |
| `SignatureDoesNotMatch` | Verify credentials, URL style and endpoint; do not pre-encode object names |
| Missing output after publication failure | Check container logs and retry publication or recalculation |
| Container cannot write cached data | Set a writable volume and verify mount permissions |

For publication recovery, use:

```powershell
Rscript retry_s3_publication.R "<assessment-name>"
```

Do not edit generated cache files manually. If a pending publication is reported
as changed or incomplete, stop the app, remove the affected assessment's local
output cache and retry after restoring valid inputs and configuration.

## 10. Installation Record

The repository and deployment assets were reviewed for this report. The host
provided Docker Engine 29.1.3, so Docker-based installation is available. A full
container build or live S3 deployment was not recorded as part of this document.
The exact installation state should be captured after deployment with:

- Docker image name and digest
- Application/container start command
- Storage mode
- S3 bucket and prefix, if enabled
- Test-suite results
- Container log output
- Application URL and port
