## Submission

AirEcuador 0.3.2 is prepared for resubmission following the review of
version 0.3.1.

## Response to the requested corrections

1. The supplementary municipal catalogue hyperlink that timed out during
   checking has been removed from README.md. Source attribution and access
   to Cuenca observations are retained through the direct IERSE–Universidad
   del Azuay portal. The municipal catalogue is not used for data extraction.
2. The relative README link to dev/render-readme-figures.R has been replaced
   by its absolute GitHub URL. The script remains a development resource,
   while the link can now be followed from the source package where dev/
   is excluded.

The version is increased to distinguish the corrected archive. Extraction,
quality-control logic and monitoring-station coverage are unchanged.

## Verification

Package checks are run on GitHub-hosted Linux (R-release and R-devel),
Windows (R-release) and macOS (R-release). A separate CRAN-source workflow
builds the submission tarball with current R-release and checks that exact
archive using --as-cran --no-manual. URLs and file URIs in that exact tarball
are also checked explicitly with urlchecker. The source archive, URL-check
report, check log, validation summary and SHA-256 checksum are retained
together as an artifact.
The expected New submission NOTE applies to this first CRAN publication.

## External sources and examples

Quito observations are retrieved from the official Environment Secretariat
archives. Cuenca coverage is limited to the Universidad del Azuay station
published by IERSE, with CO, NO2, O3, PM2.5 and SO2. The municipal CAIRE
network and Ambato are not included in this release.

Internet access is performed only on explicit extraction calls. Examples
are guarded by interactive(), and regression tests are offline. Unavailable
resources and changed formats are handled with messages and empty results.
Temporary download and extraction files are removed on success and failure.

Quito archives without a separate unit header are supported. Unreported
units are returned as NA. Cuenca units are retrieved from the original
measurement metadata; no conversion between mass and volume fractions is
performed. Hourly Cuenca means require an explicit valid-minute coverage
threshold. Optional percentile screening is documented and can be disabled.

No historical observation database is bundled. The two small regression
archives contain synthetic workbooks. README figures are derived from public
monitoring observations and are attributed to the original providers.
The optional openair examples and their rendering script are not run during
package checks.

## Dependencies and compatibility

All required dependencies are available on CRAN. The former non-CRAN
dependency lhmetools is replaced by archive. Existing Quito function names,
station columns, percentile defaults and legacy numeric timestamps are
retained. Local-time interpretation is available explicitly through tz.
