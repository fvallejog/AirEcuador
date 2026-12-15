# AirEcuador CRAN submissions

Maintainer: Fidel Vallejo <fidel.vallejo@unach.edu.ec>

## 0.3.2 resubmission status

Version 0.3.2 addresses the two README link issues raised in the 0.3.1
review. The supplementary municipal catalogue hyperlink is removed, while
the direct IERSE source attribution is retained. The figure-rendering script
is linked by its absolute GitHub URL so that it can be reached from the
source distribution, where dev/ is excluded.

Extraction and filtering functions are unchanged. The source-package
workflow now checks URLs and file URIs explicitly on the built tarball,
then runs R CMD check --as-cran. The exact archive and validation reports
are retained together in its artifact.

The exact validated AirEcuador_0.3.2.tar.gz was uploaded and submitted through
the CRAN web form on 2026-12-15 (America/Guayaquil), with upload identifier
**366677**. The optional comment explains both documentation corrections
requested in the 0.3.1 review.

The portal reached **Step 3 (Confirmation)** and reported that a confirmation
email had been sent to Fidel Vallejo <fidel.vallejo@unach.edu.ec>.
**Maintainer email confirmation is pending.** CRAN states that submission
is not complete until that email link is followed. Acceptance or publication
has not been granted.

- Uploaded archive: AirEcuador_0.3.2.tar.gz.
- SHA-256: 615030ef07a70fa7a9819a0be406b061d5482c07317b537721381a78c7763cfe.
- Source commit: c1cb287940a7a05d5884ee9684303aa44cf603ec.
- Exact source validation: <https://github.com/fvallejog/AirEcuador/actions/runs/49526591833>.
- Validation artifact: AirEcuador-CRAN-source (ID 16872620407).
- R 4.6.2: 0 errors, 0 warnings and one NOTE (New submission).
- URL and file URI checks passed with urlchecker 2.0.0.
- Linux, Windows, macOS and R-devel checks: <https://github.com/fvallejog/AirEcuador/actions/runs/49526591924>.
- All five UDA pollutant downloads passed: <https://github.com/fvallejog/AirEcuador/actions/runs/49526592095>.

## 0.3.1 review history

On 2026-12-15, CRAN requested corrections to the two README links described
above and a resubmission. Acceptance or publication was not reported.

The validated AirEcuador_0.3.1.tar.gz was uploaded and submitted through the
CRAN web form on 2026-12-14 (America/Santiago). The portal assigned upload
identifier **366637** and reached **Step 3 (Confirmation)**.

At the end of the initial upload, the portal reported that an email had been
sent to the maintainer and that email confirmation was pending. That was the
portal state observed at upload time; email confirmation has not been
independently checked here.

**The exact uploaded 0.3.1 archive was independently verified in CRAN's
pretest queue** on 2026-12-14 (America/Guayaquil):
<https://cran.r-project.org/incoming/pretest/AirEcuador_0.3.1.tar.gz>.
The file returned HTTP 200, contained 438419 bytes and matched the SHA-256
checksum of the validated source archive listed below. This verifies the
archive's presence in the queue. Acceptance or publication has not been
granted.

The uploaded archive is the exact source package retained by the successful
CRAN-source workflow:

- Archive: AirEcuador_0.3.1.tar.gz.
- SHA-256: 43fa689b11690dc9c420e9ffb85807bb96e7e3faed507b998326390d694601aa.
- Source commit: d1e708a792e16d4d07712d929d68b33f9156ffa1.
- Source validation: <https://github.com/fvallejog/AirEcuador/actions/runs/49446416076>.
- Artifact: AirEcuador-CRAN-source (ID 16835214581).
- R 4.6.2 check result: 0 errors, 0 warnings and one NOTE (New submission).
- Linux, Windows, macOS and R-devel checks: <https://github.com/fvallejog/AirEcuador/actions/runs/49446416098>.

## Submitted candidate

Version 0.3.1 covers Quito and the IERSE–Universidad del Azuay station in
Cuenca. CAIRE and Ambato are excluded. The GitHub homepage includes source
acknowledgements, reproducible openair examples and derived figures.
Missing Quito unit metadata remain explicitly represented by NA; a display
of those unavailable units is omitted from the introductory example.

The CRAN-source workflow builds and checks the exact source archive with
current R-release. Its AirEcuador-CRAN-source artifact retains the tarball,
check results, VALIDATION.txt and SHA256SUMS. The current candidate's check
results must be reviewed from its own workflow run.

The web submission and maintainer email confirmation are separate from
commits to GitHub and from automated package checks. This record does not
alter the uploaded archive.

## Earlier 0.3.0 upload

An archive was uploaded through the CRAN form on 2026-10-28 (upload
identifier 360569). The portal reached Step 3 and reported that a confirmation
email had been sent. The maintainer then requested a hold before accepting
that email link while Cuenca coverage was reviewed. Acceptance or
publication was not recorded. GitHub changes do not alter that old archive.

The earlier archive and validation record were:

- Archive: AirEcuador_0.3.0.tar.gz.
- SHA-256: 7b3604105f0ca4d074af4b4b361eac057814ae76ac527069668ba92253c1311f.
- Build/check run: <https://github.com/fvallejog/AirEcuador/actions/runs/40711720676>.
- Retained artifact: AirEcuador-0.3.0-CRAN-source (ID 12826686283).

The earlier email link is associated with that 0.3.0 upload and does not
confirm any later 0.3.1 archive.
