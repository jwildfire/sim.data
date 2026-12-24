# Outside hosts

Every outside host this project depends on, and why. Each line below was checked against `DESCRIPTION`, `.github/workflows/`, `site/vendor/README.md` and the site's files, and, for CI, against the source of `r-lib/actions` at tag v2.

## Site at runtime

The pages at https://jwildfire.github.io/sim.data/ load only files from the same site, including `site/data/*.json`. DuckDB-Wasm, the table viewer and all styles are vendored (see `site/vendor/README.md`). No analytics, cookies, outside fonts or forms.

- Content security policy: each page sets one in a `<meta>` tag that allows connections to the site itself only (`connect-src 'self'`). It binds the page's own scripts. It may not bind the dedicated worker DuckDB-Wasm runs in: a worker loaded from the site's own address takes its policy from its own response headers, and GitHub Pages sends no policy header. In a test of the Demo page served from a local server without a policy header, a second DuckDB connection opened in the page without `enable_external_access = false` did send a request to https://example.com/ from its worker: the browser reported a CORS error for that request, not a policy violation, so the request was made.
- DuckDB-Wasm can read `https://` URLs by itself, without any extension. So external access is switched off inside DuckDB itself: before any workflow SQL runs, the Demo page's connection runs `SET autoinstall_known_extensions = false`, `SET autoload_known_extensions = false`, `SET enable_external_access = false` and then `SET lock_configuration = true`, so no later statement can change them. With these, `SELECT * FROM read_csv('https://example.com/')` on the Demo page's DuckDB stops with "Permission Error: Cannot access file "https://example.com/" - file system operations are disabled by configuration", and no request is made. `tools/check-site.sh` fails if a site script, or the unserved early check page in `tools/dev-check/`, opens a DuckDB connection without these four statements.
- DuckDB extensions are never fetched, so extensions.duckdb.org is never contacted.
- Links to https://github.com/jwildfire/sim.data (the source) are ordinary links; nothing is fetched until a visitor follows one.
- The link-share image address is in each page's tags. Only a service that shows a link preview requests it, never the page itself.

## Vendored browser files

Copied into `site/vendor/` at exact versions, and served from the site itself:

| What | Version | License | Source |
|---|---|---|---|
| DuckDB-Wasm (`@duckdb/duckdb-wasm`) | 1.32.0 (DuckDB v1.4.3 inside) | MIT | npm registry; repository https://github.com/duckdb/duckdb-wasm |
| apache-arrow, inlined in the DuckDB-Wasm bundle | 17.0.0 | Apache-2.0 | npm registry |
| flatbuffers, inlined in the DuckDB-Wasm bundle (a dependency of apache-arrow) | 24.12.23 | Apache-2.0 | npm registry |
| tslib, inlined in the DuckDB-Wasm bundle (a dependency of apache-arrow) | 2.9.1 | 0BSD | npm registry |
| Study Builder table viewer (`study.viewer.js`) | 0.9.0 | Apache-2.0 | https://github.com/jwildfire/study.builder, release v0.9.0 |
| rainbow-hex style sheet, tokens and hex mark | 1.1 (commit c68361e) | MIT | https://github.com/jwildfire/rainbow-hex; see `site/vendor/rainbow-hex/SOURCE.md` |
| Instrument Sans (`@fontsource-variable/instrument-sans`) | 5.3.0 | OFL-1.1 | npm registry; see `site/vendor/fonts/SOURCE.md` |
| Instrument Serif (`@fontsource/instrument-serif`) | 5.3.0 | OFL-1.1 | npm registry; see `site/vendor/fonts/SOURCE.md` |
| IBM Plex Mono (`@fontsource/ibm-plex-mono`) | 5.3.0 | OFL-1.1 | npm registry; see `site/vendor/fonts/SOURCE.md` |

## R package and CI

The package needs only CRAN packages and workr. CI (`.github/workflows/check.yaml`) runs on `ubuntu-latest` with `r-lib/actions` v2 (`setup-r` with `use-public-rspm: true`, then `check-r-package`). Between them, one plain R step installs pak from CRAN and uses it to install the package's dependencies and rcmdcheck. `r-lib/actions/setup-r-dependencies` is not used: it holds a Quarto step from `quarto-dev/quarto-actions`, which is outside the actions this repository allows. The hosts below are what those actions and that step reach, read from the actions' source at tag v2 and from the sources of the packages they run (pak's pkgcache and pkgdepends, and the rversions API client). This repository does not set them; they can change when r-lib/actions v2 or pak changes.

| Host | Used for | Notes |
|---|---|---|
| github.com | Source hosting, GitHub Actions, GitHub Pages | CI uses `actions/checkout`, `r-lib/actions` (setup-r, check-r-package), `actions/configure-pages`, `actions/upload-pages-artifact` and `actions/deploy-pages`. Inside them, check-r-package uses `actions/upload-artifact` for the check results when the check fails. No R package library is cached between runs. Pages serves the `site/` folder. Every time pak updates its package metadata, pkgcache also downloads `https://github.com/r-lib/pkgcache/raw/HEAD/inst/bioc-sysreqs.dcf.gz` (Bioconductor system requirements; a failure there is ignored), which github.com redirects to raw.githubusercontent.com. |
| raw.githubusercontent.com | pkgcache's `bioc-sysreqs.dcf.gz`, by the redirect from github.com above | Read only, during pak's metadata update. |
| https://github.com/Gilead-Public/workr | The workflow engine of the R package: `workr` at tag v1.1.1 (MIT) | Named in `DESCRIPTION` under `Remotes` as `Gilead-Public/workr@v1.1.1`, the only package not from CRAN. pak resolves the tag through api.github.com and downloads the source from api.github.com (GitHub serves such downloads from codeload.github.com). |
| api.r-hub.io | Which R release to install, and where to download it | setup-r asks the rversions API for the current release for the runner's Ubuntu version. |
| cdn.posit.co | R itself: Posit's Ubuntu build of the current R release (a `.deb` file under `https://cdn.posit.co/r/ubuntu-.../pkgs/`) | The address api.r-hub.io returns for Linux. |
| The Ubuntu package archive set in the runner image | `apt-get update`, then `gdebi-core`, `qpdf`, `devscripts` and `ghostscript` to install R; any system library pak finds missing for a package | setup-r on Ubuntu, and pak's system requirements step. |
| packagemanager.posit.co (Posit Public Package Manager) | CRAN packages as Ubuntu binaries: pak, DBI, duckdb, jsonlite, yaml, testthat, rcmdcheck, sessioninfo and their dependencies | `use-public-rspm: true` makes setup-r set the repository `https://packagemanager.posit.co/cran/__linux__/<Ubuntu codename>/latest`. |
| cran.rstudio.com (a CRAN mirror) | The CRAN repository setup-r sets next to the package manager: package lists, and source packages for anything without a binary | setup-r's default `cran` value. |
| cran.r-pkg.org | pak's extended CRAN metadata (`METADATA2.gz` under `https://cran.r-pkg.org/metadata/`), for every repository of type CRAN and for the package manager | pkgcache's default metadata address (`R_PKG_CRAN_METADATA_URL` or the option `pkg.cran_metadata_url` changes it). |
| https://github.com/r-hub/r-system-requirements | pak's database of system requirements, read before it installs packages on Linux | pkgdepends reads it with git over https. |
| bioconductor.posit.co | Bioconductor's version list and package lists, which pak reads by default when it updates its package metadata | pkgcache's default Bioconductor mirror. Nothing is installed from it: no dependency is a Bioconductor package. |

CI installs nothing from npm and runs no `curl`.

## Done by hand, never in CI or at runtime

| Host | Used for |
|---|---|
| registry.npmjs.org (npm) | `@duckdb/duckdb-wasm` 1.32.0, the packages inlined in its bundle (apache-arrow 17.0.0, flatbuffers 24.12.23, tslib 2.9.1) and esbuild 0.28.2 for the bundle step, all at exact versions, when vendoring. `@duckdb/duckdb-wasm` 1.32.0 again, with its dependencies pinned in `tools/parity/package-lock.json`, for the local parity check in `tools/parity/`. |
| https://github.com/Gilead-Public/gsm.mapping and https://github.com/Gilead-Public/gsm.core | gsm.mapping from its dev branch (1.3.0.9000), 1.1.6 or 1.4.0, and its dependency gsm.core, for the local check `tools/gsm-mapping-check.R` only. Neither is on CRAN, neither is named in `DESCRIPTION`, and CI does not install them. Given a study.builder checkout, the check also uses gsm.reporting, and gsm.kri when it is installed. The check also uses gsm.endpoints for the Consents mapping when it is installed, and skips that mapping when it is not. |
| https://github.com/Gilead-Public/gsm.datasim | gsm.datasim (dev branch), with its dependencies from CRAN and from Gilead-Public/gsm.core and Gilead-Public/workr, for the local tool `tools/gsm-schema-build.R` only, which writes `tests/testthat/fixtures/gsm_datasim_schema.json`. gsm.datasim is not named in `DESCRIPTION`; CI and the tests do not install or use it. |
