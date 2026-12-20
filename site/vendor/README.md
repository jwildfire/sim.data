# Vendored files

Everything the site loads at runtime is in this folder or elsewhere under `site/`. Nothing is fetched from another host.
Files are copied at exact versions. Do not edit them by hand.

## DuckDB-Wasm 1.32.0 (in `duckdb-wasm/`)

- Name: DuckDB-Wasm, npm package `@duckdb/duckdb-wasm`, exact version 1.32.0 (a stable release).
- Source: the npm registry. The source repository is named in `hosts.md` at the root of the sim.data repository.
- Engine inside: DuckDB v1.4.3 (`SELECT version()` in the browser).
- License: MIT (copyright DuckDB Foundation), in `duckdb-wasm/LICENSE`.
- Files copied unchanged from the package's `dist/` folder:
  - `duckdb-eh.wasm`, `duckdb-mvp.wasm`: the engine (WebAssembly, exception-handling build and baseline build).
  - `duckdb-browser-eh.worker.js`, `duckdb-browser-mvp.worker.js`: the worker scripts for those two builds.
- `duckdb-browser.bundle.mjs` is built, not copied. The package's `duckdb-browser.mjs` imports `apache-arrow` by bare name, which a browser cannot resolve under our content security policy (no inline import map). `tools/bundle-duckdb-wasm.sh` bundles that file with `apache-arrow` 17.0.0 and its dependencies `flatbuffers` 24.12.23 and `tslib` 2.9.1 inlined, using esbuild 0.28.2 (minified, license comments left out). The script installs all five at these exact versions.
- apache-arrow 17.0.0 (inlined in the bundle): Apache-2.0, in `duckdb-wasm/LICENSE-apache-arrow.txt` and `duckdb-wasm/NOTICE-apache-arrow.txt`.
- flatbuffers 24.12.23 (inlined in the bundle, The FlatBuffers project): Apache-2.0, in `duckdb-wasm/LICENSE-flatbuffers.txt` (the package's `LICENSE`; it has no NOTICE file).
- tslib 2.9.1 (inlined in the bundle, copyright Microsoft Corporation): 0BSD, in `duckdb-wasm/LICENSE-tslib.txt` (the package's `LICENSE.txt`).
- The `.map` comments at the end of some files point to source maps that are not shipped. That is harmless.
- DuckDB extensions are not used. Before any workflow SQL, the Demo page turns off extension auto-install and auto-load and DuckDB's external access (`SET enable_external_access = false`, so DuckDB reads no file or URL), then locks the configuration.

| File | Bytes | sha256 |
|---|---|---|
| duckdb-wasm/duckdb-eh.wasm | 34242586 | 4c221bfa59c11f24dbd750e70c90b9252eca6eec5633936e6a2ec766e55fd879 |
| duckdb-wasm/duckdb-mvp.wasm | 39362651 | 45d72a81fba8e57693d890da837c7041310e385e75619a8559839b15388dfe97 |
| duckdb-wasm/duckdb-browser-eh.worker.js | 772759 | f8ab72b6b90b3ad83077d47426d4a99d5d9a4c7e07cba1a2be37d655adc7c1ab |
| duckdb-wasm/duckdb-browser-mvp.worker.js | 844644 | b0387027f174e2b60c2d5cfa31cecca9b89d8a9762346b6449a784cd1c4dde3c |
| duckdb-wasm/duckdb-browser.bundle.mjs | 227413 | 69c7e67b41c57e9092ccf9eb609d94c12f917a41949863a56edeaabfeb4b6c62 |
| duckdb-wasm/LICENSE | 1072 | 7e17fd31249fa875cb3b1c5e05c6c3e99b75509f6a2804ca176c217834de1dcb |
| duckdb-wasm/LICENSE-apache-arrow.txt | 110423 | 229dbe29e4e1344e95172f6f3a4277ec0da5c7850cb03897c47f3a24b7afce08 |
| duckdb-wasm/NOTICE-apache-arrow.txt | 3032 | b62ea242642d3a18f1e29b0c1fe082415a6943fe158ee22b48cff3762f354009 |
| duckdb-wasm/LICENSE-flatbuffers.txt | 11358 | cfc7749b96f63bd31c3c42b5c471bf756814053e847c10f3eb003417bc523d30 |
| duckdb-wasm/LICENSE-tslib.txt | 655 | 210b19e543130388c68654b7497e967119ce17145f66ab7d85688fbd70f08751 |

Both wasm files are under GitHub's 100 MB per-file limit. A visitor's browser loads only one of them (the `eh` build when supported).

## Study Builder table viewer 0.9.0 (in `study-builder/`)

- Name: Study Builder, file `dist/study.viewer.js` (global `StudyViewer`).
- Source: the Study Builder repository named in `hosts.md` at the root of the sim.data repository, release v0.9.0, commit b86d6c45deaf547a9897c6f83e55cdf7686ac43e, file copied unchanged.
- License: Apache-2.0, text in `study-builder/LICENSE`.
- The file adds its own stylesheet to the page as a `<style>` element. The Demo page's content security policy allows exactly that stylesheet by its sha256 hash (`sha256-EOZGLqmvCtk44zwQO66XdSuLrr2xi05Y16sPPrQVRO4=`), not `unsafe-inline`. If the file is updated, the hash must be recomputed (the browser console names the new one).

| File | Bytes | sha256 |
|---|---|---|
| study-builder/study.viewer.js | 38243 | ab70c7c485b1cd422fba0150dda076a18a2bfea894a3409200400c1421d33e97 |
| study-builder/LICENSE | 11357 | c71d239df91726fc519c6eb72d318ec65820627232b2f796219e87dcf35d0ab4 |

## rainbow-hex 1.1 (in `rainbow-hex/`)

- Name: rainbow-hex, the site's style sheet: paper and graphite, plum links, three typefaces and a seven-hue spectrum seen through hexes.
- Source: the rainbow-hex repository of the same owner as sim.data, version 1.1. Its address is in `rainbow-hex/SOURCE.md`.
- License: MIT, in `rainbow-hex/LICENSE`.
- Files copied unchanged: `rainbow-hex.css` (the sheet, linked by the homepage), `rainbow-hex-tokens.css` (colours and type only, imported by `assets/site.css` on every page) and `hex-mark.svg` (the rainbow hex: the site's mark in the header and its tab icon, on every page).
- The upstream sheet loads its typefaces from Google Fonts. This site does not: the fonts are in `fonts/`, declared in `assets/site.css`.

| File | Bytes | sha256 |
|---|---|---|
| rainbow-hex/rainbow-hex.css | 14473 | 18173f52ca5ed339bd4475b8967cb0520ea557b9b246b2544c9c858b8f1764e0 |
| rainbow-hex/rainbow-hex-tokens.css | 3302 | ca967274761259b2d6df3da6b2e126430dc559971d746e7cb43f4e2fae5cec93 |
| rainbow-hex/hex-mark.svg | 761 | 3d9fa6f5fd8f87dea81d19a99a7fa8cefcaa3e6ef3318f2df4f5728e79ed7cdf |
| rainbow-hex/LICENSE | 1072 | 7c5a3e1a9f814e6b9bd0aca297efe90d692e2e855df5aa9b8b406cc054f0dd95 |

## Fonts (in `fonts/`)

- Instrument Sans (variable, weight 400 to 700), Instrument Serif (regular and italic) and IBM Plex Mono (400 and 500), Latin subsets.
- Source: the Fontsource npm packages `@fontsource-variable/instrument-sans`, `@fontsource/instrument-serif` and `@fontsource/ibm-plex-mono`, version 5.3.0 each. Files copied unchanged; see `fonts/SOURCE.md`.
- License: SIL Open Font License 1.1, one text per typeface in `fonts/LICENSE-*.txt`.

| File | Bytes | sha256 |
|---|---|---|
| fonts/instrument-sans-latin-wght-normal.woff2 | 30092 | 2ee17598a98d8a59e4df8152d015bec9ab8e4d5672cc0ab42bef806b568e3971 |
| fonts/instrument-serif-latin-400-normal.woff2 | 21032 | 5eb09b5ac0e28b67c2f041c8ba6d244604ca0c0980d65912ab2d47fed84ddc31 |
| fonts/instrument-serif-latin-400-italic.woff2 | 22128 | 5a51946dfffa82972bc98745359c46761515641fda557c25116459a9f83da4a7 |
| fonts/ibm-plex-mono-latin-400-normal.woff2 | 14708 | 08949f728dc52d528e69b1667d15c89a5686a4ee9a296ff90983985f99c380f7 |
| fonts/ibm-plex-mono-latin-500-normal.woff2 | 14888 | 01d285447409c8a588692162439a038b8cbd7871309ee20267b0d2d91c6e8e22 |
| fonts/LICENSE-instrument-sans.txt | 4538 | c27a3c53c3beed7f5c26853afa15991478ff7145d3754a36b0382f84e10c0d03 |
| fonts/LICENSE-instrument-serif.txt | 4532 | b6106a757902d2d412e09d94dc4a226fe3da80485208a98003969f1b8b6b1d74 |
| fonts/LICENSE-ibm-plex-mono.txt | 5299 | 23b0a9d0c6d3f140a0b77e483c5cfa6bba574325ef5cb189ed9f2fec4884533f |
