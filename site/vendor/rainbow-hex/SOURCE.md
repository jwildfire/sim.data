# rainbow-hex 1.1

- Source: https://github.com/jwildfire/rainbow-hex, version 1.1 (the version named at the top of `rainbow-hex.css`), commit c68361e42652371bf28d3130cd576eb4439d3a05.
- License: MIT, in `LICENSE` beside this file.
- Files copied unchanged: `rainbow-hex.css`, `rainbow-hex-tokens.css`, `hex-mark.svg`, `LICENSE`.
- Not copied: the Google Fonts link the upstream README suggests. The site's content security policy allows fonts from the site itself only, so the three typefaces are served from `../fonts/` (see `../README.md`).
- Used by: `assets/site.css` imports `rainbow-hex-tokens.css` on every page (colours and type only); the homepage also links `rainbow-hex.css` for its components (`.card`, `.spec-edge`, `.kicker`, `.chip`). `hex-mark.svg` is the mark beside the name in the shared header and the tab icon on every page. The faded honeycomb band in the shared header is drawn by `assets/site.css` from the tokens' `--spec` and `--hexfield`.

## Bytes and sha256

| File | Bytes | sha256 |
|---|---|---|
| rainbow-hex.css | 14473 | 18173f52ca5ed339bd4475b8967cb0520ea557b9b246b2544c9c858b8f1764e0 |
| rainbow-hex-tokens.css | 3302 | ca967274761259b2d6df3da6b2e126430dc559971d746e7cb43f4e2fae5cec93 |
| hex-mark.svg | 761 | 3d9fa6f5fd8f87dea81d19a99a7fa8cefcaa3e6ef3318f2df4f5728e79ed7cdf |
| LICENSE | 1072 | 7c5a3e1a9f814e6b9bd0aca297efe90d692e2e855df5aa9b8b406cc054f0dd95 |
