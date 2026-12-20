# rainbow-hex 1.1

- Source: https://github.com/jwildfire/rainbow-hex, version 1.1 (the version named at the top of `rainbow-hex.css`).
- License: MIT, in `LICENSE` beside this file.
- Files copied unchanged: `rainbow-hex.css`, `rainbow-hex-tokens.css`, `hex-mark.svg`, `LICENSE`.
- Not copied: the Google Fonts link the upstream README suggests. The site's content security policy allows fonts from the site itself only, so the three typefaces are served from `../fonts/` (see `../README.md`).
- Used by: `assets/site.css` imports `rainbow-hex-tokens.css` on every page (colours and type only); the homepage also links `rainbow-hex.css` for its components (`.card`, `.spec-edge`, `.kicker`, `.chip`). `hex-mark.svg` is the mark beside the name in the shared header and the tab icon on every page. The faded honeycomb band in the shared header is drawn by `assets/site.css` from the tokens' `--spec` and `--hexfield`.
