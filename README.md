# parlelm

an implementation of mastermind with 5 letter words on a constrained vocabulary with a UI
that might be inspired to something mentioned in this [article](https://www.404media.co/nytimes-files-copyright-takedowns-against-hundreds-of-wordle-clones/).

goal is to have in production version that can replace this (with changes in the UI, e.g. color changes) https://github.com/pietroppeter/wordle-it

## Features

- the word of the day changes at midnight UTC, from a curated list of Italian
  five-letter words; the day counter ("N. 1815") starts at inizio (2022-01-03)
- **semantic colors**: cyan marks a letter in the right spot, amber a letter
  in the wrong one (strong hue *and* lightness separation, so the two can
  never be mistaken for each other), slate for absent letters; borders follow
  their fill and never suggest a different verdict; original-Wordle
  green/yellow deliberately avoided
- responsive layout: the board and the keyboard are sized from the viewport,
  from 320px phones to desktop; touch-first (on-screen keyboard, no zoom,
  no overscroll)
- **rules**: the `?` button opens a "Come si gioca" modal (Esc or tapping the
  dark area closes it)
- **practice mode**: the ◀ ▶ buttons replay the word of a past day; each day
  has a URL (`/YYYY-MM-DD`, e.g. `/2026-12-22`) so past matches can be shared
  as links and browser back/forward works
- **result sharing**: after a win or a loss, *Condividi* shares the day's
  **link** (today's root, or the permanent `/YYYY-MM-DD` permalink of a
  practice day, so past puzzles can be revisited) together with the emoji
  grid. On phones that goes through the Web Share sheet (`navigator.share`);
  on desktop the grid is rendered as a **PNG card** (canvas) and shared
  where Web Share supports files, copied to the clipboard as an image, or
  saved to disk — falling back to plain text:

  ```
  Parlelm N. 1814 (2026-12-22, pratica) 1/6

  🟦🟦🟦🟦🟦

  https://uordel.it/2026-12-22
  ```

- **results sheet & statistics**: finishing today's game opens a Wordle-style
  results sheet with the outcome, the lifetime stats (played, win rate,
  current and best streak, guess distribution). They are stored in
  `localStorage` only — nothing leaves the device. Practice games never
  touch them, and a day is scored at most once
- **flip mode**: the ⇅ button moves the keyboard to the top of the screen for
  one-handed play (the setting is persisted too)
- **motion**: typed letters pop in; a confirmed guess flips over tile by
  tile in a Wordle-style wave, each column revealing its verdict color as
  it turns, and the results sheet slides up only after the wave has played
  (1.1s); notices pop with a small bounce, modals fade/rise in and sink out,
  refused guesses shake the board, the board glides sideways when changing
  days, keyboard colors cross-fade and buttons compress on press; all of
  it is disabled under `prefers-reduced-motion` (CSS in index.html)
- invalid guesses get a notice ("«QQQQQ» non è nel vocabolario!") and keep
  your letters; input is locked once the game ends; a loss reveals the word

future ideas
- history of all your past games (localStorage)
- share a custom game

Started at [![Open Source Saturday](https://img.shields.io/badge/%E2%9D%A4%EF%B8%8F-open%20source%20saturday-F64060.svg)](https://www.meetup.com/it-IT/Open-Source-Saturday-Milano/)
Shared project by @pietroppeter (beginner in Elm and functional languages) and @akiross (code ninja that wants to put more Elm in production).

We also tried (on the first meetup) to have a NixOS based Elm setup with help by @kristoff-it but it did not work out.
In the end it is actually very simple to just setup elm with the installer.

## Building

The Elm toolchain comes from the flake (or any `elm` 0.19.1):

```sh
nix develop          # provides elm, elm-format, elm-test
elm make src/Main.elm --optimize --output=static/main.js
```

Then serve the `static` folder with the SPA fallback that the `/YYYY-MM-DD`
links need:

```sh
python3 tools/serve.py 4242    # binds 127.0.0.1:4242
```

On tallon4 the site runs as the `parlelm` systemd **user** unit and is
published to mesh clients as <https://4242.ports.at.ale.re>
(any loopback port is auto-published as `<port>.ports.at.ale.re`; clients
outside the VPN get caddy's "public" answer instead).

## Deploy

Two remotes, one history (the GitHub repo is where this project started,
so pushes there fast-forward):

- `origin` → the forge (`kanbudong/parlelm`): the upstream we work against
- `deploy` → <https://github.com/akiross/parlelm>: pushing `main` there
  triggers [`.github/workflows/elm-to-gh-pages.yml`](.github/workflows/elm-to-gh-pages.yml),
  which builds `static/main.js` with Elm 0.19.1 and publishes `static/` to
  GitHub Pages. The canonical URL is the custom domain
  <https://uordel.it/> (`akiross.github.io/parlelm/` 301-redirects there)

```sh
git push origin main    # day-to-day work
git push deploy main    # release: CI builds and deploys to GitHub Pages
```

## tests

the matching-logic suite lives in `src/Word.elm` (`suite`) and runs with
[elm-test](https://github.com/elm-explorations/test):

```sh
nix shell nixpkgs#elmPackages.elm-test nixpkgs#elmPackages.elm --command elm-test src/Word.elm
```
