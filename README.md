# Elm template

Elm template with the most things I use when creating a new Elm thing

## Effects instead of Cmds

Using effects instead of the built in Cmd type allow you to test your program end to end, simulate Cmds like HTTP calls or getting system time.
Here's more documentation on the benefits: https://github.com/avh4/elm-program-test/blob/main/docs/cmds.md

This template also includes an initial test which tests the initial document structure

## Service worker for offline access

Since most of my Elm apps are client side only, we can also make them work offline by adding a service worker.
The service worker caches the resources used by the template and makes it so it can load even if offline.

## Pipeline

The included pipeline include three steps:

- A test step that runs all tests and reports if all tests succeeded
- A build step that compiles the code and optimizes/minimizes it
- A publishing step that publishes it to Github pages

## Development

```sh
npm install       # install the toolchain
npm run dev       # start the Vite dev server
npm test          # run the Elm tests
npm run review    # run elm-review
npm run build     # build a minified app into dist/
```

The app starts in `main.js`, which imports `src/Main.elm` and passes flags and ports to it. The service worker and the web app manifest come from `vite-plugin-pwa`.

## Keeping a template created repo up to date

Run this once in the repo you made from the template:

```sh

git remote add upstream https://github.com/Qluxzz/elm-template.git
git fetch upstream
git config rerere.enabled true    # remembers conflict resolutions between merge

# First merge needs --allow-unrelated-histories to allow merging the two repos together
git merge upstream/main --allow-unrelated-histories

```

Run this each time you want the newest template changes:

```sh
git fetch upstream
git merge upstream/main
```

Fix the conflicts once, and `rerere` reuses the same fixes on later merges.
