# Elm Wordle

A clone of the popular word guessing game Wordle.

## How to play:

Wordle is a word game where you have six attempts
to guess the correct five letter word

For each attempt you will get the result of that attempt:

If a letter is in the correct spot it is marked with a green background\
If a letter appears in the word but is in the wrong place, it is marked with an orange background\
If the letter does not appear in the word, it is marked with a gray background

## Development

- `npm run dev` starts the Vite dev server with the Elm debugger enabled
- `npm run build` builds and minimizes the app into `dist/`
- `npm run test` runs the test suite
- `npm run review` runs elm-review

Made with [Elm](https://elm-lang.org/)

## Keeping this repo up to date with the template

This repo was made from [elm-template](https://github.com/Qluxzz/elm-template). The `upstream` remote is already added.

```sh
git fetch upstream
git config rerere.enabled true    # remembers conflict resolutions between merge

# Only the first merge needs --allow-unrelated-histories
git merge upstream/main --allow-unrelated-histories
```

After the first merge, update with `git merge upstream/main`.
