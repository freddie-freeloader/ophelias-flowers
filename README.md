# Ophelia's Flowers

Reusable Elm components shared by Hedwig and mental-weather.

Intended to be consumed as a git submodule.

## Usage

```sh
git submodule add https://github.com/freddie-freeloader/ophelias-flowers vendor/ophelias-flowers
```

Then add `vendor/ophelias-flowers/src` to `source-directories` in the consuming app's `elm.json`.

## Stylesheet

`flowers.css` is the shared sheet: colors, type, the top bar, buttons, fields, choices, section navigation, the More menu, the welcome, the install hint, the wax seal, and letter cards.

`Flowers.Welcome` draws a first visit. The app passes its mark, short lines, button label, and an optional story. An empty story hides the disclosure. The button stays above the story, so the story can be long without moving the first action.

From `src/index.css` in an app that keeps this repo at `vendor/ophelias-flowers`:

```css
@import "../vendor/ophelias-flowers/flowers.css";
```
