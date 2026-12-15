# Ophelia's Flowers

Reusable Elm components shared by Hedwig and mental-weather.

Intended to be consumed as a git submodule.

## Where this is heading

Ophelia's Flowers is meant to become a super app: a gentle game with houses. In these houses, the flowers are little games of their own. Interact with a rosemary, and Ophelia's Rosemaries opens, for letters to the people you love. Interact with a pansy, and Ophelia's Pansies opens, for your mental weather and letters to a future you or to someone you love. Today, Flowers holds the shared Elm pieces those apps use. The first house, a playable cottage, lives in `house/`.

## Usage

```sh
git submodule add https://github.com/freddie-freeloader/ophelias-flowers vendor/ophelias-flowers
```

Then add `vendor/ophelias-flowers/src` to `source-directories` in the consuming app's `elm.json`.

## Stylesheet

`flowers.css` is the shared sheet: colors, type, the top bar, buttons, fields, choices, section navigation, the More menu, the welcome, the install hint, the wax seal, and letter cards.

`Flowers.Welcome` draws a first visit. The app passes its mark, short lines, button label, and an optional story. An empty story hides the disclosure. The button stays above the story, so the story can be long without moving the first action. `viewWith` places extra content, such as a name field, just before that button. `view` is the same welcome with nothing extra.

From `src/index.css` in an app that keeps this repo at `vendor/ophelias-flowers`:

```css
@import "../vendor/ophelias-flowers/flowers.css";
```

## The house

`house/` is its own Elm application. It reuses the modules in `src/` by listing that folder in its `source-directories`. The package `elm.json` at the repository root is unchanged, so a consumer at `vendor/ophelias-flowers` keeps the same modules and paths.

### Nix

From the repository root:

```sh
nix develop
```

The shell provides `elm` 0.19.1, `elm-test`, `elm-format`, and `python3`. No global npm install is required.

```sh
cd house
elm make src/Main.elm --output main.js
elm-test
cd ..
python3 -m http.server 8000
```

Or compile and serve in one step:

```sh
nix run
```

Then open http://localhost:8000/house/

`nix run` compiles in a temporary directory and serves this repository's layout, so `house/` can still load `flowers.css`. Elm downloads its packages on that run, which needs a network. The Nix build sandbox is not asked to fetch them.

### npm

```sh
cd house
npm install
npx elm make src/Main.elm --output main.js
npx elm-test
```

Serve this repository and open `house/`:

```sh
python3 -m http.server 8000
```

Arrow keys or WASD walk. Tap the floor to walk. Tap a flower, or stand beside it and press Enter. Escape closes a sheet. Visit steps into another cottage.

### GitHub Pages

Pushes to `main` publish the cottage at https://freddie-freeloader.github.io/ophelias-flowers/

The workflow builds `house/`, runs `elm-test`, then stages a site whose `index.html`, `main.js`, `flowers.css`, and `house.css` sit side by side. `house/index.html` keeps `../flowers.css` for local serving. The published copy uses `flowers.css`, so that path does not climb out of the site. In the repository settings, Pages → Build and deployment → Source should be GitHub Actions.
