# elm-dnd-srd

**Purpose:** D&D 5e SRD reference client that browses monsters from the public D&D 5e API, with favorites and a two-team "arena" XP-balancing builder.

## Stack
- Elm 0.19.1
- `elm/http`, `elm/json` (API calls + decoders), `elm/browser`, `elm/random`
- Vanilla HTML + CSS (no UI framework)
- Persistence via a JS port to `localStorage`

## Build/Run
No npm/Parcel — plain Elm compilation. See `build.sh`:
```
elm make src/Main.elm --output main.js --debug
```
Then open `index.html` (it restores favorites from localStorage and mounts the app to `#content`).

## Structure
- `src/Main.elm` (~500 lines) — model (monster list, selection, favorites `Set`, home/away arena teams), HTTP fetching, name/favorite filtering, XP-based team balance %, JSON decoders (Monster, Abilities, Actions, Damage), 3-column view.
- `src/Ports.elm` — outbound `storeData` port for persistence.
- `index.html`, `style.css` — shell + styling.

## API
Calls `https://www.dnd5eapi.co`: `/api/monsters` (list) and `/api/monsters/{id}` (details).

## Status/Notes
Working small app with a complete feature set (browse, filter, favorite, arena). No README; learned from source.
