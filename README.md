# eukhe-rex

A Rex-native GUI frontend for [Eukhe](https://github.com/gildrb/eukhe), written in Haskell.

One process owns the chat UI: transcript, native-looking composer, context sidebar,
model picker and overlays. Eukhe runs as a backend over `eukhe --mode rpc` (stdio
JSONL), so the frontend releases independently of the Rust core and can also be
tested outside Rex. Inside a Rex pane, eukhe-rex opens its context sidebar as a
real Rex split pane and closes it when the chat exits.

## Requirements

- Linux or macOS
- GHC 9.8+ (Cabal 3.0+ to build the package)
- `eukhe` on `PATH` (or set `EUKHE_BIN`)
- Rex for the native sidebar split and palette integration; without Rex the GUI
  still runs with an in-pane sidebar

## Build

```sh
cabal build --offline
cabal install --installdir ~/.local/bin --overwrite-policy=always
```

Without Cabal:

```sh
ghc -threaded -O2 -isrc app/Main.hs -o eukhe-rex
```

## Run

Run inside a Rex pane:

```sh
eukhe-rex                 # new session
eukhe-rex --resume <id>   # resume a session
eukhe-rex --no-session    # in-memory session
```

Arguments after `eukhe-rex` are passed to `eukhe --mode rpc`.
`EUKHE_BIN` overrides the `eukhe` binary path.

## Keys

| Key | Action |
| --- | --- |
| `Enter` | Send |
| `Ctrl+J` | Newline |
| `Ctrl+O` | Toggle thinking blocks |
| `PgUp` / `PgDn` | Scroll transcript |
| `Home` / `End`, `Ctrl+A` / `Ctrl+E` | Line / draft movement |
| `Ctrl+U` / `Ctrl+K` / `Ctrl+W` | Delete line / forward / word |
| `Ctrl+C` | Abort the running turn, or quit when idle |
| `Ctrl+D` | Quit when the composer is empty |
| `Esc` | Close overlay / clear draft |

## Slash commands

- `/model` — pick a model from the available catalog (`set_model`)
- `/context` — model, context window, tokens, cost and workspace
- `/new` — start a new session (`new_session`)
- `/compact` — compact the conversation (`compact`)
- `/clear` — clear the local transcript
- `/help` — command reference
- `/quit` — exit

Other slash text and normal prompts go to the Eukhe backend.

## Rex integration

Inside Rex (`REX_SESSION` and `REX_BLOCK` set), eukhe-rex calls
`rex api call session.new_split` to create a right-hand **Eukhe context** split.
The helper pane (`eukhe-rex pane --frame PATH --parent PID`) polls an ANSI frame
file written by the main process, watches its parent, and exits — closing the
split — about a tenth of a second after the chat exits, crashes, or its pane is
closed; it also removes the frame file. Outside Rex the same sidebar renders
inside the main pane when the pane is wide enough.

The renderer adapts to narrow and short panes, waits for a real terminal size,
redraws on resize, and reports working/idle/done/error state through the
[Program Status Protocol](https://www.superlogical.com/rex/docs/build/program-status)
(OSC 7501) so Rex can show activity in session and tab chrome.

`rex/eukhe.lua` carries the Rex palette actions (`eukhe_open`, `eukhe_attach`,
`eukhe_context`, `eukhe_model`, `eukhe_commands`, `eukhe_prompt`). Install it
into your Rex config:

```lua
require("eukhe")
```

Bindings: `alt+cmd+e` open, `alt+shift+cmd+e` attach, `alt+cmd+c` context,
`alt+cmd+m` model, `alt+cmd+p` commands, `alt+cmd+s` prompt.

## Proof

`proof/rex-pane.py` proves the Rex path against a real Rex daemon: it creates a
scratch session, runs eukhe-rex over a faux Eukhe backend, asserts the native
**Eukhe context** block exists and renders `/model`/key hints, asserts the typed
prompt and assistant reply on the main pane, and kills the scratch session. It
leaves no helper processes behind.

```sh
python3 proof/rex-pane.py ~/.local/bin/eukhe-rex path/to/eukhe
```

## Architecture

```
app/Main.hs              CLI, event loop, renderer glue
src/EukheRex/Model.hs    typed state: entries, tools, overlays, App
src/EukheRex/App.hs      RPC event folding, key and draft transitions
src/EukheRex/Render.hs   pure terminal layout and frame rendering
src/EukheRex/Rpc.hs      spawns `eukhe --mode rpc`, JSONL writer/reader
src/EukheRex/Json.hs     JSON parser/encoder (Parsec)
src/EukheRex/Term.hs     raw terminal, ANSI size, key/paste parser
src/EukheRex/Rex.hs      Rex split creation, frame sidebar helper
rex/eukhe.lua            Rex palette actions
```

The 16-color ANSI palette is intentional: it follows the terminal/Rex theme
rather than hard-coding a color scheme.

## Limitations

- Rex has no native widget protocol; the pane contents are a full-screen ANSI
  renderer (like neorex). The sidebar split is a real Rex pane.
- One session per frontend process; `/new` replaces the active session.
- Image clipboard paste and scheduled/heartbeat commands are not implemented;
  `eukhe-rex` uses the in-process RPC backend, not the daemon scheduling plane.
