# /btw — side questions

A from-scratch port of Claude Code's `/btw` command.

Ask a quick question about the current session without derailing the main task. The answer
is generated from a read-only snapshot of the conversation and shown in a panel. Nothing is
added to the main conversation, so it costs a single isolated model call and never pollutes
the agent's context.

## Usage

```
/btw <question>   ask a side question
/btw              reopen the most recent side question
```

## Panel keys

| Key                | Action |
|--------------------|--------|
| drag with mouse    | select text; copies to clipboard on release |
| `[` / `Shift+←`    | previous side question |
| `]` / `Shift+→`    | next side question |
| `c`                | copy the whole answer as markdown |
| `Enter` / `Esc`    | close |

## Copy-on-select

The panel implements its own drag-to-select: dragging over the answer highlights the
selection and copies the underlying plain text to the clipboard the moment you release the
mouse.

Mouse events are only delivered by pi in **fullscreen** mode (`tuiMode: "fullscreen"`). In
regular mode the terminal keeps native selection, so use your terminal's copy shortcut
after selecting, or press `c` in the panel. Note that fullscreen mode also has pi's own
`fullscreenCopyOnSelect` setting; the panel's handler takes precedence over it.

## Notes

- History is persisted in the session and restored on resume, so bare `/btw` keeps working
  across restarts.
- The conversation context passed to the model is truncated to the most recent ~120k
  characters.
- Requires interactive (TUI/RPC) mode.
