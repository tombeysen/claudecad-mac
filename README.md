# ClaudeCAD for Mac

Lets Claude (Claude Code or Claude Desktop) read and edit the drawing open in **full AutoCAD for Mac** (tested target: 2027). AutoCAD LT for Mac is not supported: it has no AutoLISP.

```
Claude  --MCP-->  claudecad_server.py  --files in ~/ClaudeCAD/queue-->  claudecad.lsp in AutoCAD
```

AutoCAD for Mac has no .NET, ObjectARX, ActiveX or Visual LISP (`vla-`/`vlax-`/`vlr-`), so the AutoCAD side is plain AutoLISP. The helper wakes AutoCAD by typing `CC` into it with macOS automation. If that is not possible, set `CLAUDECAD_TRIGGER=manual` and type `CC` yourself after asking Claude something.

## Install

```bash
git clone <this repo> && cd claudecad-mac
./install.sh
```

Then follow the three steps it prints (AutoCAD Startup Suite, Claude config, macOS permissions).

## Review workflow

Everything Claude draws or changes goes to layer `_CLAUDE_REVIEW` (magenta). Objects it modifies or erases stay visible as faded ghosts on the locked layer `_CLAUDE_ORIGINAL`. Both layers are set to not plot.

| AutoCAD command | Effect |
|---|---|
| `CCLIST` | List pending changes with Claude's description |
| `CCACCEPT` | Pick objects; their whole change goes to the real layer, ghosts removed |
| `CCACCEPTALL` | Accept everything |
| `CCREJECT` | Pick objects; that change is removed and originals restored |
| `CCREJECTALL` | Reject everything |
| `CC` | Process what Claude queued (normally typed automatically) |

You can also say "accept all" or "reject the door change" to Claude. Each Claude action is one undo step.

## Stage 1 test (connection) — please report results

Use a copy of a real drawing.

1. Open the drawing. Type `CC`. Expected: `ClaudeCAD: nothing queued.`
2. Ask Claude: "check the AutoCAD connection". Expected: AutoCAD comes to the front briefly, Claude reports the drawing name, `centimeters`, and `catch_all: true`.
   - If AutoCAD comes forward but nothing happens: note what appears on the AutoCAD command line.
   - If macOS asks for permissions: allow, then retry.
3. Ask Claude: "describe this drawing: layers, blocks, dimension styles". Compare with what you know is in it.
4. Select a wall in AutoCAD, then ask Claude: "what is selected?"
5. Ask Claude: "draw a 100 cm line on layer 0 from 0,0", then run `CCLIST`, `CCREJECTALL`.
6. Ask Claude to move one wall 10 cm with stretch. Check the ghost, then `CCACCEPT` it, then undo.

Report back: which steps worked, the exact text of any error (AutoCAD command line and Claude), and anything that looked wrong.

## Known limitations

- **Dynamic block parameters** (door flip, visibility states, stretch grips) cannot be set from plain AutoLISP on Mac. Claude copies an existing instance that already has the right parameters instead.
- `query_entities` window filter is approximate (by defining points).
- `stretch` zooms to the work area for a moment; the view is restored afterwards.
- Object colours set explicitly (not ByLayer) will not show the review layer colour.
- No picture export yet (stage 2). Until then Claude works from geometry only.

## Development

```bash
python3 -m pytest tests        # helper serialisation + queue protocol, static LISP check
```

`tests/check_lisp.py` checks parentheses and that the LISP calls no functions missing on Mac. It cannot run the LISP: behaviour in AutoCAD is verified by the stage tests above.
