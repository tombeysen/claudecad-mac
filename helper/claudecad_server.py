"""ClaudeCAD MCP server: lets Claude read and edit the drawing open in
AutoCAD for Mac through the claudecad.lsp dispatcher.

Transport to AutoCAD: one request file (~/ClaudeCAD/queue/request.lsp) is
written, AutoCAD is told to run the CLAUDERUN command, and the dispatcher writes
result-<id>.json followed by done-<id>.

Environment variables:
  CLAUDECAD_QUEUE    queue folder (default ~/ClaudeCAD/queue)
  CLAUDECAD_APP      AutoCAD application name (default "AutoCAD 2027")
  CLAUDECAD_TRIGGER  "keystroke" (default) or "manual"
  CLAUDECAD_ESC      "1" to press Esc twice before typing the command
                     (cancels a running command, but also clears selection)
"""
from __future__ import annotations

import json
import os
import subprocess
import threading
import time
import uuid
from pathlib import Path
from typing import Any

try:  # mcp >= 2
    from mcp.server.mcpserver import MCPServer as _Server
except ImportError:  # mcp 1.x
    from mcp.server.fastmcp import FastMCP as _Server

QUEUE = Path(os.environ.get("CLAUDECAD_QUEUE", "~/ClaudeCAD/queue")).expanduser()
APP = os.environ.get("CLAUDECAD_APP", "AutoCAD 2027")
TRIGGER = os.environ.get("CLAUDECAD_TRIGGER", "keystroke")
SEND_ESC = os.environ.get("CLAUDECAD_ESC", "0") == "1"
TRIGGER_COMMAND = "CLAUDERUN"

_lock = threading.Lock()


# ----------------------------------------------------------------------
# Serialising parameters to AutoLISP data
# ----------------------------------------------------------------------

def to_lisp(v: Any) -> str:
    """Python value -> AutoLISP literal that (read) parses back as data.
    dicts become association lists ("key" . value); all numbers are floats."""
    if v is None or v is False:
        return "nil"
    if v is True:
        return "T"
    if isinstance(v, (int, float)):
        return f"{float(v):.6f}"
    if isinstance(v, str):
        s = v.replace("\\", "\\\\").replace('"', '\\"').replace("\n", "\\n").replace("\r", "")
        return f'"{s}"'
    if isinstance(v, (list, tuple)):
        return "(" + " ".join(to_lisp(x) for x in v) + ")" if v else "nil"
    if isinstance(v, dict):
        pairs = [f"({to_lisp(str(k))} . {to_lisp(val)})" for k, val in v.items() if val is not None]
        return "(" + " ".join(pairs) + ")" if pairs else "nil"
    raise TypeError(f"cannot send {type(v).__name__} to AutoCAD")


# ----------------------------------------------------------------------
# Talking to AutoCAD
# ----------------------------------------------------------------------

LOG = QUEUE.parent / "helper.log"


def _log(msg: str) -> None:
    try:
        LOG.parent.mkdir(parents=True, exist_ok=True)
        with LOG.open("a", encoding="utf-8") as f:
            f.write(time.strftime("%Y-%m-%d %H:%M:%S ") + msg + "\n")
    except OSError:
        pass


def _osascript(script: str) -> subprocess.CompletedProcess:
    return subprocess.run(["osascript", "-e", script], capture_output=True, text=True, timeout=15)


def autocad_running() -> bool | None:
    try:
        r = _osascript(f'application "{APP}" is running')
        return r.stdout.strip() == "true"
    except Exception:
        return None


def _trigger() -> tuple[str | None, str | None]:
    """Bring AutoCAD forward and type CLAUDERUN + Return. Returns (previous_app, error)."""
    prev = None
    try:
        r = _osascript('tell application "System Events" to get name of first application process whose frontmost is true')
        prev = r.stdout.strip() or None
        a = _osascript(f'tell application "{APP}" to activate')
        _log(f"activate rc={a.returncode} err={a.stderr.strip()!r}")
        # wait until AutoCAD really is frontmost (activation is asynchronous)
        front = None
        for _ in range(20):
            time.sleep(0.15)
            f = _osascript('tell application "System Events" to get name of first application process whose frontmost is true')
            front = f.stdout.strip()
            if "autocad" in front.lower():
                break
        _log(f"frontmost after activate: {front!r}")
        if "autocad" not in (front or "").lower():
            return prev, (f"Could not bring AutoCAD to the front (frontmost app is {front!r}). "
                          "Click into AutoCAD once and retry, or type CC in AutoCAD.")
        time.sleep(0.2)
        esc = 'key code 53\ndelay 0.1\nkey code 53\ndelay 0.1\n' if SEND_ESC else ""
        # Type a command name with no doubled letters, one key at a time: fast repeated
        # keystrokes can be dropped (a lone "C" + Enter starts COPY). A dropped letter
        # in CLAUDERUN just gives "Unknown command".
        keys = "".join(f'keystroke "{ch}"\ndelay 0.04\n' for ch in TRIGGER_COMMAND)
        r = _osascript(f'tell application "System Events"\n{esc}{keys}delay 0.1\nkey code 36\nend tell')
        _log(f"keystroke rc={r.returncode} out={r.stdout.strip()!r} err={r.stderr.strip()!r}")
        if r.returncode != 0:
            return prev, ("macOS refused the keystroke: " + r.stderr.strip() +
                          ". Give the app that runs Claude Accessibility permission "
                          "(System Settings > Privacy & Security > Accessibility), or type CC in AutoCAD.")
    except Exception as e:  # noqa: BLE001
        return prev, f"Could not trigger AutoCAD ({e}). Type CC in AutoCAD."
    return prev, None


# ----------------------------------------------------------------------
# Background trigger: post the keystrokes straight to the AutoCAD process
# (CGEventPostToPid) without bringing it to the front. Experimental.
# Mode is read per call from ~/ClaudeCAD/trigger_mode (keystroke|background|manual),
# falling back to CLAUDECAD_TRIGGER, so it can be switched without a restart.
# ----------------------------------------------------------------------

def _trigger_mode() -> str:
    try:
        m = (QUEUE.parent / "trigger_mode").read_text(encoding="utf-8").strip().lower()
        if m in ("keystroke", "background", "manual", "external"):
            return m
    except OSError:
        pass
    return TRIGGER


def _autocad_pid() -> int | None:
    try:
        r = _osascript(f'tell application "System Events" to get unix id of first application process whose name contains "AutoCAD"')
        return int(r.stdout.strip())
    except Exception:
        return None


def _trigger_background() -> str | None:
    """Returns an error string, or None when the keys were posted."""
    import ctypes
    import ctypes.util
    pid = _autocad_pid()
    if not pid:
        return "AutoCAD is not running."
    try:
        cg = ctypes.cdll.LoadLibrary(ctypes.util.find_library("ApplicationServices"))
        cg.CGEventCreateKeyboardEvent.restype = ctypes.c_void_p
        cg.CGEventCreateKeyboardEvent.argtypes = [ctypes.c_void_p, ctypes.c_uint16, ctypes.c_bool]
        cg.CGEventKeyboardSetUnicodeString.argtypes = [ctypes.c_void_p, ctypes.c_ulong, ctypes.POINTER(ctypes.c_uint16)]
        cg.CGEventPostToPid.argtypes = [ctypes.c_int, ctypes.c_void_p]
        cf = ctypes.cdll.LoadLibrary(ctypes.util.find_library("CoreFoundation"))
        cf.CFRelease.argtypes = [ctypes.c_void_p]

        def post(keycode: int, ch: str | None) -> None:
            for down in (True, False):
                ev = cg.CGEventCreateKeyboardEvent(None, keycode, down)
                if ch:
                    buf = (ctypes.c_uint16 * 1)(ord(ch))
                    cg.CGEventKeyboardSetUnicodeString(ev, 1, buf)
                cg.CGEventPostToPid(pid, ev)
                cf.CFRelease(ev)
                time.sleep(0.02)

        for ch in TRIGGER_COMMAND:
            post(0, ch)
            time.sleep(0.03)
        post(36, None)  # Return
        _log(f"background keys posted to pid {pid}")
    except Exception as e:  # noqa: BLE001
        return f"Background trigger failed ({e})."
    return None


def _restore_focus(prev: str | None) -> None:
    if prev and prev != APP:
        try:
            _osascript(f'tell application "{prev}" to activate')
        except Exception:
            pass


_pending: dict[str, float] = {}


def call(op: str, params: dict | None = None, timeout: float = 30.0) -> dict:
    """Queue one request, trigger AutoCAD, wait for the result."""
    with _lock:
        QUEUE.mkdir(parents=True, exist_ok=True)
        rid = uuid.uuid4().hex[:12]
        req = QUEUE / "request.lsp"
        tmp = QUEUE / "request.tmp"
        tmp.write_text(f'({to_lisp(rid)} {to_lisp(op)} {to_lisp(params or {})})\n', encoding="utf-8")
        os.replace(tmp, req)
        done = QUEUE / f"done-{rid}"
        result = QUEUE / f"result-{rid}.json"

        prev, trig_err = (None, None)
        mode = _trigger_mode()
        if mode == "external":
            # Claude triggers AutoCAD itself (background typing via computer use), then calls wait_result
            _pending[rid] = time.time()
            return {"ok": True, "queued": rid,
                    "next": "Type CLAUDERUN + Return into AutoCAD's command line in the background "
                            "(computer_app_type target=focused, then computer_app_key return), then call wait_result with this id."}
        if mode == "keystroke":
            prev, trig_err = _trigger()
        elif mode == "background":
            trig_err = _trigger_background()
        deadline = time.time() + (timeout if mode != "manual" and not trig_err else max(timeout, 120))
        try:
            while time.time() < deadline:
                if done.exists():
                    data = json.loads(result.read_text(encoding="utf-8", errors="replace"))
                    for f in (done, result, req):
                        f.unlink(missing_ok=True)
                    return data
                time.sleep(0.15)
        finally:
            _restore_focus(prev)
        req.unlink(missing_ok=True)
        if mode == "background" and not trig_err:
            trig_err = ("AutoCAD did not react to the background trigger. Either it ignores keys while in the "
                        "background, or it is busy. Type CLAUDERUN in AutoCAD, or switch ~/ClaudeCAD/trigger_mode to keystroke.")
        hint = trig_err or ("AutoCAD did not answer. Check that the drawing is open, claudecad.lsp is "
                            "loaded (type CC: it should say 'nothing queued'), and AutoCAD is not busy in a command or dialog.")
        return {"ok": False, "error": "timeout", "hint": hint}


def _edit(op: str, change_id: str | None, description: str, params: dict) -> dict:
    params = dict(params)
    params["change_id"] = change_id or ("chg-" + uuid.uuid4().hex[:6])
    params["description"] = description
    return call(op, params)


# ----------------------------------------------------------------------
# MCP tools
# ----------------------------------------------------------------------

INSTRUCTIONS = """You are acting as a technical drafter in the user's open AutoCAD drawing (AutoCAD for Mac).
Rules:
- Start every task with drawing_info. Drawings are in centimeters; if units are not centimeters, say so before editing.
- Only use layers, blocks, dimension styles and text styles that already exist in the drawing. Copy the conventions of
  similar existing objects (query them first). If something you need does not exist or the instruction or markup is
  ambiguous, ask the user instead of guessing.
- To find what the user means by "this wall/door", use get_selection (ask them to select it in AutoCAD), or query
  by layer/window.
- Group all edits for one requested change under one change_id with a clear description. Every edit lands on the
  _CLAUDE_REVIEW layer; originals you modify or erase stay visible as ghosts on _CLAUDE_ORIGINAL until the user
  accepts (CCACCEPT / CCACCEPTALL in AutoCAD, or accept_changes here). Never accept changes unless the user asks.
- Coordinates are world coordinates in drawing units (cm). Angles are degrees, counter-clockwise from +X.
- After editing, summarize what you changed and the change_id(s)."""

mcp = _Server("claudecad", instructions=INSTRUCTIONS)


@mcp.tool()
def autocad_status() -> dict:
    """Check the connection: is AutoCAD running, is claudecad.lsp loaded, which drawing is open."""
    running = autocad_running()
    if running is False:
        return {"ok": False, "error": f"{APP} is not running"}
    r = call("ping", {}, timeout=15)
    r["trigger_mode"] = TRIGGER
    r["queue"] = str(QUEUE)
    return r


@mcp.tool()
def drawing_info() -> dict:
    """Units, layers (colour, linetype, on/frozen/locked), block definitions with attribute tags and reference
    counts, dimension styles, text styles, linetypes, object counts per layer/type, extents."""
    return call("drawing_info", {}, timeout=60)


@mcp.tool()
def query_entities(types: str | None = None, layer: str | None = None, block: str | None = None,
                   window: list[float] | None = None, handles: list[str] | None = None,
                   space: str = "Model", limit: int = 300, offset: int = 0) -> dict:
    """Read objects with their geometry.
    types: DXF names, comma separated, e.g. "LINE,LWPOLYLINE,INSERT,DIMENSION,MTEXT,TEXT,HATCH,ARC,CIRCLE".
    layer / block: exact names or wildcards (e.g. "A-WALL*"). block matches dynamic blocks by their real name.
    window: [x1, y1, x2, y2]; objects with any defining point inside are returned (approximate crossing).
    handles: fetch specific objects. space: "Model", a layout name, or "any"."""
    return call("query", {"types": types, "layer": layer, "block": block, "window": window,
                          "handles": handles, "space": space, "limit": limit, "offset": offset}, timeout=60)


@mcp.tool()
def get_selection(prompt_user: bool = False, message: str = "select objects for Claude") -> dict:
    """Objects the user has selected in AutoCAD. With prompt_user=True and nothing selected, AutoCAD asks the
    user to select (tell them to do so in AutoCAD, then press Enter there); waits up to 3 minutes."""
    return call("selection", {"prompt": prompt_user, "message": message}, timeout=180 if prompt_user else 30)


@mcp.tool()
def list_changes() -> dict:
    """Pending Claude changes awaiting review: change_id, description, counts."""
    return call("list_changes", {})


@mcp.tool()
def accept_changes(change_id: str) -> dict:
    """Accept a change (or "all"): new objects move to their real layer, kept originals are deleted.
    Only when the user explicitly asks."""
    return call("decide", {"change_id": change_id, "accept": True})


@mcp.tool()
def reject_changes(change_id: str) -> dict:
    """Reject a change (or "all"): Claude's objects are deleted, originals restored to their layer."""
    return call("decide", {"change_id": change_id, "accept": False})


@mcp.tool()
def draw_line(layer: str, start: list[float], end: list[float], description: str,
              change_id: str | None = None) -> dict:
    """Draw a line. layer = the real target layer (it is placed on the review layer until accepted)."""
    return _edit("line", change_id, description, {"layer": layer, "start": start, "end": end})


@mcp.tool()
def draw_polyline(layer: str, points: list[list[float]], description: str, closed: bool = False,
                  bulges: list[float] | None = None, width: float | None = None,
                  change_id: str | None = None) -> dict:
    """Draw a lightweight polyline. bulges: optional per-vertex bulge (tan(arc angle/4)); 0 = straight."""
    return _edit("polyline", change_id, description,
                 {"layer": layer, "points": points, "closed": closed, "bulges": bulges, "width": width})


@mcp.tool()
def draw_circle(layer: str, center: list[float], radius: float, description: str,
                change_id: str | None = None) -> dict:
    """Draw a circle."""
    return _edit("circle", change_id, description, {"layer": layer, "center": center, "radius": radius})


@mcp.tool()
def draw_arc(layer: str, center: list[float], radius: float, start_angle: float, end_angle: float,
             description: str, change_id: str | None = None) -> dict:
    """Draw an arc, counter-clockwise from start_angle to end_angle (degrees). Door swings are arcs."""
    return _edit("arc", change_id, description, {"layer": layer, "center": center, "radius": radius,
                                                 "start_angle": start_angle, "end_angle": end_angle})


@mcp.tool()
def add_text(layer: str, position: list[float], text: str, description: str, height: float | None = None,
             style: str | None = None, width: float | None = None, rotation: float = 0.0,
             attachment: int = 1, change_id: str | None = None) -> dict:
    """Add multiline text (MTEXT). Use an existing text style and the height used by similar annotations.
    attachment: 1 top-left ... 9 bottom-right. Use \\P for a line break."""
    return _edit("text", change_id, description, {"layer": layer, "position": position, "text": text,
                                                  "height": height, "style": style, "width": width,
                                                  "rotation": rotation, "attachment": attachment})


@mcp.tool()
def insert_block(layer: str, block: str, point: list[float], description: str, scale: float = 1.0,
                 rotation: float = 0.0, attributes: dict[str, str] | None = None,
                 change_id: str | None = None) -> dict:
    """Insert a block that already exists in the drawing. attributes: {TAG: value}.
    Dynamic block parameters (flip, visibility, stretch) cannot be set on Mac; copy an existing instance
    that already has the right parameters instead (copy_entities)."""
    return _edit("insert", change_id, description, {"layer": layer, "block": block, "point": point,
                                                    "scale": scale, "rotation": rotation,
                                                    "attributes": {k.upper(): v for k, v in (attributes or {}).items()} or None})


@mcp.tool()
def add_dimension(layer: str, p1: list[float], p2: list[float], dimline_point: list[float], description: str,
                  dimstyle: str | None = None, aligned: bool = False, rotation: float | None = None,
                  text: str | None = None, change_id: str | None = None) -> dict:
    """Linear dimension between p1 and p2, dimension line through dimline_point. Horizontal/vertical is chosen
    from dimline_point unless rotation (degrees) is given; aligned=True for an aligned dimension.
    Use the dimension style existing dimensions on that layer use. text overrides the measured value."""
    return _edit("dimension", change_id, description, {"layer": layer, "p1": p1, "p2": p2,
                                                       "dimline_point": dimline_point, "dimstyle": dimstyle,
                                                       "aligned": aligned, "rotation": rotation, "text": text})


@mcp.tool()
def move_entities(handles: list[str], displacement: list[float], description: str,
                  change_id: str | None = None) -> dict:
    """Move objects by [dx, dy]. The original position stays visible as a ghost until accepted.
    To move a wall together with the walls connected to it, use stretch instead."""
    return _edit("move", change_id, description, {"handles": handles, "displacement": displacement})


@mcp.tool()
def copy_entities(handles: list[str], displacement: list[float], description: str,
                  layer: str | None = None, change_id: str | None = None) -> dict:
    """Copy objects by [dx, dy] (use [0,0] plus move for in-place work). Copies keep the source layer
    as target unless layer is given."""
    return _edit("copy", change_id, description, {"handles": handles, "displacement": displacement,
                                                  "layer": layer})


@mcp.tool()
def rotate_entities(handles: list[str], base: list[float], angle: float, description: str,
                    change_id: str | None = None) -> dict:
    """Rotate objects around base by angle degrees (counter-clockwise)."""
    return _edit("rotate", change_id, description, {"handles": handles, "base": base, "angle": angle})


@mcp.tool()
def erase_entities(handles: list[str], description: str, change_id: str | None = None) -> dict:
    """Mark objects for deletion. They move to _CLAUDE_ORIGINAL and are only deleted when accepted."""
    return _edit("erase", change_id, description, {"handles": handles})


@mcp.tool()
def change_layer(handles: list[str], layer: str, description: str, change_id: str | None = None) -> dict:
    """Move objects to another existing layer (after review)."""
    return _edit("set_layer", change_id, description, {"handles": handles, "layer": layer})


@mcp.tool()
def offset_entity(handle: str, distance: float, side_point: list[float], description: str,
                  layer: str | None = None, change_id: str | None = None) -> dict:
    """Offset a line/polyline/arc by distance towards side_point. Useful for wall build-ups
    (e.g. stud + board layers). layer: target layer for the new object (default: source layer)."""
    return _edit("offset", change_id, description, {"handle": handle, "distance": distance,
                                                    "side_point": side_point, "layer": layer})


@mcp.tool()
def stretch(window: list[float], displacement: list[float], description: str,
            change_id: str | None = None) -> dict:
    """Like AutoCAD STRETCH with a crossing window [x1, y1, x2, y2]: vertices inside move by [dx, dy], objects
    crossing the window stretch. Use this to move a wall while keeping connecting walls attached.
    Query the window first so you know exactly what it will catch."""
    return _edit("stretch", change_id, description, {"window": window, "displacement": displacement})


@mcp.tool()
def set_polyline_vertices(handle: str, vertices: list[list[float]], description: str,
                          bulges: list[float] | None = None, closed: bool | None = None,
                          change_id: str | None = None) -> dict:
    """Replace all vertices of a lightweight polyline (e.g. cut an opening into a wall outline, extend a board).
    The original is kept for review; layer, linetype and width are preserved. closed: None keeps the current state."""
    params = {"handle": handle, "vertices": vertices, "bulges": bulges}
    if closed is not None:
        params["closed"] = closed
    return _edit("set_vertices", change_id, description, params)


@mcp.tool()
def add_hatch(layer: str, boundary_handles: list[str], pattern: str, description: str, scale: float = 1.0,
              angle: float = 0.0, change_id: str | None = None) -> dict:
    """Create associative hatches inside closed boundary objects (e.g. new wall outlines): one separate hatch
    per boundary, never one hatch over several contours. Use the pattern,
    scale and angle of the existing hatch you replace (query it first). The pattern must exist on the Mac."""
    return _edit("hatch", change_id, description, {"layer": layer, "handles": boundary_handles,
                                                   "pattern": pattern, "scale": scale, "angle": angle})


@mcp.tool()
def hatch_audit(fix: bool = False, color: int = 30, change_id: str = "hatch-assoc", limit: int | None = None) -> dict:
    """Check every hatch in model space for associativity.
    fix=False: report only. fix=True: re-create each non-associative hatch on the closed contour(s) it
    exactly covers (same pattern, scale, angle, layer, colour; one hatch per contour, islands kept), the old
    hatch is kept for review; hatches without an exact closed contour get colour `color` (change
    '<change_id>-check') so the user can pick their contours. Can take a minute on big drawings."""
    return call("hatch_audit", {"fix": fix, "color": color, "change_id": change_id, "limit": limit,
                                "description": "Hatch associativity check"}, timeout=300)


@mcp.tool()
def run_op(op: str, params: dict | None = None, timeout: float = 120.0) -> dict:
    """Advanced: run any operation of the loaded claudecad.lsp by name with raw parameters
    (for operations added to the LISP side after this helper was installed)."""
    return call(op, params or {}, timeout=timeout)


@mcp.tool()
def wait_result(request_id: str, timeout: float = 120.0) -> dict:
    """Only in 'external' trigger mode: wait for AutoCAD's answer to a queued request
    (after CLAUDERUN was typed into AutoCAD in the background)."""
    done = QUEUE / f"done-{request_id}"
    result = QUEUE / f"result-{request_id}.json"
    deadline = time.time() + min(max(timeout, 1.0), 600.0)
    while time.time() < deadline:
        if done.exists():
            data = json.loads(result.read_text(encoding="utf-8", errors="replace"))
            for f in (done, result):
                f.unlink(missing_ok=True)
            (QUEUE / "request.lsp").unlink(missing_ok=True)
            _pending.pop(request_id, None)
            return data
        time.sleep(0.15)
    return {"ok": False, "error": "timeout", "hint": "No answer yet. If CLAUDERUN showed 'Unknown command', "
            "claudecad.lsp is not loaded; if 'nothing queued', the request was replaced. You can call wait_result again."}


def main() -> None:
    mcp.run()


if __name__ == "__main__":
    main()
