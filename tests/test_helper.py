"""Tests for the helper's AutoLISP serialisation and file queue (no AutoCAD needed)."""
import json, os, re, sys, threading, time
from pathlib import Path

import pytest

sys.path.insert(0, str(Path(__file__).resolve().parents[1] / "helper"))


def parse_lisp(s):
    """Minimal AutoLISP (read) for data: strings, reals, T/nil, lists, dotted pairs."""
    toks = re.findall(r'"(?:\\.|[^"\\])*"|\(|\)|\.(?=\s)|[^\s()]+', s)
    pos = 0
    def atom(t):
        if t.startswith('"'):
            return bytes(t[1:-1], "utf-8").decode("unicode_escape").encode("latin-1").decode("utf-8")
        if t == "nil": return None
        if t == "T": return True
        return float(t)
    def expr():
        nonlocal pos
        t = toks[pos]; pos += 1
        if t == "(":
            items = []
            while toks[pos] != ")":
                if toks[pos] == ".":
                    pos += 1
                    tail = expr()
                    assert toks[pos] == ")"; pos += 1
                    return ("pair", items, tail)
                items.append(expr())
            pos += 1
            return items or None
        return atom(t)
    return expr()


@pytest.fixture
def srv(tmp_path, monkeypatch):
    monkeypatch.setenv("CLAUDECAD_QUEUE", str(tmp_path))
    monkeypatch.setenv("CLAUDECAD_TRIGGER", "manual")
    import importlib, claudecad_server
    importlib.reload(claudecad_server)
    return claudecad_server


def test_to_lisp_values(srv):
    assert srv.to_lisp(None) == "nil"
    assert srv.to_lisp(True) == "T"
    assert srv.to_lisp(3) == "3.000000"
    assert srv.to_lisp([]) == "nil"
    assert srv.to_lisp('a "b" \\ c\nd') == '"a \\"b\\" \\\\ c\\nd"'


def test_to_lisp_roundtrip_dict(srv):
    params = {"layer": "A-WALL é", "points": [[0, 0], [120.5, -3]], "closed": True, "skip": None}
    parsed = parse_lisp(srv.to_lisp(params))
    assert parsed[0] == ("pair", ["layer"], "A-WALL é")
    assert parsed[1] == ("pair", ["points"], [[0.0, 0.0], [120.5, -3.0]])
    assert parsed[2] == ("pair", ["closed"], True)
    assert len(parsed) == 3


def fake_autocad(queue: Path, respond, stop):
    """Plays the role of claudecad.lsp: picks up request.lsp, writes result + done."""
    seen = set()
    while not stop.is_set():
        req = queue / "request.lsp"
        if req.exists():
            text = req.read_text()
            m = re.match(r'\("([0-9a-f]+)" "([a-z_]+)"', text)
            if m and m.group(1) not in seen:
                rid, op = m.groups(); seen.add(rid)
                (queue / f"result-{rid}.json").write_text(json.dumps(respond(rid, op, text)))
                (queue / f"done-{rid}").write_text("done")
        time.sleep(0.02)


def test_call_roundtrip(srv, tmp_path):
    stop = threading.Event()
    t = threading.Thread(target=fake_autocad, args=(tmp_path, lambda rid, op, txt: {"ok": True, "id": rid, "result": {"op": op}}, stop))
    t.start()
    try:
        r = srv.call("ping", {}, timeout=5)
        assert r["ok"] and r["result"]["op"] == "ping"
        r = srv._edit("line", None, "test", {"layer": "0", "start": [0, 0], "end": [100, 0]})
        assert r["result"]["op"] == "line"
    finally:
        stop.set(); t.join()
    assert not list(tmp_path.glob("done-*")) and not (tmp_path / "request.lsp").exists()


def test_edit_request_contains_change_and_description(srv, tmp_path):
    captured = {}
    stop = threading.Event()
    def respond(rid, op, txt):
        captured["txt"] = txt; return {"ok": True, "id": rid, "result": {}}
    t = threading.Thread(target=fake_autocad, args=(tmp_path, respond, stop)); t.start()
    try:
        srv._edit("move", "chg-wall1", "Move wall 15 cm east", {"handles": ["2A3"], "displacement": [15, 0]})
    finally:
        stop.set(); t.join()
    parsed = parse_lisp(captured["txt"])
    params = {p[1][0]: p[2] for p in parsed[2]}
    assert params["change_id"] == "chg-wall1"
    assert params["handles"] == ["2A3"]
    assert params["displacement"] == [15.0, 0.0]


def test_timeout_cleans_request(srv, tmp_path, monkeypatch):
    monkeypatch.setattr(srv, "TRIGGER", "keystroke")
    monkeypatch.setattr(srv, "_trigger", lambda: (None, None))
    r = srv.call("ping", {}, timeout=0.3)
    assert r["ok"] is False and r["error"] == "timeout"
    assert not (tmp_path / "request.lsp").exists()


def test_lisp_static_check():
    import subprocess
    root = Path(__file__).resolve().parents[1]
    r = subprocess.run([sys.executable, str(root / "tests/check_lisp.py"), str(root / "lisp/claudecad.lsp")],
                       capture_output=True, text=True)
    assert r.returncode == 0, r.stdout + r.stderr
