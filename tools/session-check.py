#!/usr/bin/env python3
"""Run the key-press half of Session 1 with assertions, no screenshots.

Each step taps keys through a virtual /dev/uinput keyboard (imported from
tools/uinput-drive.py, so the real libinput path is exercised), then asks the
running window manager for (screen-state), (screen-text) and (journal) over its
control socket and asserts on the answer: the window list, the cursor path,
the status line's text, that the step changed what it should, and that no core
invariant broke and no damage fault was recorded.

WHAT IT REPLACES.  doc/BARE-METAL-TESTING.org Session 1 was a person pressing
keys and reporting what they saw; that is still the right check for how things
look and feel.  Everything on that list that is a fact about the model or the
window manager's own surfaces is checked here instead, deterministically,
against the real input stack.

Permissions are the same as tools/uinput-drive.py: /dev/uinput must be writable
(be in group uinput, or a udev rule).  Without it this exits 2 with the reason.
--selftest checks the screen-state parser and diff helpers offline.
"""

import argparse
import importlib.util
import os
import subprocess
import sys
import time
from pathlib import Path

HERE = Path(__file__).resolve().parent
REPO = HERE.parent


def load_uinput():
    spec = importlib.util.spec_from_file_location(
        "uinput_drive", HERE / "uinput-drive.py")
    module = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(module)
    return module


# ----------------------------------------------------------------- screen-state parser
# (screen-state) is a pure readable plist -- keywords, strings, numbers and
# lists -- so a small reader is enough and no JSON encoder in Lisp is needed.

def parse_sexp(text):
    tokens = []
    i, n = 0, len(text)
    while i < n:
        ch = text[i]
        if ch in " \t\r\n":
            i += 1
        elif ch in "()":
            tokens.append(ch)
            i += 1
        elif ch == '"':
            i += 1
            out = []
            while i < n:
                if text[i] == "\\":
                    out.append(text[i + 1])
                    i += 2
                elif text[i] == '"':
                    i += 1
                    break
                else:
                    out.append(text[i])
                    i += 1
            tokens.append(("str", "".join(out)))
        else:
            start = i
            while i < n and text[i] not in " \t\r\n()":
                i += 1
            tokens.append(("atom", text[start:i]))
    pos = [0]

    def read():
        tok = tokens[pos[0]]
        pos[0] += 1
        if tok == "(":
            items = []
            while tokens[pos[0]] != ")":
                items.append(read())
            pos[0] += 1
            return items
        if isinstance(tok, tuple):
            if tok[0] == "str":
                return tok[1]
            atom = tok[1]
            if atom == "NIL":
                return None
            if atom == "T":
                return True
            try:
                return int(atom)
            except ValueError:
                pass
            try:
                return float(atom)
            except ValueError:
                pass
            return atom
        raise ValueError("unexpected token %r" % (tok,))

    return read()


def getf(plist, key, default=None):
    if not isinstance(plist, list):
        return default
    for i in range(0, len(plist) - 1, 2):
        if plist[i] == key:
            return plist[i + 1]
    return default


# ------------------------------------------------------------------ socket / keys

def find_display():
    display = os.environ.get("WAYLAND_DISPLAY")
    if display:
        return display
    runtime = os.environ.get("XDG_RUNTIME_DIR", "/tmp")
    sockets = sorted(Path(runtime).glob("latticewm-*.sock"),
                     key=lambda p: p.stat().st_mtime, reverse=True)
    if not sockets:
        raise SystemExit("session-check: no control socket; run inside the WM session")
    return sockets[0].name[len("latticewm-"):-len(".sock")]


def evaluate(form, display):
    env = dict(os.environ, WAYLAND_DISPLAY=display)
    result = subprocess.run(
        [str(REPO / "latticewm"), "--eval", form],
        capture_output=True, text=True, env=env, timeout=15)
    out = result.stdout.strip()
    if not out.startswith("(:ok "):
        raise SystemExit("session-check: eval failed for %s: %s %s"
                         % (form[:40], out, result.stderr.strip()))
    return parse_sexp(out[5:-1])


class Session:
    def __init__(self, display, keyboard):
        self.display = display
        self.keyboard = keyboard
        self.failures = 0
        self.checks = 0

    def state(self):
        return evaluate(
            "(let ((*print-length* nil) (*print-level* nil)) (screen-state))",
            self.display)

    def text(self):
        return evaluate("(screen-text)", self.display)

    def journal(self):
        return evaluate(
            "(let ((*print-length* nil) (*print-level* nil)) (journal 100))",
            self.display)

    def check(self, name, condition, detail=""):
        self.checks += 1
        if condition:
            print("  ok    %s" % name)
        else:
            self.failures += 1
            print("  FAIL  %s%s" % (name, (" -- " + str(detail)) if detail else ""))

    def wait(self, predicate, seconds=3.0):
        deadline = time.time() + seconds
        while time.time() < deadline:
            try:
                value = predicate()
                if value:
                    return value
            except SystemExit:
                raise
            except Exception:
                pass
            time.sleep(0.05)
        return None

    def tap(self, chord, settle=0.35):
        self.keyboard.tap_spec(chord)
        time.sleep(settle)

    def invariants_and_damage_clean(self, label):
        state = self.state()
        entries = self.journal()
        broken = broken_invariants(entries)
        self.check("%s: no live invariant broken" % label, not broken, broken)
        self.check("%s: no damage fault recorded" % label,
                   not getf(state, ":PAINT-FAULTS"),
                   getf(state, ":PAINT-FAULTS"))


def broken_invariants(entries):
    """The journal entries recording a live invariant violation.

    The journal is printed by PRIN1 with the default upcasing, so the key is
    :KIND, and getf compares strings case-sensitively (#294)."""
    return [e for e in entries
            if getf(e, ":KIND") == ":INVARIANT"]


def surface(state, kind, visible_only=True):
    for row in getf(state, ":SURFACES") or []:
        if getf(row, ":KIND") == kind:
            if not visible_only or getf(row, ":VISIBLE"):
                return row
    return None


def windows(state):
    return getf(state, ":WINDOWS") or []


def cursor(state):
    return getf(state, ":CURSOR")


def run_session(args):
    uinput = load_uinput()
    display = find_display()
    keyboard = uinput.VirtualKeyboard(args.device_name)
    session = Session(display, keyboard)
    try:
        evaluate("(journal-clear)", display)
        base = session.state()
        session.check("screen-state answers with version 1",
                      getf(base, ":VERSION") == 1)
        session.check("it names the policy class",
                      isinstance(getf(base, ":POLICY"), str))
        session.check("at least one output is reported",
                      bool(getf(base, ":OUTPUTS")))
        echo = surface(base, ":ECHO")
        session.check("the echo area is visible", bool(echo))
        if echo:
            session.check("the status line has text",
                          any(getf(echo, ":LINES") or []))
        session.check("a window manager with no windows has none",
                      len(windows(base)) == 0, len(windows(base)))

        # Help overlay: open, read the text, dismiss, gone.
        #
        # THIS FIRST CHORD IS ALSO THE FOCUS GATE.  uinput goes to whatever has
        # keyboard focus on the seat; when the session under test is nested in
        # a desktop and its window does not have focus, every chord after this
        # would land in the desktop instead -- Super+1/2 on a KDE virtual
        # desktop, Super+q on a focused window.  Super+/ is harmless in both
        # places, so if it does not open HELP here, stop before anything that
        # could touch the host.
        session.tap("super+slash", 0.6)
        opened = session.wait(lambda: surface(session.state(), ":HELP"), 2.0)
        session.check("Super+/ shows the help overlay", bool(opened))
        if not opened:
            print("  stop  keys did not reach the session under test (its "
                  "window is not focused); aborting before more chords")
            return 3
        if opened:
            joined = " ".join(getf(opened, ":LINES") or [])
            session.check("the help overlay has key bindings in it",
                          "Super" in joined or "focus" in joined,
                          joined[:60])
        session.invariants_and_damage_clean("after help opened")
        session.tap("Escape")
        gone = session.wait(
            lambda: surface(session.state(), ":HELP") is None, 2.0)
        session.check("Escape takes the help overlay down", gone)

        # Workspaces: across and back.
        def workspace():
            outputs = session.state()
            first = getf(outputs, ":OUTPUTS")[0]
            return getf(first, ":WORKSPACE")
        if args.avoid_host_shortcuts:
            print("  skip  workspace chords (Super+1/2 are desktop shortcuts on a "
                  "host that reserves them)")
        else:
            before_ws = workspace()
            session.tap("super+2")
            session.check("Super+2 switches workspace",
                          session.wait(lambda: workspace() != before_ws, 2.0))
            session.tap("super+1")
            session.check("Super+1 switches back",
                          session.wait(lambda: workspace() == before_ws, 2.0))

        # Split: the layout changes, and the model still holds.  On a desktop
        # that owns Super+d (show desktop) the vertical split key stands in.
        before_state = session.state()
        split_chord = "super+s" if args.avoid_host_shortcuts else "super+d"
        session.tap(split_chord)
        after_split = session.state()
        session.check("%s changes the screen" % split_chord,
                      after_split != before_state)
        session.invariants_and_damage_clean("after %s" % split_chord)

        # Spawn a terminal if the session has one; a missing terminal is not a
        # failure of the window manager.
        count_before = len(windows(session.state()))
        session.tap("super+Return", 1.2)
        spawned = session.wait(
            lambda: len(windows(session.state())) > count_before, 3.0)
        if spawned:
            state = session.state()
            new_window = windows(state)[-1]
            rect = getf(new_window, ":RECT")
            session.check("Super+Return opens a window with a rectangle",
                          rect and getf(rect, ":W") > 0 and getf(rect, ":H") > 0)
            session.check("the new window is focused",
                          getf(new_window, ":FOCUSED") is True)
            session.invariants_and_damage_clean("after Super+Return")
        else:
            print("  skip  Super+Return opened no window "
                  "(no terminal program installed?)")

        # Focus moves through the panes.
        before_cursor = cursor(session.state())
        focus_chord = "super+k" if args.avoid_host_shortcuts else "super+l"
        session.tap(focus_chord)
        session.check("%s leaves a cursor somewhere" % focus_chord,
                      cursor(session.state()) is not None,
                      before_cursor)
        session.invariants_and_damage_clean("after focus moves")

        # screen-text is the coarse picture: header plus grid.
        lines = session.text()
        session.check("screen-text prints a header",
                      isinstance(lines, list) and lines
                      and "output=" in lines[0])
        session.check("screen-text prints a grid of rows",
                      len(lines) > 5, len(lines))

        # The pixel probe: our canvases agree with their op logs.
        probe = evaluate(
            "(let ((*print-length* nil) (*print-level* nil)) (screen-probe))",
            display)
        surfaces = getf(probe, ":SURFACES") or []
        bad = [getf(row, ":KIND") for row in surfaces
               if getf(row, ":LOG-MATCHES-P") is False]
        session.check("every probed surface's pixels match its op log",
                      not bad, bad)
        session.check("the probe found at least one surface", bool(surfaces))
    finally:
        keyboard.close()
    print("\n%d checks, %s" % (session.checks,
                               "PASS" if session.failures == 0 else "FAIL"))
    return 0 if session.failures == 0 else 1


def run_no_keys(display):
    """Checks that need no keyboard: screen-state, screen-text and the probe."""
    session = Session(display, None)
    base = session.state()
    session.check("screen-state answers with version 1",
                  getf(base, ":VERSION") == 1)
    session.check("it names the policy class",
                  isinstance(getf(base, ":POLICY"), str))
    session.check("at least one output is reported",
                  bool(getf(base, ":OUTPUTS")))
    echo = surface(base, ":ECHO")
    session.check("the echo area is visible", bool(echo))
    if echo:
        session.check("the status line has text",
                      any(getf(echo, ":LINES") or []))
    session.invariants_and_damage_clean("initial state")
    lines = session.text()
    session.check("screen-text prints a header",
                  isinstance(lines, list) and lines and "output=" in lines[0])
    session.check("screen-text prints a grid of rows", len(lines) > 5,
                  len(lines))
    probe = evaluate(
        "(let ((*print-length* nil) (*print-level* nil)) (screen-probe))",
        display)
    surfaces = getf(probe, ":SURFACES") or []
    bad = [getf(row, ":KIND") for row in surfaces
           if getf(row, ":LOG-MATCHES-P") is False]
    session.check("every probed surface's pixels match its op log",
                  not bad, bad)
    session.check("the probe found at least one surface", bool(surfaces))
    print("\n%d checks, %s" % (session.checks,
                               "PASS" if session.failures == 0 else "FAIL"))
    return 0 if session.failures == 0 else 1


def selftest():
    sample = '''(:VERSION 1 :POLICY "LATTICE-POLICY"
 :CURSOR (0 (4 . 4)) :OUTPUTS ((:NAME "WL-1" :RECT (:X 0 :Y 0 :W 1280 :H 720)))
 :WINDOWS ((:APP-ID "foot" :TITLE "t" :RECT (:X 0 :Y 0 :W 10 :H 10)
            :FLOATING NIL :FULLSCREEN NIL :MINIMIZED NIL :FOCUSED T))
 :SURFACES ((:KIND :ECHO :VISIBLE T :LINES ("hello"))) :PAINT-FAULTS NIL)'''
    state = parse_sexp(sample)
    assert getf(state, ":VERSION") == 1
    assert getf(state, ":POLICY") == "LATTICE-POLICY"
    assert getf(getf(state, ":OUTPUTS")[0], ":NAME") == "WL-1"
    assert getf(windows(state)[0], ":FOCUSED") is True
    assert getf(surface(state, ":ECHO"), ":LINES") == ["hello"]
    assert surface(state, ":HELP") is None
    # A live invariant violation in the journal must be seen: the printed key
    # is :KIND, and looking it up as :kind silently matched nothing (#294).
    journal = [parse_sexp('(:SEQ 1 :KIND :SEQUENCE :LABEL "manage")'),
               parse_sexp('(:SEQ 2 :KIND :INVARIANT :LABEL "a window in two leaves")')]
    assert [getf(e, ":LABEL") for e in broken_invariants(journal)] == [
        "a window in two leaves"]
    print("selftest: parser ok")
    return 0


def main():
    parser = argparse.ArgumentParser(
        description="Session 1 key steps with screen-state assertions.")
    parser.add_argument("--device-name", default="latticewm-session-check")
    parser.add_argument("--selftest", action="store_true")
    parser.add_argument("--no-keys", action="store_true",
                        help="only the checks that need no keyboard")
    parser.add_argument("--avoid-host-shortcuts", action="store_true",
                        help="skip/substitute chords the host desktop reserves "
                             "(for a session nested inside KDE)")
    args = parser.parse_args()
    if args.selftest:
        return selftest()
    if args.no_keys:
        return run_no_keys(find_display())
    return run_session(args)


if __name__ == "__main__":
    sys.exit(main())
