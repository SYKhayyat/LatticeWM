#!/usr/bin/env python3
"""Drive the desktop through /dev/uinput: the real libinput path, no hands.

WHY.  The nested suite and tools/sequences.lisp inject protocol events; they do
not prove that a real libinput device reaches the window manager and that a key
press does what its binding says.  A virtual keyboard created on /dev/uinput is
an ordinary input device to river: kernel -> libinput -> river -> LatticeWM,
exactly the path a keyboard takes.  Combined with (screen-state) and (journal)
this runs most of Session 1 of doc/BARE-METAL-TESTING.org without a person, and
announces a real device the way #159 asks the log to name.

PERMISSION.  /dev/uinput is root:uinput 0660 on most systems.  The user running
this needs to be in the uinput group (log out and back in after adding it), or
a udev rule can widen the mode:

    KERNEL=="uinput", GROUP="uinput", MODE="0660"

If opening it fails this exits 2 and says that; it never falls back to a
weaker device behind your back.

USAGE

    tools/uinput-drive.py tap super+Return
    tools/uinput-drive.py type "echo hello" --enter
    tools/uinput-drive.py --script steps.txt
    tools/uinput-drive.py --list-keys

A script is one action per line:

    # comment
    sleep 0.4
    tap super+d
    tap shift+super+q
    type foot

Keys are pressed and released with a small gap and SYN_REPORT after every
change, so a compositor sees a normal device.  Chords: any of
super/meta/logo, ctrl/control, shift, alt plus one key name.
"""

import argparse
import ctypes
import fcntl
import os
import struct
import sys
import time

# UI_SET_EVBIT and UI_SET_KEYBIT are _IOW(int) ioctls whose legacy kernel
# handler takes the int by value, not through a pointer.  fcntl.ioctl with a
# packed buffer passes a pointer and the kernel rejects it with EINVAL; libc's
# ioctl with an integer third argument is what every C example means.
LIBC = ctypes.CDLL(None, use_errno=True)


def ioctl_int(fd, request, value):
    ctypes.set_errno(0)
    result = LIBC.ioctl(fd, ctypes.c_ulong(request), ctypes.c_ulong(value))
    if result < 0:
        err = ctypes.get_errno()
        raise OSError(err, os.strerror(err))

UINPUT_DEVICE = "/dev/uinput"

EV_SYN = 0
EV_KEY = 1
SYN_REPORT = 0

UI_DEV_CREATE = 0x5501
UI_DEV_DESTROY = 0x5502
UI_SET_EVBIT = 0x40045564
UI_SET_KEYBIT = 0x40045565
UI_DEV_SETUP = 0x405C5503
BUS_USB = 0x03

# linux/input-event-codes.h, the names these keys are known by.
KEY = {
    "escape": 1, "esc": 1,
    "1": 2, "2": 3, "3": 4, "4": 5, "5": 6,
    "6": 7, "7": 8, "8": 9, "9": 10, "0": 11,
    "minus": 12, "-": 12, "equal": 13, "=": 13, "backspace": 14,
    "tab": 15, "q": 16, "w": 17, "e": 18, "r": 19, "t": 20, "y": 21,
    "u": 22, "i": 23, "o": 24, "p": 25, "leftbrace": 26, "[": 26,
    "rightbrace": 27, "]": 27, "enter": 28, "return": 28,
    "leftctrl": 29, "ctrl": 29, "control": 29,
    "a": 30, "s": 31, "d": 32, "f": 33, "g": 34, "h": 35, "j": 36,
    "k": 37, "l": 38, "semicolon": 39, ";": 39, "apostrophe": 40, "'": 40,
    "grave": 41, "`": 41, "leftshift": 42, "shift": 42,
    "backslash": 43, "\\": 43,
    "z": 44, "x": 45, "c": 46, "v": 47, "b": 48, "n": 49, "m": 50,
    "comma": 51, ",": 51, "dot": 52, ".": 52, "slash": 53, "/": 53,
    "rightshift": 54, "leftalt": 56, "alt": 56, "space": 57,
    "capslock": 58,
    "f1": 59, "f2": 60, "f3": 61, "f4": 62, "f5": 63, "f6": 64,
    "f7": 65, "f8": 66, "f9": 67, "f10": 68, "f11": 87, "f12": 88,
    "f13": 183,
    "numlock": 69, "scrolllock": 70,
    "kpminus": 74, "kpplus": 78, "kpenter": 96,
    "rightctrl": 97, "rightalt": 100,
    "home": 102, "up": 103, "pageup": 104, "page_up": 104,
    "left": 105, "right": 106, "end": 107, "down": 108,
    "pagedown": 109, "page_down": 109, "insert": 110, "delete": 111,
    "leftmeta": 125, "super": 125, "meta": 125, "logo": 125,
    "rightmeta": 126, "compose": 127,
    "pause": 119, "menu": 139,
}

MODIFIERS = {"super", "meta", "logo", "leftmeta", "ctrl", "control",
             "leftctrl", "shift", "leftshift", "rightshift", "alt", "leftalt"}

# Characters that need shift on a US layout: (key name, shift?).
SHIFTED = {
    "!": ("1", True), "@": ("2", True), "#": ("3", True), "$": ("4", True),
    "%": ("5", True), "^": ("6", True), "&": ("7", True), "*": ("8", True),
    "(": ("9", True), ")": ("0", True), "_": ("minus", True),
    "+": ("equal", True), "{": ("leftbrace", True), "}": ("rightbrace", True),
    "|": ("backslash", True), ":": ("semicolon", True), '"': ("apostrophe", True),
    "<": ("comma", True), ">": ("dot", True), "?": ("slash", True),
    "~": ("grave", True),
}


class VirtualKeyboard:
    def __init__(self, name="latticewm-test-keyboard"):
        try:
            self.fd = os.open(UINPUT_DEVICE, os.O_WRONLY | os.O_NONBLOCK)
        except OSError as exc:
            sys.stderr.write(
                "uinput-drive: cannot open %s: %s\n"
                "  add yourself to the uinput group (then log out and back in),\n"
                "  or install a udev rule: KERNEL==\"uinput\", GROUP=\"uinput\", MODE=\"0660\"\n"
                % (UINPUT_DEVICE, exc.strerror))
            raise SystemExit(2)
        try:
            # Enable a keyboard: EV_KEY events, and every key code we know.
            ioctl_int(self.fd, UI_SET_EVBIT, EV_KEY)
            for code in sorted(set(KEY.values())):
                ioctl_int(self.fd, UI_SET_KEYBIT, code)
            setup = struct.pack("<HHHH80sI", BUS_USB, 0x1234, 0x5678, 1,
                                name.encode()[:79], 0)
            fcntl.ioctl(self.fd, UI_DEV_SETUP, setup)
            fcntl.ioctl(self.fd, UI_DEV_CREATE)
        except OSError as exc:
            os.close(self.fd)
            sys.stderr.write("uinput-drive: could not create the device: %s\n" % exc)
            raise SystemExit(2)
        # The compositor needs a moment to open the new node before keys land.
        time.sleep(0.3)

    def _event(self, kind, code, value):
        now = time.time()
        sec, usec = int(now), int((now - int(now)) * 1e6)
        os.write(self.fd, struct.pack("<qqHHi", sec, usec, kind, code, value))

    def key(self, name, value):
        self._event(EV_KEY, KEY[name], value)

    def syn(self):
        self._event(EV_SYN, SYN_REPORT, 0)

    def tap_spec(self, spec, gap=0.03):
        """Tap a chord like 'super+Return' or a single key name."""
        parts = [part.strip().lower() for part in spec.split("+") if part.strip()]
        if not parts:
            raise ValueError("empty key spec")
        for part in parts:
            if part not in KEY:
                raise ValueError("unknown key %r (try --list-keys)" % part)
        mods = [part for part in parts if part in MODIFIERS]
        keys = [part for part in parts if part not in MODIFIERS]
        for part in mods:
            self.key(part, 1)
            self.syn()
        for part in keys:
            self.key(part, 1)
            self.syn()
        time.sleep(gap)
        for part in reversed(keys):
            self.key(part, 0)
            self.syn()
        for part in reversed(mods):
            self.key(part, 0)
            self.syn()
        time.sleep(gap)

    def type_text(self, text, gap=0.02):
        for char in text:
            shift = char.isupper()
            if char == " ":
                name = "space"
            elif char in SHIFTED:
                name, shift = SHIFTED[char]
            else:
                name = char.lower()
            if name not in KEY:
                raise ValueError("cannot type character %r" % char)
            if shift:
                self.key("leftshift", 1)
                self.syn()
            self.key(name, 1)
            self.syn()
            time.sleep(gap / 2)
            self.key(name, 0)
            self.syn()
            if shift:
                self.key("leftshift", 0)
                self.syn()
            time.sleep(gap / 2)

    def close(self):
        try:
            fcntl.ioctl(self.fd, UI_DEV_DESTROY)
        except OSError:
            pass
        os.close(self.fd)


def run_script(keyboard, path):
    with open(path) as handle:
        for number, raw in enumerate(handle, 1):
            line = raw.strip()
            if not line or line.startswith("#"):
                continue
            words = line.split(None, 1)
            action = words[0]
            rest = words[1] if len(words) > 1 else ""
            try:
                if action == "sleep":
                    time.sleep(float(rest))
                elif action == "tap":
                    keyboard.tap_spec(rest)
                elif action == "type":
                    keyboard.type_text(rest)
                else:
                    raise ValueError("unknown action %r" % action)
            except ValueError as exc:
                sys.stderr.write("%s:%d: %s\n" % (path, number, exc))
                raise SystemExit(1)


def main():
    parser = argparse.ArgumentParser(
        description="Drive a desktop through a virtual uinput keyboard.")
    parser.add_argument("action", nargs="?", choices=["tap", "type", "sleep"])
    parser.add_argument("value", nargs="?")
    parser.add_argument("--script", help="read tap/type/sleep lines from a file")
    parser.add_argument("--enter", action="store_true",
                        help="after 'type', press Return")
    parser.add_argument("--device-name", default="latticewm-test-keyboard")
    parser.add_argument("--list-keys", action="store_true",
                        help="print the key names this driver understands")
    args = parser.parse_args()

    if args.list_keys:
        for name in sorted(KEY):
            print(name)
        return

    if not args.script and not (args.action and args.value is not None):
        parser.print_help()
        raise SystemExit(1)

    keyboard = VirtualKeyboard(args.device_name)
    try:
        if args.script:
            run_script(keyboard, args.script)
        elif args.action == "tap":
            keyboard.tap_spec(args.value)
        elif args.action == "type":
            keyboard.type_text(args.value)
            if args.enter:
                keyboard.tap_spec("Return")
        elif args.action == "sleep":
            time.sleep(float(args.value))
    finally:
        keyboard.close()


if __name__ == "__main__":
    main()
