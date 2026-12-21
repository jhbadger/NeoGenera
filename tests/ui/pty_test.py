#!/usr/bin/env python3
"""pty_test.py -- run `bin/neogenera --ui` in a pseudo-terminal and check what a user would see.

A small VT100/xterm emulator replays the exact bytes the program writes (cursor addressing,
clear, UTF-8 text; colours are ignored), so this validates the screen diffing, the input parser
(keys, mouse, resize) and terminal setup/restore against a real tty.
"""
import os, pty, sys, time, select, struct, fcntl, termios, signal, re, tempfile, shutil, unicodedata

ROOT = os.path.dirname(os.path.dirname(os.path.dirname(os.path.abspath(__file__))))

class Term:
    def __init__(self, rows, cols):
        self.resize(rows, cols); self.buf = b""; self.cursor_visible = None
        self.alt_screen = False; self.mouse = False; self.raw = b""; self.apcs = []
    def resize(self, rows, cols):
        self.rows, self.cols = rows, cols
        self.grid = [[" "] * cols for _ in range(rows)]; self.r = self.c = 0
    def feed(self, data):
        self.raw += data; self.buf += data
        text = self.buf.decode("utf-8", errors="ignore") if False else None
        # decode what is complete; keep a trailing partial sequence for next time
        try:
            s = self.buf.decode("utf-8"); self.buf = b""
        except UnicodeDecodeError as e:
            s = self.buf[:e.start].decode("utf-8", errors="replace"); self.buf = self.buf[e.start:]
        i = 0
        while i < len(s):
            ch = s[i]
            if ch == "\x1b" and i + 1 < len(s) and s[i + 1] in "_P":      # APC / DCS (kitty graphics, XTVERSION)
                end = s.find("\x1b\\", i + 2)
                if end < 0: self.buf = s[i:].encode("utf-8"); return
                self.apcs.append(s[i + 2:end]); i = end + 2; continue
            if ch == "\x1b":
                m = re.compile(r"\x1b\[([?0-9;]*)([A-Za-z])").match(s, i)
                if not m:
                    if len(s) - i < 64 and "[" in s[i:i+2] + "[": self.buf = s[i:].encode("utf-8"); return
                    i += 1; continue
                params, final = m.group(1), m.group(2); i = m.end()
                if final == "H":
                    p = [int(x) if x else 1 for x in params.split(";")] if params else [1, 1]
                    self.r = min(self.rows - 1, p[0] - 1); self.c = min(self.cols - 1, (p[1] if len(p) > 1 else 1) - 1)
                elif final == "J":
                    self.grid = [[" "] * self.cols for _ in range(self.rows)]
                elif final in "hl" and params.startswith("?"):
                    on = final == "h"
                    for code in params[1:].split(";"):
                        if code == "25": self.cursor_visible = on
                        elif code == "1049": self.alt_screen = on
                        elif code in ("1000", "1003", "1006"): self.mouse = on
                continue
            if ch == "\r": self.c = 0
            elif ch == "\n": self.r = min(self.rows - 1, self.r + 1)
            elif unicodedata.combining(ch):                         # a combining mark joins the previous cell
                if 0 < self.c <= self.cols: self.grid[self.r][self.c - 1] += ch
            elif ch >= " ":
                if self.c < self.cols: self.grid[self.r][self.c] = ch
                self.c += 1
            i += 1
    def text(self): return "\n".join("".join(row).rstrip() for row in self.grid)
    def has(self, s): return s in self.text()

class Session:
    def __init__(self, rows=30, cols=100, home=None, env_extra=None, kitty=False):
        self.term = Term(rows, cols)
        self.kitty = kitty                     # answer the graphics probes the way kitty does
        # NEOGENERA_HOME keeps the settings file away from the real ~/.neogenera
        env = dict(os.environ, TERM="xterm-256color", COLORTERM="truecolor", USER="tester",
                   NEOGENERA_HOME=home or tempfile.mkdtemp(prefix="ng-pty-"))
        for k in ("KITTY_WINDOW_ID", "GHOSTTY_RESOURCES_DIR", "TERM_PROGRAM", "NG_GRAPHICS", "TMUX"): env.pop(k, None)
        env.update(env_extra or {})
        self.pid, self.fd = pty.fork()
        if self.pid == 0:
            os.chdir(ROOT); os.execvpe(os.path.join(ROOT, "bin/neogenera"), ["neogenera", "--ui"], env)
        self.set_size(rows, cols)
    def set_size(self, rows, cols):
        fcntl.ioctl(self.fd, termios.TIOCSWINSZ, struct.pack("HHHH", rows, cols, 0, 0))
    def pump(self, timeout=0.3):
        end = time.time() + timeout
        while time.time() < end:
            r, _, _ = select.select([self.fd], [], [], 0.05)
            if r:
                try: data = os.read(self.fd, 65536)
                except OSError: return False
                if not data: return False
                self.term.feed(data)
                if self.kitty: self.answer(data)
        return True
    def answer(self, data):
        if b"\x1b_Gi=31," in data: self.send("\x1b_Gi=31;OK\x1b\\")
        if b"\x1b[>q" in data: self.send("\x1bP>|kitty(0.35.2)\x1b\\")
        if b"\x1b[16t" in data: self.send("\x1b[6;20;10t")
        if b"\x1b[c" in data: self.send("\x1b[?62;22c")
    def wait_for(self, text, timeout=8):
        end = time.time() + timeout
        while time.time() < end:
            self.pump(0.2)
            if self.term.has(text): return True
        return False
    def send(self, data):
        os.write(self.fd, data.encode() if isinstance(data, str) else data)
    def locate(self, text):
        for r, row in enumerate(self.term.grid):
            line = "".join(cell[:1] for cell in row); c = line.find(text)   # one character per cell (no combining marks)
            if c >= 0: return r, c
        return None

failures = []
def check(name, ok):
    print(("PASS " if ok else "FAIL ") + name)
    if not ok: failures.append(name)

def quit_session(s):
    """Press F10 and wait for the process to exit; returns its wait status, or None if it did not."""
    s.send("\x1b[21~"); s.pump(0.3); s.send("y")      # F10, then confirm
    deadline = time.time() + 6
    while time.time() < deadline:
        s.pump(0.2)
        try:
            p, status = os.waitpid(s.pid, os.WNOHANG)
        except ChildProcessError:
            p, status = s.pid, 0
        if p: return status
    try: os.kill(s.pid, signal.SIGKILL)
    except OSError: pass
    return None

def clean_exit(status):
    return status is not None and os.WIFEXITED(status) and os.WEXITSTATUS(status) == 0

def settings_persistence(home):
    path = os.path.join(home, "settings.lisp")
    check("plain use does not create a settings file", not os.path.exists(path))
    s = Session(30, 100, home)
    s.wait_for("CL-USER>")
    s.send(":set theme green\r")
    check(":set theme applies at once", s.wait_for("theme is now green"))
    s.send(":set tile grid\r")
    check(":set tile-mode accepts a name prefix", s.wait_for("tile-mode is now grid"))
    s.send(":save-settings\r")
    check(":save-settings reports the file", s.wait_for("Settings saved to"))
    s.send("(+ 40 2)\r")
    check("evaluates after saving", s.wait_for("=> 42"))
    s.send(":settings\r")
    check(":settings opens the Settings window", s.wait_for("NeoGenera Settings") and s.term.has("[Save settings]"))
    pos = s.locate("( ) amber")
    if pos:
        r, c = pos
        s.send("\x1b[<0;%d;%dM\x1b[<0;%d;%dm" % (c + 3, r + 1, c + 3, r + 1))   # click the amber choice
        check("clicking a value in the Settings window applies it", s.wait_for("(x) amber") and s.term.has("Theme *"))
    else:
        check("found the amber choice to click", False)
    check("quitting exits cleanly", clean_exit(quit_session(s)))
    text = open(path).read().lower() if os.path.exists(path) else ""
    check("the settings file holds the saved theme and tile mode", ":theme :green" in text and ":tile-mode :grid" in text)
    check("an unsaved change is not written at exit", ":amber" not in text)
    check("history is kept for the next session", "(+ 40 2)" in text)

    s = Session(30, 100, home)
    check("saved settings are loaded at startup", s.wait_for("CL-USER>"))
    s.send(":set theme\r")
    check("the saved theme is in effect", s.wait_for("theme is green"))
    s.send(":set tile-mode\r")
    check("the saved tile mode is in effect", s.wait_for("tile-mode is grid"))
    found = False
    for _ in range(8):                                         # Up past the newer lines until the saved one shows
        s.send("\x1b[A"); s.pump(0.3)
        if s.term.has("CL-USER> (+ 40 2)"): found = True; break
    check("saved history is recalled with Up", found)
    s.send("\x15")
    check("second session exits cleanly", clean_exit(quit_session(s)))

def graphics_session():
    """A terminal that answers like kitty: a graph is sent with the kitty graphics protocol and shown as placeholder cells."""
    s = Session(30, 100, env_extra={"TERM": "xterm-kitty"}, kitty=True)
    check("starts in a kitty-like terminal", s.wait_for("CL-USER>"))
    s.send(":graphics\r")
    check("graphics are detected (kitty, cell size from the terminal)", s.wait_for("kitty graphics protocol") and s.wait_for("kitty(0.35.2)"))
    s.send("(graph-function (function sin) 0 6 :title \"Wave\")\r")
    check("a graph is drawn", s.wait_for("\U0010EEEE"))
    s.pump(0.5)
    sent = [a for a in s.term.apcs if a.startswith("Ga=T,U=1")]
    params = dict(kv.split("=", 1) for kv in sent[0].split(";")[0].split(",") if "=" in kv) if sent else {}
    # the picture is the 60 x 16 plot with margins for its title (1 row), the numbers of the y axis (a few columns) and of the x axis (1 row)
    check("the image is transmitted with a virtual placement",
          len(sent) > 0 and "f=24" in sent[0] and 60 < int(params.get("c", 0)) <= 72 and int(params.get("r", 0)) == 18)
    check("its cells are Unicode placeholders", "\U0010EEEE" in s.term.text())
    check("the image is not drawn as text", "\u28ff" not in s.term.text())
    status = quit_session(s)
    check("graphics session exits cleanly", clean_exit(status))
    check("the images are freed at exit", any(a.startswith("Ga=d,d=A") for a in s.term.apcs))

    # a plain terminal is not probed and gets the text plot
    s = Session(30, 100)
    s.wait_for("CL-USER>")
    s.send("(graph-function (function sin) 0 6 :title \"Plain\")\r")
    check("elsewhere a graph prints as a text plot", s.wait_for("Plain") and not any(a.startswith("G") for a in s.term.apcs))
    check("a plain terminal is not probed", b"\x1b_Gi=31" not in s.term.raw)
    check("plain session exits cleanly", clean_exit(quit_session(s)))

def demo_session():
    """The :Demo menu and an animated demo, with kitty graphics and with half blocks."""
    s = Session(30, 100, env_extra={"TERM": "xterm-kitty"}, kitty=True)
    s.wait_for("CL-USER>")
    s.send(":demo\r")
    check("the demo menu pops up", s.wait_for("Colour Circles") and s.wait_for("Munching Squares"))
    s.send("\r")
    check("choosing a demo opens it", s.wait_for("Space pause"))
    s.pump(0.3)
    before = len([a for a in s.term.apcs if a.startswith("Ga=T,U=1")])
    s.pump(1.0)
    frames = len([a for a in s.term.apcs if a.startswith("Ga=T,U=1")]) - before
    check("the demo animates by itself (%d frames in a second)" % frames, frames >= 8)
    # every image chunk is sent inside a synchronized update, so the terminal never shows a half-sent frame
    raw = s.term.raw; begin, end = b"\x1b[?2026h", b"\x1b[?2026l"
    starts = [m.start() for m in re.finditer(re.escape(b"\x1b_G"), raw)][-20:]
    check("frames are synchronized updates",
          len(starts) > 0 and all(raw.rfind(begin, 0, p) > raw.rfind(end, 0, p) for p in starts))
    s.send(" "); s.pump(0.3); paused_at = len([a for a in s.term.apcs if a.startswith("Ga=T,U=1")])
    s.pump(0.8)
    check("space pauses it", len([a for a in s.term.apcs if a.startswith("Ga=T,U=1")]) == paused_at and s.term.has("Space resume"))
    s.send("q")
    check("q closes the demo", s.wait_for("CL-USER>") and not s.term.has("Space"))
    check("demo session exits cleanly", clean_exit(quit_session(s)))

    s = Session(30, 100)
    s.wait_for("CL-USER>")
    s.send(":demo circles\r")
    check("a demo opens by name", s.wait_for("Space pause"))
    s.pump(0.3); n = len(s.term.raw); s.pump(1.0)
    check("half-block frames keep coming", len(s.term.raw) - n > 20000 and "▀" in s.term.text())
    check("F10 quits while a demo runs", clean_exit(quit_session(s)))

def games_session():
    """The :Games menu; Minichess played with the keyboard and the mouse; Blockfall falling by itself."""
    s = Session(30, 100, env_extra={"TERM": "xterm-kitty"}, kitty=True)
    s.wait_for("CL-USER>")
    s.send(":games\r")
    check("the games menu pops up", s.wait_for("Blockfall") and s.wait_for("Minichess") and s.wait_for("Reversi") and s.wait_for("Mines") and s.wait_for("Grognard"))
    s.send("\x1b[B\r")
    check("choosing Minichess opens it", s.wait_for("Gardner's Minichess") and s.wait_for("Your move."))
    s.pump(0.5)
    idle = len([a for a in s.term.apcs if a.startswith("Ga=T")])
    s.pump(1.0)
    check("an idle game sends no images", len([a for a in s.term.apcs if a.startswith("Ga=T")]) == idle)
    s.send("\x1b[A\x1b[B\r\x1b[A\r")                  # the cursor to c2, pick up the pawn, up to c3, put it down
    check("a move made with the keyboard is listed", s.wait_for(" 1. c2-c3"))
    check("the computer replies", s.wait_for("Your move.") and re.search(r" 1\. c2-c3 +\S", s.term.text()) is not None)
    pos = s.locate("[Hint]")
    if pos:
        r, c = pos
        s.send("\x1b[<0;%d;%dM\x1b[<0;%d;%dm" % (c + 2, r + 1, c + 2, r + 1))
        check("clicking [Hint] suggests a move", s.wait_for("Hint: "))
    else:
        check("found the [Hint] button", False)
    s.send("q")
    check("q closes the game", s.wait_for("CL-USER>") and not s.term.has("Minichess"))
    s.send(":games grognard\r")
    check("Grognard opens on its choice of battle", s.wait_for("Grognard: battles on squares") and s.wait_for("[Cowpens]"))
    check("Nightspire is on the list of battles", s.term.has("[Nightspire]"))
    check("Pickett's Charge is on the list of battles", s.term.has("[Pickett's Charge]"))
    sent = len([a for a in s.term.apcs if a.startswith("Ga=T")])
    s.send("1")                                       # play the British: the computer moves the Americans first
    end = time.time() + 60                            # its moves in sight of the British wait for a key
    while time.time() < end and not s.term.has("British: movement (you)"):
        if s.term.has("[Continue]"): s.send(" ")
        s.pump(0.2)
    check("the computer plays the Americans, then it's the British turn", s.wait_for("British: movement (you)", 2))
    check("the map is sent as an image", len([a for a in s.term.apcs if a.startswith("Ga=T")]) > sent)
    s.send("q")
    check("q closes Grognard", s.wait_for("CL-USER>") and not s.term.has("Grognard: battles"))
    check("games session exits cleanly", clean_exit(quit_session(s)))

    s = Session(30, 100)
    s.wait_for("CL-USER>")
    s.send(":games block\r")
    check("Blockfall opens by name", s.wait_for("BLOCKFALL") and s.wait_for("Score  0"))
    s.pump(0.3); n = len(s.term.raw); s.pump(1.5)
    check("pieces fall by themselves", len(s.term.raw) - n > 500)
    s.send(" ")
    check("Space drops the piece and scores", s.wait_for("Score  ") and not s.term.has("Score  0 "))
    check("F10 quits while a game runs", clean_exit(quit_session(s)))

def designer_session():
    """The Game Boy Tile Designer: opened by its command and by F9 A, drawn in with real mouse reports."""
    s = Session(30, 100)
    s.wait_for("CL-USER>")
    s.send(":Design Tiles hero 16x16\r")
    check(":Design Tiles NAME SIZE opens a designer", s.wait_for("16x16: 4 tiles") and s.term.has("hero"))
    r, c = s.locate("[]")                                        # the cursor, on the pixel 0, 0
    s.send("\x1b[<0;%d;%dM" % (c + 1, r + 1) + "\x1b[<32;%d;%dM" % (c + 7, r + 4) + "\x1b[<0;%d;%dm" % (c + 7, r + 4))
    s.pump(0.5)
    check("dragging the mouse draws and moves the cursor", s.locate("[]") == (r + 3, c + 6) and s.term.has("hero *"))
    s.send("y"); s.pump(0.3)
    check("copying the design marks it as kept", s.term.has("Copied") and not s.term.has("hero *"))
    s.send("q"); s.pump(0.3)
    check("q closes the designer", not s.term.has("16x16: 4 tiles"))
    s.send("\x1b[20~"); s.pump(0.3); s.send("a")
    check("F9 A opens an empty 8x8 design", s.wait_for("8x8: 1 tile"))
    check("F10 quits from the designer", clean_exit(quit_session(s)))

def paste_session():
    """Bracketed paste and F11 (give the mouse to the terminal for its own copy and paste)."""
    s = Session(30, 100)
    s.wait_for("CL-USER>")
    check("bracketed paste and button-motion tracking are turned on", b"\x1b[?2004h" in s.term.raw and b"\x1b[?1002h" in s.term.raw)
    s.send("\x1b[200~(list 1\r 2\r 3)\x1b[201~")
    s.pump(0.5)
    check("a multi-line paste is not evaluated line by line", not s.term.has("=> ("))
    s.send("\r")
    check("the pasted form evaluates whole", s.wait_for("(1 2 3)"))
    before = len(s.term.raw)
    s.send("\x1b[23~")                                       # F11
    check("F11 turns mouse reporting off", s.wait_for("Copy/paste mode") and b"\x1b[?1000l" in s.term.raw[before:])
    before = len(s.term.raw)
    s.send("\x1b")
    s.pump(0.5)
    check("a key gives the mouse back to NeoGenera", b"\x1b[?1000h" in s.term.raw[before:])
    check("paste session exits cleanly", clean_exit(quit_session(s)))

def main():
    home = tempfile.mkdtemp(prefix="ng-pty-")
    s = Session(30, 100, home)
    check("window system starts (title, prompt, who-line)", s.wait_for("CL-USER>") and s.term.has("Listener") and s.term.has("Package:"))
    check("alternate screen and mouse reporting enabled", s.term.alt_screen and s.term.mouse)
    check("cursor is shown for the input line", s.term.cursor_visible is True)

    s.send("(+ 1 2)\r")
    check("evaluating (+ 1 2) shows => 3", s.wait_for("=> 3"))
    s.send("(expt 2 100)\r")
    check("bignum result displayed", s.wait_for("=> 1267650600228229401496703205376"))
    s.send("(defvar *dv* 1)\r")
    s.wait_for("=> COMMON-LISP-USER::*DV*")
    s.send("(let ((*dv* 99)) (car 5))\r")
    check("an error enters the debugger in the window",
          s.wait_for("Error: The value 5 is not of type LIST") and s.wait_for("CL-USER debug 1>") and s.term.has("0: Return to the Listener"))
    s.send("(list :dv *dv*)\r")
    check("forms in the debugger see the bindings at the error", s.wait_for("=> (:DV 99)"))
    s.send("(format t \"hello~%\")\r")
    check("output goes to the pane", s.wait_for("hello"))
    s.send("0\r")
    check("restart 0 returns to the Listener", s.wait_for("; Back to the Listener"))
    s.send("(list :after *dv*)\r")
    check("the binding is undone after the restart", s.wait_for("=> (:AFTER 1)"))
    s.send("(list :n (accept 'integer :prompt \"Size\"))\r")
    check("accept prompts in the Listener", s.wait_for("Size (an integer):"))
    s.send("big\r")
    check("accept reports text of the wrong type", s.wait_for("big is not an integer"))
    s.send("12\r")
    check("accept returns the typed value", s.wait_for("=> (:N 12)"))

    # mouse: hover a result, then click it
    pos = s.locate("=> 3")
    if pos:
        r, c = pos
        s.send("\x1b[<35;%d;%dM" % (c + 4, r + 1))          # motion over the value (1-based coords)
        check("hover shows mouse documentation", s.wait_for("L: Describe"))
        s.send("\x1b[<0;%d;%dM\x1b[<0;%d;%dm" % (c + 4, r + 1, c + 4, r + 1))
        check("left click describes the object", s.wait_for("is of type fixnum"))
    else:
        check("found result to click", False)

    s.send(":help\r")
    check(":help lists commands", s.wait_for(":tile"))
    # the editor: open the source of MAPCAR from the Listener, edit, and close the window again
    s.send(":edit mapcar\r")
    check("editor opens at the definition of MAPCAR", s.wait_for("(defun mapcar (fn list &rest more)") and s.term.has("Editor:"))
    s.send("\x01XYZ")                                        # C-a then type: inserts at the start of the line
    check("typing edits the buffer (modified flag shown)", s.wait_for("XYZ(defun mapcar") and s.term.has("**"))
    s.send("\x1f")                                          # C-_ : undo
    check("undo reverts the edit", s.wait_for("--") )
    s.send("\x182")                                         # C-x 2: two views of the buffer
    s.pump(0.5)
    check("C-x 2 shows two views", s.term.text().count("(Lisp") >= 2)
    s.send("\x181")                                         # C-x 1
    s.pump(0.5)
    check("C-x 1 leaves one", s.term.text().count("(Lisp") == 1)
    s.send("\x1b%")                                         # ESC % is M-%: query replace
    check("M-% prompts for the text to replace", s.wait_for("Query replace:"))
    s.send("\x07")                                          # C-g
    s.send("\x18\x03")                                      # C-x C-c: close the editor window
    s.pump(0.6)
    check("closing the editor returns to the Listener", s.wait_for("CL-USER>") and not s.term.has("Editor:"))
    s.send("\x1b[19~")                                        # F8: next theme
    s.pump(0.5)
    s.send("(+ 20 22)\r")
    check("still responsive after a theme change", s.wait_for("=> 42"))

    # resize the terminal: the window system must relayout and keep the who-line on the last row
    s.set_size(20, 70); s.term.resize(20, 70)
    s.pump(1.0)
    ok = False
    end = time.time() + 6
    while time.time() < end and not ok:
        s.pump(0.3)
        ok = "Package:" in "".join(s.term.grid[19])
    check("resize relays out the screen (who-line on the new last row)", ok)
    s.send("(* 6 7)\r")
    check("works after resize", s.wait_for("=> 42"))

    # tab completion
    s.send("(defu\t")
    check("tab completes defun", s.wait_for("(defun"))
    s.send("\x15")                                           # C-u clears the line

    # processes: a background process in an endless loop must not freeze the window system
    s.send('(defvar *ctr* 0)\r')
    s.wait_for("=> *CTR*")
    s.send('(process-run-function "Counter" (lambda () (loop (setq *ctr* (+ *ctr* 1)))))\r')
    check("a background process starts", s.wait_for("#<PROCESS Counter"))
    s.pump(0.5)
    s.send("(list :big (> *ctr* 1000))\r")
    check("the Listener stays responsive while it runs, and it runs", s.wait_for("=> (:BIG T)"))
    check("the who-line counts the processes", s.wait_for("Processes: 2"))
    s.send(":peek\r")
    check("Peek shows the process", s.wait_for("Peek: Processes") and s.wait_for("Counter"))
    s.send("q")                                              # close Peek
    s.pump(0.5)
    s.send('(process-kill (find-process "Counter"))\r')
    check("the process can be killed", s.wait_for("=> T"))
    s.send('(process-run-function "Sleeper" (lambda () (process-sleep 1000)))\r')
    check("a second process starts", s.wait_for("#<PROCESS Sleeper"))

    # leave with F10 (with the Sleeper still alive) and verify the terminal is restored
    s.send("\x1b[21~"); s.pump(0.3); s.send("y")      # F10, then confirm
    deadline = time.time() + 6; exited = None
    while time.time() < deadline:
        s.pump(0.2)
        try:
            p, status = os.waitpid(s.pid, os.WNOHANG)
        except ChildProcessError:
            p, status = s.pid, 0
        if p: exited = status; break
    check("F10 exits cleanly", exited is not None and os.WIFEXITED(exited) and os.WEXITSTATUS(exited) == 0)
    raw = s.term.raw
    check("terminal state restored (alternate screen off, mouse off, cursor shown)",
          b"\x1b[?1049l" in raw and b"\x1b[?1000l" in raw and b"\x1b[?25h" in raw)
    if exited is None:
        try: os.kill(s.pid, signal.SIGKILL)
        except OSError: pass
    final_screen = s.term.text()
    try: settings_persistence(home)
    finally: shutil.rmtree(home, ignore_errors=True)
    graphics_session()
    paste_session()
    demo_session()
    games_session()
    designer_session()
    print("\n%d failure(s)" % len(failures))
    if failures:
        print("--- final screen ---"); print(final_screen)
    sys.exit(1 if failures else 0)

if __name__ == "__main__":
    main()
