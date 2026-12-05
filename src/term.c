/* term.c -- terminal backend: raw mode, UTF-8 output, key/mouse/resize input events.
 *
 * Events are returned to Lisp as lists:
 *   (:KEY code mods)                      code = code point, or a keyword (:UP :F5 ...)
 *   (:MOUSE kind col row button mods)     kind :PRESS :RELEASE :DRAG :MOVE :WHEEL-UP :WHEEL-DOWN; 0-based
 *   (:RESIZE rows cols)   (:EOF)
 *   (:PASTE string)                       text pasted while bracketed paste (2004) is on
 * mods is a bit mask: 1 shift, 2 meta/alt, 4 control.  Mouse reporting uses the
 * SGR (1006) encoding with any-motion tracking (1003); 1002 (button-motion) is asked for too, for
 * terminals such as Termux that have no 1003.  Bracketed paste (2004) makes a paste one event.  The input parser works on
 * an internal byte buffer, so it can be tested without a terminal (%TERM-PARSE).
 */
#include "neogenera.h"
#include <termios.h>
#include <unistd.h>
#include <poll.h>
#include <signal.h>
#include <errno.h>
#include <sys/ioctl.h>
#include <time.h>
#include <math.h>

static struct termios saved_tio;
static int term_active, atexit_set;
static volatile sig_atomic_t winch_flag;
static unsigned char ibuf[8192];
static size_t ilen;
static int in_paste;                      /* between ESC [ 200 ~ and ESC [ 201 ~ */
static int kitty_keys_on;                 /* we pushed the kitty keyboard mode (ESC [ > 1 u) and must pop it */
static char *pbuf; static size_t plen, pcap;

static void paste_append(const unsigned char *p, size_t n) {
  if (plen + n > pcap) { size_t c = pcap ? pcap : 1024; while (c < plen + n) c *= 2; char *nb = realloc(pbuf, c); if (!nb) return; pbuf = nb; pcap = c; }
  memcpy(pbuf + plen, p, n); plen += n;
}

#define MOUSE_ON  "\033[?1000h\033[?1002h\033[?1003h\033[?1006h"
#define MOUSE_OFF "\033[?1006l\033[?1003l\033[?1002l\033[?1000l"

static void on_winch(int s) { (void)s; winch_flag = 1; }

static void write_all(const char *p, size_t n) {
  while (n) {
    ssize_t w = write(1, p, n);
    if (w < 0) { if (errno == EINTR) continue; return; }
    p += w; n -= (size_t)w;
  }
}

void term_cleanup(void) {
  if (!term_active) return;
  const char *s = "\033[?2004l" MOUSE_OFF "\033[0m\033[?25h\033[?1049l";
  if (kitty_keys_on) { write_all("\033[<u", 4); kitty_keys_on = 0; }      /* pop the keyboard mode we pushed */
  write_all(s, strlen(s));
  tcsetattr(0, TCSAFLUSH, &saved_tio);
  term_active = 0;
}

PRIM(p_term_isatty) { UNUSED_ARGS; return BOOL(isatty(0) && isatty(1)); }

PRIM(p_term_init) {
  UNUSED_ARGS;
  if (!isatty(0) || !isatty(1)) return NIL;
  if (term_active) return TT;
  tcgetattr(0, &saved_tio);
  struct termios raw = saved_tio;
  cfmakeraw(&raw);
  raw.c_oflag |= OPOST;
  raw.c_cc[VMIN] = 1; raw.c_cc[VTIME] = 0;
  tcsetattr(0, TCSAFLUSH, &raw);
  struct sigaction sa; memset(&sa, 0, sizeof sa);
  sa.sa_handler = on_winch; sigaction(SIGWINCH, &sa, NULL);
  if (!atexit_set) { atexit(term_cleanup); atexit_set = 1; }
  const char *s = "\033[?1049h" MOUSE_ON "\033[?2004h\033[2J";
  write_all(s, strlen(s));
  term_active = 1;
  ilen = 0; in_paste = 0; plen = 0;
  return TT;
}

PRIM(p_term_restore) { UNUSED_ARGS; term_cleanup(); return NIL; }

PRIM(p_term_kitty_keys) {
  /* (%term-kitty-keys on): ask the terminal for the kitty keyboard protocol's "disambiguate" level, in which modified
     keys such as Shift-Return, Ctrl-Return and Meta-Return arrive as distinct ESC [ code ; mods u sequences, or give
     it back.  Terminals that do not know the sequence ignore it.  Returns whether the mode is now on. */
  UNUSED_ARGS;
  if (!term_active) return NIL;
  if (argv[0] != NIL && !kitty_keys_on) { write_all("\033[>1u", 5); kitty_keys_on = 1; }
  else if (argv[0] == NIL && kitty_keys_on) { write_all("\033[<u", 4); kitty_keys_on = 0; }
  return BOOL(kitty_keys_on);
}

PRIM(p_term_mouse) {
  /* (%term-mouse on): turn mouse reporting on or off.  Off, the terminal's own selection, copy and paste work. */
  UNUSED_ARGS;
  if (term_active) { const char *s = argv[0] != NIL ? MOUSE_ON : MOUSE_OFF; write_all(s, strlen(s)); }
  return argv[0] != NIL ? TT : NIL;
}

static void get_size(int *rows, int *cols) {
  struct winsize ws;
  *rows = 24; *cols = 80;
  if (ioctl(1, TIOCGWINSZ, &ws) == 0 && ws.ws_row > 0 && ws.ws_col > 0) { *rows = ws.ws_row; *cols = ws.ws_col; return; }
  const char *l = getenv("LINES"), *c = getenv("COLUMNS");
  if (l && atoi(l) > 0) *rows = atoi(l);
  if (c && atoi(c) > 0) *cols = atoi(c);
}

PRIM(p_term_size) {
  UNUSED_ARGS;
  int r, c; get_size(&r, &c);
  mv_vals[0] = FIX(r); mv_vals[1] = FIX(c); mv_count = 2;
  return mv_vals[0];
}

static size_t put_utf8(unsigned char *o, long c) {
  if (c < 0x80) { o[0] = (unsigned char)c; return 1; }
  if (c < 0x800) { o[0] = (unsigned char)(0xC0 | (c >> 6)); o[1] = (unsigned char)(0x80 | (c & 0x3F)); return 2; }
  if (c < 0x10000) { o[0] = (unsigned char)(0xE0 | (c >> 12)); o[1] = (unsigned char)(0x80 | ((c >> 6) & 0x3F)); o[2] = (unsigned char)(0x80 | (c & 0x3F)); return 3; }
  o[0] = (unsigned char)(0xF0 | (c >> 18)); o[1] = (unsigned char)(0x80 | ((c >> 12) & 0x3F)); o[2] = (unsigned char)(0x80 | ((c >> 6) & 0x3F)); o[3] = (unsigned char)(0x80 | (c & 0x3F)); return 4;
}

PRIM(p_term_write_codes) {
  /* (%term-write-codes vector) -- a vector (or adjustable vector with fill pointer) of code points */
  UNUSED_ARGS;
  Obj v = argv[0]; size_t n; Obj data;
  if (IS_TYPE(v, T_VECTOR)) { data = v; n = OBJ_NWORDS(v); }
  else if (IS_TYPE(v, T_ADVEC) && SLOT(v, AV_DISP) == NIL && VECTORP(SLOT(v, AV_DATA))) { data = SLOT(v, AV_DATA); n = (size_t)UNFIX(SLOT(v, AV_FILL)); }
  else type_error("VECTOR", v);
  unsigned char *buf = malloc(n * 4 + 1);
  size_t len = 0;
  for (size_t i = 0; i < n; i++) { Obj c = SLOT(data, i); if (FIXP(c) && UNFIX(c) >= 0 && UNFIX(c) < 0x110000) len += put_utf8(buf + len, UNFIX(c)); }
  write_all((char *)buf, len);
  free(buf);
  return FIX((SObj)len);
}

/* ---- input parsing ----------------------------------------------------- */
static Obj kw(const char *n) { return intern_kw(n); }
static Obj mk_key(long code, int mods) { return list3(kw("KEY"), FIX(code), FIX(mods)); }
static Obj mk_keysym(const char *name, int mods) { return list3(kw("KEY"), kw(name), FIX(mods)); }

static const char *tilde_key(int n) {
  switch (n) {
  case 1: case 7: return "HOME"; case 2: return "INSERT"; case 3: return "DELETE"; case 4: case 8: return "END";
  case 5: return "PGUP"; case 6: return "PGDN"; case 11: return "F1"; case 12: return "F2"; case 13: return "F3"; case 14: return "F4";
  case 15: return "F5"; case 17: return "F6"; case 18: return "F7"; case 19: return "F8"; case 20: return "F9"; case 21: return "F10";
  case 23: return "F11"; case 24: return "F12"; default: return NULL;
  }
}
static void consume(size_t n) { memmove(ibuf, ibuf + n, ilen - n); ilen -= n; }

/* returns 1 event produced (*out; NIL if the bytes were ignored), 0 need more, 2 lone ESC pending */
static Obj take_paste(void) { Obj s = make_string_utf8(pbuf ? pbuf : "", plen); plen = 0; in_paste = 0; return list2(kw("PASTE"), s); }

static int parse_one(Obj *out) {
  *out = NIL;
  if (ilen == 0) return 0;
  if (in_paste) {                          /* collect the pasted bytes up to ESC [ 201 ~ */
    for (size_t i = 0; i + 6 <= ilen; i++)
      if (memcmp(ibuf + i, "\033[201~", 6) == 0) { paste_append(ibuf, i); consume(i + 6); *out = take_paste(); return 1; }
    size_t keep = ilen < 5 ? ilen : 5;      /* the end marker may be split across reads */
    paste_append(ibuf, ilen - keep); consume(ilen - keep);
    return 0;
  }
  unsigned char b = ibuf[0];
  if (b != 0x1b) {
    int need = b >= 0xF0 ? 4 : b >= 0xE0 ? 3 : b >= 0xC0 ? 2 : 1;
    if ((size_t)need > ilen) return 0;
    long code = need == 4 ? (b & 7) : need == 3 ? (b & 15) : need == 2 ? (b & 31) : b;
    for (int i = 1; i < need; i++) code = (code << 6) | (ibuf[i] & 0x3F);
    consume((size_t)need);
    *out = mk_key(code, 0);
    return 1;
  }
  if (ilen == 1) return 2;
  unsigned char c = ibuf[1];
  /* replies the terminal sends on its own (kitty graphics APC "ESC _ G ... ESC \", DCS "ESC P > | ... ESC \"):
     swallow them so they never turn into keys */
  if ((c == '_' && ilen >= 3 && ibuf[2] == 'G') || (c == 'P' && ilen >= 3 && (ibuf[2] == '>' || ibuf[2] == '1' || ibuf[2] == '0'))) {
    for (size_t i = 2; i + 1 < ilen; i++)
      if (ibuf[i] == 0x1b && ibuf[i + 1] == '\\') { consume(i + 2); return 1; }
    return ilen >= sizeof ibuf / 2 ? (consume(ilen), 1) : 0;
  }
  if (c == '[') {
    size_t i = 2;
    while (i < ilen && !(ibuf[i] >= 0x40 && ibuf[i] <= 0x7e)) i++;
    if (i >= ilen) return 0;
    unsigned char fin = ibuf[i];
    char params[64]; size_t pl = i - 2 < 63 ? i - 2 : 63;
    memcpy(params, ibuf + 2, pl); params[pl] = 0;
    consume(i + 1);
    if (params[0] == '<' && (fin == 'M' || fin == 'm')) {
      int b2, x, y;
      if (sscanf(params + 1, "%d;%d;%d", &b2, &x, &y) == 3) {
        int btn = b2 & 3, mods = ((b2 & 4) ? 1 : 0) | ((b2 & 8) ? 2 : 0) | ((b2 & 16) ? 4 : 0);
        const char *kind; int button = btn;
        if (b2 & 64) { kind = (b2 & 1) ? "WHEEL-DOWN" : "WHEEL-UP"; button = 0; }
        else if (b2 & 32) { kind = btn == 3 ? "MOVE" : "DRAG"; }
        else kind = fin == 'M' ? "PRESS" : "RELEASE";
        *out = cons(kw("MOUSE"), cons(kw(kind), cons(FIX(x - 1), cons(FIX(y - 1), cons(FIX(button), cons(FIX(mods), NIL))))));
      }
      return 1;
    }
    /* parameters: up to four numbers separated by ';'.  A ':' starts sub-parameters (kitty's alternate keys, event
       types), which are skipped. */
    int pv[4] = {0, 0, 0, 0}, np = 0;
    { const char *p = params;
      while (*p && np < 4) {
        int v = 0;
        while (*p >= '0' && *p <= '9') { v = v * 10 + (*p - '0'); p++; }
        pv[np++] = v;
        while (*p && *p != ';') p++;                  /* skip ':' sub-parameters (or anything else) */
        if (*p == ';') p++; else break;
      } }
    int p1 = pv[0], p2 = pv[1];
    int mods = p2 > 1 ? (p2 - 1) & 7 : 0;             /* xterm: 1 + (shift 1, alt 2, ctrl 4); kitty adds super 8 ... */
    const char *name = NULL;
    if (params[0] == '?') return 1;                   /* a reply to a query (kitty keyboard flags, DA1 ...): not a key */
    if (fin == 'u') {
      /* the kitty keyboard protocol (ESC [ code ; mods u) as a terminal sends it once asked with %TERM-KITTY-KEYS.
         Super/hyper/meta-modified keys belong to the terminal or the OS: dropped.  Lock bits are ignored. */
      if (p2 > 1 && (((p2 - 1) & 0x38) != 0)) return 1;
      if (p1 <= 0 || p1 >= 57344) return 1;           /* private-use code points: caps lock, media keys, ... */
      if (p1 == 47 && mods == 4) p1 = 95;             /* Ctrl-/ is what a legacy terminal sends as Ctrl-_ (undo) */
      *out = mk_key(p1, mods);
      return 1;
    }
    if (fin == '~' && p1 == 27 && np >= 3 && pv[2] > 0) {
      /* xterm's modifyOtherKeys form ESC [ 27 ; mods ; code ~ (Ghostty sends it for modified Return) */
      *out = mk_key(pv[2], mods);
      return 1;
    }
    switch (fin) {
    case 'A': name = "UP"; break; case 'B': name = "DOWN"; break; case 'C': name = "RIGHT"; break; case 'D': name = "LEFT"; break;
    case 'H': name = "HOME"; break; case 'F': name = "END"; break;
    case 'P': name = "F1"; break; case 'Q': name = "F2"; break; case 'R': name = "F3"; break; case 'S': name = "F4"; break;
    case 'Z': *out = mk_key(9, 1); return 1;
    case '~': name = tilde_key(p1); break;
    default: break;
    }
    if (fin == '~' && p1 == 200) { in_paste = 1; plen = 0; return 1; }
    if (fin == '~' && p1 == 201) return 1;   /* a stray end marker */
    if (name) *out = mk_keysym(name, mods);
    return 1;
  }
  if (c == 'O') {
    if (ilen < 3) return 0;
    unsigned char d = ibuf[2]; const char *name = NULL;
    switch (d) { case 'A': name = "UP"; break; case 'B': name = "DOWN"; break; case 'C': name = "RIGHT"; break; case 'D': name = "LEFT"; break;
                 case 'H': name = "HOME"; break; case 'F': name = "END"; break; case 'P': name = "F1"; break; case 'Q': name = "F2"; break;
                 case 'R': name = "F3"; break; case 'S': name = "F4"; break; default: break; }
    consume(3);
    if (name) *out = mk_keysym(name, 0);
    return 1;
  }
  /* ESC <char>: Meta-char (ESC ESC is Meta-Escape) */
  int need = c >= 0xF0 ? 4 : c >= 0xE0 ? 3 : c >= 0xC0 ? 2 : 1;
  if ((size_t)(1 + need) > ilen) return 0;
  long code = need == 4 ? (c & 7) : need == 3 ? (c & 15) : need == 2 ? (c & 31) : c;
  for (int i = 1; i < need; i++) code = (code << 6) | (ibuf[1 + i] & 0x3F);
  consume((size_t)(1 + need));
  *out = mk_key(code, 2);
  return 1;
}

PRIM(p_term_parse) {
  /* (%term-parse bytes-string) -> list of events; for tests, never touches the terminal */
  UNUSED_ARGS;
  if (!STRINGP(argv[0])) type_error("STRING", argv[0]);
  ilen = 0;
  size_t n; const char *u = str_c(argv[0], &n); if (n > sizeof ibuf) n = sizeof ibuf;
  memcpy(ibuf, u, n); ilen = n;
  Obj head = NIL, tail = NIL, ev;
  for (;;) {
    int r = parse_one(&ev);
    if (r == 0) break;
    if (r == 2) { consume(1); ev = mk_key(27, 0); }
    if (ev == NIL) continue;
    Obj cell = cons(ev, NIL);
    if (head == NIL) head = cell; else CDR(tail) = cell;
    tail = cell;
  }
  if (in_paste) {                          /* an unterminated paste: what came of it */
    paste_append(ibuf, ilen);
    Obj cell = cons(take_paste(), NIL);
    if (head == NIL) head = cell; else CDR(tail) = cell;
  }
  ilen = 0;
  return head;
}

static long now_ms(void) { struct timespec ts; clock_gettime(CLOCK_MONOTONIC, &ts); return (long)ts.tv_sec * 1000 + ts.tv_nsec / 1000000; }

PRIM(p_term_read_event) {
  /* (%term-read-event timeout-ms) -> event or NIL on timeout */
  UNUSED_ARGS;
  long timeout = FIXP(argv[0]) ? (long)UNFIX(argv[0]) : -1;
  long deadline = timeout < 0 ? -1 : now_ms() + timeout;
  for (;;) {
    if (winch_flag) { winch_flag = 0; int r, c; get_size(&r, &c); return list3(kw("RESIZE"), FIX(r), FIX(c)); }
    Obj ev;
    int r = parse_one(&ev);
    if (r == 1) { if (ev == NIL) continue; return ev; }
    long wait;
    if (r == 2) wait = 30;
    else if (deadline < 0) wait = 100;
    else { wait = deadline - now_ms(); if (wait < 0) wait = 0; if (wait > 100) wait = 100; }
    struct pollfd pf = { 0, POLLIN, 0 };
    int tok = proc_blocking_begin();                 /* other processes run while the terminal is idle */
    int pr = poll(&pf, 1, (int)wait);
    proc_blocking_end(tok);
    if (pr > 0) {
      if (ilen >= sizeof ibuf) ilen = 0;
      ssize_t n = read(0, ibuf + ilen, sizeof ibuf - ilen);
      if (n == 0) return list1(kw("EOF"));
      if (n > 0) ilen += (size_t)n;
      continue;
    }
    if (r == 2) { consume(1); return mk_key(27, 0); }
    if (deadline >= 0 && now_ms() >= deadline && !winch_flag) return NIL;
  }
}

/* ---- graphics: probing the terminal, sending images (kitty graphics protocol) -------------------------- */

static long now_ms2(void) { struct timespec ts; clock_gettime(CLOCK_MONOTONIC, &ts); return (long)ts.tv_sec * 1000 + ts.tv_nsec / 1000000; }

static const char *mem_find(const unsigned char *h, size_t hn, const char *needle) {
  size_t nn = strlen(needle);
  for (size_t i = 0; i + nn <= hn; i++) if (memcmp(h + i, needle, nn) == 0) return (const char *)h + i;
  return NULL;
}

PRIM(p_term_graphics_probe) {
  /* (%term-graphics-probe timeout-ms) -> (graphics-ok terminal-name cell-width cell-height)
     Asks the terminal (in raw mode) whether it accepts kitty graphics, what it is (XTVERSION) and its cell size
     in pixels, then waits for the primary device attributes reply, which every terminal sends, as the end
     marker.  Anything else that arrives meanwhile (keys typed) is kept for the input parser. */
  UNUSED_ARGS;
  if (!term_active) return NIL;
  long timeout = FIXP(argv[0]) ? (long)UNFIX(argv[0]) : 500;
  const char *q = "\033_Gi=31,s=1,v=1,a=q,t=d,f=24;AAAA\033\\\033[>q\033[16t\033[c";
  write_all(q, strlen(q));
  static unsigned char rb[4096]; size_t rn = 0;
  long deadline = now_ms2() + timeout;
  int done = 0;
  while (!done && rn < sizeof rb) {
    long wait = deadline - now_ms2(); if (wait <= 0) break;
    struct pollfd pf = { 0, POLLIN, 0 };
    if (poll(&pf, 1, (int)wait) <= 0) continue;
    ssize_t n = read(0, rb + rn, sizeof rb - rn);
    if (n <= 0) break;
    rn += (size_t)n;
    for (size_t i = 0; i + 2 < rn; i++)            /* DA1 reply: ESC [ ? ... c */
      if (rb[i] == 0x1b && rb[i + 1] == '[' && rb[i + 2] == '?') {
        size_t j = i + 3; while (j < rn && ((rb[j] >= '0' && rb[j] <= '9') || rb[j] == ';')) j++;
        if (j < rn && rb[j] == 'c') { done = 1; break; }
      }
  }
  int ok = mem_find(rb, rn, "\033_Gi=31;OK") != NULL;
  char name[128] = "";
  const char *v = mem_find(rb, rn, "\033P>|");
  if (v) {
    v += 4; size_t k = 0;
    while ((const unsigned char *)v < rb + rn && *v != 0x1b && k < sizeof name - 1) name[k++] = *v++;
    name[k] = 0;
  }
  int cw = 0, ch = 0;
  struct winsize ws;
  if (ioctl(1, TIOCGWINSZ, &ws) == 0 && ws.ws_col > 0 && ws.ws_row > 0 && ws.ws_xpixel > 0 && ws.ws_ypixel > 0) {
    cw = ws.ws_xpixel / ws.ws_col; ch = ws.ws_ypixel / ws.ws_row;
  } else {
    const char *t = mem_find(rb, rn, "\033[6;");
    if (t) { int h = 0, w = 0; if (sscanf(t + 4, "%d;%dt", &h, &w) == 2) { ch = h; cw = w; } }
  }
  /* keep whatever is not a reply (keys typed during the probe) for the input parser */
  for (size_t i = 0; i < rn; ) {
    if (rb[i] == 0x1b && i + 1 < rn && (rb[i + 1] == '_' || rb[i + 1] == 'P')) {     /* APC / DCS reply */
      size_t j = i + 2; while (j + 1 < rn && !(rb[j] == 0x1b && rb[j + 1] == '\\')) j++;
      i = j + 2; continue;
    }
    if (rb[i] == 0x1b && i + 2 < rn && rb[i + 1] == '[' && (rb[i + 2] == '?' || rb[i + 2] == '6')) {   /* DA1, cell size */
      size_t j = i + 2; while (j < rn && !(rb[j] >= 0x40 && rb[j] <= 0x7e && rb[j] != '?')) j++;
      if (j < rn && (rb[j] == 'c' || rb[j] == 't')) { i = j + 1; continue; }
    }
    if (ilen < sizeof ibuf) ibuf[ilen++] = rb[i];
    i++;
  }
  Obj nm = make_cstring(name);
  return cons(BOOL(ok), cons(nm, cons(FIX(cw), cons(FIX(ch), NIL))));
}

static const char b64[] = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

static void send_image(long id, const unsigned char *px, long w, long h, long cols, long rows, int placeholder) {
  size_t n = (size_t)(w * h * 3);
  size_t enc_len = (n + 2) / 3 * 4;
  char *enc = malloc(enc_len + 1);
  size_t k = 0;
  for (size_t i = 0; i < n; i += 3) {
    unsigned v = (unsigned)px[i] << 16 | (i + 1 < n ? (unsigned)px[i + 1] << 8 : 0) | (i + 2 < n ? px[i + 2] : 0);
    enc[k++] = b64[(v >> 18) & 63]; enc[k++] = b64[(v >> 12) & 63];
    enc[k++] = i + 1 < n ? b64[(v >> 6) & 63] : '='; enc[k++] = i + 2 < n ? b64[v & 63] : '=';
  }
  char head[256];
  const size_t chunk = 4096;
  for (size_t off = 0; off < k || off == 0; off += chunk) {
    size_t len = k - off < chunk ? k - off : chunk;
    int more = off + len < k;
    int hl;
    if (off == 0) {
      if (placeholder)
        hl = snprintf(head, sizeof head, "\033_Ga=T,U=1,q=2,f=24,i=%ld,s=%ld,v=%ld,c=%ld,r=%ld,m=%d;", id, w, h, cols, rows, more);
      else
        hl = snprintf(head, sizeof head, "\033_Ga=T,q=2,f=24,s=%ld,v=%ld,c=%ld,r=%ld,m=%d;", w, h, cols, rows, more);
    } else hl = snprintf(head, sizeof head, "\033_Gm=%d;", more);
    write_all(head, (size_t)hl);
    write_all(enc + off, len);
    write_all("\033\\", 2);
    if (!more) break;
  }
  free(enc);
}

static void need_image(Obj s, Obj w, Obj h) {
  if (!STRINGP(s)) type_error("STRING", s);
  if (!FIXP(w) || !FIXP(h) || UNFIX(w) <= 0 || UNFIX(h) <= 0) lisp_error("image size must be positive fixnums");
  if (!IS_TYPE(s, T_STRING)) type_error("STRING (of bytes)", s);
  if ((long)NSTR_LEN(s) < UNFIX(w) * UNFIX(h) * 3) lisp_error("image pixel string too short");
}

PRIM(p_term_image_send) {
  /* (%term-image-send id pixels width height cols rows): transmit an RGB image and give it a virtual placement
     of COLS x ROWS cells, for Unicode placeholder cells to show */
  UNUSED_ARGS;
  need_image(argv[1], argv[2], argv[3]);
  if (term_active) send_image((long)UNFIX(argv[0]), (const unsigned char *)NSTR_DATA(argv[1]), (long)UNFIX(argv[2]), (long)UNFIX(argv[3]),
                              (long)UNFIX(argv[4]), (long)UNFIX(argv[5]), 1);
  return NIL;
}

PRIM(p_term_image_inline) {
  /* (%term-image-inline pixels width height cols rows): show an image at the cursor (line mode, no window system) */
  UNUSED_ARGS;
  need_image(argv[0], argv[1], argv[2]);
  fflush(stdout);
  send_image(0, (const unsigned char *)NSTR_DATA(argv[0]), (long)UNFIX(argv[1]), (long)UNFIX(argv[2]), (long)UNFIX(argv[3]), (long)UNFIX(argv[4]), 0);
  return NIL;
}

/* ---- graphics: Sixel (line mode in Termux, xterm, foot ...) ------------------------------------------------
   A Sixel image is drawn at the cursor in bands six pixels high; each band is written once per colour it uses,
   as characters 63 + (a bit per pixel row), run-length compressed with "!count".  Sixel allows at most 256
   colours, so the image is first scaled to the size it will cover and its colours reduced: kept exactly when it
   has at most 256, otherwise by median cut over 15-bit colours. */

typedef struct { char *p; size_t n, cap; } SxBuf;

static void sx_put(SxBuf *b, const char *s, size_t n) {
  if (b->n + n > b->cap) {
    size_t c = b->cap ? b->cap : 65536; while (c < b->n + n) c *= 2;
    char *nb = realloc(b->p, c); if (!nb) lisp_error("out of memory encoding a Sixel image");
    b->p = nb; b->cap = c;
  }
  memcpy(b->p + b->n, s, n); b->n += n;
}
static void sx_str(SxBuf *b, const char *s) { sx_put(b, s, strlen(s)); }
static void sx_num(SxBuf *b, long v) { char t[24]; int n = snprintf(t, sizeof t, "%ld", v); sx_put(b, t, (size_t)n); }

/* Scale W x H RGB pixels to OW x OH by area averaging (each output pixel the mean of the source it covers). */
static unsigned char *sx_resample(const unsigned char *px, long w, long h, long ow, long oh) {
  unsigned char *out = malloc((size_t)(ow * oh * 3));
  if (!out) lisp_error("out of memory scaling an image");
  if (ow == w && oh == h) { memcpy(out, px, (size_t)(w * h * 3)); return out; }
  float *tmp = malloc(sizeof(float) * (size_t)(ow * h * 3));
  if (!tmp) { free(out); lisp_error("out of memory scaling an image"); }
  double sx = (double)w / ow, sy = (double)h / oh;
  for (long ox = 0; ox < ow; ox++) {                     /* horizontally: W x H -> OW x H */
    double s0 = ox * sx, s1 = (ox + 1) * sx;
    long i0 = (long)s0, i1 = (long)ceil(s1); if (i1 > w) i1 = w;
    for (long y = 0; y < h; y++) {
      double acc[3] = { 0, 0, 0 };
      for (long ix = i0; ix < i1; ix++) {
        double wt = (s1 < ix + 1 ? s1 : ix + 1) - (s0 > ix ? s0 : ix);
        const unsigned char *p = px + (y * w + ix) * 3;
        acc[0] += wt * p[0]; acc[1] += wt * p[1]; acc[2] += wt * p[2];
      }
      float *t = tmp + (y * ow + ox) * 3;
      for (int k = 0; k < 3; k++) t[k] = (float)(acc[k] / (s1 - s0));
    }
  }
  for (long oy = 0; oy < oh; oy++) {                     /* vertically: OW x H -> OW x OH */
    double s0 = oy * sy, s1 = (oy + 1) * sy;
    long i0 = (long)s0, i1 = (long)ceil(s1); if (i1 > h) i1 = h;
    for (long x = 0; x < ow; x++) {
      double acc[3] = { 0, 0, 0 };
      for (long iy = i0; iy < i1; iy++) {
        double wt = (s1 < iy + 1 ? s1 : iy + 1) - (s0 > iy ? s0 : iy);
        const float *t = tmp + (iy * ow + x) * 3;
        acc[0] += wt * t[0]; acc[1] += wt * t[1]; acc[2] += wt * t[2];
      }
      unsigned char *o = out + (oy * ow + x) * 3;
      for (int k = 0; k < 3; k++) { double v = acc[k] / (s1 - s0) + 0.5; o[k] = (unsigned char)(v > 255 ? 255 : v < 0 ? 0 : v); }
    }
  }
  free(tmp);
  return out;
}

/* median cut over a histogram of 15-bit colours */
static int sx_axis;
static int sx_chan(int c, int axis) { return (c >> (10 - 5 * axis)) & 31; }
static int sx_cmp(const void *a, const void *b) { return sx_chan(*(const int *)a, sx_axis) - sx_chan(*(const int *)b, sx_axis); }

/* Reduce N pixels to at most 256 colours: fills PAL (r, g, b triples) and IDX (a palette index per pixel);
   returns the number of colours. */
static int sx_quantize(const unsigned char *px, size_t n, unsigned char pal[256][3], unsigned char *idx) {
  /* exact, when there are few colours (an open-addressing table of 1024 slots) */
  static long key[1024]; static int val[1024];
  for (int i = 0; i < 1024; i++) key[i] = -1;
  int nc = 0; size_t i;
  for (i = 0; i < n; i++) {
    long c = (long)px[i * 3] << 16 | px[i * 3 + 1] << 8 | px[i * 3 + 2];
    unsigned hsh = (unsigned)((c * 2654435761u) >> 8) & 1023;
    while (key[hsh] != -1 && key[hsh] != c) hsh = (hsh + 1) & 1023;
    if (key[hsh] == -1) {
      if (nc == 256) break;
      key[hsh] = c; val[hsh] = nc;
      pal[nc][0] = (unsigned char)(c >> 16); pal[nc][1] = (unsigned char)(c >> 8); pal[nc][2] = (unsigned char)c;
      nc++;
    }
    idx[i] = (unsigned char)val[hsh];
  }
  if (i == n) return nc;
  /* median cut */
  static long hist[32768]; static int cols[32768]; static unsigned char lut[32768];
  memset(hist, 0, sizeof hist);
  for (i = 0; i < n; i++) hist[(px[i * 3] >> 3) << 10 | (px[i * 3 + 1] >> 3) << 5 | px[i * 3 + 2] >> 3]++;
  int m = 0;
  for (int c = 0; c < 32768; c++) if (hist[c]) cols[m++] = c;
  int lo[256], hi[256], nb = 1; lo[0] = 0; hi[0] = m;
  while (nb < 256) {
    int best = -1; double bscore = 0; int baxis = 0;
    for (int b = 0; b < nb; b++) {
      if (hi[b] - lo[b] < 2) continue;
      int mn[3] = { 31, 31, 31 }, mx[3] = { 0, 0, 0 }; long cnt = 0;
      for (int k = lo[b]; k < hi[b]; k++)
        for (int a = 0; a < 3; a++) { int v = sx_chan(cols[k], a); if (v < mn[a]) mn[a] = v; if (v > mx[a]) mx[a] = v; }
      for (int k = lo[b]; k < hi[b]; k++) cnt += hist[cols[k]];
      int ax = 0; for (int a = 1; a < 3; a++) if (mx[a] - mn[a] > mx[ax] - mn[ax]) ax = a;
      double score = (double)(mx[ax] - mn[ax]) * (mx[ax] - mn[ax]) * pow((double)cnt, 0.25);
      if (score > bscore) { bscore = score; best = b; baxis = ax; }
    }
    if (best < 0) break;
    sx_axis = baxis;
    qsort(cols + lo[best], (size_t)(hi[best] - lo[best]), sizeof(int), sx_cmp);
    long total = 0, half = 0;
    for (int k = lo[best]; k < hi[best]; k++) total += hist[cols[k]];
    int cut = lo[best] + 1;
    for (int k = lo[best]; k < hi[best] - 1; k++) { half += hist[cols[k]]; cut = k + 1; if (half * 2 >= total) break; }
    lo[nb] = cut; hi[nb] = hi[best]; hi[best] = cut; nb++;
  }
  for (int b = 0; b < nb; b++) {
    double s[3] = { 0, 0, 0 }; double cnt = 0;
    for (int k = lo[b]; k < hi[b]; k++) {
      int c = cols[k]; double h = (double)hist[c];
      for (int a = 0; a < 3; a++) s[a] += h * (sx_chan(c, a) * 8 + 4);
      cnt += h; lut[c] = (unsigned char)b;
    }
    for (int a = 0; a < 3; a++) { double v = s[a] / cnt + 0.5; pal[b][a] = (unsigned char)(v > 255 ? 255 : v); }
  }
  for (i = 0; i < n; i++) idx[i] = lut[(px[i * 3] >> 3) << 10 | (px[i * 3 + 1] >> 3) << 5 | px[i * 3 + 2] >> 3];
  return nb;
}

static void sx_run(SxBuf *b, int ch, long count) {
  if (count <= 0) return;
  char c = (char)(63 + ch);
  if (count > 3) { sx_put(b, "!", 1); sx_num(b, count); sx_put(b, &c, 1); }
  else for (long k = 0; k < count; k++) sx_put(b, &c, 1);
}

/* The Sixel sequence (DCS ... ST) for W x H RGB pixels shown as OW x OH pixels; the caller frees B->p. */
static void sixel_encode(SxBuf *b, const unsigned char *px, long w, long h, long ow, long oh) {
  unsigned char *img = sx_resample(px, w, h, ow, oh);
  size_t n = (size_t)(ow * oh);
  unsigned char *idx = malloc(n), (*pal)[3] = malloc(256 * 3), *bits = malloc((size_t)(256 * ow));
  if (!idx || !pal || !bits) { free(img); free(idx); free(pal); free(bits); lisp_error("out of memory encoding a Sixel image"); }
  int nc = sx_quantize(img, n, pal, idx);
  free(img);
  sx_str(b, "\033P0;1;0q\"1;1;"); sx_num(b, ow); sx_put(b, ";", 1); sx_num(b, oh);      /* transparent background, 1:1 pixels */
  for (int c = 0; c < nc; c++) {
    sx_put(b, "#", 1); sx_num(b, c); sx_put(b, ";2;", 3);
    for (int a = 0; a < 3; a++) { if (a) sx_put(b, ";", 1); sx_num(b, (pal[c][a] * 100 + 127) / 255); }
  }
  for (long y0 = 0; y0 < oh; y0 += 6) {
    unsigned char used[256]; memset(used, 0, sizeof used);
    for (long y = y0; y < y0 + 6 && y < oh; y++)
      for (long x = 0; x < ow; x++) {
        int c = idx[y * ow + x];
        if (!used[c]) { used[c] = 1; memset(bits + (size_t)c * ow, 0, (size_t)ow); }
        bits[(size_t)c * ow + x] |= (unsigned char)(1 << (y - y0));
      }
    int first = 1;
    for (int c = 0; c < nc; c++) {
      if (!used[c]) continue;
      if (!first) sx_put(b, "$", 1);
      first = 0;
      sx_put(b, "#", 1); sx_num(b, c);
      const unsigned char *row = bits + (size_t)c * ow;
      long end = ow; while (end > 0 && row[end - 1] == 0) end--;       /* trailing empty sixels are not written */
      long x = 0;
      while (x < end) { long r = x; while (r < end && row[r] == row[x]) r++; sx_run(b, row[x], r - x); x = r; }
    }
    if (y0 + 6 < oh) sx_put(b, "-", 1);
  }
  sx_str(b, "\033\\");
  free(idx); free(pal); free(bits);
}

static void need_out_size(Obj ow, Obj oh) {
  if (!FIXP(ow) || !FIXP(oh) || UNFIX(ow) <= 0 || UNFIX(oh) <= 0 || UNFIX(ow) > 8192 || UNFIX(oh) > 8192)
    lisp_error("Sixel output size must be between 1 and 8192 pixels");
}

PRIM(p_sixel_encode) {
  /* (%sixel-encode pixels width height out-width out-height): the Sixel sequence for an RGB image shown as
     OUT-WIDTH x OUT-HEIGHT pixels, as a string */
  UNUSED_ARGS;
  need_image(argv[0], argv[1], argv[2]); need_out_size(argv[3], argv[4]);
  SxBuf b = { 0, 0, 0 };
  sixel_encode(&b, (const unsigned char *)NSTR_DATA(argv[0]), (long)UNFIX(argv[1]), (long)UNFIX(argv[2]), (long)UNFIX(argv[3]), (long)UNFIX(argv[4]));
  Obj s = make_string(b.p, b.n);
  free(b.p);
  return s;
}

PRIM(p_term_sixel_inline) {
  /* (%term-sixel-inline pixels width height out-width out-height): show an image at the cursor with Sixel
     (line mode, no window system), scaled to OUT-WIDTH x OUT-HEIGHT pixels */
  UNUSED_ARGS;
  need_image(argv[0], argv[1], argv[2]); need_out_size(argv[3], argv[4]);
  SxBuf b = { 0, 0, 0 };
  sixel_encode(&b, (const unsigned char *)NSTR_DATA(argv[0]), (long)UNFIX(argv[1]), (long)UNFIX(argv[2]), (long)UNFIX(argv[3]), (long)UNFIX(argv[4]));
  fflush(stdout);
  write_all(b.p, b.n);
  free(b.p);
  return NIL;
}

PRIM(p_term_da1_query) {
  /* (%term-da1-query timeout-ms) -> the terminal's primary device attributes reply ("ESC [ ? 64;1;4;...c") as a
     string, or NIL.  For line mode (no window system): it puts the terminal in raw mode without echo just long
     enough to ask and read the reply, then restores it.  An attribute 4 means the terminal draws Sixel images. */
  UNUSED_ARGS;
  if (term_active || !isatty(0) || !isatty(1)) return NIL;
  long timeout = FIXP(argv[0]) ? (long)UNFIX(argv[0]) : 300;
  struct termios saved, raw;
  if (tcgetattr(0, &saved) != 0) return NIL;
  raw = saved;
  raw.c_lflag &= ~(tcflag_t)(ICANON | ECHO);
  raw.c_cc[VMIN] = 0; raw.c_cc[VTIME] = 0;
  if (tcsetattr(0, TCSANOW, &raw) != 0) return NIL;
  fflush(stdout);
  write_all("\033[c", 3);
  unsigned char rb[256]; size_t rn = 0;
  long deadline = now_ms2() + timeout;
  long start = -1, end = -1;
  while (end < 0 && rn < sizeof rb) {
    long wait = deadline - now_ms2(); if (wait <= 0) break;
    struct pollfd pf = { 0, POLLIN, 0 };
    if (poll(&pf, 1, (int)wait) <= 0) continue;
    ssize_t n = read(0, rb + rn, sizeof rb - rn);
    if (n <= 0) break;
    rn += (size_t)n;
    for (size_t i = 0; i + 2 < rn && end < 0; i++)
      if (rb[i] == 0x1b && rb[i + 1] == '[' && rb[i + 2] == '?') {
        size_t j = i + 3; while (j < rn && ((rb[j] >= '0' && rb[j] <= '9') || rb[j] == ';')) j++;
        if (j < rn && rb[j] == 'c') { start = (long)i; end = (long)j; }
      }
  }
  tcsetattr(0, TCSANOW, &saved);
  if (end < 0) return NIL;
  return make_string((const char *)rb + start, (size_t)(end - start + 1));
}

PRIM(p_term_cell_pixels) {
  /* (%term-cell-pixels) -> (width height) of a terminal cell in pixels, when the terminal reports its size in
     pixels (TIOCGWINSZ), else NIL */
  UNUSED_ARGS;
  struct winsize ws;
  if (isatty(1) && ioctl(1, TIOCGWINSZ, &ws) == 0 && ws.ws_col > 0 && ws.ws_row > 0 && ws.ws_xpixel > 0 && ws.ws_ypixel > 0)
    return cons(FIX(ws.ws_xpixel / ws.ws_col), cons(FIX(ws.ws_ypixel / ws.ws_row), NIL));
  return NIL;
}

PRIM(p_term_clipboard_set) {
  /* (%term-clipboard-set string): put STRING on the system clipboard with OSC 52 (kitty, Ghostty, iTerm2,
     WezTerm, Alacritty, xterm, Termux...).  Terminals without it ignore the sequence. */
  UNUSED_ARGS;
  if (!STRINGP(argv[0])) type_error("STRING", argv[0]);
  size_t n; const unsigned char *u = (const unsigned char *)str_c(argv[0], &n);
  char *enc = malloc((n + 2) / 3 * 4 + 16);
  size_t k = 0;
  memcpy(enc, "\033]52;c;", 7); k = 7;
  for (size_t i = 0; i < n; i += 3) {
    unsigned v = (unsigned)u[i] << 16 | (i + 1 < n ? (unsigned)u[i + 1] << 8 : 0) | (i + 2 < n ? u[i + 2] : 0);
    enc[k++] = b64[(v >> 18) & 63]; enc[k++] = b64[(v >> 12) & 63];
    enc[k++] = i + 1 < n ? b64[(v >> 6) & 63] : '='; enc[k++] = i + 2 < n ? b64[v & 63] : '=';
  }
  enc[k++] = 0x1b; enc[k++] = '\\';
  if (term_active) write_all(enc, k);
  free(enc);
  return argv[0];
}

PRIM(p_term_image_delete) {
  /* (%term-image-delete id) frees an image in the terminal; id 0 frees all of them */
  UNUSED_ARGS;
  char buf[64]; long id = FIXP(argv[0]) ? (long)UNFIX(argv[0]) : 0;
  int n = id ? snprintf(buf, sizeof buf, "\033_Ga=d,d=I,i=%ld,q=2\033\\", id) : snprintf(buf, sizeof buf, "\033_Ga=d,d=A,q=2\033\\");
  if (term_active || !id) write_all(buf, (size_t)n);
  return NIL;
}

void init_prims_term(void) {
  defprim("%TERM-ISATTY", p_term_isatty, 0, 0); defprim("%TERM-INIT", p_term_init, 0, 0);
  defprim("%TERM-RESTORE", p_term_restore, 0, 0); defprim("%TERM-MOUSE", p_term_mouse, 1, 1);
  defprim("%TERM-KITTY-KEYS", p_term_kitty_keys, 1, 1);
  defprim("%TERM-CLIPBOARD-SET", p_term_clipboard_set, 1, 1); defprim_mv("%TERM-SIZE", p_term_size, 0, 0);
  defprim("%TERM-WRITE-CODES", p_term_write_codes, 1, 1); defprim("%TERM-PARSE", p_term_parse, 1, 1);
  defprim("%TERM-READ-EVENT", p_term_read_event, 1, 1);
  defprim("%TERM-GRAPHICS-PROBE", p_term_graphics_probe, 1, 1);
  defprim("%TERM-IMAGE-SEND", p_term_image_send, 6, 6);
  defprim("%TERM-IMAGE-INLINE", p_term_image_inline, 5, 5);
  defprim("%TERM-IMAGE-DELETE", p_term_image_delete, 1, 1);
  defprim("%SIXEL-ENCODE", p_sixel_encode, 5, 5);
  defprim("%TERM-SIXEL-INLINE", p_term_sixel_inline, 5, 5);
  defprim("%TERM-CELL-PIXELS", p_term_cell_pixels, 0, 0);
  defprim("%TERM-DA1-QUERY", p_term_da1_query, 1, 1);
}
