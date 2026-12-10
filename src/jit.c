/* jit.c -- a baseline native-code compiler (aarch64).  See docs/design/jit.md.
 *
 * A bytecode function that has become hot is translated, instruction by instruction, into aarch64 code that works on the
 * same stack in memory as the interpreter, so frames, errors, the debugger and the collector are unchanged.  Simple
 * instructions are open-coded with fixnum fast paths; every other data instruction calls vm_step, which runs the
 * interpreter's own handler (vm_dataops.h), so the two cannot disagree.  Calls, returns and anything unusual return to the
 * interpreter loop (JIT_EXIT_BAIL); a backward jump with a collection or interrupt pending returns too (JIT_EXIT_SAFEPOINT),
 * so garbage collection still happens only where it always did.  Native code is entered at any instruction start through a
 * table, which is how a loop that is already running in the interpreter moves into native code.
 *
 * Registers while native code runs:
 *   x19  value-stack pointer: the next free slot          x20  frame pointer: &stack[base], the locals
 *   x21  the constants vector (&SLOT(consts, 0))          x22  the JitCtx
 *   x23  NIL                                              x24  T
 *   x25  the running closure, untagged (for FREF)         x26  the stack limit (used at entry only)
 *   x0-x7, x16, x17: scratch
 */
#include "neogenera.h"

int jit_enabled = 0, jit_epoch = 0, jit_ncodes = 0, jit_fvars = 0, jit_shadows = 0;
JitCode *jit_codes = NULL;

#if !NG_JIT_AVAILABLE

void jit_init(void) { jit_enabled = 0; }
int jit_configure(int enabled, int threshold) { (void)enabled; (void)threshold; return -1; }
JitCode *jit_lookup(Obj code) { (void)code; return NULL; }

#else

#include <sys/mman.h>
#include <pthread.h>
#include <time.h>
#include <unistd.h>
#include <stddef.h>
#ifdef __APPLE__
#include <libkern/OSCacheControl.h>
#endif

#define ARENA_SIZE ((size_t)256 << 20)
static uint8_t *arena, *arena_top;
static int jit_capacity, jit_threshold = 200, jit_verbose, jit_dump;

/* ---- executable memory ---- */
static int arena_init(void) {
  int flags = MAP_PRIVATE | MAP_ANONYMOUS;
#ifdef MAP_NORESERVE
  flags |= MAP_NORESERVE;
#endif
#ifdef __APPLE__
  flags |= MAP_JIT;
#endif
  void *p = mmap(NULL, ARENA_SIZE, PROT_READ | PROT_WRITE | PROT_EXEC, flags, -1, 0);
  if (p == MAP_FAILED) return 0;
  arena = arena_top = p;
  return 1;
}

static void jit_write_begin(void) {
#if defined(__APPLE__) && defined(__aarch64__)
  pthread_jit_write_protect_np(0);
#endif
}
static void jit_write_end(void *from, size_t len) {
#if defined(__APPLE__) && defined(__aarch64__)
  pthread_jit_write_protect_np(1);
  sys_icache_invalidate(from, len);
#else
  __builtin___clear_cache((char *)from, (char *)from + len);
#endif
}

static void jit_wb(Obj c, Obj v) { WB(c, v); }                     /* the write barrier, for native stores of heap pointers */

#if NG_JIT_X64
#include "jit_x64.inc"      /* the x86-64 back end: jit_compile and build_resume_stub */
#else                       /* ---- the aarch64 back end, up to the matching #endif before jit_lookup ---- */

/* ---- the aarch64 encoder ---- */
enum { X0, X1, X2, X3, X4, X5, X6, X7, X8, X9, X10, X11, X12, X13, X14, X15, X16, X17, X18, X19, X20, X21, X22, X23, X24, X25,
       X26, X27, X28, X29, X30, XZR = 31, SPREG = 31 };
enum { C_EQ = 0, C_NE = 1, C_VS = 6, C_VC = 7, C_HI = 8, C_GE = 10, C_LT = 11, C_GT = 12, C_LE = 13 };
enum { FX_B = 0, FX_BCOND = 1, FX_ADR = 3, FX_LIT = 4 };

static uint32_t *cb; static int cn, ccap;                        /* the code, in words */
static int *lpos; static int nl, lcap;                           /* label positions (word index), -1: unbound */
typedef struct { int at, label, kind; } Fix;
static Fix *fxs; static int nfx, fxcap;
static uint64_t *lits; static int nlit, litcap;                  /* the literal pool */

static void E(uint32_t w) {
  if (cn == ccap) { ccap = ccap ? ccap * 2 : 4096; cb = realloc(cb, (size_t)ccap * 4); if (!cb) abort(); }
  cb[cn++] = w;
}
static int new_label(void) {
  if (nl == lcap) { lcap = lcap ? lcap * 2 : 1024; lpos = realloc(lpos, (size_t)lcap * sizeof(int)); if (!lpos) abort(); }
  lpos[nl] = -1;
  return nl++;
}
static void bind(int l) { lpos[l] = cn; }
static void fixup(int label, int kind) {
  if (nfx == fxcap) { fxcap = fxcap ? fxcap * 2 : 1024; fxs = realloc(fxs, (size_t)fxcap * sizeof(Fix)); if (!fxs) abort(); }
  fxs[nfx].at = cn - 1; fxs[nfx].label = label; fxs[nfx].kind = kind; nfx++;
}

/* moves */
static void mov_imm64(int rd, uint64_t v) {
  E(0xD2800000u | (uint32_t)((v & 0xFFFF) << 5) | rd);
  for (int hw = 1; hw < 4; hw++) { uint32_t chunk = (uint32_t)((v >> (16 * hw)) & 0xFFFF); if (chunk) E(0xF2800000u | (uint32_t)hw << 21 | chunk << 5 | rd); }
}
static void mov_imm32(int rd, uint32_t v) {                       /* MOVZ/MOVK on the W register */
  E(0x52800000u | (v & 0xFFFF) << 5 | rd);
  if (v >> 16) E(0x72A00000u | (v >> 16) << 5 | rd);
}
static void mov_reg(int rd, int rm) { E(0xAA0003E0u | (uint32_t)rm << 16 | rd); }
/* loads and stores */
static void ldr_x(int rt, int rn, int off) {                       /* scaled, else unscaled (-256..255), else through x17 */
  if (off >= 0 && off % 8 == 0 && off / 8 < 4096) E(0xF9400000u | (uint32_t)(off / 8) << 10 | rn << 5 | rt);
  else if (off >= -256 && off < 256) E(0xF8400000u | (uint32_t)(off & 0x1FF) << 12 | rn << 5 | rt);
  else { mov_imm64(X17, (uint64_t)(int64_t)off); E(0xF8606800u | X17 << 16 | rn << 5 | rt); }
}
static void str_x(int rt, int rn, int off) {
  if (off >= 0 && off % 8 == 0 && off / 8 < 4096) E(0xF9000000u | (uint32_t)(off / 8) << 10 | rn << 5 | rt);
  else if (off >= -256 && off < 256) E(0xF8000000u | (uint32_t)(off & 0x1FF) << 12 | rn << 5 | rt);
  else { mov_imm64(X17, (uint64_t)(int64_t)off); E(0xF8206800u | X17 << 16 | rn << 5 | rt); }
}
static void ldr_w(int rt, int rn, int off) { E(0xB9400000u | (uint32_t)(off / 4) << 10 | rn << 5 | rt); }
static void ldrsw(int rt, int rn, int off) { E(0xB9800000u | (uint32_t)(off / 4) << 10 | rn << 5 | rt); }
static void str_w(int rt, int rn, int off) { E(0xB9000000u | (uint32_t)(off / 4) << 10 | rn << 5 | rt); }
static void str_post(int rt, int rn, int simm) { E(0xF8000400u | (uint32_t)(simm & 0x1FF) << 12 | rn << 5 | rt); }
static void ldr_pre(int rt, int rn, int simm) { E(0xF8400C00u | (uint32_t)(simm & 0x1FF) << 12 | rn << 5 | rt); }
static void ldr_lit(int rt, uint64_t v) {                         /* LDR Xt, =v (a literal pool entry) */
  int i;
  for (i = 0; i < nlit; i++) if (lits[i] == v) break;
  if (i == nlit) { if (nlit == litcap) { litcap = litcap ? litcap * 2 : 64; lits = realloc(lits, (size_t)litcap * 8); if (!lits) abort(); } lits[nlit++] = v; }
  E(0x58000000u | rt);
  fixup(i, FX_LIT);
}
/* arithmetic */
static void add_imm(int rd, int rn, int v) {
  if (v >= 0 && v < 4096) E(0x91000000u | (uint32_t)v << 10 | rn << 5 | rd);
  else { mov_imm64(X17, (uint64_t)(int64_t)v); E(0x8B000000u | X17 << 16 | rn << 5 | rd); }
}
static void sub_imm(int rd, int rn, int v) {
  if (v >= 0 && v < 4096) E(0xD1000000u | (uint32_t)v << 10 | rn << 5 | rd);
  else { mov_imm64(X17, (uint64_t)(int64_t)v); E(0xCB000000u | X17 << 16 | rn << 5 | rd); }
}
static void add_reg(int rd, int rn, int rm) { E(0x8B000000u | (uint32_t)rm << 16 | rn << 5 | rd); }
static void adds_reg(int rd, int rn, int rm) { E(0xAB000000u | (uint32_t)rm << 16 | rn << 5 | rd); }
static void subs_reg(int rd, int rn, int rm) { E(0xEB000000u | (uint32_t)rm << 16 | rn << 5 | rd); }
static void cmp_reg(int rn, int rm) { E(0xEB00001Fu | (uint32_t)rm << 16 | rn << 5); }
static void orr_reg(int rd, int rn, int rm) { E(0xAA000000u | (uint32_t)rm << 16 | rn << 5 | rd); }
static void and_reg(int rd, int rn, int rm) { E(0x8A000000u | (uint32_t)rm << 16 | rn << 5 | rd); }
static void eor_reg(int rd, int rn, int rm) { E(0xCA000000u | (uint32_t)rm << 16 | rn << 5 | rd); }
static void orr_w(int rd, int rn, int rm) { E(0x2A000000u | (uint32_t)rm << 16 | rn << 5 | rd); }
static void tst7(int rn) { E(0xF2400800u | rn << 5 | 0x1F); }      /* TST Xn, #7: both operands fixnums when (a|b)&7 == 0 */
static void csel(int rd, int rn, int rm, int cond) { E(0x9A800000u | (uint32_t)rm << 16 | (uint32_t)cond << 12 | rn << 5 | rd); }
static void blr(int rn) { E(0xD63F0000u | rn << 5); }
/* branches */
static void b_to(int label) { E(0x14000000u); fixup(label, FX_B); }
static void bcond(int cond, int label) { E(0x54000000u | (uint32_t)cond); fixup(label, FX_BCOND); }
static void cbnz_w(int rt, int label) { E(0x35000000u | rt); fixup(label, FX_BCOND); }
static void adr(int rd, int label) { E(0x10000000u | rd); fixup(label, FX_ADR); }

/* more encodings */
enum { C_CS = 2, C_CC = 3, C_MI = 4, C_LS = 9 };
static void and_imm7(int rd, int rn) { E(0x92400800u | rn << 5 | rd); }                       /* AND Xd, Xn, #7 */
static void cmp_imm(int rn, int v) { E(0xF100001Fu | (uint32_t)v << 10 | rn << 5); }
static void ldur(int rt, int rn, int simm) { E(0xF8400000u | (uint32_t)(simm & 0x1FF) << 12 | rn << 5 | rt); }
static void stur(int rt, int rn, int simm) { E(0xF8000000u | (uint32_t)(simm & 0x1FF) << 12 | rn << 5 | rt); }
static void ubfx(int rd, int rn, int lsb, int width) { E(0xD3400000u | (uint32_t)lsb << 16 | (uint32_t)(lsb + width - 1) << 10 | rn << 5 | rd); }
static void lsr_imm(int rd, int rn, int s) { E(0xD340FC00u | (uint32_t)s << 16 | rn << 5 | rd); }
static void asr_imm(int rd, int rn, int s) { E(0x9340FC00u | (uint32_t)s << 16 | rn << 5 | rd); }
static void lsl_imm(int rd, int rn, int s) { E(0xD3400000u | (uint32_t)((64 - s) & 63) << 16 | (uint32_t)(63 - s) << 10 | rn << 5 | rd); }
static void mul_reg(int rd, int rn, int rm) { E(0x9B007C00u | (uint32_t)rm << 16 | rn << 5 | rd); }
static void smulh(int rd, int rn, int rm) { E(0x9B407C00u | (uint32_t)rm << 16 | rn << 5 | rd); }
static void cmp_asr63(int rn, int rm) { E(0xEB80FC00u | (uint32_t)rm << 16 | rn << 5 | 0x1F); }  /* CMP Xn, Xm, ASR #63 */
static void ldur_d(int dt, int rn, int simm) { E(0xFC400000u | (uint32_t)(simm & 0x1FF) << 12 | rn << 5 | dt); }
static void stur_d(int dt, int rn, int simm) { E(0xFC000000u | (uint32_t)(simm & 0x1FF) << 12 | rn << 5 | dt); }
static void fop(uint32_t base, int dd, int dn, int dm) { E(base | (uint32_t)dm << 16 | dn << 5 | dd); }
#define FADD 0x1E602800u
#define FSUB 0x1E603800u
#define FMUL 0x1E600800u
#define FDIV 0x1E601800u
static void fcmp(int dn, int dm) { E(0x1E602000u | (uint32_t)dm << 16 | dn << 5); }
static void fcmp0(int dn) { E(0x1E602008u | dn << 5); }
static void scvtf(int dd, int xn) { E(0x9E620000u | xn << 5 | dd); }
static void sxt(int kind, int rd, int rn) {             /* 0 sxtb 1 sxth 2 sxtw (to 64 bits), 3 uxtb 4 uxth 5 uxtw (to the low 32) */
  static const uint32_t enc[] = { 0x93401C00u, 0x93403C00u, 0x93407C00u, 0x53001C00u, 0x53003C00u, 0x2A0003E0u };
  if (kind == 5) E(enc[5] | (uint32_t)rn << 16 | rd); else E(enc[kind] | rn << 5 | rd);
}

static void stp_off(int rt, int rt2, int rn, int off) { E(0xA9000000u | (uint32_t)((off / 8) & 0x7F) << 15 | (uint32_t)rt2 << 10 | rn << 5 | rt); }
static void ldp_off(int rt, int rt2, int rn, int off) { E(0xA9400000u | (uint32_t)((off / 8) & 0x7F) << 15 | (uint32_t)rt2 << 10 | rn << 5 | rt); }
static void stp_pre(int rt, int rt2, int rn, int off) { E(0xA9800000u | (uint32_t)((off / 8) & 0x7F) << 15 | (uint32_t)rt2 << 10 | rn << 5 | rt); }
static void ldp_post(int rt, int rt2, int rn, int off) { E(0xA8C00000u | (uint32_t)((off / 8) & 0x7F) << 15 | (uint32_t)rt2 << 10 | rn << 5 | rt); }
static void add_lsl(int rd, int rn, int rm, int sh) { E(0x8B000000u | (uint32_t)rm << 16 | (uint32_t)sh << 10 | rn << 5 | rd); }
static void cbz_x(int rt, int label) { E(0xB4000000u | rt); fixup(label, FX_BCOND); }
static void br_reg(int rn) { E(0xD61F0000u | rn << 5); }
enum { C_HS = 2 };
#define FRAME_BYTES 160
static void stp_d(int dt, int dt2, int off) { E(0x6D000000u | (uint32_t)((off / 8) & 0x7F) << 15 | (uint32_t)dt2 << 10 | (uint32_t)SPREG << 5 | (uint32_t)dt); }
static void ldp_d(int dt, int dt2, int off) { E(0x6D400000u | (uint32_t)((off / 8) & 0x7F) << 15 | (uint32_t)dt2 << 10 | (uint32_t)SPREG << 5 | (uint32_t)dt); }
/* the common entry and exit sequences: all native code shares one frame layout, so any blob's exit can leave any blob's entry.
   d8 holds an unboxed float result (PK_FLO), d9 a second one, d10-d15 hold unboxed float variables (see "float variables" below):
   all of d8-d15 are callee-saved, so they are saved here. */
static void emit_prologue_regs(void) {
  stp_pre(X29, X30, SPREG, -FRAME_BYTES); E(0x910003FDu);          /* mov x29, sp */
  stp_off(X19, X20, SPREG, 16); stp_off(X21, X22, SPREG, 32); stp_off(X23, X24, SPREG, 48);
  stp_off(X25, X26, SPREG, 64); stp_off(X27, X28, SPREG, 80);
  stp_d(8, 9, 96); stp_d(10, 11, 112); stp_d(12, 13, 128); stp_d(14, 15, 144);
}
static void emit_epilogue_regs(void) {
  ldp_d(14, 15, 144); ldp_d(12, 13, 128); ldp_d(10, 11, 112); ldp_d(8, 9, 96);
  ldp_off(X27, X28, SPREG, 80); ldp_off(X25, X26, SPREG, 64); ldp_off(X23, X24, SPREG, 48);
  ldp_off(X21, X22, SPREG, 32); ldp_off(X19, X20, SPREG, 16); ldp_post(X29, X30, SPREG, FRAME_BYTES);
  E(0xD65F03C0u);                                                  /* ret */
}

/* the context field offsets */
#define OFF(f) ((int)offsetof(JitCtx, f))

/* ---- what to do about each instruction ---- */
static int op_delta(int op, const int32_t *ip, int pc) {
  switch (op) {
  case OP_CONST: case OP_LREF: case OP_FREF: case OP_GREF: case OP_GFUN: case OP_DUP: return 1;
  case OP_LSET: case OP_GSET: case OP_POP: case OP_JNIL: case OP_JNNIL: case OP_BIND: case OP_RET: case OP_RETV: case OP_CONS:
  case OP_EQ: case OP_ADD: case OP_SUB: case OP_LT: case OP_GT: case OP_LE: case OP_GE: case OP_NUMEQ: case OP_BOXSET:
  case OP_MUL: case OP_ADDFX: case OP_SUBFX: case OP_MULFX: case OP_LTFX: case OP_GTFX: case OP_LEFX: case OP_GEFX:
  case OP_NUMEQFX: case OP_LOGANDFX: case OP_LOGIORFX: case OP_LOGXORFX: case OP_REMFX: case OP_MODFX: case OP_ADDFL:
  case OP_SUBFL: case OP_MULFL: case OP_DIVFL: case OP_LTFL: case OP_GTFL: case OP_LEFL: case OP_GEFL: case OP_NUMEQFL:
  case OP_SVREF: case OP_SVREFX: case OP_SCHAR: case OP_CAREF: case OP_CAREFAGG: case OP_CDIV: case OP_CREM: return -1;
  case OP_DIV: case OP_FLOAT2: case OP_DVREF: case OP_DVREFX: return -1;
  case OP_SVSET: case OP_SVSETX: case OP_CASET: case OP_AREF2: case OP_DVSET: case OP_AREF2F: case OP_DVSETX: case OP_AREF2FX: return -2;
  case OP_ASET2: return -3;
  case OP_CALL: case OP_TAILCALL: return -ip[pc + 1];
  case OP_CLOSURE: return 1 - ip[pc + 2];
  case OP_SLIDE: return -ip[pc + 1];
  default: return 0;
  }
}

/* ---- deferred operands ----
   Within straight-line code, LREF and CONST do not push anything: they add a pending entry, a note of where the value is (a frame slot or
   a constant), and an instruction that consumes it loads it from there directly.  At most MAXPEND entries are pending, always the top of
   the stack, above everything that is in memory (x19).  They are flushed -- pushed for real -- before any instruction that is not
   written to use them, at every jump target (so every label is reached with nothing pending), and in every slow path (each stub records
   the entries pending when it was created and pushes them before calling vm_step, so the interpreter's handler sees the exact stack). */
typedef struct { uint8_t kind; int val; } Pend;
enum { PK_LOCAL = 1, PK_CONST, PK_REG, PK_FLO, PK_DREG, PK_WEB };   /* PK_REG: an instruction's result, boxed, in x28 (see lazy_push_result);
                                                       PK_FLO: a typed float instruction's result, unboxed, in d8 (see flo_result);
                                                       PK_DREG: the value of a float variable, unboxed, in d<val> (a LREF of a variable that lives in a register);
                                                       PK_WEB: the stack slot of such a variable, not pushed yet (pushing it stores NIL: the value is in d<val>) */
#define MAXPEND 4
static Pend pend[MAXPEND]; static int npend;
/* Shadow slots.  A PK_DREG entry that has to leave the pending list (something above it needs the operands in memory) is not boxed: its
   stack slot gets a NIL placeholder and the value stays in the variable's register.  Compile time keeps a note of each such slot (its
   position from the frame base, and the register); typed float instructions read it from the register (fopnd), and everything else
   boxes it into the slot first (sh_materialize_all: at every instruction that is not a float instruction, every jump target, and in
   every slow path, from the snapshot the stub kept). */
typedef struct { int pos, reg; } Shadow;
#define MAXSH 8
static Shadow sh[MAXSH]; static int nsh;
static int cur_depth;                                               /* the stack depth before the instruction being compiled (-1: not known) */

typedef struct { int label, cont, pc, next, kind, op; Pend mat[MAXPEND]; int nmat; int regres, flores; Shadow sh[MAXSH]; int nsh; } Stub;   /* the join expects the result in x28 / unboxed in d8 */
enum { STUB_STEP, STUB_FLOARITH, STUB_ALLOC, STUB_TEST, STUB_BAILSTEP, STUB_BAIL };   /* STUB_BAIL: push what is pending, the interpreter resumes at PC */
static Stub *stubs; static int nstubs, stubcap;
static int L_EXIT, L_START, L_TABLE;

static void exit_seq(int reason, int pc, int arg) {            /* leave native code: w0 reason, w1 pc, w2 arg, then the common exit */
  mov_imm32(X0, (uint32_t)reason); mov_imm32(X1, (uint32_t)pc); mov_imm32(X2, (uint32_t)arg);
  b_to(L_EXIT);
}

/* after a helper that may have run Lisp code (and so collected garbage and moved the code object): reload the registers that point
   into it from the frame, which the collector keeps up to date.  closure -> code -> constants vector. */
static void reload_regs(void) {
  ldr_x(X3, X22, OFF(fr)); ldr_x(X25, X3, 0);                        /* the closure (tagged) */
  ldur(X4, X25, 6);                                                   /* its code object: SLOT(closure, 0) */
  ldur(X5, X4, -2 + 8 * (1 + C_CONSTS));                              /* the constants vector */
  add_imm(X21, X5, 6);                                                /* &SLOT(consts, 0) */
  sub_imm(X25, X25, 2);                                               /* PTR(closure) */
}

/* ---- float variables: let-variables that hold a flonum for their whole life live unboxed in d10-d15 ----
   The interpreter keeps a variable in its stack slot, boxed, and every assignment of a float allocates a new box.  Here a variable (a
   "web": every value that can be in that stack position through one let, found by reaching definitions over the abstract stack) whose
   values are all provably flonums, and that is used mostly by typed float instructions, is kept in one of d10-d15 instead.  The rules:
   * A LREF of it is a pending entry PK_DREG (the double, in its register); typed float instructions read it with fopnd.  Any other
     consumer finds PK_DREG entries flushed first, which boxes them.
   * Its definition (the instruction that pushes the initial value) and every LSET move the double into the register.  The slot is
     still pushed, so the frame has its usual shape, but only as a placeholder: NIL (PK_WEB, stored when it is flushed).
   * Whenever the frame can be looked at (vm_step, a call, a safe point, a bail-out) the live variables are first stored boxed into their
     slots (fv_spill_call), after the pending entries are flushed, so the interpreter, the debugger and the collector see the real values.
     The registers are callee-saved, so a helper call does not lose them; a native call does (the callee uses the same registers), but
     the return comes back through the entry table.
   * Native code is entered only at jump targets, and a target where variables are live is entered through a short loader that unboxes
     them from their slots (checking that they are flonums, else it hands the frame to the interpreter).
   The analysis proves FLO from constants, typed float results, float array elements and CHKTYPE, never from declarations, so nothing
   here depends on trusting the program.  Only functions made entirely of instructions whose stack effect is listed in fv_effect are
   analysed. */
#define FV_MAXREGS 6
#define FV_FIRSTREG 10
#define FV_MAXDEPTH 40
#define FV_MAXWORDS 3000
static int fv_enabled = 1, fv_why;
#define FV_FAIL(n) do { fv_why = (n); fv_nweb = 0; return; } while (0)
static int fv_nweb, fv_posk[FV_MAXREGS];
static uint8_t *fv_def, *fv_ref, *fv_mask;     /* per bytecode word: k+1 if its result is the initial value of variable k; k+1 if its LREF/LSET names variable k; the variables live on entry */
static int fv_cap;
static int fv_sub_label[1 << FV_MAXREGS];      /* the spill routine for each set of live variables (-1: not used) */
static void bl_to(int label) { E(0x94000000u); fixup(label, FX_B); }
static void fv_spill_call(int pc) {            /* (the memory stack must be complete: everything pending has been flushed) */
  int m = fv_mask[pc];
  if (!m) return;
  if (fv_sub_label[m] < 0) fv_sub_label[m] = new_label();
  bl_to(fv_sub_label[m]);
}

/* (pops, pushes, reads) of an instruction: the P entries on top of the stack are removed, Q (0 or 1) is pushed, the R topmost are read
   (the rest are dropped unread).  0: not known, so the function gets no float variables. */
static int fv_effect(int op, const int32_t *ip, int pc, int *P, int *Q, int *R) {
  switch (op) {
  case OP_CONST: case OP_LREF: case OP_FREF: case OP_GREF: case OP_GFUN: *P = 0; *Q = 1; *R = 0; return 1;
  case OP_DUP: *P = 0; *Q = 1; *R = 1; return 1;
  case OP_POP: *P = 1; *Q = 0; *R = 0; return 1;
  case OP_LSET: case OP_GSET: case OP_JNIL: case OP_JNNIL: case OP_RET: case OP_BIND: *P = 1; *Q = 0; *R = 1; return 1;
  case OP_UNBIND: case OP_JMP: case OP_BINDFL: *P = 0; *Q = 0; *R = 0; return 1;
  case OP_SLIDE: *P = ip[pc + 1] + 1; *Q = 1; *R = 1; return 1;
  case OP_CALL: *P = ip[pc + 1] + 1; *Q = 1; *R = *P; return 1;
  case OP_TAILCALL: *P = ip[pc + 1] + 1; *Q = 0; *R = *P; return 1;
  case OP_CONS: case OP_EQ: case OP_ADD: case OP_SUB: case OP_MUL: case OP_LT: case OP_GT: case OP_LE: case OP_GE: case OP_NUMEQ:
  case OP_ADDFX: case OP_SUBFX: case OP_MULFX: case OP_LTFX: case OP_GTFX: case OP_LEFX: case OP_GEFX: case OP_NUMEQFX:
  case OP_LOGANDFX: case OP_LOGIORFX: case OP_LOGXORFX: case OP_REMFX: case OP_MODFX:
  case OP_ADDFL: case OP_SUBFL: case OP_MULFL: case OP_DIVFL: case OP_LTFL: case OP_GTFL: case OP_LEFL: case OP_GEFL: case OP_NUMEQFL:
  case OP_SVREF: case OP_SVREFX: case OP_SCHAR: case OP_CAREF: case OP_CAREFAGG: case OP_DIV: case OP_FLOAT2: case OP_DVREF: case OP_DVREFX:
    *P = 2; *Q = 1; *R = 2; return 1;
  case OP_SVSET: case OP_SVSETX: case OP_CASET: case OP_AREF2: case OP_DVSET: case OP_DVSETX: case OP_AREF2F: case OP_AREF2FX:
    *P = 3; *Q = 1; *R = 3; return 1;
  case OP_ASET2: *P = 4; *Q = 1; *R = 4; return 1;
  case OP_NOT: case OP_CAR: case OP_CDR: case OP_CARX: case OP_CDRX: case OP_INCFX: case OP_DECFX: case OP_FIXTOFL: case OP_ROUND32:
  case OP_CHKTYPE: case OP_CHKFIX: case OP_CHKUNDEF: case OP_IXCHK: case OP_WRAP: case OP_SQRT: case OP_ZEROP: case OP_FLOAT1:
    *P = 1; *Q = 1; *R = 1; return 1;
  default: return 0;
  }
}
static int fv_find(int *par, int x) { if (x < 0) return x; while (par[x] != x) { par[x] = par[par[x]]; x = par[x]; } return x; }
static int fv_float_consumer(int op) {
  switch (op) {
  case OP_ADDFL: case OP_SUBFL: case OP_MULFL: case OP_DIVFL: case OP_LTFL: case OP_GTFL: case OP_LEFL: case OP_GEFL: case OP_NUMEQFL:
  case OP_ROUND32: case OP_LSET: return 1;
  default: return 0;
  }
}
/* does the instruction at PC always leave a flonum (1), a value of the type of its operand (2), or anything (0)? */
static int fv_result_kind(Obj code, const int32_t *ip, int pc) {
  switch (ip[pc]) {
  case OP_CONST: return FLONUMP(SLOT(SLOT(code, C_CONSTS), ip[pc + 1])) ? 1 : 0;
  case OP_ADDFL: case OP_SUBFL: case OP_MULFL: case OP_DIVFL: case OP_FIXTOFL: case OP_ROUND32:
  case OP_DVREF: case OP_DVREFX: case OP_AREF2F: case OP_AREF2FX: return 1;
  case OP_CHKTYPE: return ip[pc + 1] == TC_FLONUM ? 1 : 0;
  case OP_LREF: case OP_DUP: case OP_SLIDE: case OP_CHKUNDEF: return 2;
  default: return 0;
  }
}
static void fv_analyze(Obj code, const int32_t *ip, int n, const int *depths) {
  static int *st, *par, *posn, *Dc, *Oc, *Fc; static uint8_t *reached, *wty, *twty, *isvar, *bad; static int wcap;
  fv_nweb = 0;
  if (n + 1 > fv_cap) {
    fv_cap = n + 64;
    fv_def = realloc(fv_def, (size_t)fv_cap); fv_ref = realloc(fv_ref, (size_t)fv_cap); fv_mask = realloc(fv_mask, (size_t)fv_cap);
    if (!fv_def || !fv_ref || !fv_mask) abort();
  }
  memset(fv_def, 0, (size_t)n + 1); memset(fv_ref, 0, (size_t)n + 1); memset(fv_mask, 0, (size_t)n + 1);
  if (!fv_enabled || n > FV_MAXWORDS) FV_FAIL(1);
  int nargs = depths[0];
  if (nargs < 0 || nargs >= FV_MAXDEPTH - 2) FV_FAIL(2);
  for (int pc = 0, len; pc < n; pc += len) {                      /* every reachable instruction must have a known effect and a known depth */
    int op = ip[pc], P, Q, R;
    len = 1 + vm_op_nargs(op);
    if (depths[pc] == -2) FV_FAIL(3);
    if (depths[pc] >= 0 && (depths[pc] > FV_MAXDEPTH - 2 || !fv_effect(op, ip, pc, &P, &Q, &R) || P > depths[pc])) FV_FAIL(4);
    if (depths[pc] >= 0 && op != OP_TAILCALL && Q - P != op_delta(op, ip, pc)) FV_FAIL(5);   /* (the two tables must agree) */
  }
  if (n + 1 > wcap) {
    wcap = n + 64;
    st = realloc(st, (size_t)wcap * FV_MAXDEPTH * sizeof(int));
    par = realloc(par, (size_t)wcap * sizeof(int)); posn = realloc(posn, (size_t)wcap * sizeof(int));
    Dc = realloc(Dc, (size_t)wcap * sizeof(int)); Oc = realloc(Oc, (size_t)wcap * sizeof(int)); Fc = realloc(Fc, (size_t)wcap * sizeof(int));
    reached = realloc(reached, (size_t)wcap); wty = realloc(wty, (size_t)wcap); twty = realloc(twty, (size_t)wcap);
    isvar = realloc(isvar, (size_t)wcap); bad = realloc(bad, (size_t)wcap);
    if (!st || !par || !posn || !Dc || !Oc || !Fc || !reached || !wty || !twty || !isvar || !bad) abort();
  }
  for (int i = 0; i < n; i++) { par[i] = i; posn[i] = -1; Dc[i] = Oc[i] = Fc[i] = 0; reached[i] = 0; wty[i] = 1; isvar[i] = 0; bad[i] = 0; }
  #define ST(pc, i) st[(size_t)(pc) * FV_MAXDEPTH + (i)]
  /* reaching definitions: ST(pc, i) is the instruction that pushed the value in stack position i (a def), or -2 for an argument;
     the defs that meet at a join are one web */
  reached[0] = 1;
  for (int i = 0; i < nargs; i++) ST(0, i) = -2;
  for (int changed = 1; changed; ) {
    changed = 0;
    for (int pc = 0, len; pc < n; pc += len) {
      int op = ip[pc], P, Q, R, tmp[FV_MAXDEPTH];
      len = 1 + vm_op_nargs(op);
      if (!reached[pc]) continue;
      int d = depths[pc];
      fv_effect(op, ip, pc, &P, &Q, &R);
      int nd = d - P + Q;
      memcpy(tmp, &ST(pc, 0), (size_t)d * sizeof(int));
      if (Q) tmp[nd - 1] = pc;
      int succ[2], ns = 0;
      if (op == OP_JMP || op == OP_JNIL || op == OP_JNNIL) succ[ns++] = ip[pc + 1];
      if (op != OP_JMP && op != OP_RET && op != OP_RETV && op != OP_TAILCALL) succ[ns++] = pc + len;
      for (int k = 0; k < ns; k++) {
        int t = succ[k];
        if (t < 0 || t >= n) continue;
        if (depths[t] != nd) { fv_nweb = 0; FV_FAIL(6); }              /* (cannot happen: the depth pass agreed) */
        if (!reached[t]) { reached[t] = 1; memcpy(&ST(t, 0), tmp, (size_t)nd * sizeof(int)); changed = 1; }
        else for (int i = 0; i < nd; i++) {
          int a = fv_find(par, ST(t, i)), b = fv_find(par, tmp[i]);
          if (a != b) { if (a < 0 || b < 0) { FV_FAIL(7); } par[a] = b; changed = 1; }
        }
      }
    }
  }
  /* which webs are variables (named by an LREF or LSET), where do they live, and are they ever read as a value directly */
  for (int pc = 0, len; pc < n; pc += len) {
    int op = ip[pc]; len = 1 + vm_op_nargs(op);
    if (!reached[pc] || (op != OP_LREF && op != OP_LSET)) continue;
    int p = ip[pc + 1];
    if (p < 0 || p >= depths[pc]) FV_FAIL(8);
    if (p >= nargs) isvar[fv_find(par, ST(pc, p))] = 1;
  }
  for (int pc = 0, len; pc < n; pc += len) {                      /* where each web lives */
    int op = ip[pc], P, Q, R; len = 1 + vm_op_nargs(op);
    if (!reached[pc]) continue;
    fv_effect(op, ip, pc, &P, &Q, &R);
    if (Q) { int r = fv_find(par, pc), np = depths[pc] - P + Q - 1; if (posn[r] < 0) posn[r] = np; else if (posn[r] != np) bad[r] = 1; }
  }
  for (int pc = 0, len; pc < n; pc += len) {
    int op = ip[pc], P, Q, R; len = 1 + vm_op_nargs(op);
    if (!reached[pc]) continue;
    fv_effect(op, ip, pc, &P, &Q, &R);
    int d = depths[pc];
    if ((op == OP_LREF || op == OP_LSET) && ip[pc + 1] >= nargs) {
      int r = fv_find(par, ST(pc, ip[pc + 1]));
      if (posn[r] != ip[pc + 1]) bad[r] = 1;                       /* (also when it has no position: nothing pushes it) */
    }
    for (int j = 0; j < R; j++) { int id = ST(pc, d - 1 - j); if (id >= 0 && isvar[fv_find(par, id)]) bad[fv_find(par, id)] = 1; }
  }
  /* which webs hold only flonums: a descending fixpoint (every web starts as "all flonums") */
  for (int changed = 1; changed; ) {
    changed = 0;
    for (int i = 0; i < n; i++) twty[i] = 1;
    for (int pc = 0, len; pc < n; pc += len) {
      int op = ip[pc], P, Q, R; len = 1 + vm_op_nargs(op);
      if (!reached[pc]) continue;
      fv_effect(op, ip, pc, &P, &Q, &R);
      int d = depths[pc], v = 0;
      if (Q) {
        int k = fv_result_kind(code, ip, pc);
        if (k == 1) v = 1;
        else if (k == 2) {
          if (op == OP_LREF) v = ip[pc + 1] >= nargs ? wty[fv_find(par, ST(pc, ip[pc + 1]))] : 0;
          else { int id = ST(pc, d - 1); v = id >= 0 ? wty[fv_find(par, id)] : 0; }
        }
        int r = fv_find(par, pc);
        twty[r] &= (uint8_t)v;
      }
      if (op == OP_LSET && ip[pc + 1] >= nargs) {
        int id = ST(pc, d - 1);
        twty[fv_find(par, ST(pc, ip[pc + 1]))] &= (uint8_t)(id >= 0 ? wty[fv_find(par, id)] : 0);
      }
    }
    for (int i = 0; i < n; i++) if (twty[i] != wty[i]) { wty[i] = twty[i]; changed = 1; }
  }
  /* what would it save: one allocation per definition and assignment, against one per use by something that is not a float instruction */
  for (int pc = 0, len; pc < n; pc += len) {
    int op = ip[pc], P, Q, R; len = 1 + vm_op_nargs(op);
    if (!reached[pc]) continue;
    fv_effect(op, ip, pc, &P, &Q, &R);
    int d = depths[pc];
    if (Q) Dc[fv_find(par, pc)]++;
    if (op == OP_LSET && ip[pc + 1] >= nargs) Dc[fv_find(par, ST(pc, ip[pc + 1]))]++;
    for (int j = 0; j < R; j++) {
      int id = ST(pc, d - 1 - j);
      if (id < 0 || ip[id] != OP_LREF || ip[id + 1] < nargs) continue;
      int w = fv_find(par, ST(id, ip[id + 1]));
      if (!isvar[w]) continue;
      if (fv_float_consumer(op)) Fc[w]++; else Oc[w]++;
    }
  }
  if (getenv("NG_JIT_FVDEBUG"))
    for (int r = 0; r < n; r++) if (isvar[r]) fprintf(stderr, "; jit: fv web %d pos %d bad %d flo %d defs+sets %d otheruses %d floatuses %d\n", r, posn[r], bad[r], wty[r], Dc[r], Oc[r], Fc[r]);
  int root[FV_MAXREGS];
  for (int k = 0; k < FV_MAXREGS; k++) {
    int best = -1, score = 0;
    for (int r = 0; r < n; r++) {
      if (!isvar[r] || bad[r] || !wty[r] || posn[r] < nargs || Dc[r] <= Oc[r] || Fc[r] <= 0) continue;
      int already = 0;
      for (int q = 0; q < k; q++) if (root[q] == r) already = 1;
      if (already) continue;
      if (Dc[r] + Fc[r] > score) { score = Dc[r] + Fc[r]; best = r; }
    }
    if (best < 0) break;
    root[k] = best; fv_posk[k] = posn[best]; fv_nweb = k + 1;
  }
  if (!fv_nweb) FV_FAIL(9);
  for (int pc = 0, len; pc < n; pc += len) {
    int op = ip[pc], P, Q, R; len = 1 + vm_op_nargs(op);
    if (!reached[pc]) continue;
    fv_effect(op, ip, pc, &P, &Q, &R);
    int d = depths[pc];
    for (int k = 0; k < fv_nweb; k++) {
      if (Q && fv_find(par, pc) == root[k]) fv_def[pc] = (uint8_t)(k + 1);
      if ((op == OP_LREF || op == OP_LSET) && ip[pc + 1] == fv_posk[k] && fv_find(par, ST(pc, ip[pc + 1])) == root[k]) fv_ref[pc] = (uint8_t)(k + 1);
      if (fv_posk[k] < d && fv_find(par, ST(pc, fv_posk[k])) == root[k]) fv_mask[pc] |= (uint8_t)(1 << k);
    }
  }
  #undef ST
}
/* the code of a spill routine: store the live variables boxed into their slots (called with bl, so it saves x30; the memory stack is complete) */
static void flo_alloc(int pc, int next);
static void fmov_dd(int dd, int dn);
static void emit_spill_routine(int mask) {
  E(0xA9BF7FFEu);                                                  /* stp x30, xzr, [sp, #-16]! */
  for (int k = 0; k < fv_nweb; k++) if (mask & (1 << k)) {
    fmov_dd(0, FV_FIRSTREG + k); flo_alloc(0, 0);
    str_x(X0, X20, fv_posk[k] * 8);
  }
  E(0xA8C17FFEu);                                                  /* ldp x30, xzr, [sp], #16 */
  E(0xD65F03C0u);                                                  /* ret */
}

/* run one data instruction in the interpreter's handler: sp = vm_step(sp, ctx, pc) */
static void step_call(int pc, int next) {
  fv_spill_call(pc);
  mov_reg(X0, X19); mov_reg(X1, X22); mov_imm32(X2, (uint32_t)pc);
  ldr_x(X3, X22, OFF(fr)); mov_imm32(X4, (uint32_t)next); str_w(X4, X3, (int)offsetof(VFrame, pc));
  ldr_lit(X16, (uint64_t)(uintptr_t)vm_step); blr(X16);
  mov_reg(X19, X0);
  reload_regs();
}
/* a slow path out of line: branch to the returned label, which runs vm_step and rejoins at CONT */
static int add_stub(int kind, int pc, int next, int cont, int op) {
  if (nstubs == stubcap) { stubcap = stubcap ? stubcap * 2 : 256; stubs = realloc(stubs, (size_t)stubcap * sizeof(Stub)); if (!stubs) abort(); }
  stubs[nstubs].label = new_label(); stubs[nstubs].cont = cont; stubs[nstubs].pc = pc; stubs[nstubs].next = next;
  stubs[nstubs].kind = kind; stubs[nstubs].op = op;
  memcpy(stubs[nstubs].mat, pend, sizeof pend); stubs[nstubs].nmat = npend;   /* what the slow path must push first */
  stubs[nstubs].regres = 0; stubs[nstubs].flores = 0;
  memcpy(stubs[nstubs].sh, sh, sizeof sh); stubs[nstubs].nsh = nsh;   /* the shadow slots its slow path must box first */
  return stubs[nstubs++].label;
}
static int slow_stub(int pc, int next, int cont) { return add_stub(STUB_STEP, pc, next, cont, 0); }
/* test-and-branch, out of line: pop a value and jump to bytecode TARGET if it is NIL (JNIL) or not (JNNIL), else continue at NEXT.  It is the
   bytecode jump instruction itself when a comparison has been fused with it, and where the slow paths of a fused comparison rejoin. */
static void add_test_stub(int label, int target, int next, int jnil) {
  if (nstubs == stubcap) { stubcap = stubcap ? stubcap * 2 : 256; stubs = realloc(stubs, (size_t)stubcap * sizeof(Stub)); if (!stubs) abort(); }
  stubs[nstubs].label = label; stubs[nstubs].cont = next; stubs[nstubs].pc = target; stubs[nstubs].next = 0;
  stubs[nstubs].kind = STUB_TEST; stubs[nstubs].op = jnil; stubs[nstubs].nmat = 0; stubs[nstubs].regres = 0; stubs[nstubs].flores = 0; stubs[nstubs].nsh = 0;
  nstubs++;
}

/* Which bytecode words are jump targets (or points where native code is entered)?  A comparison is fused with the JNIL / JNNIL after it only
   when nothing jumps to that jump: the code that does, `or` and `cond` expansions, arrives with the comparison's value on the stack. */
static uint8_t *jit_targets; static int jit_nwords;
/* The stack depth (entries above the frame base) at each instruction start, from a dataflow pass over the bytecode; -1 unreachable, -2 the
   paths into it disagree.  A LET creates its variables by pushing their values, so a slot can be one of the pending entries: an LREF of
   a slot at or above the depth in memory must flush first.  Where the depth is not known nothing is deferred. */
static int *jit_depth;
/* the CHKTYPE double-float right after an instruction, when nothing jumps to it: that instruction and the check can be done together */
static int fusible_flocheck(const int32_t *ip, int next) {
  return next + 1 < jit_nwords && ip[next] == OP_CHKTYPE && ip[next + 1] == TC_FLONUM && !jit_targets[next] && jit_depth[next] >= 0;
}
static int fusible_jump(const int32_t *ip, int next) {
  if (next >= jit_nwords) return -1;
  int op = ip[next];
  return ((op == OP_JNIL || op == OP_JNNIL) && !jit_targets[next]) ? next : -1;
}

static void push_x0(void) { str_post(X0, X19, 8); }

static void fmov_dd(int dd, int dn) { if (dd != dn) E(0x1E604000u | (uint32_t)dn << 5 | (uint32_t)dd); }
static void flo_alloc(int pc, int next);
static void load_pend(int reg, Pend p) {
  if (p.kind == PK_FLO || p.kind == PK_DREG || p.kind == PK_WEB) { fprintf(stderr, "jit: internal error: an unboxed float used as a boxed operand\n"); abort(); }   /* see materialize_flo */
  if (p.kind == PK_REG) { if (reg != X28) mov_reg(reg, X28); }
  else ldr_x(reg, p.kind == PK_LOCAL ? X20 : X21, p.val * 8);
}
/* push one pending entry; an unboxed float is boxed first (flo_alloc: clobbers x0, x4-x7, x16, x17, and everything caller-saved on its slow
   path, so this runs only where no other register is live) */
static void store_entry(Pend p) {
  if (p.kind == PK_FLO || p.kind == PK_DREG) { fmov_dd(0, p.val); flo_alloc(0, 0); str_post(X0, X19, 8); }
  else if (p.kind == PK_DREG) { fmov_dd(0, p.val); flo_alloc(0, 0); str_post(X0, X19, 8); }
  else if (p.kind == PK_WEB) str_post(X23, X19, 8);                 /* the variable's slot: a placeholder, its value is in the register */
  else { load_pend(X15, p); str_post(X15, X19, 8); }
}
static void flush_list(const Pend *ps, int k) { for (int i = 0; i < k; i++) store_entry(ps[i]); }   /* uses x15 */
static void sh_box(Shadow x) { fmov_dd(0, x.reg); flo_alloc(0, 0); str_x(X0, X20, x.pos * 8); }   /* (clobbers what flo_alloc does) */
static void sh_materialize_all(void) { for (int i = 0; i < nsh; i++) sh_box(sh[i]); nsh = 0; }
static void sh_materialize_from(int pos) {                         /* the shadow slots at or above POS (an instruction's operands) */
  for (int i = 0; i < nsh; ) if (sh[i].pos >= pos) { sh_box(sh[i]); sh[i] = sh[--nsh]; } else i++;
}
static void sh_materialize_pos(int pos) {
  for (int i = 0; i < nsh; i++) if (sh[i].pos == pos) { sh_box(sh[i]); sh[i] = sh[--nsh]; return; }
}
static void sh_materialize_reg(int reg) {
  for (int i = 0; i < nsh; ) if (sh[i].reg == reg) { sh_box(sh[i]); sh[i] = sh[--nsh]; } else i++;
}
static void sh_drop_from(int pos) { for (int i = 0; i < nsh; ) if (sh[i].pos >= pos) sh[i] = sh[--nsh]; else i++; }
static Shadow *sh_find(int pos) { for (int i = 0; i < nsh; i++) if (sh[i].pos == pos) return &sh[i]; return NULL; }
static void flush(void) { sh_materialize_all(); flush_list(pend, npend); npend = 0; }
/* push the bottom M pending entries so that memory is complete up to the instruction's operands; a float variable's value (PK_DREG) is not
   boxed but left in its register behind a placeholder (a shadow slot) when there is room for another note */
static void flush_below(int m) {
  int base = cur_depth >= 0 ? cur_depth - npend : -1;
  for (int i = 0; i < m; i++) {
    if ((pend[i].kind == PK_DREG || pend[i].kind == PK_FLO) && base >= 0 && nsh < MAXSH) { str_post(X23, X19, 8); sh[nsh].pos = base + i; sh[nsh].reg = pend[i].val; nsh++; jit_shadows++; }
    else store_entry(pend[i]);
  }
}
static int dreg_in_top(int k) {                                    /* is one of the K topmost pending entries a float variable? */
  for (int i = 0; i < k && i < npend; i++) if (pend[npend - 1 - i].kind == PK_DREG || pend[npend - 1 - i].kind == PK_WEB) return 1;
  return 0;
}
static int has_dreg(void) { for (int i = 0; i < npend; i++) if (pend[i].kind == PK_DREG || pend[i].kind == PK_WEB) return 1; return 0; }
/* box an unboxed float that is pending, leaving it pending as a boxed result in x28 (only one result can be pending, so x28 is free) */
static void materialize_flo(void) {
  int any = 0, reg = -1;
  for (int i = 0; i < npend; i++) if (pend[i].kind == PK_FLO) {
    any = 1;
    if (reg >= 0 && reg != pend[i].val) { fprintf(stderr, "jit: internal error: two unboxed temporaries pending\n"); abort(); }
    reg = pend[i].val;
  }
  if (!any) return;
  fmov_dd(0, reg); flo_alloc(0, 0); mov_reg(X28, X0);
  for (int i = 0; i < npend; i++) if (pend[i].kind == PK_FLO) { pend[i].kind = PK_REG; pend[i].val = X28; }
}
static void defer(int kind, int val) {
  if (npend == MAXPEND) { flush_below(1); memmove(pend, pend + 1, sizeof(Pend) * (MAXPEND - 1)); npend--; }
  pend[npend].kind = (uint8_t)kind; pend[npend].val = val; npend++;
}
/* an instruction that takes K operands: afterwards everything pending is one of its operands (what was pending below them is pushed) */
static void lazy_begin(int k) {
  if (npend > k && npend <= MAXPEND && k >= 0) { int m = npend - k; flush_below(m); for (int i = 0; i < k && m + i < MAXPEND; i++) pend[i] = pend[m + i]; npend = k; }
}
/* operand I (0: the top) into REG, from the frame, the constants or the stack in memory */
static void opnd(int reg, int i) { if (i < npend) load_pend(reg, pend[npend - 1 - i]); else ldr_x(reg, X19, -8 * (i - npend + 1)); }
/* replace M operands in memory by the value in REG (M = 0: push it) */
static void push_m(int reg, int m) { if (m == 0) str_post(reg, X19, 8); else { if (m > 1) sub_imm(X19, X19, 8 * (m - 1)); str_x(reg, X19, -8); } }
/* The instruction's K operands are consumed and REG is its result.  When the next instruction will consume it (REG_RESULT_OK, decided by
   the compile loop: it is a lazy instruction and not a jump target), the result stays in x28 as a pending entry; the slow paths created
   for this instruction then pop vm_step's result into x28 when they rejoin.  Otherwise it is pushed.  Only one result can be pending:
   every instruction that takes operands first flushes whatever is not its operand (lazy_begin), so x28 is free when a result is made.
   x28 is callee-saved (it survives make_flonum and jit_wb) and no template writes it before its slow-path branches. */
static int reg_result_ok, flo_result_ok, istub0;
static void lazy_push_result(int reg, int k) {
  int m = k - npend;
  npend = 0;
  if (!reg_result_ok) { push_m(reg, m); return; }
  if (m > 0) sub_imm(X19, X19, 8 * m);
  if (reg != X28) mov_reg(X28, reg);
  pend[0].kind = PK_REG; pend[0].val = X28; npend = 1;
  for (int i = istub0; i < nstubs; i++) if (stubs[i].kind == STUB_STEP || stubs[i].kind == STUB_FLOARITH) stubs[i].regres = 1;
}
static void lazy_drop(int k) { int m = k - npend; npend = 0; if (m > 0) sub_imm(X19, X19, 8 * m); }

/* the write barrier after storing the value in x1 into the object in x0: nothing unless the value is a pointer into the nursery
   (a cheap range test first; the real barrier is jit_wb).  Clobbers the caller-saved registers when it calls. */
static void tst_bit4(int rn) { E(0xF27C0000u | rn << 5 | 0x1F); }            /* TST Xn, #16 */
static void tst_bit3(int rn) { E(0xF27D0000u | rn << 5 | 0x1F); }            /* TST Xn, #8 */
static void wb_check(void) {
  int skip = new_label();
  tst7(X1); bcond(C_EQ, skip);                                    /* a fixnum */
  ldur(X4, X0, -2); tst_bit3(X4); bcond(C_NE, skip);              /* the container is already in the remembered set (REM_BIT in its header) */
  lsr_imm(X2, X1, 3); lsl_imm(X2, X2, 3);
  ldr_lit(X16, (uint64_t)(uintptr_t)&ng_nur_lo); ldr_x(X3, X16, 0); cmp_reg(X2, X3); bcond(C_CC, skip);
  ldr_lit(X16, (uint64_t)(uintptr_t)&ng_nur_hi); ldr_x(X3, X16, 0); cmp_reg(X2, X3); bcond(C_HS, skip);
  ldr_lit(X16, (uint64_t)(uintptr_t)jit_wb); blr(X16);
  bind(skip);
}

/* branch to LABEL when a collection, an interrupt or a profile sample is pending (the interpreter's safe-point conditions) */
static void poll_flags(int label) {
  uintptr_t a[3] = { (uintptr_t)&gc_pending, (uintptr_t)&ng_attention, (uintptr_t)&prof_pending }, lo = a[0], hi = a[0];
  for (int i = 1; i < 3; i++) { if (a[i] < lo) lo = a[i]; if (a[i] > hi) hi = a[i]; }
  if (hi - lo <= 16000) {                                         /* the three flags are near each other: one base register (the common case) */
    ldr_lit(X16, (uint64_t)lo);
    ldr_w(X0, X16, (int)(a[0] - lo)); ldr_w(X1, X16, (int)(a[1] - lo)); orr_w(X0, X0, X1);
    ldr_w(X1, X16, (int)(a[2] - lo)); orr_w(X0, X0, X1);
  } else {
    ldr_lit(X16, (uint64_t)(uintptr_t)&gc_pending); ldr_w(X0, X16, 0);
    ldr_lit(X16, (uint64_t)(uintptr_t)&ng_attention); ldr_w(X1, X16, 0); orr_w(X0, X0, X1);
    ldr_lit(X16, (uint64_t)(uintptr_t)&prof_pending); ldr_w(X1, X16, 0); orr_w(X0, X0, X1);
  }
  cbnz_w(X0, label);
}

/* a call of a function that is not a closure (a primitive, ...): apply_stack, then push the result.  Done like the interpreter. */
static Obj *jit_call(Obj *spp, JitCtx *ctx, int n, int next) {
  ctx->fr->pc = next;
  vsp = (int)(spp - ctx->stk);
  Obj r = apply_stack(n);
  if (vsp >= vstack_size - 8) lisp_error("value stack exhausted");
  vstack[vsp++] = r;
  return vstack + vsp;
}
static void *jit_resume_stub;                                       /* shared code: resume the frame in x27 natively (built by jit_init) */

/* decode a code object's handle (a fixnum in x5, not 0) to its JitCode in x8, or branch to FAIL.  Clobbers x6, x7, x16. */
static void decode_handle(int fail) {
  asr_imm(X6, X5, 3); lsr_imm(X7, X6, 24);
  ldr_lit(X16, (uint64_t)(uintptr_t)&jit_epoch); ldrsw(X8, X16, 0); cmp_reg(X7, X8); bcond(C_NE, fail);   /* (a handle of this process's epoch names a code that exists) */
  ubfx(X6, X6, 0, 24); sub_imm(X6, X6, 1);
  ldr_lit(X16, (uint64_t)(uintptr_t)&jit_codes); ldr_x(X8, X16, 0); lsl_imm(X6, X6, 6); add_reg(X8, X8, X6);
}

/* a call (not a tail call).  A closure that takes exactly N arguments and whose code is already compiled is entered natively: the
   VM frame is pushed here and control jumps into the callee, with no return address (a RET resumes the caller from its frame).
   Anything else that is a closure is left to the interpreter; every other function goes through apply_stack. */
static void emit_call(int n, int pc, int next) {
  int bail = new_label(), prim = new_label(), cont = new_label();
  fv_spill_call(pc);                                                /* the callee, the interpreter and the collector must see the float variables */
  if (n > 400) { exit_seq(JIT_EXIT_BAIL, pc, 0); return; }          /* (immediates below) */
  poll_flags(bail);
  ldr_x(X0, X19, -(n + 1) * 8);
  and_imm7(X2, X0); cmp_imm(X2, TAG_OBJ); bcond(C_NE, prim);
  ldur(X3, X0, -2); ubfx(X3, X3, 8, 8); cmp_imm(X3, T_CLOSURE); bcond(C_NE, prim);
  /* a closure: exactly N required arguments, no &optional, no &rest, and compiled */
  ldur(X4, X0, 6);                                                    /* its code object */
  ldur(X5, X4, -2 + 8 * (1 + C_JIT)); cbz_x(X5, bail);
  decode_handle(bail);                                                /* x8 = the callee's JitCode */
  ldrsw(X5, X8, (int)offsetof(JitCode, arity)); cmp_imm(X5, n); bcond(C_NE, bail);   /* exactly N required arguments, no &optional, no &rest */
  ldr_x(X9, X8, (int)offsetof(JitCode, call_entry));
  /* room for another frame and for the arguments' stack */
  ldr_lit(X16, (uint64_t)(uintptr_t)&vfp); ldrsw(X10, X16, 0);
  ldr_lit(X16, (uint64_t)(uintptr_t)&ng_vfp_limit); ldrsw(X11, X16, 0); cmp_reg(X10, X11); bcond(C_GE, bail);
  ldr_lit(X16, (uint64_t)(uintptr_t)&ng_vsp_limit); ldrsw(X11, X16, 0); ldr_x(X12, X22, OFF(stk)); add_lsl(X12, X12, X11, 3);
  cmp_reg(X19, X12); bcond(C_HI, bail);
  /* push the callee's frame: vframes[vfp] = { closure, 0, base, spsp }; vfp++ */
  add_imm(X13, X27, (int)sizeof(VFrame));                             /* the new frame: the one after the current (the top of the frame stack) */
  str_x(X0, X13, (int)offsetof(VFrame, closure));
  str_w(XZR, X13, (int)offsetof(VFrame, pc));
  ldr_x(X14, X22, OFF(stk)); subs_reg(X14, X19, X14); asr_imm(X14, X14, 3); sub_imm(X14, X14, n); str_w(X14, X13, (int)offsetof(VFrame, base));
  ldr_lit(X16, (uint64_t)(uintptr_t)&spsp); ldr_w(X15, X16, 0); str_w(X15, X13, (int)offsetof(VFrame, spsp));
  add_imm(X10, X10, 1); ldr_lit(X16, (uint64_t)(uintptr_t)&vfp); str_w(X10, X16, 0);
  mov_imm32(X14, (uint32_t)next); str_w(X14, X27, (int)offsetof(VFrame, pc));     /* the caller resumes here */
  mov_reg(X27, X13); sub_imm(X20, X19, n * 8);
  str_x(X20, X22, OFF(fp)); str_x(X27, X22, OFF(fr));
  br_reg(X9);
  /* a function that is not a closure: apply_stack */
  bind(prim);
  mov_reg(X0, X19); mov_reg(X1, X22); mov_imm32(X2, (uint32_t)n); mov_imm32(X3, (uint32_t)next);
  ldr_lit(X16, (uint64_t)(uintptr_t)jit_call); blr(X16);
  mov_reg(X19, X0);
  reload_regs();
  b_to(cont);
  bind(bail); exit_seq(JIT_EXIT_BAIL, pc, 0);
  bind(cont);
}

/* RET: pop the result, drop the frame, and either return from the run (the outermost frame), resume the caller's native code, or
   leave a caller that is not compiled to the interpreter (the shared resume stub decides). */
static void emit_ret(int pc) {
  int outer = new_label();
  if (npend > 0) { load_pend(X0, pend[npend - 1]); npend = 0; }    /* the stack is reset below: nothing else needs pushing */
  else ldr_pre(X0, X19, -8);
  ldr_lit(X16, (uint64_t)(uintptr_t)&mv_count); mov_imm32(X1, 1); str_w(X1, X16, 0);
  sub_imm(X19, X20, 8);                                               /* vsp = base - 1 */
  ldr_lit(X16, (uint64_t)(uintptr_t)&vfp); ldr_w(X10, X16, 0); sub_imm(X10, X10, 1); str_w(X10, X16, 0);
  ldr_w(X11, X22, OFF(stop_vfp)); cmp_reg(X10, X11); bcond(C_EQ, outer);
  str_post(X0, X19, 8);
  sub_imm(X27, X27, (int)sizeof(VFrame));                             /* the caller's frame: the one below */
  str_x(X27, X22, OFF(fr));
  ldr_lit(X16, (uint64_t)(uintptr_t)jit_resume_stub); br_reg(X16);   /* (built before any blob is compiled) */
  bind(outer); str_x(X0, X22, OFF(retval)); exit_seq(JIT_EXIT_RETURN, pc, 0);
}

/* the shared stub: the result is on the stack, x27 is the frame to continue.  Compiled code resumes natively at the frame's saved pc;
   otherwise return to the interpreter with JIT_EXIT_RESUME. */
static void build_resume_stub(void) {
  cn = 0; nl = 0; nfx = 0; nlit = 0; nstubs = 0;
  int nojit = new_label();
  ldr_x(X0, X27, 0); sub_imm(X25, X0, 2);
  ldur(X4, X0, 6); ldur(X5, X4, -2 + 8 * (1 + C_CONSTS)); add_imm(X21, X5, 6);
  ldur(X5, X4, -2 + 8 * (1 + C_JIT)); cbz_x(X5, nojit);
  decode_handle(nojit);
  ldrsw(X6, X27, (int)offsetof(VFrame, base)); ldr_x(X7, X22, OFF(stk)); add_lsl(X20, X7, X6, 3);
  str_x(X20, X22, OFF(fp));
  ldrsw(X0, X27, (int)offsetof(VFrame, pc));
  ldr_x(X1, X8, (int)offsetof(JitCode, table)); E(0xB8607800u | (uint32_t)X0 << 16 | X1 << 5 | X2);
  ldr_x(X3, X8, (int)offsetof(JitCode, start)); E(0x8B204000u | (uint32_t)X2 << 16 | X3 << 5 | X2);
  br_reg(X2);
  bind(nojit);
  ldrsw(X1, X27, (int)offsetof(VFrame, pc)); mov_imm32(X0, JIT_EXIT_RESUME); mov_imm32(X2, 0);
  str_x(X19, X22, OFF(sp)); str_w(X1, X22, OFF(pc)); str_w(X0, X22, OFF(reason)); str_w(X2, X22, OFF(arg));
  emit_epilogue_regs();
  if (cn & 1) E(0);
  int pool_at = cn;
  for (int i = 0; i < nlit; i++) { E((uint32_t)(lits[i] & 0xFFFFFFFFu)); E((uint32_t)(lits[i] >> 32)); }
  for (int i = 0; i < nfx; i++) {
    Fix *f = &fxs[i];
    int target = f->kind == FX_LIT ? pool_at + 2 * f->label : lpos[f->label];
    int rel = target - f->at;
    switch (f->kind) {
    case FX_B: cb[f->at] |= (uint32_t)rel & 0x3FFFFFF; break;
    case FX_BCOND: case FX_LIT: cb[f->at] |= ((uint32_t)rel & 0x7FFFF) << 5; break;
    case FX_ADR: { uint32_t off = (uint32_t)(rel * 4); cb[f->at] |= (off & 3) << 29 | ((off >> 2) & 0x7FFFF) << 5; break; }
    }
  }
  size_t bytes = (size_t)cn * 4;
  uint8_t *dst = (uint8_t *)(((uintptr_t)arena_top + 15) & ~(uintptr_t)15);
  jit_write_begin(); memcpy(dst, cb, bytes); jit_write_end(dst, bytes);
  arena_top = dst + bytes;
  jit_resume_stub = dst;
}

/* the two operands of a binary operation: b -> x1 (popped), a -> x0 (still on the stack) */

/* ---- flonums: a header test and an inline nursery allocation ---- */

static void flo_check(int r, int slow) {                           /* R must be a flonum; clobbers x2, x3 */
  and_imm7(X2, r); cmp_imm(X2, TAG_OBJ); bcond(C_NE, slow);
  ldur(X3, r, -2); ubfx(X3, X3, 8, 8); cmp_imm(X3, T_FLONUM); bcond(C_NE, slow);
}
/* a new flonum holding d0, in x0 (the nursery's bump allocator, open-coded; the slow path calls make_flonum) */
static void flo_alloc(int pc, int next) {
#if defined(__SANITIZE_ADDRESS__)
  ldr_lit(X16, (uint64_t)(uintptr_t)make_flonum); blr(X16);
  (void)pc; (void)next;
#else
  int join = new_label(), slow = add_stub(STUB_ALLOC, pc, next, join, 0);
  ldr_lit(X16, (uint64_t)(uintptr_t)&n_o_hp); ldr_x(X4, X16, 0);
  ldr_lit(X17, (uint64_t)(uintptr_t)&n_o_limit); ldr_x(X6, X17, 0);
  add_imm(X5, X4, 16); cmp_reg(X5, X6); bcond(C_HI, slow);
  str_x(X5, X16, 0);
  mov_imm64(X7, HDR(1, T_FLONUM)); str_x(X7, X4, 0);
  stur_d(0, X4, 8); add_imm(X0, X4, TAG_OBJ);
  bind(join);
#endif
}

/* one binary instruction with both operands on the stack, a fixnum fast path and out-of-line slow paths: the flonum case
   (generic arithmetic on two flonums) and vm_step.  The stack is left untouched until a fast path succeeds. */
static int arith_fixnum(const int32_t *ip, int op, int pc, int next) {   /* returns the number of extra bytecode words consumed */
  int jpc = (op == OP_LT || op == OP_GT || op == OP_LE || op == OP_GE || op == OP_NUMEQ) ? fusible_jump(ip, next) : -1;
  lazy_begin(2);
  int cont = new_label();
  int jnil = jpc >= 0 && ip[jpc] == OP_JNIL;
  if (jpc >= 0) { add_test_stub(cont, ip[jpc + 1], jpc + 2, jnil); add_test_stub(jpc, ip[jpc + 1], jpc + 2, jnil); }   /* where the slow paths rejoin; the jump itself */
  int slow = slow_stub(pc, next, cont), flo = add_stub(STUB_FLOARITH, pc, next, cont, op);
  opnd(X1, 0); opnd(X0, 1);
  orr_reg(X2, X0, X1); tst7(X2); bcond(C_NE, flo);
  switch (op) {
  case OP_ADD: adds_reg(X3, X0, X1); bcond(C_VS, slow); break;
  case OP_SUB: subs_reg(X3, X0, X1); bcond(C_VS, slow); break;
  case OP_MUL: asr_imm(X2, X1, 3); mul_reg(X3, X0, X2); smulh(X4, X0, X2); cmp_asr63(X4, X3); bcond(C_NE, slow); break;
  case OP_LT: case OP_GT: case OP_LE: case OP_GE: case OP_NUMEQ: {
    int cond = op == OP_LT ? C_LT : op == OP_GT ? C_GT : op == OP_LE ? C_LE : op == OP_GE ? C_GE : C_EQ;
    cmp_reg(X0, X1);
    if (jpc >= 0) {                                                    /* compare and branch: no boolean is made */
      lazy_drop(2);
      bcond(jnil ? (cond ^ 1) : cond, ip[jpc + 1]);                   /* (an ARM condition inverts by flipping its low bit) */
      return 2;
    }
    csel(X3, X24, X23, cond); break; }
  }
  lazy_push_result(X3, 2);
  bind(cont);
  return 0;
}

/* the out-of-line flonum case of generic arithmetic: x0 = a, x1 = b, both still on the stack */
static void emit_floarith_stub(Stub *st) {
  memcpy(pend, st->mat, sizeof pend); npend = st->nmat;            /* its own slow path pushes what the instruction had pending */
  int op = st->op, slow = slow_stub(st->pc, st->next, st->cont), m = 2 - st->nmat;
  stubs[nstubs - 1].regres = st->regres;
  npend = 0;
  flo_check(X0, slow); flo_check(X1, slow);
  ldur_d(0, X0, 6); ldur_d(1, X1, 6);
  switch (op) {
  case OP_ADD: fop(FADD, 0, 0, 1); break;
  case OP_SUB: fop(FSUB, 0, 0, 1); break;
  case OP_MUL: fop(FMUL, 0, 0, 1); break;
  default: {
    int cond = op == OP_LT ? C_MI : op == OP_GT ? C_GT : op == OP_LE ? C_LS : op == OP_GE ? C_GE : C_EQ;
    fcmp(0, 1); bcond(C_VS, slow);                                  /* a NaN: the library's answer (it treats a NaN as equal to anything) */
    csel(X0, X24, X23, cond);
    if (st->regres) { if (m > 0) sub_imm(X19, X19, 8 * m); mov_reg(X28, X0); } else push_m(X0, m);
    b_to(st->cont);
    return; }
  }
  flo_alloc(st->pc, st->next);
  if (st->regres) { if (m > 0) sub_imm(X19, X19, 8 * m); mov_reg(X28, X0); } else push_m(X0, m);
  b_to(st->cont);
}

/* typed flonum instructions: the operands are trusted flonums */
/* operand I of a typed float instruction, as a double, into DREG: straight from d8 when it is the unboxed pending result, else from its box
   (GPR is the scratch register for the box: operand 0 uses x1, operand 1 x0) */
static void fopnd(int dreg, int i, int gpr) {
  if (i < npend && (pend[npend - 1 - i].kind == PK_FLO || pend[npend - 1 - i].kind == PK_DREG)) fmov_dd(dreg, pend[npend - 1 - i].val);
  else if (i >= npend && cur_depth >= 0 && sh_find(cur_depth - 1 - i)) fmov_dd(dreg, sh_find(cur_depth - 1 - i)->reg);   /* a shadow slot */
  else { opnd(gpr, i); ldur_d(dreg, gpr, 6); }
}
/* the double in d0 is a typed float instruction's result (K operands consumed): unboxed in d8 when the instruction that will consume it is
   a typed float instruction too (FLO_RESULT_OK), else boxed and pushed (or left in x28) as before */
/* the temporary (d8 or d9) that is free once the K operands of the instruction being compiled are consumed, or -1: not one that a pending
   entry or a shadow slot that stays is using */
static int temp_free_after(int k) {
  int used = 0;
  for (int i = 0; i + k < npend; i++)
    if ((pend[i].kind == PK_FLO || pend[i].kind == PK_DREG) && (pend[i].val == 8 || pend[i].val == 9)) used |= 1 << pend[i].val;
  for (int i = 0; i < nsh; i++)
    if ((sh[i].reg == 8 || sh[i].reg == 9) && (cur_depth < 0 || sh[i].pos < cur_depth - k)) used |= 1 << sh[i].reg;
  for (int r = 8; r <= 9; r++) if (!(used >> r & 1)) return r;
  return -1;
}
static void flo_result(int k, int pc, int next) {
  int r = flo_result_ok ? temp_free_after(k) : -1;
  if (r < 0) { flo_alloc(pc, next); lazy_push_result(X0, k); return; }
  int m = k - npend;
  npend = 0;
  if (m > 0) sub_imm(X19, X19, 8 * m);
  if (cur_depth >= 0) sh_drop_from(cur_depth - k);               /* (the operands that were shadow slots are consumed) */
  fmov_dd(r, 0);
  pend[0].kind = PK_FLO; pend[0].val = r; npend = 1;
  for (int i = istub0; i < nstubs; i++) if (stubs[i].kind == STUB_STEP) stubs[i].flores = r;
}

static int flonum_binary(const int32_t *ip, int op, int pc, int next) {
  lazy_begin(2);
  if (fusible_jump(ip, next) >= 0 && op != OP_DIVFL && op != OP_ADDFL && op != OP_SUBFL && op != OP_MULFL) sh_materialize_all();   /* (a branch: the target expects memory to be real) */
  if (op == OP_DIVFL) {
    int slow = slow_stub(pc, next, new_label());                    /* the join label is bound below */
    int cont = stubs[nstubs - 1].cont;
    fopnd(1, 0, X1); fopnd(0, 1, X0);
    fcmp0(1); bcond(C_EQ, slow);
    fop(FDIV, 0, 0, 1);
    flo_result(2, pc, next);
    bind(cont);
    return 0;
  }
  fopnd(1, 0, X1); fopnd(0, 1, X0);
  switch (op) {
  case OP_ADDFL: fop(FADD, 0, 0, 1); break;
  case OP_SUBFL: fop(FSUB, 0, 0, 1); break;
  case OP_MULFL: fop(FMUL, 0, 0, 1); break;
  default: {
    int cond = op == OP_LTFL ? C_MI : op == OP_GTFL ? C_GT : op == OP_LEFL ? C_LS : op == OP_GEFL ? C_GE : C_EQ;
    int jpc = fusible_jump(ip, next);
    fcmp(0, 1);
    if (jpc >= 0) {                                                    /* compare and branch (an unordered result is "false" for every condition here) */
      int jnil = ip[jpc] == OP_JNIL;
      add_test_stub(jpc, ip[jpc + 1], jpc + 2, jnil);
      lazy_drop(2);
      bcond(jnil ? (cond ^ 1) : cond, ip[jpc + 1]);
      return 2;
    }
    csel(X0, X24, X23, cond); lazy_push_result(X0, 2);
    return 0; }
  }
  flo_result(2, pc, next);
  return 0;
}

/* a simple vector in x0 with its header left in x3, or a branch to SLOW */
static void vec_check(int slow) {
  and_imm7(X2, X0); cmp_imm(X2, TAG_OBJ); bcond(C_NE, slow);
  ldur(X3, X0, -2); ubfx(X4, X3, 8, 8); cmp_imm(X4, T_VECTOR); bcond(C_NE, slow);
}
/* the index in x1 must be a fixnum below the vector's length (x3 holds the header; LIMIT_ADJUST 1: the last word is not an element) */
static void index_check(int slow, int limit_adjust) {
  tst7(X1); bcond(C_NE, slow);
  lsr_imm(X5, X3, 16);
  if (limit_adjust) { cmp_imm(X5, 1); bcond(C_CC, slow); sub_imm(X5, X5, 1); }     /* an empty vector has no descriptor: slow */
  asr_imm(X6, X1, 3); cmp_reg(X6, X5); bcond(C_CS, slow);
}
/* an element in x7 must not be a symbol (CAREF's uninitialised markers are symbols); clobbers x2, x3 */
static void not_symbol(int slow) {
  int ok = new_label();
  and_imm7(X2, X7); cmp_imm(X2, TAG_OBJ); bcond(C_NE, ok);
  ldur(X3, X7, -2); ubfx(X3, X3, 8, 8); cmp_imm(X3, T_SYMBOL); bcond(C_EQ, slow);
  bind(ok);
}

static int emit_svref(const int32_t *ip, int op, int pc, int next) {   /* ( v i -- x ) */
  lazy_begin(2);
  /* CAREF then CHKTYPE double-float: check the element is a float (which also says it is not a marker); any failure goes to the
     interpreter, which runs both instructions from the CAREF */
  int flo = op == OP_CAREF && fusible_flocheck(ip, next);
  int cont = new_label(), slow;
  if (flo) { slow = add_stub(STUB_BAIL, pc, pc, 0, 0); }
  else slow = slow_stub(pc, next, cont);
  int trusted = op == OP_SVREFX;
  opnd(X1, 0); opnd(X0, 1);
  if (!trusted) { vec_check(slow); index_check(slow, op == OP_CAREF || op == OP_CAREFAGG); }
  add_reg(X2, X0, X1); ldur(X7, X2, 6);
  if (flo) flo_check(X7, slow);
  else if (op == OP_CAREF) not_symbol(slow);
  lazy_push_result(X7, 2);
  bind(cont);
  return flo ? 2 : 0;
}
static void emit_svset(int op, int pc, int next) {              /* ( v i x -- x ) */
  lazy_begin(3);
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  int trusted = op == OP_SVSETX;
  opnd(X8, 0); opnd(X1, 1); opnd(X0, 2);
  if (!trusted) { vec_check(slow); index_check(slow, op == OP_CASET); }
  add_reg(X9, X0, X1);                                            /* the element's address (x2 and x3 are scratch below) */
  if (op == OP_CASET) { ldur(X7, X9, 6); not_symbol(slow); }
  stur(X8, X9, 6);
  mov_reg(X28, X8); mov_reg(X1, X8); wb_check();                  /* x0 still holds the vector; x28 survives the call */
  lazy_push_result(X28, 3);
  bind(cont);
}

/* AREF2 / ASET2: the checks of md2_index (neogenera.h) in native code.  Expects x0 = the array, x1 = i, x8 = j (all from the stack, which is not
   modified); on success x12 = the storage vector, x13 = the element's index in it.  Clobbers x2-x7, x9-x11, x14. */
static void md2_prepare(int slow) {
  and_imm7(X2, X0); cmp_imm(X2, TAG_OBJ); bcond(C_NE, slow);
  ldur(X3, X0, -2); ubfx(X4, X3, 8, 8); cmp_imm(X4, T_MDARRAY); bcond(C_NE, slow);
  ldur(X5, X0, -2 + 8 * (1 + AR_OFFSET)); cmp_reg(X5, X23); bcond(C_NE, slow);            /* not displaced */
  ldur(X5, X0, -2 + 8 * (1 + AR_DIMS));                                                   /* exactly two dimensions */
  and_imm7(X6, X5); cmp_imm(X6, TAG_CONS); bcond(C_NE, slow);
  ldur(X6, X5, -1); ldur(X7, X5, 7);                                                      /* d0, the rest */
  and_imm7(X9, X7); cmp_imm(X9, TAG_CONS); bcond(C_NE, slow);
  ldur(X9, X7, -1); ldur(X10, X7, 7);                                                     /* d1, nothing after it */
  cmp_reg(X10, X23); bcond(C_NE, slow);
  orr_reg(X11, X6, X9); orr_reg(X11, X11, X1); orr_reg(X11, X11, X8); tst7(X11); bcond(C_NE, slow);   /* d0 d1 i j fixnums */
  ldur(X12, X0, -2 + 8 * (1 + AR_DATA));                                                  /* the storage: a plain vector */
  and_imm7(X2, X12); cmp_imm(X2, TAG_OBJ); bcond(C_NE, slow);
  ldur(X3, X12, -2); ubfx(X4, X3, 8, 8); cmp_imm(X4, T_VECTOR); bcond(C_NE, slow);
  cmp_reg(X1, X6); bcond(C_HS, slow); cmp_reg(X8, X9); bcond(C_HS, slow);               /* 0 <= i < d0, 0 <= j < d1 (tagged, unsigned) */
  asr_imm(X13, X1, 3); asr_imm(X14, X9, 3); mul_reg(X13, X13, X14); asr_imm(X14, X8, 3); add_reg(X13, X13, X14);
  lsr_imm(X5, X3, 16); cmp_reg(X13, X5); bcond(C_HS, slow);                               /* inside the storage */
}
static void emit_aref2(int pc, int next, int flo) {                                       /* ( a i j -- x ); FLO: AREF2F */
  lazy_begin(3);
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  opnd(X8, 0); opnd(X1, 1); opnd(X0, 2);
  md2_prepare(slow);
  add_lsl(X14, X12, X13, 3); ldur(X7, X14, 6);
  if (flo) flo_check(X7, slow);                                                           /* the result must be a float */
  lazy_push_result(X7, 3);
  bind(cont);
}
/* the storage of a float vector in x0 into x12 (header in x3), and the subscript in x1 checked against it, or a branch to SLOW: a T_ADVEC
   that is not displaced, whose storage is a plain vector.  Clobbers x2-x6. */
static void dvec_prepare(int slow) {
  and_imm7(X2, X0); cmp_imm(X2, TAG_OBJ); bcond(C_NE, slow);
  ldur(X3, X0, -2); ubfx(X4, X3, 8, 8); cmp_imm(X4, T_ADVEC); bcond(C_NE, slow);
  ldur(X5, X0, -2 + 8 * (1 + AV_DISP)); cmp_reg(X5, X23); bcond(C_NE, slow);
  ldur(X12, X0, -2 + 8 * (1 + AV_DATA));
  and_imm7(X2, X12); cmp_imm(X2, TAG_OBJ); bcond(C_NE, slow);
  ldur(X3, X12, -2); ubfx(X4, X3, 8, 8); cmp_imm(X4, T_VECTOR); bcond(C_NE, slow);
  tst7(X1); bcond(C_NE, slow);
  lsr_imm(X5, X3, 16); asr_imm(X6, X1, 3); cmp_reg(X6, X5); bcond(C_CS, slow);    /* (unsigned: a negative subscript is huge) */
}
static void emit_dvref(int pc, int next) {                                                /* ( v i -- x ): a float, or the slow path */
  lazy_begin(2);
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  opnd(X1, 0); opnd(X0, 1);
  dvec_prepare(slow);
  add_reg(X2, X12, X1); ldur(X7, X2, 6);
  flo_check(X7, slow);
  lazy_push_result(X7, 2);
  bind(cont);
}
static void emit_dvset(int pc, int next) {                                                /* ( v i x -- x ) */
  lazy_begin(3);
  int cont = new_label(), slow = slow_stub(pc, next, cont), etok = new_label();
  opnd(X8, 0); opnd(X1, 1); opnd(X0, 2);
  dvec_prepare(slow);
  ldur(X5, X0, -2 + 8 * (1 + AV_ETYPE));                                                  /* a float array: the store needs no other check */
  cmp_imm(X5, AE_DOUBLE * 8); bcond(C_EQ, etok);
  cmp_imm(X5, AE_SINGLE * 8); bcond(C_NE, slow);
  bind(etok);
  flo_check(X8, slow);
  add_reg(X9, X12, X1); stur(X8, X9, 6);
  mov_reg(X28, X8); mov_reg(X0, X12); mov_reg(X1, X8); wb_check();
  lazy_push_result(X28, 3);
  bind(cont);
}

static void emit_aset2(int pc, int next) {                                                /* ( a i j v -- v ) */
  lazy_begin(4);
  int cont = new_label(), slow = slow_stub(pc, next, cont), store = new_label(), chkflo = new_label();
  opnd(X15, 0); opnd(X8, 1); opnd(X1, 2); opnd(X0, 3);
  md2_prepare(slow);
  ldur(X5, X0, -2 + 8 * (1 + AR_ETYPE));                                                  /* the element type: T, or a flonum type, inline */
  cmp_reg(X5, X23); bcond(C_EQ, store);
  cmp_imm(X5, AE_DOUBLE * 8); bcond(C_EQ, chkflo);
  cmp_imm(X5, AE_SINGLE * 8); bcond(C_NE, slow);
  bind(chkflo); flo_check(X15, slow);
  bind(store);
  add_lsl(X14, X12, X13, 3); stur(X15, X14, 6);
  mov_reg(X28, X15); mov_reg(X0, X12); mov_reg(X1, X15); wb_check();
  lazy_push_result(X28, 4);
  bind(cont);
}

static void emit_wrap(int k, int pc, int next) {
  if (k == 7) { flush(); step_call(pc, next); return; }            /* u64: a negative fixnum becomes a bignum */
  lazy_begin(1);
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  opnd(X0, 0); tst7(X0); bcond(C_NE, slow);
  if (k != 6) {                                                    /* WRAP kinds: 0 s8, 1 u8, 2 s16, 3 u16, 4 s32, 5 u32 */
    static const int ext[] = { 0, 3, 1, 4, 2, 5 };
    asr_imm(X1, X0, 3); sxt(ext[k], X1, X1); lsl_imm(X0, X1, 3);
  }
  lazy_push_result(X0, 1);
  bind(cont);
}

static int emit_chkundef(const int32_t *ip, int pc, int next) {
  if (npend > 0 && pend[npend - 1].kind != PK_FLO && fusible_flocheck(ip, next)) {
    /* CHKUNDEF then CHKTYPE double-float on a pending value: a float is never the marker, so one float check does for both; when it
       fails the interpreter runs both instructions (from this one), with their own errors */
    int bail = add_stub(STUB_BAILSTEP, pc, pc, 0, 0);
    stubs[nstubs - 1].kind = STUB_BAIL;
    opnd(X0, 0); flo_check(X0, bail);                                 /* (flo_check uses x2 and x3) */
    return 2;
  }
  if (npend > 0) {
    /* the value is a pending entry: compare it where it is and leave it pending.  The slow path (the error) pushes everything, runs the
       instruction and lets the interpreter continue after it, since the value can no longer be described as a slot or a constant. */
    int bail = add_stub(STUB_BAILSTEP, pc, next, 0, 0);
    ldr_x(X0, X21, ip[pc + 1] * 8); ldur(X1, X0, -1);
    opnd(X2, 0); cmp_reg(X2, X1); bcond(C_EQ, bail);
    return 0;
  }
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  ldr_x(X0, X21, ip[pc + 1] * 8); ldur(X1, X0, -1);                /* the marker: CAR of the constant */
  ldr_x(X2, X19, -8); cmp_reg(X2, X1); bcond(C_EQ, slow);
  bind(cont);
  return 0;
}

static void emit_ixchk(const int32_t *ip, int pc, int next) {
  lazy_begin(1);
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  opnd(X0, 0); tst7(X0); bcond(C_NE, slow);
  ldr_x(X1, X21, ip[pc + 1] * 8);
  ldur(X2, X1, -1);                                                /* lo */
  ldur(X3, X1, 7); ldur(X4, X3, -1);                               /* hi (NIL: no upper bound) */
  cmp_reg(X0, X2); bcond(C_LT, slow);
  cmp_reg(X4, X23); { int nohi = new_label(); bcond(C_EQ, nohi); cmp_reg(X0, X4); bcond(C_GT, slow); bind(nohi); }
  subs_reg(X5, X0, X2); bcond(C_VS, slow);
  lazy_push_result(X5, 1);
  bind(cont);
}

static void emit_div(int pc, int next) {                            /* ( a b -- a/b ): two flonums, the divisor not zero */
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  ldr_x(X1, X19, -8); ldr_x(X0, X19, -16);
  flo_check(X0, slow); flo_check(X1, slow);
  ldur_d(0, X0, 6); ldur_d(1, X1, 6); fcmp0(1); bcond(C_EQ, slow);
  fop(FDIV, 0, 0, 1);
  sub_imm(X19, X19, 8); flo_alloc(pc, next); str_x(X0, X19, -8);
  bind(cont);
}
static void emit_sqrt(int pc, int next) {                           /* ( x -- r ): a flonum that is not negative (and not a NaN) */
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  ldr_x(X0, X19, -8); flo_check(X0, slow);
  ldur_d(0, X0, 6); fcmp0(0); bcond(C_LT, slow);
  E(0x1E61C000u);                                                   /* fsqrt d0, d0 */
  flo_alloc(pc, next); str_x(X0, X19, -8);
  bind(cont);
}
static void emit_zerop(int pc, int next) {                          /* ( x -- bool ): a fixnum, or a flonum that is not a NaN */
  int cont = new_label(), slow = slow_stub(pc, next, cont), notfix = new_label();
  ldr_x(X0, X19, -8); tst7(X0); bcond(C_NE, notfix);
  cmp_imm(X0, 0); csel(X0, X24, X23, C_EQ); str_x(X0, X19, -8); b_to(cont);
  bind(notfix); flo_check(X0, slow);
  ldur_d(0, X0, 6); fcmp0(0); bcond(C_VS, slow);
  csel(X0, X24, X23, C_EQ); str_x(X0, X19, -8);
  bind(cont);
}
static void emit_float(int two, int pc, int next) {                 /* ( x -- f ) or ( x proto -- f ): a fixnum is converted, a flonum kept */
  int cont = new_label(), slow = slow_stub(pc, next, cont), notfix = new_label();
  ldr_x(X0, X19, -8 - 8 * two); tst7(X0); bcond(C_NE, notfix);
  asr_imm(X1, X0, 3); scvtf(0, X1);
  if (two) sub_imm(X19, X19, 8);
  flo_alloc(pc, next); str_x(X0, X19, -8); b_to(cont);
  bind(notfix); flo_check(X0, slow);
  if (two) { sub_imm(X19, X19, 8); str_x(X0, X19, -8); }
  bind(cont);
}

static void emit_bind(const int32_t *ip, int pc, int next) {        /* ( v -- ): bind the symbol dynamically */
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  ldr_x(X0, X21, ip[pc + 1] * 8); ldr_x(X1, X19, -8);
  ldr_lit(X16, (uint64_t)(uintptr_t)&spsp); ldrsw(X2, X16, 0);
  ldr_lit(X17, (uint64_t)(uintptr_t)&spec_size); ldrsw(X3, X17, 0); cmp_reg(X2, X3); bcond(C_GE, slow);
  ldr_lit(X17, (uint64_t)(uintptr_t)&specpdl); ldr_x(X4, X17, 0); add_lsl(X4, X4, X2, 4);
  ldur(X5, X0, 14);                                               /* the old value */
  str_x(X0, X4, 0); str_x(X5, X4, 8);
  add_imm(X2, X2, 1); str_w(X2, X16, 0);
  stur(X1, X0, 14);
  sub_imm(X19, X19, 8);
  wb_check();
  bind(cont);
}
/* BINDFL c  ( -- ), c = (SYM1 VALUE . SYM2): bind SYM1 to VALUE and SYM2 to its own current value (two specpdl entries).  Touches nothing on
   the stack.  The tagged cons cells hold their car at -1 and cdr at +7; a symbol's value is at +14 (as in emit_bind). */
static void emit_bindfl(const int32_t *ip, int pc, int next) {
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  ldr_x(X6, X21, ip[pc + 1] * 8);
  ldur(X0, X6, -1); ldur(X6, X6, 7);                              /* x0 = SYM1, x6 = (VALUE . SYM2) */
  ldur(X1, X6, -1); ldur(X7, X6, 7);                              /* x1 = VALUE, x7 = SYM2 */
  ldr_lit(X16, (uint64_t)(uintptr_t)&spsp); ldrsw(X2, X16, 0);
  ldr_lit(X17, (uint64_t)(uintptr_t)&spec_size); ldrsw(X3, X17, 0); add_imm(X5, X2, 2); cmp_reg(X5, X3); bcond(C_GT, slow);
  ldr_lit(X17, (uint64_t)(uintptr_t)&specpdl); ldr_x(X4, X17, 0); add_lsl(X4, X4, X2, 4);
  ldur(X5, X0, 14);                                               /* SYM1's old value */
  str_x(X0, X4, 0); str_x(X5, X4, 8);
  stur(X1, X0, 14);                                               /* bind SYM1 (before SYM2 is read, as the interpreter does) */
  ldur(X5, X7, 14);                                               /* SYM2's value, which stays what it is */
  str_x(X7, X4, 16); str_x(X5, X4, 24);
  add_imm(X2, X2, 2); str_w(X2, X16, 0);
  wb_check();                                                     /* the value VALUE stored into SYM1 (x0, x1) */
  bind(cont);
}
static void emit_unbind(int n) {
  for (int i = 0; i < n; i++) {
    ldr_lit(X16, (uint64_t)(uintptr_t)&spsp); ldrsw(X2, X16, 0); sub_imm(X2, X2, 1); str_w(X2, X16, 0);
    ldr_lit(X17, (uint64_t)(uintptr_t)&specpdl); ldr_x(X4, X17, 0); add_lsl(X4, X4, X2, 4);
    ldr_x(X0, X4, 0); ldr_x(X1, X4, 8);
    stur(X1, X0, 14);
    wb_check();
  }
}
static void emit_gset(const int32_t *ip, int pc, int next) {        /* ( v -- ): set the global value; a constant is an error (slow path) */
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  ldr_x(X0, X21, ip[pc + 1] * 8); ldur(X2, X0, 46);               /* S_FLAGS */
  tst_bit4(X2); bcond(C_NE, slow);                                /* SF_CONSTANT */
  ldr_pre(X1, X19, -8);
  stur(X1, X0, 14);
  wb_check();
  bind(cont);
}

/* the instructions written to take their operands from pending entries; every other one flushes them first */
static int lazy_op(int op) {
  switch (op) {
  case OP_CONST: case OP_LREF: case OP_POP: case OP_DUP: case OP_LSET: case OP_JNIL: case OP_JNNIL: case OP_RET:
  case OP_EQ: case OP_NOT: case OP_CAR: case OP_CDR: case OP_CARX: case OP_CDRX:
  case OP_ADD: case OP_SUB: case OP_MUL: case OP_LT: case OP_GT: case OP_LE: case OP_GE: case OP_NUMEQ:
  case OP_ADDFX: case OP_SUBFX: case OP_MULFX: case OP_INCFX: case OP_DECFX: case OP_LTFX: case OP_GTFX: case OP_LEFX: case OP_GEFX:
  case OP_NUMEQFX: case OP_LOGANDFX: case OP_LOGIORFX: case OP_LOGXORFX:
  case OP_ADDFL: case OP_SUBFL: case OP_MULFL: case OP_DIVFL: case OP_LTFL: case OP_GTFL: case OP_LEFL: case OP_GEFL: case OP_NUMEQFL:
  case OP_FIXTOFL: case OP_ROUND32: case OP_SVREF: case OP_SVREFX: case OP_CAREF: case OP_CAREFAGG: case OP_SVSET: case OP_SVSETX: case OP_CASET:
  case OP_AREF2: case OP_ASET2: case OP_WRAP: case OP_IXCHK: case OP_CHKUNDEF: case OP_DVREF: case OP_DVSET: case OP_AREF2F:
  case OP_DVREFX: case OP_DVSETX: case OP_AREF2FX: case OP_CHKTYPE:
    return 1;
  default: return 0;
  }
}

/* the instructions that accept an unboxed float (PK_FLO) as it is: the typed float instructions take it as a double, POP drops it, DUP
   copies it, LREF and CONST only add entries above it */
static int flo_aware(int op) {
  switch (op) {
  case OP_ROUND32:
  case OP_ADDFL: case OP_SUBFL: case OP_MULFL: case OP_DIVFL: case OP_LTFL: case OP_GTFL: case OP_LEFL: case OP_GEFL: case OP_NUMEQFL:
  case OP_POP: case OP_DUP: case OP_LREF: case OP_CONST: case OP_CHKTYPE:
    return 1;
  default: return 0;
  }
}
static int flo_consumer(int op) {                                   /* (a result is left unboxed only for one of these) */
  switch (op) {
  case OP_ROUND32:
  case OP_ADDFL: case OP_SUBFL: case OP_MULFL: case OP_DIVFL: case OP_LTFL: case OP_GTFL: case OP_LEFL: case OP_GEFL: case OP_NUMEQFL:
  case OP_POP:
    return 1;
  default: return 0;
  }
}

/* a binary instruction on two fixnums (trusted), result in x0: REG_OP emits it from x0 = a, x1 = b */
#define FX_BINARY(code) do { lazy_begin(2); opnd(X1, 0); opnd(X0, 1); code; lazy_push_result(X0, 2); } while (0)
#define UNARY(code) do { lazy_begin(1); opnd(X0, 0); code; lazy_push_result(X0, 1); } while (0)

/* the instruction just emitted pushed the first value of float variable K (its result is the top of the stack: pending, or in memory):
   move the double into the variable's register and leave the slot pending as a placeholder (PK_WEB) */
static void fv_capture(int k) {
  int r = FV_FIRSTREG + k;
  sh_materialize_reg(r);                                            /* (a shadow slot that still shows the register's old value) */
  if (npend == 0) { ldr_pre(X0, X19, -8); ldur_d(r, X0, 6); defer(PK_WEB, r); return; }
  Pend p = pend[npend - 1];
  if (p.kind == PK_FLO || p.kind == PK_DREG) fmov_dd(r, p.val);
  else { load_pend(X0, p); ldur_d(r, X0, 6); }
  pend[npend - 1].kind = PK_WEB; pend[npend - 1].val = r;
}

static int emit_instruction(const int32_t *ip, int pc, int op, int next) {
  int depth = jit_depth[pc];
  cur_depth = depth;
  if (!lazy_op(op) || depth < 0) flush();
  else if (!flo_aware(op) && !(op == OP_LSET && fv_ref[pc])) {
    int P, Q, R;
    if (fv_nweb && fv_effect(op, ip, pc, &P, &Q, &R)) {             /* (float variables in registers: the entries below its operands may stay as they are) */
      if (dreg_in_top(R)) flush();
      else { sh_materialize_from(depth - R); materialize_flo(); }
    }
    else if (has_dreg()) flush();                                   /* only float instructions take a float variable's register as it is */
    else { sh_materialize_all(); materialize_flo(); }               /* an instruction that needs its operands boxed */
  }
  switch (op) {
  case OP_BIND: emit_bind(ip, pc, next); break;
  case OP_BINDFL: emit_bindfl(ip, pc, next); break;
  case OP_UNBIND: emit_unbind(ip[pc + 1]); break;
  case OP_GSET: emit_gset(ip, pc, next); break;
  case OP_CONST:
    if (depth < 0) { ldr_x(X0, X21, ip[pc + 1] * 8); push_x0(); } else defer(PK_CONST, ip[pc + 1]);
    break;
  case OP_LREF:
    if (depth < 0) { ldr_x(X0, X20, ip[pc + 1] * 8); push_x0(); break; }
    if (fv_ref[pc]) { defer(PK_DREG, FV_FIRSTREG + fv_ref[pc] - 1); break; }   /* a float variable: its value is in a register */
    if (ip[pc + 1] >= depth - npend) {                              /* the slot itself is pending (a LET variable just made): push up to it, no further */
      int m = ip[pc + 1] - (depth - npend) + 1;
      if (m > npend) m = npend;
      flush_below(m);
      for (int i = m; i < npend; i++) pend[i - m] = pend[i];
      npend -= m;
    }
    sh_materialize_pos(ip[pc + 1]);                                 /* (a shadow slot holds only a placeholder) */
    defer(PK_LOCAL, ip[pc + 1]);
    break;
  case OP_LSET:
    if (fv_ref[pc]) {                                               /* a float variable: the value (a flonum, by the analysis) goes to its register */
      int dst = FV_FIRSTREG + fv_ref[pc] - 1, src = -1, boxed = 0;
      Pend p = { 0, 0 };
      if (npend > 0) { p = pend[--npend]; if (p.kind == PK_FLO || p.kind == PK_DREG) src = p.val; else boxed = 1; }
      else if (sh_find(depth - 1)) { src = sh_find(depth - 1)->reg; sh_drop_from(depth - 1); sub_imm(X19, X19, 8); }
      flush();                                                      /* pending entries may still hold the old value (a PK_DREG of this variable is boxed here); registers survive it */
      if (src >= 0) fmov_dd(dst, src);
      else if (boxed) { load_pend(X0, p); ldur_d(dst, X0, 6); }     /* (x28, a constant or a slot: none is touched by flush) */
      else { ldr_pre(X0, X19, -8); ldur_d(dst, X0, 6); }
      break;
    }
    if (npend > 0) load_pend(X0, pend[--npend]); else ldr_pre(X0, X19, -8);
    flush();                                                        /* nothing pending may still refer to the slot's old value (x0 survives: flush uses x15) */
    str_x(X0, X20, ip[pc + 1] * 8);
    break;
  case OP_FREF: ldr_x(X0, X25, (2 + ip[pc + 1]) * 8); push_x0(); break;
  case OP_POP: if (npend > 0) npend--; else sub_imm(X19, X19, 8); break;
  case OP_DUP:
    if (npend > 0) defer(pend[npend - 1].kind == PK_WEB ? PK_DREG : pend[npend - 1].kind, pend[npend - 1].val);
    else if (sh_find(depth - 1)) defer(PK_DREG, sh_find(depth - 1)->reg);       /* (the copy of a shadow slot is the register again) */
    else { ldr_x(X0, X19, -8); push_x0(); }
    break;
  case OP_SLIDE: ldr_x(X0, X19, -8); sub_imm(X19, X19, ip[pc + 1] * 8); str_x(X0, X19, -8); break;
  case OP_GREF: {
    int cont = new_label(), slow = slow_stub(pc, next, cont);
    ldr_x(X0, X21, ip[pc + 1] * 8); ldur(X1, X0, 14); cmp_imm(X1, 11); bcond(C_EQ, slow);   /* S_VALUE; UNBOUND */
    str_post(X1, X19, 8); bind(cont); break; }
  case OP_GFUN: {
    int cont = new_label(), slow = slow_stub(pc, next, cont);
    ldr_x(X0, X21, ip[pc + 1] * 8); ldur(X1, X0, 22);                                         /* S_FUNC */
    cmp_reg(X1, X23); bcond(C_EQ, slow);
    and_imm7(X2, X1); cmp_imm(X2, TAG_CONS); bcond(C_EQ, slow);                              /* a macro */
    str_post(X1, X19, 8); bind(cont); break; }
  case OP_JNIL: case OP_JNNIL:
    lazy_begin(1); opnd(X0, 0); lazy_drop(1);
    cmp_reg(X0, X23); bcond(op == OP_JNIL ? C_EQ : C_NE, ip[pc + 1]);
    break;
  case OP_JMP: {
    int t = ip[pc + 1];
    if (t <= pc) {                                              /* a backward jump is a safe point */
      int safe = new_label();
      poll_flags(safe);
      b_to(t);
      bind(safe); fv_spill_call(pc); exit_seq(JIT_EXIT_SAFEPOINT, t, 0);
    } else b_to(t);
    break; }
  case OP_CALL: emit_call(ip[pc + 1], pc, next); break;
  case OP_RET: emit_ret(pc); break;
  case OP_TAILCALL: case OP_RETV: fv_spill_call(pc); exit_seq(JIT_EXIT_BAIL, pc, 0); break;
  case OP_EQ: FX_BINARY((cmp_reg(X0, X1), csel(X0, X24, X23, C_EQ))); break;
  case OP_NOT: UNARY((cmp_reg(X0, X23), csel(X0, X24, X23, C_EQ))); break;
  case OP_CAR: case OP_CDR: case OP_CARX: case OP_CDRX: {
    lazy_begin(1);
    int cont = new_label(), slow = 0;
    if (op == OP_CAR || op == OP_CDR) slow = slow_stub(pc, next, cont);
    opnd(X0, 0);
    if (op == OP_CAR || op == OP_CDR) { and_imm7(X2, X0); cmp_imm(X2, TAG_CONS); bcond(C_NE, slow); }
    ldur(X0, X0, (op == OP_CAR || op == OP_CARX) ? -1 : 7);
    lazy_push_result(X0, 1);
    bind(cont); break; }
  case OP_ADD: case OP_SUB: case OP_MUL: case OP_LT: case OP_GT: case OP_LE: case OP_GE: case OP_NUMEQ: return arith_fixnum(ip, op, pc, next);
  case OP_ADDFX: FX_BINARY(add_reg(X0, X0, X1)); break;
  case OP_SUBFX: FX_BINARY(E(0xCB000000u | (uint32_t)X1 << 16 | X0 << 5 | X0)); break;
  case OP_MULFX: FX_BINARY((asr_imm(X1, X1, 3), mul_reg(X0, X0, X1))); break;
  case OP_INCFX: UNARY(add_imm(X0, X0, 8)); break;
  case OP_DECFX: UNARY(sub_imm(X0, X0, 8)); break;
  case OP_LTFX: case OP_GTFX: case OP_LEFX: case OP_GEFX: case OP_NUMEQFX: {
    int cond = op == OP_LTFX ? C_LT : op == OP_GTFX ? C_GT : op == OP_LEFX ? C_LE : op == OP_GEFX ? C_GE : C_EQ;
    int jpc = fusible_jump(ip, next);
    lazy_begin(2); opnd(X1, 0); opnd(X0, 1); cmp_reg(X0, X1);
    if (jpc >= 0) {
      int jnil = ip[jpc] == OP_JNIL;
      add_test_stub(jpc, ip[jpc + 1], jpc + 2, jnil);
      lazy_drop(2);
      bcond(jnil ? (cond ^ 1) : cond, ip[jpc + 1]);
      return 2;
    }
    csel(X0, X24, X23, cond); lazy_push_result(X0, 2); break; }
  case OP_LOGANDFX: FX_BINARY(and_reg(X0, X0, X1)); break;
  case OP_LOGIORFX: FX_BINARY(orr_reg(X0, X0, X1)); break;
  case OP_LOGXORFX: FX_BINARY(eor_reg(X0, X0, X1)); break;
  case OP_ADDFL: case OP_SUBFL: case OP_MULFL: case OP_DIVFL: case OP_LTFL: case OP_GTFL: case OP_LEFL: case OP_GEFL: case OP_NUMEQFL:
    return flonum_binary(ip, op, pc, next);
  case OP_FIXTOFL: lazy_begin(1); opnd(X0, 0); asr_imm(X0, X0, 3); scvtf(0, X0); flo_result(1, pc, next); break;
  case OP_ROUND32: {                                                /* ( x -- r ): the flonum x (checked before it by the compiler's CHKTYPE) rounded to single */
    lazy_begin(1); fopnd(0, 0, X0);
    E(0x1E624000u);                                                 /* fcvt s0, d0 */
    E(0x1E22C000u);                                                 /* fcvt d0, s0 */
    flo_result(1, pc, next); break; }
  case OP_SVREF: case OP_SVREFX: case OP_CAREF: case OP_CAREFAGG: return emit_svref(ip, op, pc, next);
  case OP_SVSET: case OP_SVSETX: case OP_CASET: emit_svset(op, pc, next); break;
  case OP_AREF2: emit_aref2(pc, next, 0); break;
  case OP_AREF2F: emit_aref2(pc, next, 1); break;
  case OP_CHKTYPE:
    if (ip[pc + 1] != TC_FLONUM) { flush(); step_call(pc, next); break; }
    if (npend > 0) {                                                /* the value is pending: check it where it is and leave it */
      if (pend[npend - 1].kind == PK_FLO || pend[npend - 1].kind == PK_DREG) break;   /* an unboxed float is a float */
      materialize_flo();
      int bail = add_stub(STUB_BAILSTEP, pc, next, 0, 0);
      opnd(X0, 0); flo_check(X0, bail);
    } else if (!sh_find(depth - 1)) {                               /* (a shadow slot holds a float variable's value: it is a float) */
      int cont = new_label(), slow = slow_stub(pc, next, cont);
      ldr_x(X0, X19, -8); flo_check(X0, slow);
      bind(cont);
    }
    break;
  case OP_DVREF: emit_dvref(pc, next); break;
  case OP_DVREFX: {                                                 /* the array trusted: its storage, the subscript checked, the element */
    lazy_begin(2);
    int cont = new_label(), slow = slow_stub(pc, next, cont);
    opnd(X1, 0); opnd(X0, 1);
    ldur(X12, X0, -2 + 8 * (1 + AV_DATA)); ldur(X3, X12, -2);
    tst7(X1); bcond(C_NE, slow);
    lsr_imm(X5, X3, 16); asr_imm(X6, X1, 3); cmp_reg(X6, X5); bcond(C_CS, slow);
    add_reg(X2, X12, X1); ldur(X7, X2, 6);
    lazy_push_result(X7, 2);
    bind(cont); break; }
  case OP_DVSETX: {
    lazy_begin(3);
    int cont = new_label(), slow = slow_stub(pc, next, cont);
    opnd(X8, 0); opnd(X1, 1); opnd(X0, 2);
    ldur(X12, X0, -2 + 8 * (1 + AV_DATA)); ldur(X3, X12, -2);
    tst7(X1); bcond(C_NE, slow);
    lsr_imm(X5, X3, 16); asr_imm(X6, X1, 3); cmp_reg(X6, X5); bcond(C_CS, slow);
    flo_check(X8, slow);
    add_reg(X9, X12, X1); stur(X8, X9, 6);
    mov_reg(X28, X8); mov_reg(X0, X12); mov_reg(X1, X8); wb_check();
    lazy_push_result(X28, 3);
    bind(cont); break; }
  case OP_AREF2FX: {                                                /* the array trusted: data[i * d1 + j], the subscripts checked */
    lazy_begin(3);
    int cont = new_label(), slow = slow_stub(pc, next, cont);
    opnd(X8, 0); opnd(X1, 1); opnd(X0, 2);
    orr_reg(X2, X1, X8); tst7(X2); bcond(C_NE, slow);
    ldur(X5, X0, -2 + 8 * (1 + AR_DIMS)); ldur(X6, X5, -1); ldur(X5, X5, 7); ldur(X5, X5, -1);   /* d0, d1 */
    cmp_reg(X1, X6); bcond(C_CS, slow); cmp_reg(X8, X5); bcond(C_CS, slow);                       /* (tagged, unsigned) */
    asr_imm(X13, X1, 3); asr_imm(X14, X5, 3); mul_reg(X13, X13, X14); asr_imm(X14, X8, 3); add_reg(X13, X13, X14);
    ldur(X12, X0, -2 + 8 * (1 + AR_DATA)); add_lsl(X14, X12, X13, 3); ldur(X7, X14, 6);
    lazy_push_result(X7, 3);
    bind(cont); break; }
  case OP_DVSET: emit_dvset(pc, next); break;
  case OP_ASET2: emit_aset2(pc, next); break;
  case OP_WRAP: emit_wrap(ip[pc + 1], pc, next); break;
  case OP_CHKUNDEF: return emit_chkundef(ip, pc, next);
  case OP_IXCHK: emit_ixchk(ip, pc, next); break;
  case OP_CHKFIX: { int cont = new_label(), slow = slow_stub(pc, next, cont); ldr_x(X0, X19, -8); tst7(X0); bcond(C_NE, slow); bind(cont); break; }
  case OP_DIV: emit_div(pc, next); break;
  case OP_SQRT: emit_sqrt(pc, next); break;
  case OP_ZEROP: emit_zerop(pc, next); break;
  case OP_FLOAT1: emit_float(0, pc, next); break;
  case OP_FLOAT2: emit_float(1, pc, next); break;
  default: step_call(pc, next); break;
  }
  return 0;
}

/* ---- compiling one code object ---- */
static JitCode *jit_compile(Obj code) {
  Obj instrs = SLOT(code, C_INSTRS);
  size_t nbytes = NSTR_LEN(instrs);
  int n = (int)(nbytes / 4);
  const int32_t *ip = (const int32_t *)NSTR_DATA(instrs);
  if (n <= 0 || n > 60000 || jit_ncodes >= 0xFFFFF0 || arena_top + 1024 > arena + ARENA_SIZE) return NULL;
  cn = 0; nl = 0; nfx = 0; nlit = 0; nstubs = 0;
  for (int i = 0; i < n; i++) new_label();                       /* label i is the bytecode word i */
  L_EXIT = new_label(); L_START = new_label(); L_TABLE = new_label();
  int L_BAILSTACK = new_label(), L_TRAP = new_label();
  /* where can control arrive from somewhere other than the previous instruction? (see fusible_jump) */
  static uint8_t *targets; static int targets_cap;
  if (n + 1 > targets_cap) { targets_cap = n + 64; targets = realloc(targets, (size_t)targets_cap); if (!targets) abort(); }
  memset(targets, 0, (size_t)n + 1);
  targets[0] = 1;
  for (int pc = 0; pc < n; ) {
    int op = ip[pc], len = 1 + vm_op_nargs(op);
    if ((op == OP_JMP || op == OP_JNIL || op == OP_JNNIL) && ip[pc + 1] >= 0 && ip[pc + 1] <= n) targets[ip[pc + 1]] = 1;
    if (op == OP_CALL && pc + len <= n) targets[pc + len] = 1;                  /* a return into this function resumes here */
    pc += len;
  }
  jit_targets = targets; jit_nwords = n;
  /* the stack depth at each instruction (see jit_depth) */
  static int *depths; static int depths_cap;
  if (n + 1 > depths_cap) { depths_cap = n + 64; depths = realloc(depths, (size_t)depths_cap * sizeof(int)); if (!depths) abort(); }
  for (int i = 0; i <= n; i++) depths[i] = -1;
  depths[0] = (int)UNFIX(SLOT(code, C_NREQ)) + (int)UNFIX(SLOT(code, C_NOPT)) + (SLOT(code, C_REST) != NIL);
  for (int changed = 1; changed; ) {
    changed = 0;
    for (int pc = 0; pc < n; ) {
      int op = ip[pc], len = 1 + vm_op_nargs(op), d = depths[pc];
      if (d != -1) {
        int nd = d < 0 ? -2 : d + op_delta(op, ip, pc);
        int succ[2], ns = 0;
        if (op == OP_JMP || op == OP_JNIL || op == OP_JNNIL) succ[ns++] = ip[pc + 1];
        if (op != OP_JMP && op != OP_RET && op != OP_RETV && op != OP_TAILCALL) succ[ns++] = pc + len;
        for (int k = 0; k < ns; k++) {
          int t = succ[k];
          if (t < 0 || t >= n) continue;
          int v = nd < 0 ? -2 : nd;
          if (depths[t] == -1) { depths[t] = v; changed = 1; }
          else if (depths[t] != v && depths[t] != -2) { depths[t] = -2; changed = 1; }
        }
      }
      pc += len;
    }
  }
  jit_depth = depths;
  fv_analyze(code, ip, n, depths);
  jit_fvars += fv_nweb;
  for (int m = 0; m < (1 << FV_MAXREGS); m++) fv_sub_label[m] = -1;
  if (jit_verbose) { if (fv_nweb) fprintf(stderr, "; jit: %d float variable%s in registers\n", fv_nweb, fv_nweb == 1 ? "" : "s"); else if (fv_why) fprintf(stderr, "; jit: no float variables (%d)\n", fv_why); }
  /* the largest the stack can grow while this function runs: the sum of the pushes (a safe overestimate) */
  int bound = 8;
  for (int pc = 0; pc < n; ) {
    int op = ip[pc], d = op_delta(op, ip, pc);
    if (d > 0) bound += d;
    pc += 1 + vm_op_nargs(op);
  }
  /* entry: save registers, load the context, check the headroom, jump through the table */
  bind(L_START);
  emit_prologue_regs();
  mov_reg(X22, X0);
  ldr_x(X27, X22, OFF(fr));
  ldr_x(X19, X22, OFF(sp)); ldr_x(X20, X22, OFF(fp)); ldr_x(X21, X22, OFF(consts));
  ldr_x(X23, X22, OFF(nil)); ldr_x(X24, X22, OFF(tt));
  ldr_x(X25, X22, OFF(closure)); sub_imm(X25, X25, 2);
  ldr_x(X26, X22, OFF(splim));
  ldrsw(X0, X22, OFF(pc));
  mov_imm64(X1, (uint64_t)bound * 8); add_reg(X1, X19, X1); cmp_reg(X1, X26); bcond(C_HI, L_BAILSTACK);
  adr(X1, L_TABLE); E(0xB8607800u | (uint32_t)X0 << 16 | X1 << 5 | X2);   /* ldr w2, [x1, x0, lsl #2] */
  adr(X3, L_START); E(0x8B204000u | (uint32_t)X2 << 16 | X3 << 5 | X2);    /* add x2, x3, w2, uxtw */
  E(0xD61F0000u | X2 << 5);                                      /* br x2 */
  bind(L_BAILSTACK); mov_reg(X1, X0); mov_imm32(X0, JIT_EXIT_BAIL); mov_imm32(X2, 0); b_to(L_EXIT);
  bind(L_TRAP); mov_imm32(X0, JIT_EXIT_BAIL); mov_imm32(X1, 0); mov_imm32(X2, 0);
  bind(L_EXIT);
  str_x(X19, X22, OFF(sp)); str_w(X1, X22, OFF(pc)); str_w(X0, X22, OFF(reason)); str_w(X2, X22, OFF(arg));
  emit_epilogue_regs();
  /* the entry for calls from other native code (see emit_call): x0 = the closure, its frame already pushed, execution at pc 0 */
  int L_CALLENTRY = new_label(), L_CALLBAIL = new_label();
  bind(L_CALLENTRY);
  sub_imm(X25, X0, 2); ldur(X4, X0, 6); ldur(X5, X4, -2 + 8 * (1 + C_CONSTS)); add_imm(X21, X5, 6);
  mov_imm64(X1, (uint64_t)bound * 8); add_reg(X1, X19, X1); cmp_reg(X1, X26); bcond(C_HI, L_CALLBAIL);
  b_to(0);
  bind(L_CALLBAIL); exit_seq(JIT_EXIT_BAIL, 0, 0);
  /* the instructions.  Every jump target is reached with nothing pending: the code falling into it flushes first. */
  npend = 0; nsh = 0; cur_depth = -1;
  for (int pc = 0; pc < n; ) {
    int op = ip[pc], len = 1 + vm_op_nargs(op);
    if (targets[pc]) flush();
    bind(pc);
    { int q = pc + len;
      reg_result_ok = q < n && !targets[q] && depths[q] >= 0 && lazy_op(ip[q]);
      int k = 0;                                                    /* the instruction that will consume a result made here */
      while (q < n && !targets[q] && depths[q] >= 0 && (ip[q] == OP_LREF || ip[q] == OP_CONST) && k < MAXPEND - 1) { q += 2; k++; }
      flo_result_ok = q < n && !targets[q] && depths[q] >= 0 && (flo_consumer(ip[q]) || (ip[q] == OP_LSET && fv_ref[q])); }   /* (an assignment to a float variable takes the double) */
    istub0 = nstubs;
    if (fv_def[pc]) { reg_result_ok = 1; flo_result_ok = 1; }       /* the result becomes a float variable: keep it in a register for the capture */
    int adv = emit_instruction(ip, pc, op, pc + len);
    int last = pc;                                                  /* (an instruction may have consumed the ones after it) */
    for (int q = pc + len; q < pc + len + adv; q += 1 + vm_op_nargs(ip[q])) last = q;
    if (last != pc && fv_def[pc]) return NULL;                      /* cannot happen: a fused instruction is never a float definition */
    if (fv_def[last]) fv_capture(fv_def[last] - 1);
    if (nsh) {                                                      /* shadow slots at or above the consumed operands are gone (or overwritten by the result) */
      int P, Q, R;
      if (cur_depth >= 0 && fv_effect(op, ip, pc, &P, &Q, &R)) sh_drop_from(cur_depth - P); else nsh = 0;
    }
    pc += len + adv;
  }
  flush();
  npend = 0; reg_result_ok = 0; flo_result_ok = 0;              /* (slow paths never leave results pending) */
  /* out-of-line slow paths, and the spill routines they call (which can add allocation slow paths in their turn) */
  static uint8_t sub_done[1 << FV_MAXREGS];
  memset(sub_done, 0, sizeof sub_done);
  for (int si = 0;;) {
   for (; si < nstubs; si++) {                                   /* (the emitters may add stubs: nstubs grows) */
    Stub st = stubs[si];
    bind(st.label);
    if (st.kind == STUB_STEP || st.kind == STUB_BAILSTEP || st.kind == STUB_BAIL) for (int j = 0; j < st.nsh; j++) sh_box(st.sh[j]);
    if (st.kind == STUB_STEP) {
      flush_list(st.mat, st.nmat); step_call(st.pc, st.next);
      if (st.regres) ldr_pre(X28, X19, -8);                       /* the fast path left its result in x28 */
      if (st.flores) { ldr_pre(X15, X19, -8); ldur_d(st.flores, X15, 6); }  /* ... or unboxed in d8/d9 */
      b_to(st.cont);
    }
    else if (st.kind == STUB_BAILSTEP) { flush_list(st.mat, st.nmat); step_call(st.pc, st.next); exit_seq(JIT_EXIT_BAIL, st.next, 0); }
    else if (st.kind == STUB_BAIL) { flush_list(st.mat, st.nmat); fv_spill_call(st.pc); exit_seq(JIT_EXIT_BAIL, st.pc, 0); }
    else if (st.kind == STUB_ALLOC) { ldr_lit(X16, (uint64_t)(uintptr_t)make_flonum); blr(X16); b_to(st.cont); }
    else if (st.kind == STUB_TEST) { ldr_pre(X0, X19, -8); cmp_reg(X0, X23); bcond(st.op ? C_EQ : C_NE, st.pc); b_to(st.cont); }
    else emit_floarith_stub(&st);
    npend = 0;
   }
   int more = 0;
   for (int m = 1; m < (1 << FV_MAXREGS); m++)
     if (fv_sub_label[m] >= 0 && !sub_done[m]) { sub_done[m] = 1; bind(fv_sub_label[m]); emit_spill_routine(m); more = 1; }
   if (!more && si >= nstubs) break;
  }
  /* loaders: a jump target where float variables are live is entered (from the interpreter, or when a call returns) through code that
     unboxes them from their slots, or, if one is not a flonum, leaves the frame to the interpreter */
  static int *loader; static int loader_cap;
  if (n + 1 > loader_cap) { loader_cap = n + 64; loader = realloc(loader, (size_t)loader_cap * sizeof(int)); if (!loader) abort(); }
  for (int pc = 0; pc < n; pc++) loader[pc] = -1;
  for (int pc = 0; pc < n; pc++) {
    if (!targets[pc] || !fv_mask[pc]) continue;
    int ll = new_label(), badl = new_label();
    loader[pc] = ll;
    bind(ll);
    for (int k = 0; k < fv_nweb; k++) if (fv_mask[pc] & (1 << k)) {
      ldr_x(X0, X20, fv_posk[k] * 8); flo_check(X0, badl); ldur_d(FV_FIRSTREG + k, X0, 6);
    }
    b_to(pc);
    bind(badl); exit_seq(JIT_EXIT_BAIL, pc, 0);
  }
  /* the table of entry points, then the literal pool */
  bind(L_TABLE);
  int table_at = cn;
  for (int i = 0; i < n; i++) E(0);
  if (cn & 1) E(0);
  int pool_at = cn;
  for (int i = 0; i < nlit; i++) { E((uint32_t)(lits[i] & 0xFFFFFFFFu)); E((uint32_t)(lits[i] >> 32)); }
  /* resolve the labels */
  for (int i = 0; i < nfx; i++) {
    Fix *f = &fxs[i];
    int target = f->kind == FX_LIT ? pool_at + 2 * f->label : lpos[f->label];
    if (target < 0) return NULL;
    int rel = target - f->at;
    switch (f->kind) {
    case FX_B: cb[f->at] |= (uint32_t)rel & 0x3FFFFFF; break;
    case FX_BCOND: case FX_LIT: cb[f->at] |= ((uint32_t)rel & 0x7FFFF) << 5; break;
    case FX_ADR: { uint32_t off = (uint32_t)(rel * 4); cb[f->at] |= (off & 3) << 29 | ((off >> 2) & 0x7FFFF) << 5; break; }
    }
  }
  /* Native code is entered only at jump targets (function entry, loop heads, the points a call returns to): only there is nothing
     pending.  Any other instruction start goes to the interpreter, which runs from there (L_BAILSTACK); other words are a trap. */
  for (int pc = 0; pc < n; pc++) cb[table_at + pc] = (uint32_t)(lpos[L_TRAP] * 4);
  for (int pc = 0, k; pc < n; pc += k) {
    k = 1 + vm_op_nargs(ip[pc]);
    cb[table_at + pc] = (uint32_t)((targets[pc] ? lpos[loader[pc] >= 0 ? loader[pc] : pc] : lpos[L_BAILSTACK]) * 4);
  }
  /* copy it into executable memory */
  size_t bytes = (size_t)cn * 4;
  if (arena_top + bytes + 16 > arena + ARENA_SIZE) return NULL;
  uint8_t *dst = (uint8_t *)(((uintptr_t)arena_top + 15) & ~(uintptr_t)15);
  jit_write_begin();
  memcpy(dst, cb, bytes);
  jit_write_end(dst, bytes);
  arena_top = dst + bytes;
  if (jit_ncodes == jit_capacity) { jit_capacity = jit_capacity ? jit_capacity * 2 : 256; jit_codes = realloc(jit_codes, (size_t)jit_capacity * sizeof(JitCode)); if (!jit_codes) abort(); }
  jit_codes[jit_ncodes].entry = (int (*)(JitCtx *))dst;
  jit_codes[jit_ncodes].start = dst;
  jit_codes[jit_ncodes].table = (uint32_t *)(dst + (size_t)table_at * 4);
  jit_codes[jit_ncodes].call_entry = dst + (size_t)lpos[L_CALLENTRY] * 4;
  jit_codes[jit_ncodes].size = bytes;
  jit_codes[jit_ncodes].arity = (UNFIX(SLOT(code, C_NOPT)) == 0 && SLOT(code, C_REST) == NIL) ? (int32_t)UNFIX(SLOT(code, C_NREQ)) : -1;
  jit_ncodes++;
  SLOT(code, C_JIT) = FIX(((SObj)jit_epoch << 24) | jit_ncodes);
  if (jit_verbose) fprintf(stderr, "; jit: %s: %d words -> %zu bytes\n", SLOT(code, C_NAME) == NIL ? "(anonymous)" : "code", n, bytes);
  if (jit_dump) {
    char path[128]; snprintf(path, sizeof path, "/tmp/jitdump-%d.bin", jit_ncodes);
    FILE *f = fopen(path, "wb"); if (f) { fwrite(cb, 4, (size_t)cn, f); fclose(f); }
  }
  return &jit_codes[jit_ncodes - 1];
}
#endif /* NG_JIT_X64 */

JitCode *jit_lookup(Obj code) {
  Obj h = SLOT(code, C_JIT);
  if (h != FIX(0) && FIXP(h)) {
    SObj v = UNFIX(h);
    if ((v >> 24) == jit_epoch && (v & 0xFFFFFF) - 1 < jit_ncodes) return &jit_codes[(v & 0xFFFFFF) - 1];
    SLOT(code, C_JIT) = FIX(0);                                  /* a handle from another process (a heap image) */
  }
  Obj c = SLOT(code, C_JITCNT);
  SObj cnt = FIXP(c) ? UNFIX(c) : 0;
  if (cnt < 0) return NULL;
  if (cnt + 1 < jit_threshold) { SLOT(code, C_JITCNT) = FIX(cnt + 1); return NULL; }
  JitCode *jc = jit_compile(code);
  if (!jc) SLOT(code, C_JITCNT) = FIX(-1);
  return jc;
}

static void jit_stats(void) {                                  /* at exit: the instructions that still go through vm_step */
  static const char *names[] = { "const","lref","lset","fref","gref","gset","gfun","pop","dup","jmp","jnil","jnnil","call","tailcall","ret","closure","box","unbox","boxset","bind","unbind","slide","car","cdr","cons","eq","not","add","sub","lt","gt","le","ge","numeq","retv","mul","addfx","subfx","mulfx","incfx","decfx","ltfx","gtfx","lefx","gefx","numeqfx","logandfx","logiorfx","logxorfx","remfx","modfx","ashfx","addfl","subfl","mulfl","divfl","ltfl","gtfl","lefl","gefl","numeqfl","fixtofl","carx","cdrx","svref","svrefx","svset","svsetx","schar","chkfix","chktype","chkrange","wrap","chkundef","caref","carefagg","caset","cdiv","crem","ixchk" };
  unsigned long long total = 0;
  for (int i = 0; i < OP_COUNT; i++) total += jit_step_counts[i];
  fprintf(stderr, "; jit: %d functions compiled, %zu KB of native code (of %zu KB)\n", jit_ncodes, (size_t)(arena_top - arena) / 1024, ARENA_SIZE / 1024);
#ifdef NG_X64_EMU
  fprintf(stderr, "; jit: the x86-64 interpreter executed %llu instructions\n", xe_icount);
#endif
  fprintf(stderr, "; jit: %llu instructions run by vm_step:", total);
  for (int shown = 0; shown < 8; shown++) {
    int best = -1;
    for (int i = 0; i < OP_COUNT; i++) if (jit_step_counts[i] && (best < 0 || jit_step_counts[i] > jit_step_counts[best])) best = i;
    if (best < 0) break;
    fprintf(stderr, " %s %llu%%", best < (int)(sizeof names / sizeof *names) ? names[best] : "?", jit_step_counts[best] * 100 / (total ? total : 1));
    jit_step_counts[best] = 0;
  }
  fprintf(stderr, "\n");
}

int jit_configure(int enabled, int threshold) {
  int previous = jit_enabled;
  if (enabled && !arena) { if (!arena_init()) return -1; build_resume_stub(); }
  jit_enabled = enabled; jit_threshold = threshold;
  return previous;
}

void jit_init(void) {
  const char *e = getenv("NG_JIT");                              /* on by default; NG_JIT=0 (or off, no, false) turns it off */
  jit_enabled = !(e && (!strcmp(e, "0") || !strcmp(e, "off") || !strcmp(e, "no") || !strcmp(e, "false")));
  const char *t = getenv("NG_JIT_THRESHOLD");
  if (t) jit_threshold = atoi(t);
  jit_verbose = getenv("NG_JIT_VERBOSE") != NULL;
  jit_dump = getenv("NG_JIT_DUMP") != NULL;
#if !NG_JIT_X64
  { const char *fv = getenv("NG_JIT_FV"); fv_enabled = !(fv && !strcmp(fv, "0")); }      /* NG_JIT_FV=0: no float variables in registers */
#endif
  jit_epoch = (int)(((unsigned)time(NULL) * 2654435761u ^ (unsigned)getpid() * 40503u) & 0x3FFFFFFu) + 1;
  if (jit_enabled && !arena_init()) jit_enabled = 0;
  if (jit_enabled) build_resume_stub();
  if (jit_enabled && getenv("NG_JIT_STATS")) atexit(jit_stats);
}

#endif
