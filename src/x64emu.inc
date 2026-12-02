/* x64emu.inc -- a small x86-64 interpreter, so that the code generator in jit_x64.inc can be tested on a machine that is not x86-64
 * (make jit-x64-emu builds the kernel with -DNG_X64_EMU; included at the end of jit_x64.inc).  It is not a general emulator: it decodes
 * exactly the instruction forms the generator emits, and stops with a message on anything else, so an encoding mistake shows up as a
 * decode failure, a wrong result or a crash instead of silently working.
 *
 * It runs the emitted bytes directly in this process (memory accesses are real pointers), and it is deliberately unforgiving:
 *   - a call to a helper (vm_step, jit_call, make_flonum, jit_wb) is made on the host with the System V argument registers, and afterwards
 *     every caller-saved register, every xmm register and the flags are overwritten with junk, so code that keeps a value in one across
 *     a call fails;
 *   - rsp must be 16-byte aligned at every call;
 *   - when the outermost blob returns, the callee-saved registers and rsp must be what they were on entry;
 *   - the flags a shift or imul leaves undefined are randomised;
 *   - the high-byte registers (ah ...) and every opcode the generator does not use are rejected.
 * The emulated stack is a local array: an error unwinds with longjmp straight through it, as it does through native frames. */
#include <math.h>
#if !defined(__BYTE_ORDER__) || __BYTE_ORDER__ != __ORDER_LITTLE_ENDIAN__
#error "x64emu.inc assumes a little-endian host"
#endif

typedef struct { uint64_t r[16]; uint64_t x[16]; int cf, zf, sf, of, pf; const uint8_t *ip; } XCpu;
typedef struct { int mod, reg, rm, isreg; uint64_t ea; } XModrm;

static unsigned long long xe_icount, xe_rand = 0x9E3779B97F4A7C15ull;
static int xe_rbit(void) { xe_rand ^= xe_rand << 13; xe_rand ^= xe_rand >> 7; xe_rand ^= xe_rand << 17; return (int)(xe_rand & 1); }
static void xe_die(XCpu *c, const char *msg) {
  fprintf(stderr, "x64emu: %s at %p (blob offset %ld):", msg, (const void *)c->ip, (long)(c->ip - (const uint8_t *)arena));
  for (int i = 0; i < 12; i++) fprintf(stderr, " %02x", c->ip[i]);
  fprintf(stderr, "\n");
  abort();
}
static inline uint64_t xe_mask(int sz) { return sz == 8 ? ~0ULL : (1ULL << (sz * 8)) - 1; }
static inline uint64_t xe_rd(uint64_t a, int sz) { uint64_t v = 0; memcpy(&v, (const void *)(uintptr_t)a, (size_t)sz); return v; }
static inline void xe_wr(uint64_t a, uint64_t v, int sz) { memcpy((void *)(uintptr_t)a, &v, (size_t)sz); }
static int xe_parity(uint64_t v) { return !(__builtin_popcountll(v & 0xFF) & 1); }
static uint64_t xe_getreg(XCpu *c, int r, int sz, int rex) {
  if (sz == 1 && !rex && r >= 4 && r < 8) xe_die(c, "high-byte register");
  return c->r[r] & xe_mask(sz);
}
static void xe_setreg(XCpu *c, int r, uint64_t v, int sz, int rex) {
  if (sz == 8) c->r[r] = v;
  else if (sz == 4) c->r[r] = v & 0xFFFFFFFFu;                                  /* a 32-bit write clears the upper half */
  else {
    if (sz == 1 && !rex && r >= 4 && r < 8) xe_die(c, "high-byte register");
    c->r[r] = (c->r[r] & ~xe_mask(sz)) | (v & xe_mask(sz));
  }
}
/* decode a ModRM (and SIB, displacement); a rip-relative operand is relative to the end of the displacement (only LEA uses it: no immediate follows) */
static const uint8_t *xe_modrm(XCpu *c, const uint8_t *p, int rex, XModrm *m) {
  uint8_t b = *p++;
  m->mod = b >> 6; m->reg = ((b >> 3) & 7) | ((rex & 4) ? 8 : 0);
  int rm = b & 7;
  if (m->mod == 3) { m->isreg = 1; m->rm = rm | ((rex & 1) ? 8 : 0); return p; }
  m->isreg = 0;
  uint64_t ea;
  int nobase = 0;
  if (rm == 4) {
    uint8_t s = *p++;
    int idx = ((s >> 3) & 7) | ((rex & 2) ? 8 : 0), base = (s & 7) | ((rex & 1) ? 8 : 0);
    nobase = (s & 7) == 5 && m->mod == 0;
    ea = nobase ? 0 : c->r[base];
    if (idx != 4) ea += c->r[idx] << (s >> 6);
  } else if (rm == 5 && m->mod == 0) {
    int32_t d; memcpy(&d, p, 4); p += 4;
    m->ea = (uint64_t)(uintptr_t)p + (uint64_t)(int64_t)d;
    return p;
  } else ea = c->r[rm | ((rex & 1) ? 8 : 0)];
  if (m->mod == 1) { ea += (uint64_t)(int64_t)(int8_t)*p++; }
  else if (m->mod == 2 || nobase) { int32_t d; memcpy(&d, p, 4); p += 4; ea += (uint64_t)(int64_t)d; }
  m->ea = ea;
  return p;
}
static uint64_t xe_get_rm(XCpu *c, XModrm *m, int sz, int rex) { return m->isreg ? xe_getreg(c, m->rm, sz, rex) : xe_rd(m->ea, sz); }
static void xe_set_rm(XCpu *c, XModrm *m, uint64_t v, int sz, int rex) { if (m->isreg) xe_setreg(c, m->rm, v, sz, rex); else xe_wr(m->ea, v, sz); }
static uint64_t xe_xget(XCpu *c, XModrm *m) { return m->isreg ? c->x[m->rm] : xe_rd(m->ea, 8); }
static double xe_d(uint64_t bits) { double d; memcpy(&d, &bits, 8); return d; }
static uint64_t xe_bits(double d) { uint64_t b; memcpy(&b, &d, 8); return b; }

static uint64_t xe_alu(XCpu *c, int ext, uint64_t a, uint64_t b, int sz) {
  uint64_t m = xe_mask(sz), r = 0; int hb = sz * 8 - 1;
  a &= m; b &= m;
  switch (ext) {
  case 0: r = (a + b) & m; c->cf = r < a; c->of = (int)((((a ^ r) & (b ^ r)) >> hb) & 1); break;
  case 1: r = a | b; c->cf = c->of = 0; break;
  case 4: r = a & b; c->cf = c->of = 0; break;
  case 5: case 7: r = (a - b) & m; c->cf = a < b; c->of = (int)((((a ^ b) & (a ^ r)) >> hb) & 1); break;
  case 6: r = a ^ b; c->cf = c->of = 0; break;
  default: xe_die(c, "unsupported ALU operation");
  }
  c->zf = r == 0; c->sf = (int)((r >> hb) & 1); c->pf = xe_parity(r);
  return r;
}
static int xe_cc(XCpu *c, int cc) {
  int r = 0;
  switch (cc >> 1) {
  case 0: r = c->of; break;
  case 1: r = c->cf; break;
  case 2: r = c->zf; break;
  case 3: r = c->cf || c->zf; break;
  case 4: r = c->sf; break;
  case 5: r = c->pf; break;
  case 6: r = c->sf != c->of; break;
  default: r = c->zf || c->sf != c->of; break;
  }
  return (cc & 1) ? !r : r;
}
static void xe_scramble(XCpu *c) {                                           /* what a call leaves in the caller-saved registers */
  static const int vol[] = { RAX, RCX, RDX, RSI, RDI, R8, R9, R10, R11 };
  for (size_t i = 0; i < sizeof vol / sizeof *vol; i++) c->r[vol[i]] = 0xDEADBEEFDEADBEEFull ^ ((uint64_t)i << 56);
  for (int i = 0; i < 16; i++) c->x[i] = 0x7FF8DEADBEEF0000ull + (uint64_t)i;
  c->cf = xe_rbit(); c->zf = xe_rbit(); c->sf = xe_rbit(); c->of = xe_rbit(); c->pf = xe_rbit();
}
static void xe_host_call(XCpu *c, uint64_t t) {
  uint64_t a0 = c->r[RDI], a1 = c->r[RSI], a2 = c->r[RDX], a3 = c->r[RCX], ret = 0;
  if ((c->r[RSP] & 15) != 0) xe_die(c, "stack not 16-byte aligned at a call");
  if (t == (uint64_t)(uintptr_t)vm_step) ret = (uint64_t)(uintptr_t)vm_step((Obj *)(uintptr_t)a0, (JitCtx *)(uintptr_t)a1, (int)a2);
  else if (t == (uint64_t)(uintptr_t)jit_call) ret = (uint64_t)(uintptr_t)jit_call((Obj *)(uintptr_t)a0, (JitCtx *)(uintptr_t)a1, (int)a2, (int)a3);
  else if (t == (uint64_t)(uintptr_t)make_flonum) ret = (uint64_t)make_flonum(xe_d(c->x[0]));
  else if (t == (uint64_t)(uintptr_t)jit_wb) jit_wb((Obj)a0, (Obj)a1);
  else xe_die(c, "call of an unknown address");
  xe_scramble(c);
  c->r[RAX] = ret;
}

#define XE_IMM8()  ((int64_t)(int8_t)*p++)
#define XE_IMM32() ({ int32_t i_; memcpy(&i_, p, 4); p += 4; (int64_t)i_; })

static int xe_exec(XCpu *c, uint64_t sentinel) {
  for (;;) {
    const uint8_t *p = c->ip;
    int pfx66 = 0, pfxF2 = 0, pfxF3 = 0, rex = 0;
    xe_icount++;
    for (;; ) { if (*p == 0x66) { pfx66 = 1; p++; } else if (*p == 0xF2) { pfxF2 = 1; p++; } else if (*p == 0xF3) { pfxF3 = 1; p++; } else break; }
    if ((*p & 0xF0) == 0x40) rex = *p++;
    int w = (rex & 8) != 0, sz = w ? 8 : 4, rexb = (rex & 1) ? 8 : 0;
    uint8_t op = *p++;
    XModrm m;
    if (op < 0x40 && (op & 7) < 4 && op != 0x0F) {                          /* the ALU group: add or and sub xor cmp, four forms each */
      int ext = op >> 3, form = op & 7, s8 = form == 0 || form == 2, osz = s8 ? 1 : sz;
      p = xe_modrm(c, p, rex, &m);
      uint64_t a, b, r;
      if (form < 2) { a = xe_get_rm(c, &m, osz, rex); b = xe_getreg(c, m.reg, osz, rex); r = xe_alu(c, ext, a, b, osz); if (ext != 7) xe_set_rm(c, &m, r, osz, rex); }
      else { a = xe_getreg(c, m.reg, osz, rex); b = xe_get_rm(c, &m, osz, rex); r = xe_alu(c, ext, a, b, osz); if (ext != 7) xe_setreg(c, m.reg, r, osz, rex); }
      c->ip = p; continue;
    }
    switch (op) {
    case 0x50: case 0x51: case 0x52: case 0x53: case 0x54: case 0x55: case 0x56: case 0x57: {
      uint64_t v = c->r[(op & 7) | rexb]; c->r[RSP] -= 8; xe_wr(c->r[RSP], v, 8); break; }
    case 0x58: case 0x59: case 0x5A: case 0x5B: case 0x5C: case 0x5D: case 0x5E: case 0x5F: {
      uint64_t v = xe_rd(c->r[RSP], 8); c->r[RSP] += 8; c->r[(op & 7) | rexb] = v; break; }
    case 0xB8: case 0xB9: case 0xBA: case 0xBB: case 0xBC: case 0xBD: case 0xBE: case 0xBF: {
      int r = (op & 7) | rexb;
      if (w) { uint64_t v; memcpy(&v, p, 8); p += 8; c->r[r] = v; } else { uint32_t v; memcpy(&v, p, 4); p += 4; c->r[r] = v; }
      break; }
    case 0x89: p = xe_modrm(c, p, rex, &m); xe_set_rm(c, &m, xe_getreg(c, m.reg, sz, rex), sz, rex); break;
    case 0x8B: p = xe_modrm(c, p, rex, &m); xe_setreg(c, m.reg, xe_get_rm(c, &m, sz, rex), sz, rex); break;
    case 0x63: p = xe_modrm(c, p, rex, &m); if (!w) xe_die(c, "movsxd without REX.W"); c->r[m.reg] = (uint64_t)(int64_t)(int32_t)xe_get_rm(c, &m, 4, rex); break;
    case 0x8D: p = xe_modrm(c, p, rex, &m); if (m.isreg) xe_die(c, "lea of a register"); xe_setreg(c, m.reg, m.ea, sz, rex); break;
    case 0x80: case 0x81: case 0x83: {
      int osz = op == 0x80 ? 1 : sz;
      p = xe_modrm(c, p, rex, &m);
      int ext = m.reg & 7;
      int64_t imm = op == 0x81 ? XE_IMM32() : XE_IMM8();
      uint64_t r = xe_alu(c, ext, xe_get_rm(c, &m, osz, rex), (uint64_t)imm, osz);
      if (ext != 7) xe_set_rm(c, &m, r, osz, rex);
      break; }
    case 0x85: { p = xe_modrm(c, p, rex, &m); xe_alu(c, 4, xe_get_rm(c, &m, sz, rex), xe_getreg(c, m.reg, sz, rex), sz); break; }
    case 0xF7: {
      p = xe_modrm(c, p, rex, &m);
      if ((m.reg & 7) != 0) xe_die(c, "unsupported F7 group member");
      int64_t imm = XE_IMM32();
      xe_alu(c, 4, xe_get_rm(c, &m, sz, rex), (uint64_t)imm, sz);
      break; }
    case 0xC1: {
      p = xe_modrm(c, p, rex, &m);
      int ext = m.reg & 7, n = *p++ & (w ? 63 : 31);
      uint64_t a = xe_get_rm(c, &m, sz, rex), r = a, mk = xe_mask(sz); int hb = sz * 8 - 1;
      if (n) {
        if (ext == 4) { r = (a << n) & mk; c->cf = (int)((a >> (sz * 8 - n)) & 1); }
        else if (ext == 5) { r = (a & mk) >> n; c->cf = (int)((a >> (n - 1)) & 1); }
        else if (ext == 7) { int64_t sa = w ? (int64_t)a : (int64_t)(int32_t)a; r = (uint64_t)(sa >> n) & mk; c->cf = (int)((sa >> (n - 1)) & 1); }
        else xe_die(c, "unsupported shift");
        c->zf = r == 0; c->sf = (int)((r >> hb) & 1); c->pf = xe_parity(r); c->of = xe_rbit();   /* (OF is undefined for a count above 1) */
        xe_set_rm(c, &m, r, sz, rex);
      }
      break; }
    case 0xC7: {
      p = xe_modrm(c, p, rex, &m);
      if ((m.reg & 7) != 0) xe_die(c, "unsupported C7 group member");
      int64_t imm = XE_IMM32();
      xe_set_rm(c, &m, (uint64_t)imm, sz, rex);
      break; }
    case 0xE9: { int64_t d = XE_IMM32(); p += d; break; }
    case 0xFF: {
      p = xe_modrm(c, p, rex, &m);
      int ext = m.reg & 7;
      if (!m.isreg || (ext != 2 && ext != 4)) xe_die(c, "unsupported FF group member");
      uint64_t t = c->r[m.rm];
      if (ext == 4) { c->ip = (const uint8_t *)(uintptr_t)t; continue; }
      xe_host_call(c, t);
      break; }
    case 0xC3: {
      uint64_t ra = xe_rd(c->r[RSP], 8); c->r[RSP] += 8;
      if (ra == sentinel) return 0;
      xe_die(c, "ret to an unknown address"); break; }
    case 0x0F: {
      uint8_t op2 = *p++;
      if (op2 >= 0x80 && op2 <= 0x8F) { int64_t d = XE_IMM32(); if (xe_cc(c, op2 & 15)) p += d; break; }
      if (op2 >= 0x90 && op2 <= 0x9F) {
        p = xe_modrm(c, p, rex, &m);
        if ((m.reg & 7) != 0) xe_die(c, "setcc with a reg field");
        xe_set_rm(c, &m, xe_cc(c, op2 & 15) ? 1 : 0, 1, rex); break;
      }
      if (op2 >= 0x40 && op2 <= 0x4F) {
        p = xe_modrm(c, p, rex, &m);
        uint64_t v = xe_get_rm(c, &m, sz, rex);                               /* (read even when the condition fails: a memory operand must be valid) */
        if (xe_cc(c, op2 & 15)) xe_setreg(c, m.reg, v, sz, rex);
        break;
      }
      switch (op2) {
      case 0xAF: {
        p = xe_modrm(c, p, rex, &m);
        int64_t a = (int64_t)xe_getreg(c, m.reg, sz, rex), b = (int64_t)xe_get_rm(c, &m, sz, rex), r; int ovf;
        if (w) ovf = __builtin_mul_overflow(a, b, &r);
        else { int32_t r32; ovf = __builtin_mul_overflow((int32_t)a, (int32_t)b, &r32); r = r32; }
        xe_setreg(c, m.reg, (uint64_t)r, sz, rex);
        c->cf = c->of = ovf; c->zf = xe_rbit(); c->sf = xe_rbit(); c->pf = xe_rbit();     /* (undefined) */
        break; }
      case 0xB6: case 0xB7: case 0xBE: case 0xBF: {
        p = xe_modrm(c, p, rex, &m);
        int ssz = (op2 & 1) ? 2 : 1;
        uint64_t v = xe_get_rm(c, &m, ssz, rex);
        if (op2 >= 0xBE) v = ssz == 1 ? (uint64_t)(int64_t)(int8_t)v : (uint64_t)(int64_t)(int16_t)v;
        xe_setreg(c, m.reg, v, sz, rex);
        break; }
      case 0x10: case 0x11: case 0x51: case 0x58: case 0x59: case 0x5C: case 0x5E: {
        if (!pfxF2) xe_die(c, "scalar double op without the F2 prefix");
        p = xe_modrm(c, p, rex, &m);
        if (op2 == 0x11) { if (m.isreg) c->x[m.rm] = c->x[m.reg]; else xe_wr(m.ea, c->x[m.reg], 8); break; }
        uint64_t sv = xe_xget(c, &m);
        double a = xe_d(c->x[m.reg]), b = xe_d(sv);
        switch (op2) {
        case 0x10: c->x[m.reg] = sv; break;
        case 0x51: c->x[m.reg] = xe_bits(sqrt(b)); break;
        case 0x58: c->x[m.reg] = xe_bits(a + b); break;
        case 0x59: c->x[m.reg] = xe_bits(a * b); break;
        case 0x5C: c->x[m.reg] = xe_bits(a - b); break;
        default:   c->x[m.reg] = xe_bits(a / b); break;
        }
        break; }
      case 0x2E: {
        if (!pfx66) xe_die(c, "ucomisd without the 66 prefix");
        p = xe_modrm(c, p, rex, &m);
        double a = xe_d(c->x[m.reg]), b = xe_d(xe_xget(c, &m));
        c->of = c->sf = 0;
        if (isnan(a) || isnan(b)) c->zf = c->pf = c->cf = 1;
        else { c->pf = 0; c->zf = a == b; c->cf = a < b; }
        break; }
      case 0x57: {
        if (!pfx66) xe_die(c, "xorpd without the 66 prefix");
        p = xe_modrm(c, p, rex, &m);
        if (!m.isreg) xe_die(c, "xorpd with a memory operand");
        c->x[m.reg] ^= c->x[m.rm]; break; }
      case 0x5A: {                                       /* cvtsd2ss (F2) and cvtss2sd (F3), xmm to xmm */
        if (pfxF2 == pfxF3) xe_die(c, "0F 5A needs exactly one of the F2 and F3 prefixes");
        p = xe_modrm(c, p, rex, &m);
        if (!m.isreg) xe_die(c, "cvtsd2ss/cvtss2sd with a memory operand");
        if (pfxF2) { float f = (float)xe_d(c->x[m.rm]); uint32_t fb; memcpy(&fb, &f, 4); c->x[m.reg] = (c->x[m.reg] & ~(uint64_t)0xFFFFFFFFu) | fb; }
        else { uint32_t fb = (uint32_t)c->x[m.rm]; float f; memcpy(&f, &fb, 4); c->x[m.reg] = xe_bits((double)f); }
        break; }
      case 0x2A: {
        if (!pfxF2 || !w) xe_die(c, "cvtsi2sd: only the 64-bit form is used");
        p = xe_modrm(c, p, rex, &m);
        c->x[m.reg] = xe_bits((double)(int64_t)xe_get_rm(c, &m, 8, rex)); break; }
      default: xe_die(c, "unsupported two-byte opcode");
      }
      break; }
    default: xe_die(c, "unsupported opcode");
    }
    c->ip = p;
  }
}

int jit_x64_emu_run(void *entry, JitCtx *ctx) {
  static const uint64_t canary[16] = { 0, 0, 0, 0x2222000022220003ull, 0, 0x2222000022220005ull, 0, 0, 0, 0, 0, 0,
                                       0x2222000022220012ull, 0x2222000022220013ull, 0x2222000022220014ull, 0x2222000022220015ull };
  uint8_t stack[1024] __attribute__((aligned(16)));
  XCpu c;
  memset(&c, 0, sizeof c);
  xe_scramble(&c);
  for (int i = 0; i < 16; i++) if (canary[i]) c.r[i] = canary[i];            /* rbx rbp r12-r15: the callee-saved registers */
  uint64_t top = (uint64_t)(uintptr_t)(stack + sizeof stack);                /* 16-aligned */
  c.r[RSP] = top - 8;                                                        /* as at a function entry: a return address was pushed */
  const uint64_t sentinel = 0xFEEDFACE0BADF00Dull;
  xe_wr(c.r[RSP], sentinel, 8);
  c.r[RDI] = (uint64_t)(uintptr_t)ctx;
  c.ip = (const uint8_t *)entry;
  xe_exec(&c, sentinel);
  if (c.r[RSP] != top) xe_die(&c, "rsp not restored at the outermost return");
  for (int i = 0; i < 16; i++) if (canary[i] && c.r[i] != canary[i]) xe_die(&c, "a callee-saved register was not restored at the outermost return");
  return (int)c.r[RAX];
}
