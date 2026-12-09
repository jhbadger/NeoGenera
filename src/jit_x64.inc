/* jit_x64.inc -- the x86-64 back end of the native-code compiler (included by jit.c).  See docs/design/jit.md.
 *
 * The same design as the aarch64 back end in jit.c (a baseline compiler: one template per bytecode instruction, the interpreter's own
 * value stack and frames, vm_step for everything that is not open-coded, deferred LREF/CONST operands, one pending result in a register),
 * written for the System V x86-64 ABI (Linux, and macOS on Intel).  The things that differ:
 *
 *   - Registers.  Only six general registers survive a call (rbx rbp r12-r15), against ten on aarch64, so:
 *         rbx  value-stack pointer: the next free slot          r12  frame pointer: &stack[base], the locals
 *         r13  the constants vector (&SLOT(consts, 0))          r14  the JitCtx
 *         r15  NIL                                              rbp  the pending result (PK_REG)
 *     T is read from the context (ctx->tt) when a boolean is made, the running closure and the current VFrame from ctx->fr (which every
 *     native call and return keeps up to date), the stack limit from ctx->splim.  rax rcx rdx rsi rdi r8-r11 are scratch, and are
 *     all lost across a helper call (every xmm register too).  r11 holds the address of a helper or of a C variable just before use.
 *   - No unboxed floats in registers: xmm registers do not survive calls, so a flonum result is always boxed (inline, from the nursery).
 *   - Flags.  x86 arithmetic sets the flags, so anything between a compare and its branch must be flag-neutral: the stack pointer is
 *     moved with LEA, never ADD/SUB, and booleans are made with MOV + CMOVcc.
 *   - Branches are all rel32, labels are byte offsets, there is no literal pool (addresses are loaded with a 64-bit immediate).
 *   - Float compares use UCOMISD; an unordered result (NaN) is "false" for every typed compare, as on aarch64, and goes to the
 *     library for the generic ones.
 *   - Stack: every blob has the same frame (six pushes and an 8-byte pad: rsp is 16-aligned in the body, so calls are aligned); native
 *     calls and returns are jumps, so native recursion does not use the machine stack.
 *
 * The exits from native code take eax = reason, ecx = pc, edx = arg.  Encodings are written by hand (op_rr / op_rm build REX, opcode,
 * ModRM and SIB); the emulator in x64emu.inc decodes them independently, which is how this file is tested off x86-64 (make jit-x64-emu).
 */
enum { RAX, RCX, RDX, RBX, RSP, RBP, RSI, RDI, R8, R9, R10, R11, R12, R13, R14, R15 };
#define VSP  RBX
#define FPR  R12
#define KON  R13
#define CTX  R14
#define NILR R15
#define RES  RBP
enum { CC_O = 0, CC_NO, CC_B, CC_AE, CC_E, CC_NE, CC_BE, CC_A, CC_S, CC_NS, CC_P, CC_NP, CC_L, CC_GE, CC_LE, CC_G };
enum { A_ADD = 0, A_OR = 1, A_AND = 4, A_SUB = 5, A_XOR = 6, A_CMP = 7 };

static uint8_t *cb; static int cn, ccap;                         /* the code, in bytes */
static int *lpos; static int nl, lcap;                           /* label positions (byte offset), -1: unbound */
typedef struct { int at, label; } Fix;                           /* a rel32 at byte AT, relative to the end of the field */
static Fix *fxs; static int nfx, fxcap;

static void B(int b) {
  if (cn == ccap) { ccap = ccap ? ccap * 2 : 16384; cb = realloc(cb, (size_t)ccap); if (!cb) abort(); }
  cb[cn++] = (uint8_t)b;
}
static void D32(uint32_t v) { B(v & 255); B((v >> 8) & 255); B((v >> 16) & 255); B((v >> 24) & 255); }
static void Q64(uint64_t v) { D32((uint32_t)v); D32((uint32_t)(v >> 32)); }
static int new_label(void) {
  if (nl == lcap) { lcap = lcap ? lcap * 2 : 1024; lpos = realloc(lpos, (size_t)lcap * sizeof(int)); if (!lpos) abort(); }
  lpos[nl] = -1;
  return nl++;
}
static void bind(int l) { lpos[l] = cn; }
static void rel32_to(int label) {                                /* a placeholder for a rel32 to LABEL */
  if (nfx == fxcap) { fxcap = fxcap ? fxcap * 2 : 1024; fxs = realloc(fxs, (size_t)fxcap * sizeof(Fix)); if (!fxs) abort(); }
  fxs[nfx].at = cn; fxs[nfx].label = label; nfx++;
  D32(0);
}

/* ---- instruction forms ---- */
static void rex(int w, int reg, int index, int base, int force) {
  int r = 0x40 | (w ? 8 : 0) | ((reg & 8) ? 4 : 0) | ((index & 8) ? 2 : 0) | ((base & 8) ? 1 : 0);
  if (r != 0x40 || force) B(r);
}
/* [base + index*scale + disp] after the reg field REG; INDEX < 0: none.  rsp/r12 as a base need a SIB byte, rbp/r13 a displacement. */
static void modrm_mem(int reg, int base, int index, int scale, int disp) {
  int mod = (disp == 0 && (base & 7) != 5) ? 0 : (disp >= -128 && disp <= 127) ? 1 : 2;
  if (index >= 0 || (base & 7) == 4) {
    int ss = scale == 1 ? 0 : scale == 2 ? 1 : scale == 4 ? 2 : 3;
    B(mod << 6 | (reg & 7) << 3 | 4);
    B(ss << 6 | (index >= 0 ? (index & 7) : 4) << 3 | (base & 7));
  } else B(mod << 6 | (reg & 7) << 3 | (base & 7));
  if (mod == 1) B(disp & 255); else if (mod == 2) D32((uint32_t)disp);
}
/* PFX (0 or a mandatory prefix), REX, one or two opcode bytes (OPC > 255: 0x0F first), ModRM for a register or a memory operand */
static void op_rr(int pfx, int w, int opc, int reg, int rm, int force) {
  if (pfx) B(pfx);
  rex(w, reg, 0, rm, force);
  if (opc > 255) B(opc >> 8);
  B(opc & 255);
  B(0xC0 | (reg & 7) << 3 | (rm & 7));
}
static void op_rm(int pfx, int w, int opc, int reg, int base, int index, int scale, int disp, int force) {
  if (pfx) B(pfx);
  rex(w, reg, index < 0 ? 0 : index, base, force);
  if (opc > 255) B(opc >> 8);
  B(opc & 255);
  modrm_mem(reg, base, index, scale, disp);
}

static void mov_rr(int d, int s)   { op_rr(0, 1, 0x89, s, d, 0); }
static void mov32_rr(int d, int s) { op_rr(0, 0, 0x89, s, d, 0); }
static void ld(int r, int base, int disp)              { op_rm(0, 1, 0x8B, r, base, -1, 1, disp, 0); }
static void st(int base, int disp, int r)              { op_rm(0, 1, 0x89, r, base, -1, 1, disp, 0); }
static void ldx(int r, int base, int idx, int sc, int disp) { op_rm(0, 1, 0x8B, r, base, idx, sc, disp, 0); }
static void stx(int base, int idx, int sc, int disp, int r) { op_rm(0, 1, 0x89, r, base, idx, sc, disp, 0); }
static void ld32(int r, int base, int disp)            { op_rm(0, 0, 0x8B, r, base, -1, 1, disp, 0); }     /* zero-extends */
static void ldx32(int r, int base, int idx, int sc, int disp) { op_rm(0, 0, 0x8B, r, base, idx, sc, disp, 0); }
static void ldsx32(int r, int base, int disp)          { op_rm(0, 1, 0x63, r, base, -1, 1, disp, 0); }     /* movsxd */
static void st32(int base, int disp, int r)            { op_rm(0, 0, 0x89, r, base, -1, 1, disp, 0); }
static void lea(int r, int base, int disp)             { op_rm(0, 1, 0x8D, r, base, -1, 1, disp, 0); }
static void lea_x(int r, int base, int idx, int sc, int disp) { op_rm(0, 1, 0x8D, r, base, idx, sc, disp, 0); }
static void st32_i(int base, int disp, int32_t imm)    { op_rm(0, 0, 0xC7, 0, base, -1, 1, disp, 0); D32((uint32_t)imm); }
static void mov_ri(int r, uint64_t v) {                          /* never touches the flags */
  if (v <= 0xFFFFFFFFu) { if (r >= 8) B(0x41); B(0xB8 + (r & 7)); D32((uint32_t)v); }
  else if ((int64_t)v < 0 && (int64_t)v >= INT32_MIN) { op_rr(0, 1, 0xC7, 0, r, 0); D32((uint32_t)v); }
  else { B(0x48 | (r >= 8 ? 1 : 0)); B(0xB8 + (r & 7)); Q64(v); }
}
static void alu_rr(int ext, int d, int s)              { op_rr(0, 1, ext * 8 + 1, s, d, 0); }              /* d = d op s */
static void alu_rm(int ext, int r, int base, int disp) { op_rm(0, 1, ext * 8 + 3, r, base, -1, 1, disp, 0); }   /* r = r op [m] */
static void alu_mr(int ext, int base, int disp, int r) { op_rm(0, 1, ext * 8 + 1, r, base, -1, 1, disp, 0); }   /* [m] = [m] op r */
static void alu_ri(int ext, int r, int32_t imm) {
  if (imm >= -128 && imm <= 127) { op_rr(0, 1, 0x83, ext, r, 0); B(imm & 255); }
  else { op_rr(0, 1, 0x81, ext, r, 0); D32((uint32_t)imm); }
}
static void alu_mi(int ext, int base, int disp, int32_t imm) {
  if (imm >= -128 && imm <= 127) { op_rm(0, 1, 0x83, ext, base, -1, 1, disp, 0); B(imm & 255); }
  else { op_rm(0, 1, 0x81, ext, base, -1, 1, disp, 0); D32((uint32_t)imm); }
}
static void alu32_ri(int ext, int r, int32_t imm) {
  if (imm >= -128 && imm <= 127) { op_rr(0, 0, 0x83, ext, r, 0); B(imm & 255); }
  else { op_rr(0, 0, 0x81, ext, r, 0); D32((uint32_t)imm); }
}
static void alu32_rm(int ext, int r, int base, int disp) { op_rm(0, 0, ext * 8 + 3, r, base, -1, 1, disp, 0); }
static void cmp8_mi(int base, int disp, int imm)       { op_rm(0, 0, 0x80, 7, base, -1, 1, disp, 0); B(imm & 255); }
static void test_rr(int a, int b)                      { op_rr(0, 1, 0x85, b, a, 0); }
static void test_ri(int r, int32_t imm)                { op_rr(0, 1, 0xF7, 0, r, 0); D32((uint32_t)imm); }
static void shl_i(int r, int n)                        { op_rr(0, 1, 0xC1, 4, r, 0); B(n); }
static void shr_i(int r, int n)                        { op_rr(0, 1, 0xC1, 5, r, 0); B(n); }
static void sar_i(int r, int n)                        { op_rr(0, 1, 0xC1, 7, r, 0); B(n); }
static void imul_rr(int d, int s)                      { op_rr(0, 1, 0x0FAF, d, s, 0); }
static void cmov_rm(int cc, int d, int base, int disp) { op_rm(0, 1, 0x0F40 | cc, d, base, -1, 1, disp, 0); }
static void setcc(int cc, int r)                       { op_rr(0, 0, 0x0F90 | cc, 0, r, r >= 4); }
static void and8_rr(int d, int s)                      { op_rr(0, 0, 0x20, s, d, 0); }                     /* d, s in al..bl */
static void push_r(int r) { if (r >= 8) B(0x41); B(0x50 + (r & 7)); }
static void pop_r(int r)  { if (r >= 8) B(0x41); B(0x58 + (r & 7)); }
static void jmp_r(int r)  { if (r >= 8) B(0x41); B(0xFF); B(0xE0 | (r & 7)); }
static void call_r(int r) { if (r >= 8) B(0x41); B(0xFF); B(0xD0 | (r & 7)); }
static void jcc(int cc, int label) { B(0x0F); B(0x80 | cc); rel32_to(label); }
static void jmp(int label)         { B(0xE9); rel32_to(label); }
static void lea_rip(int r, int label) { B(0x48 | (r >= 8 ? 4 : 0)); B(0x8D); B(0x05 | (r & 7) << 3); rel32_to(label); }
static void call_abs(const void *f) { mov_ri(R11, (uint64_t)(uintptr_t)f); call_r(R11); }
/* sign/zero extension of the low bits of S into D (WRAP): 0 s8, 1 u8, 2 s16, 3 u16, 4 s32, 5 u32 */
static void extend(int kind, int d, int s) {
  switch (kind) {
  case 0: op_rr(0, 1, 0x0FBE, d, s, 1); break;
  case 1: op_rr(0, 0, 0x0FB6, d, s, 1); break;
  case 2: op_rr(0, 1, 0x0FBF, d, s, 0); break;
  case 3: op_rr(0, 0, 0x0FB7, d, s, 0); break;
  case 4: op_rr(0, 1, 0x63, d, s, 0); break;
  default: mov32_rr(d, s); break;
  }
}
/* SSE2 */
static void movsd_ld(int x, int base, int disp) { op_rm(0xF2, 0, 0x0F10, x, base, -1, 1, disp, 0); }
static void movsd_st(int base, int disp, int x) { op_rm(0xF2, 0, 0x0F11, x, base, -1, 1, disp, 0); }
static void sse_rr(int pfx, int opc, int d, int s) { op_rr(pfx, 0, 0x0F00 | opc, d, s, 0); }
#define ADDSD 0x58
#define MULSD 0x59
#define SUBSD 0x5C
#define DIVSD 0x5E
#define SQRTSD 0x51
static void ucomisd(int a, int b) { sse_rr(0x66, 0x2E, a, b); }                                /* flags for a ? b; unordered: ZF=PF=CF=1 */
static void xorpd(int d, int s)   { sse_rr(0x66, 0x57, d, s); }
static void cvtsi2sd(int x, int r) { op_rr(0xF2, 1, 0x0F2A, x, r, 0); }

#define FRAME_PAD 8
/* the common entry and exit sequences: all native code shares one frame layout, so any blob's exit can leave any blob's entry */
static void emit_prologue_regs(void) {
  push_r(RBP); push_r(RBX); push_r(R12); push_r(R13); push_r(R14); push_r(R15);
  alu_ri(A_SUB, RSP, FRAME_PAD);
}
static void emit_epilogue_regs(void) {
  alu_ri(A_ADD, RSP, FRAME_PAD);
  pop_r(R15); pop_r(R14); pop_r(R13); pop_r(R12); pop_r(RBX); pop_r(RBP);
  B(0xC3);
}

#define OFF(f) ((int)offsetof(JitCtx, f))
#define VOFF(f) ((int)offsetof(VFrame, f))

/* the value stack pointer moves with LEA: the flags of a compare must survive it */
static void vsp_add(int bytes) { if (bytes) lea(VSP, VSP, bytes); }
static void push_reg(int r) { st(VSP, 0, r); vsp_add(8); }
static void pop_reg(int r)  { vsp_add(-8); ld(r, VSP, 0); }

/* ---- what to do about each instruction (the same analysis as the aarch64 back end) ---- */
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

/* ---- deferred operands (see jit.md): LREF and CONST add a pending entry instead of pushing; at most MAXPEND, always the top of the stack ---- */
typedef struct { uint8_t kind; int val; } Pend;
enum { PK_LOCAL = 1, PK_CONST, PK_REG };            /* PK_REG: an instruction's result, boxed, in rbp (see lazy_push_result) */
#define MAXPEND 4
static Pend pend[MAXPEND]; static int npend;

typedef struct { int label, cont, pc, next, kind, op; Pend mat[MAXPEND]; int nmat; int regres; } Stub;
enum { STUB_STEP, STUB_FLOARITH, STUB_ALLOC, STUB_TEST, STUB_BAILSTEP, STUB_BAIL };   /* STUB_BAIL: push what is pending, the interpreter resumes at PC */
static Stub *stubs; static int nstubs, stubcap;
static int L_EXIT, L_START, L_TABLE;

static void exit_seq(int reason, int pc, int arg) {            /* leave native code: eax reason, ecx pc, edx arg, then the common exit */
  mov_ri(RAX, (uint32_t)reason); mov_ri(RCX, (uint32_t)pc); mov_ri(RDX, (uint32_t)arg);
  jmp(L_EXIT);
}

/* after a helper that may have run Lisp code (and so collected garbage and moved the code object): the constants register again, from the
   frame, which the collector keeps up to date.  frame -> closure -> code -> constants vector. */
static void reload_regs(void) {
  ld(RAX, CTX, OFF(fr)); ld(RAX, RAX, 0);                           /* the closure (tagged) */
  ld(RAX, RAX, 6);                                                  /* its code object: SLOT(closure, 0) */
  ld(RAX, RAX, -2 + 8 * (1 + C_CONSTS));                            /* the constants vector */
  lea(KON, RAX, 6);                                                 /* &SLOT(consts, 0) */
}

/* run one data instruction in the interpreter's handler: sp = vm_step(sp, ctx, pc) */
static void step_call(int pc, int next) {
  mov_rr(RDI, VSP); mov_rr(RSI, CTX); mov_ri(RDX, (uint32_t)pc);
  ld(RCX, CTX, OFF(fr)); st32_i(RCX, VOFF(pc), next);
  call_abs((const void *)vm_step);
  mov_rr(VSP, RAX);
  reload_regs();
}
static int add_stub(int kind, int pc, int next, int cont, int op) {
  if (nstubs == stubcap) { stubcap = stubcap ? stubcap * 2 : 256; stubs = realloc(stubs, (size_t)stubcap * sizeof(Stub)); if (!stubs) abort(); }
  stubs[nstubs].label = new_label(); stubs[nstubs].cont = cont; stubs[nstubs].pc = pc; stubs[nstubs].next = next;
  stubs[nstubs].kind = kind; stubs[nstubs].op = op;
  memcpy(stubs[nstubs].mat, pend, sizeof pend); stubs[nstubs].nmat = npend;   /* what the slow path must push first */
  stubs[nstubs].regres = 0;
  return stubs[nstubs++].label;
}
static int slow_stub(int pc, int next, int cont) { return add_stub(STUB_STEP, pc, next, cont, 0); }
/* test-and-branch, out of line: pop a value and jump to bytecode TARGET if it is NIL (JNIL) or not (JNNIL), else continue at NEXT. */
static void add_test_stub(int label, int target, int next, int jnil) {
  if (nstubs == stubcap) { stubcap = stubcap ? stubcap * 2 : 256; stubs = realloc(stubs, (size_t)stubcap * sizeof(Stub)); if (!stubs) abort(); }
  stubs[nstubs].label = label; stubs[nstubs].cont = next; stubs[nstubs].pc = target; stubs[nstubs].next = 0;
  stubs[nstubs].kind = STUB_TEST; stubs[nstubs].op = jnil; stubs[nstubs].nmat = 0; stubs[nstubs].regres = 0;
  nstubs++;
}

static uint8_t *jit_targets; static int jit_nwords;     /* which bytecode words are jump targets / entry points */
static int *jit_depth;                                   /* the stack depth at each instruction (-1 unreachable, -2 unknown) */
static int fusible_flocheck(const int32_t *ip, int next) {
  return next + 1 < jit_nwords && ip[next] == OP_CHKTYPE && ip[next + 1] == TC_FLONUM && !jit_targets[next] && jit_depth[next] >= 0;
}
static int fusible_jump(const int32_t *ip, int next) {
  if (next >= jit_nwords) return -1;
  int op = ip[next];
  return ((op == OP_JNIL || op == OP_JNNIL) && !jit_targets[next]) ? next : -1;
}

static void load_pend(int reg, Pend p) {
  if (p.kind == PK_REG) { if (reg != RES) mov_rr(reg, RES); }
  else ld(reg, p.kind == PK_LOCAL ? FPR : KON, p.val * 8);
}
static void store_entry(Pend p) { load_pend(R10, p); push_reg(R10); }                   /* (scratch: r10) */
static void flush_list(const Pend *ps, int k) { for (int i = 0; i < k; i++) store_entry(ps[i]); }
static void flush(void) { flush_list(pend, npend); npend = 0; }
static void defer(int kind, int val) {
  if (npend == MAXPEND) { store_entry(pend[0]); memmove(pend, pend + 1, sizeof(Pend) * (MAXPEND - 1)); npend--; }
  pend[npend].kind = (uint8_t)kind; pend[npend].val = val; npend++;
}
static void lazy_begin(int k) { if (npend > k) flush(); }
/* operand I (0: the top) into REG, from the frame, the constants, the pending result or the stack in memory */
static void opnd(int reg, int i) { if (i < npend) load_pend(reg, pend[npend - 1 - i]); else ld(reg, VSP, -8 * (i - npend + 1)); }
/* replace M operands in memory by the value in REG (M = 0: push it) */
static void push_m(int reg, int m) { if (m == 0) push_reg(reg); else { vsp_add(-8 * (m - 1)); st(VSP, -8, reg); } }
/* The instruction's K operands are consumed and REG is its result: left in rbp as a pending entry when the next instruction will take it
   (reg_result_ok, decided by the compile loop), else pushed.  Its slow paths then pop vm_step's result into rbp when they rejoin. */
static int reg_result_ok, istub0;
static void lazy_push_result(int reg, int k) {
  int m = k - npend;
  npend = 0;
  if (!reg_result_ok) { push_m(reg, m); return; }
  vsp_add(-8 * (m > 0 ? m : 0));
  if (reg != RES) mov_rr(RES, reg);
  pend[0].kind = PK_REG; pend[0].val = RES; npend = 1;
  for (int i = istub0; i < nstubs; i++) if (stubs[i].kind == STUB_STEP || stubs[i].kind == STUB_FLOARITH) stubs[i].regres = 1;
}
static void lazy_drop(int k) { int m = k - npend; npend = 0; if (m > 0) vsp_add(-8 * m); }

/* DST = T if the condition CC holds (the flags are from a compare), else NIL */
static void bool_result(int dst, int cc) { mov_rr(dst, NILR); cmov_rm(cc, dst, CTX, OFF(tt)); }

/* tag tests: R's low three bits are TAG; SCR is clobbered; else jump to NE_LABEL */
static void tag_is(int r, int tag, int scr, int ne_label) {
  mov32_rr(scr, r); alu32_ri(A_AND, scr, 7); alu32_ri(A_CMP, scr, tag); jcc(CC_NE, ne_label);
}
/* R must be a header-prefixed object of type T (its header's second byte) */
static void obj_type(int r, int t, int scr, int ne_label) { tag_is(r, TAG_OBJ, scr, ne_label); cmp8_mi(r, -1, t); jcc(CC_NE, ne_label); }
static void flo_check(int r, int slow, int scr) { obj_type(r, T_FLONUM, scr, slow); }

/* the write barrier after storing the value RSI into the object RDI: nothing unless the value is a pointer into the nursery and the
   container is not yet in the remembered set.  Clobbers rdx and r11, and every caller-saved register when it calls. */
static void wb_check(void) {
  int skip = new_label();
  test_ri(RSI, 7); jcc(CC_E, skip);                                 /* a fixnum */
  ld(RDX, RDI, -2); test_ri(RDX, 8); jcc(CC_NE, skip);              /* the container is already in the remembered set (REM_BIT in its header) */
  mov_rr(RDX, RSI); alu_ri(A_AND, RDX, -8);
  mov_ri(R11, (uint64_t)(uintptr_t)&ng_nur_lo); alu_rm(A_CMP, RDX, R11, 0); jcc(CC_B, skip);
  mov_ri(R11, (uint64_t)(uintptr_t)&ng_nur_hi); alu_rm(A_CMP, RDX, R11, 0); jcc(CC_AE, skip);
  call_abs((const void *)jit_wb);
  bind(skip);
}

/* branch to LABEL when a collection, an interrupt or a profile sample is pending (the interpreter's safe-point conditions); clobbers eax, r11 */
static void poll_flags(int label) {
  mov_ri(R11, (uint64_t)(uintptr_t)&gc_pending); ld32(RAX, R11, 0);
  mov_ri(R11, (uint64_t)(uintptr_t)&ng_attention); alu32_rm(A_OR, RAX, R11, 0);
  mov_ri(R11, (uint64_t)(uintptr_t)&prof_pending); alu32_rm(A_OR, RAX, R11, 0);
  jcc(CC_NE, label);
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
static void *jit_resume_stub;                                       /* shared code: resume the frame in ctx->fr natively (built by jit_init) */

/* decode a code object's handle (a fixnum in rsi, not 0) to its JitCode in r8, or branch to FAIL.  Clobbers rcx, rdx, r11. */
static void decode_handle(int fail) {
  mov_rr(RCX, RSI); sar_i(RCX, 3);                                  /* the handle's value */
  mov_rr(RDX, RCX); shr_i(RDX, 24);                                 /* its epoch */
  mov_ri(R11, (uint64_t)(uintptr_t)&jit_epoch); ldsx32(R8, R11, 0); alu_rr(A_CMP, RDX, R8); jcc(CC_NE, fail);
  alu32_ri(A_AND, RCX, 0xFFFFFF); alu_ri(A_SUB, RCX, 1);            /* the index (a zero handle wraps to a huge one) */
  mov_ri(R11, (uint64_t)(uintptr_t)&jit_ncodes); ldsx32(R8, R11, 0); alu_rr(A_CMP, RCX, R8); jcc(CC_AE, fail);
  mov_ri(R11, (uint64_t)(uintptr_t)&jit_codes); ld(R8, R11, 0); shl_i(RCX, 6); alu_rr(A_ADD, R8, RCX);
}

/* a call (not a tail call).  A closure that takes exactly N arguments and whose code is already compiled is entered natively: the
   VM frame is pushed here and control jumps into the callee (rax = the closure), with no return address: a RET resumes the caller from
   its frame.  Anything else that is a closure is left to the interpreter; every other function goes through apply_stack. */
static void emit_call(int n, int pc, int next) {
  int bail = new_label(), prim = new_label(), cont = new_label();
  if (n > 400) { exit_seq(JIT_EXIT_BAIL, pc, 0); return; }
  poll_flags(bail);
  ld(RAX, VSP, -(n + 1) * 8);
  obj_type(RAX, T_CLOSURE, RDX, prim);
  /* a closure: exactly N required arguments, no &optional, no &rest, and compiled */
  ld(RDX, RAX, 6);                                                    /* its code object */
  alu_mi(A_CMP, RDX, -2 + 8 * (1 + C_NREQ), n * 8); jcc(CC_NE, bail);
  alu_mi(A_CMP, RDX, -2 + 8 * (1 + C_NOPT), 0); jcc(CC_NE, bail);
  alu_mr(A_CMP, RDX, -2 + 8 * (1 + C_REST), NILR); jcc(CC_NE, bail);
  ld(RSI, RDX, -2 + 8 * (1 + C_JIT)); test_rr(RSI, RSI); jcc(CC_E, bail);
  decode_handle(bail);                                                /* r8 = the callee's JitCode */
  ld(R9, R8, (int)offsetof(JitCode, call_entry));
  /* room for another frame and for the arguments' stack */
  mov_ri(R11, (uint64_t)(uintptr_t)&vfp); ldsx32(R10, R11, 0);
  mov_ri(R11, (uint64_t)(uintptr_t)&ng_vfp_limit); ldsx32(RCX, R11, 0); alu_rr(A_CMP, R10, RCX); jcc(CC_GE, bail);
  mov_ri(R11, (uint64_t)(uintptr_t)&ng_vsp_limit); ldsx32(RCX, R11, 0); ld(RDX, CTX, OFF(stk)); lea_x(RDX, RDX, RCX, 8, 0);
  alu_rr(A_CMP, VSP, RDX); jcc(CC_A, bail);
  /* push the callee's frame: vframes[vfp] = { closure, 0, base, spsp }; vfp++ */
  mov_ri(R11, (uint64_t)(uintptr_t)&vframes); ld(RCX, R11, 0);
  mov_ri(RDX, sizeof(VFrame)); imul_rr(RDX, R10); alu_rr(A_ADD, RCX, RDX);          /* rcx = &vframes[vfp] */
  st(RCX, VOFF(closure), RAX);
  st32_i(RCX, VOFF(pc), 0);
  mov_rr(RDX, VSP); alu_rm(A_SUB, RDX, CTX, OFF(stk)); sar_i(RDX, 3); alu_ri(A_SUB, RDX, n); st32(RCX, VOFF(base), RDX);
  mov_ri(R11, (uint64_t)(uintptr_t)&spsp); ld32(RDX, R11, 0); st32(RCX, VOFF(spsp), RDX);
  alu_ri(A_ADD, R10, 1); mov_ri(R11, (uint64_t)(uintptr_t)&vfp); st32(R11, 0, R10);
  ld(RDX, CTX, OFF(fr)); st32_i(RDX, VOFF(pc), next);                  /* the caller resumes here */
  st(CTX, OFF(fr), RCX);
  lea(FPR, VSP, -n * 8); st(CTX, OFF(fp), FPR);
  jmp_r(R9);
  /* a function that is not a closure: apply_stack */
  bind(prim);
  mov_rr(RDI, VSP); mov_rr(RSI, CTX); mov_ri(RDX, (uint32_t)n); mov_ri(RCX, (uint32_t)next);
  call_abs((const void *)jit_call);
  mov_rr(VSP, RAX);
  reload_regs();
  jmp(cont);
  bind(bail); exit_seq(JIT_EXIT_BAIL, pc, 0);
  bind(cont);
}

/* RET: pop the result, drop the frame, and either return from the run (the outermost frame), resume the caller's native code, or
   leave a caller that is not compiled to the interpreter (the shared resume stub decides). */
static void emit_ret(int pc) {
  int outer = new_label();
  if (npend > 0) { load_pend(RAX, pend[npend - 1]); npend = 0; }    /* the stack is reset below: nothing else needs pushing */
  else pop_reg(RAX);
  mov_ri(R11, (uint64_t)(uintptr_t)&mv_count); st32_i(R11, 0, 1);
  lea(VSP, FPR, -8);                                                  /* vsp = base - 1 */
  mov_ri(R11, (uint64_t)(uintptr_t)&vfp); ld32(R10, R11, 0); alu32_ri(A_SUB, R10, 1); st32(R11, 0, R10);
  alu32_rm(A_CMP, R10, CTX, OFF(stop_vfp)); jcc(CC_E, outer);
  push_reg(RAX);
  mov_ri(R11, (uint64_t)(uintptr_t)&vframes); ld(RCX, R11, 0);
  lea(RDX, R10, -1); mov_ri(RSI, sizeof(VFrame)); imul_rr(RDX, RSI); alu_rr(A_ADD, RCX, RDX);   /* the caller's frame */
  st(CTX, OFF(fr), RCX);
  mov_ri(R11, (uint64_t)(uintptr_t)&jit_resume_stub); ld(R11, R11, 0); jmp_r(R11);
  bind(outer); st(CTX, OFF(retval), RAX); exit_seq(JIT_EXIT_RETURN, pc, 0);
}

/* the shared stub: the result is on the stack, ctx->fr is the frame to continue.  Compiled code resumes natively at the frame's saved pc;
   otherwise return to the interpreter with JIT_EXIT_RESUME. */
static void build_resume_stub(void) {
  cn = 0; nl = 0; nfx = 0;
  int nojit = new_label();
  ld(RCX, CTX, OFF(fr));
  ld(RAX, RCX, 0); ld(RDX, RAX, 6);                                   /* the closure, its code */
  ld(RSI, RDX, -2 + 8 * (1 + C_CONSTS)); lea(KON, RSI, 6);
  ld(RSI, RDX, -2 + 8 * (1 + C_JIT)); test_rr(RSI, RSI); jcc(CC_E, nojit);
  decode_handle(nojit);                                               /* r8 = its JitCode */
  ld(RDX, CTX, OFF(fr));
  ldsx32(RCX, RDX, VOFF(base)); ld(RSI, CTX, OFF(stk)); lea_x(FPR, RSI, RCX, 8, 0);
  st(CTX, OFF(fp), FPR);
  ldsx32(RAX, RDX, VOFF(pc));
  ld(RCX, R8, (int)offsetof(JitCode, table)); ldx32(RCX, RCX, RAX, 4, 0);
  ld(RSI, R8, (int)offsetof(JitCode, start)); alu_rr(A_ADD, RSI, RCX);
  jmp_r(RSI);
  bind(nojit);
  ld(RDX, CTX, OFF(fr)); ldsx32(RCX, RDX, VOFF(pc)); mov_ri(RAX, JIT_EXIT_RESUME); mov_ri(RDX, 0);
  st(CTX, OFF(sp), VSP); st32(CTX, OFF(pc), RCX); st32(CTX, OFF(reason), RAX); st32(CTX, OFF(arg), RDX);
  emit_epilogue_regs();
  for (int i = 0; i < nfx; i++) {
    int rel = lpos[fxs[i].label] - (fxs[i].at + 4);
    memcpy(cb + fxs[i].at, &rel, 4);
  }
  size_t bytes = (size_t)cn;
  uint8_t *dst = (uint8_t *)(((uintptr_t)arena_top + 15) & ~(uintptr_t)15);
  jit_write_begin(); memcpy(dst, cb, bytes); jit_write_end(dst, bytes);
  arena_top = dst + bytes;
  jit_resume_stub = dst;
}

/* ---- flonums: a header test and an inline nursery allocation ---- */
/* a new flonum holding xmm0, in rax (the nursery's bump allocator, open-coded; the slow path calls make_flonum, with xmm0 intact).
   Clobbers rcx, rdx, rsi, r10, r11. */
static void flo_alloc(int pc, int next) {
#if defined(__SANITIZE_ADDRESS__)
  call_abs((const void *)make_flonum);
  (void)pc; (void)next;
#else
  int join = new_label(), slow = add_stub(STUB_ALLOC, pc, next, join, 0);
  mov_ri(R11, (uint64_t)(uintptr_t)&n_o_hp); ld(RCX, R11, 0);
  lea(RDX, RCX, 16);
  mov_ri(R10, (uint64_t)(uintptr_t)&n_o_limit); alu_rm(A_CMP, RDX, R10, 0); jcc(CC_A, slow);
  st(R11, 0, RDX);
  mov_ri(RSI, HDR(1, T_FLONUM)); st(RCX, 0, RSI);
  movsd_st(RCX, 8, 0); lea(RAX, RCX, TAG_OBJ);
  bind(join);
#endif
}
static void flo_result(int k, int pc, int next) { flo_alloc(pc, next); lazy_push_result(RAX, k); }

/* one binary instruction with both operands on the stack, a fixnum fast path and out-of-line slow paths: the flonum case (generic
   arithmetic on two flonums) and vm_step.  The stack is left untouched until a fast path succeeds.  a in rax, b in rcx. */
static int arith_fixnum(const int32_t *ip, int op, int pc, int next) {   /* returns the number of extra bytecode words consumed */
  int jpc = (op == OP_LT || op == OP_GT || op == OP_LE || op == OP_GE || op == OP_NUMEQ) ? fusible_jump(ip, next) : -1;
  lazy_begin(2);
  int cont = new_label();
  int jnil = jpc >= 0 && ip[jpc] == OP_JNIL;
  if (jpc >= 0) { add_test_stub(cont, ip[jpc + 1], jpc + 2, jnil); add_test_stub(jpc, ip[jpc + 1], jpc + 2, jnil); }
  int slow = slow_stub(pc, next, cont), flo = add_stub(STUB_FLOARITH, pc, next, cont, op);
  opnd(RCX, 0); opnd(RAX, 1);
  mov_rr(RDX, RAX); alu_rr(A_OR, RDX, RCX); test_ri(RDX, 7); jcc(CC_NE, flo);
  switch (op) {
  case OP_ADD: alu_rr(A_ADD, RAX, RCX); jcc(CC_O, slow); break;
  case OP_SUB: alu_rr(A_SUB, RAX, RCX); jcc(CC_O, slow); break;
  case OP_MUL: sar_i(RCX, 3); imul_rr(RAX, RCX); jcc(CC_O, slow); break;
  case OP_LT: case OP_GT: case OP_LE: case OP_GE: case OP_NUMEQ: {
    int cc = op == OP_LT ? CC_L : op == OP_GT ? CC_G : op == OP_LE ? CC_LE : op == OP_GE ? CC_GE : CC_E;
    alu_rr(A_CMP, RAX, RCX);
    if (jpc >= 0) {                                                    /* compare and branch: no boolean is made */
      lazy_drop(2);
      jcc(jnil ? (cc ^ 1) : cc, ip[jpc + 1]);                         /* (an x86 condition inverts by flipping its low bit) */
      return 2;
    }
    bool_result(RAX, cc); break; }
  }
  lazy_push_result(RAX, 2);
  bind(cont);
  return 0;
}

/* the out-of-line flonum case of generic arithmetic: rax = a, rcx = b, both still on the stack */
static void emit_floarith_stub(Stub *st) {
  memcpy(pend, st->mat, sizeof pend); npend = st->nmat;            /* its own slow path pushes what the instruction had pending */
  int op = st->op, slow = slow_stub(st->pc, st->next, st->cont), m = 2 - st->nmat;
  stubs[nstubs - 1].regres = st->regres;
  npend = 0;
  flo_check(RAX, slow, RDX); flo_check(RCX, slow, RDX);
  movsd_ld(0, RAX, 6); movsd_ld(1, RCX, 6);
  switch (op) {
  case OP_ADD: sse_rr(0xF2, ADDSD, 0, 1); break;
  case OP_SUB: sse_rr(0xF2, SUBSD, 0, 1); break;
  case OP_MUL: sse_rr(0xF2, MULSD, 0, 1); break;
  default: {
    int cc = op == OP_LT ? CC_B : op == OP_GT ? CC_A : op == OP_LE ? CC_BE : op == OP_GE ? CC_AE : CC_E;
    ucomisd(0, 1); jcc(CC_P, slow);                                 /* a NaN: the library's answer (it treats a NaN as equal to anything) */
    bool_result(RAX, cc);
    if (st->regres) { if (m > 0) vsp_add(-8 * m); mov_rr(RES, RAX); } else push_m(RAX, m);
    jmp(st->cont);
    return; }
  }
  flo_alloc(st->pc, st->next);
  if (st->regres) { if (m > 0) vsp_add(-8 * m); mov_rr(RES, RAX); } else push_m(RAX, m);
  jmp(st->cont);
}

/* typed flonum instructions: the operands are trusted flonums.  Operand I as a double into xmm DREG (GPR is the scratch for its box). */
static void fopnd(int dreg, int i, int gpr) { opnd(gpr, i); movsd_ld(dreg, gpr, 6); }
/* ucomisd for the typed compare OP of a (xmm0) and b (xmm1); returns the condition that holds exactly when the comparison is true
   (an unordered result is false: a < b is b > a, tested with "above", which an unordered result does not satisfy).  Clobbers dl, cl for EQ. */
static int fcmp_cc(int op) {
  switch (op) {
  case OP_LTFL: ucomisd(1, 0); return CC_A;
  case OP_GTFL: ucomisd(0, 1); return CC_A;
  case OP_LEFL: ucomisd(1, 0); return CC_AE;
  case OP_GEFL: ucomisd(0, 1); return CC_AE;
  default: ucomisd(0, 1); setcc(CC_NP, RDX); setcc(CC_E, RCX); and8_rr(RDX, RCX); return CC_NE;
  }
}
static int flonum_binary(const int32_t *ip, int op, int pc, int next) {
  lazy_begin(2);
  if (op == OP_DIVFL) {
    int ok = new_label();
    int slow = slow_stub(pc, next, new_label());                    /* the join label is bound below */
    int cont = stubs[nstubs - 1].cont;
    fopnd(1, 0, RCX); fopnd(0, 1, RAX);
    xorpd(2, 2); ucomisd(1, 2); jcc(CC_P, ok); jcc(CC_E, slow);     /* a zero divisor: the library's answer; a NaN divides */
    bind(ok);
    sse_rr(0xF2, DIVSD, 0, 1);
    flo_result(2, pc, next);
    bind(cont);
    return 0;
  }
  fopnd(1, 0, RCX); fopnd(0, 1, RAX);
  switch (op) {
  case OP_ADDFL: sse_rr(0xF2, ADDSD, 0, 1); break;
  case OP_SUBFL: sse_rr(0xF2, SUBSD, 0, 1); break;
  case OP_MULFL: sse_rr(0xF2, MULSD, 0, 1); break;
  default: {
    int jpc = fusible_jump(ip, next);
    int cc = fcmp_cc(op);
    if (jpc >= 0) {                                                    /* compare and branch (an unordered result is "false" for every condition here) */
      int jnil = ip[jpc] == OP_JNIL;
      add_test_stub(jpc, ip[jpc + 1], jpc + 2, jnil);
      lazy_drop(2);
      jcc(jnil ? (cc ^ 1) : cc, ip[jpc + 1]);
      return 2;
    }
    bool_result(RAX, cc); lazy_push_result(RAX, 2);
    return 0; }
  }
  flo_result(2, pc, next);
  return 0;
}

/* a simple vector in rax, or a branch to SLOW; leaves its header in rsi.  Clobbers rdx. */
static void vec_check(int slow) { obj_type(RAX, T_VECTOR, RDX, slow); ld(RSI, RAX, -2); }
/* the index in rcx must be a fixnum below the vector's length (rsi holds the header; LIMIT_ADJUST 1: the last word is not an element).
   Clobbers rdi, rdx. */
static void index_check(int slow, int limit_adjust) {
  test_ri(RCX, 7); jcc(CC_NE, slow);
  mov_rr(RDI, RSI); shr_i(RDI, 16);
  if (limit_adjust) { alu_ri(A_CMP, RDI, 1); jcc(CC_B, slow); alu_ri(A_SUB, RDI, 1); }     /* an empty vector has no descriptor: slow */
  mov_rr(RDX, RCX); sar_i(RDX, 3); alu_rr(A_CMP, RDX, RDI); jcc(CC_AE, slow);
}
/* an element in R must not be a symbol (CAREF's uninitialised markers are symbols); clobbers rdx */
static void not_symbol(int r, int slow) {
  int ok = new_label();
  mov32_rr(RDX, r); alu32_ri(A_AND, RDX, 7); alu32_ri(A_CMP, RDX, TAG_OBJ); jcc(CC_NE, ok);
  cmp8_mi(r, -1, T_SYMBOL); jcc(CC_E, slow);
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
  opnd(RCX, 0); opnd(RAX, 1);
  if (!trusted) { vec_check(slow); index_check(slow, op == OP_CAREF || op == OP_CAREFAGG); }
  ldx(R9, RAX, RCX, 1, 6);
  if (flo) flo_check(R9, slow, RDX);
  else if (op == OP_CAREF) not_symbol(R9, slow);
  lazy_push_result(R9, 2);
  bind(cont);
  return flo ? 2 : 0;
}
static void emit_svset(int op, int pc, int next) {              /* ( v i x -- x ) */
  lazy_begin(3);
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  int trusted = op == OP_SVSETX;
  opnd(R8, 0); opnd(RCX, 1); opnd(RAX, 2);
  if (!trusted) { vec_check(slow); index_check(slow, op == OP_CASET); }
  if (op == OP_CASET) { ldx(R9, RAX, RCX, 1, 6); not_symbol(R9, slow); }
  stx(RAX, RCX, 1, 6, R8);
  mov_rr(RES, R8); mov_rr(RDI, RAX); mov_rr(RSI, R8); wb_check();   /* rbp survives the call */
  lazy_push_result(RES, 3);
  bind(cont);
}

/* AREF2 / ASET2: the checks of md2_index (neogenera.h) in native code.  Expects rax = the array, rcx = i, r8 = j (all from the stack,
   which is not modified); on success r10 = the storage vector, rdx = the element's index in it.  Clobbers rsi, rdi, r9, rdx. */
static void md2_prepare(int slow) {
  obj_type(RAX, T_MDARRAY, RDX, slow);
  alu_mr(A_CMP, RAX, -2 + 8 * (1 + AR_OFFSET), NILR); jcc(CC_NE, slow);                   /* not displaced */
  ld(RSI, RAX, -2 + 8 * (1 + AR_DIMS));                                                   /* exactly two dimensions */
  tag_is(RSI, TAG_CONS, RDX, slow);
  ld(RDI, RSI, -1); ld(RSI, RSI, 7);                                                      /* d0, the rest */
  tag_is(RSI, TAG_CONS, RDX, slow);
  ld(R9, RSI, -1); alu_mr(A_CMP, RSI, 7, NILR); jcc(CC_NE, slow);                         /* d1, nothing after it */
  mov_rr(RDX, RDI); alu_rr(A_OR, RDX, R9); alu_rr(A_OR, RDX, RCX); alu_rr(A_OR, RDX, R8);
  test_ri(RDX, 7); jcc(CC_NE, slow);                                                      /* d0 d1 i j fixnums */
  ld(R10, RAX, -2 + 8 * (1 + AR_DATA));                                                   /* the storage: a plain vector */
  obj_type(R10, T_VECTOR, RDX, slow);
  alu_rr(A_CMP, RCX, RDI); jcc(CC_AE, slow); alu_rr(A_CMP, R8, R9); jcc(CC_AE, slow);     /* 0 <= i < d0, 0 <= j < d1 (tagged, unsigned) */
  mov_rr(RDX, RCX); sar_i(RDX, 3); mov_rr(RSI, R9); sar_i(RSI, 3); imul_rr(RDX, RSI);
  mov_rr(RSI, R8); sar_i(RSI, 3); alu_rr(A_ADD, RDX, RSI);
  ld(RSI, R10, -2); shr_i(RSI, 16); alu_rr(A_CMP, RDX, RSI); jcc(CC_AE, slow);            /* inside the storage */
}
static void emit_aref2(int pc, int next, int flo) {                                       /* ( a i j -- x ); FLO: AREF2F */
  lazy_begin(3);
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  opnd(R8, 0); opnd(RCX, 1); opnd(RAX, 2);
  md2_prepare(slow);
  ldx(R9, R10, RDX, 8, 6);
  if (flo) flo_check(R9, slow, RDX);                                                      /* the result must be a float */
  lazy_push_result(R9, 3);
  bind(cont);
}
/* the storage of a float vector in rax into r10, and the subscript in rcx checked against it, or a branch to SLOW: a T_ADVEC that is not
   displaced, whose storage is a plain vector.  Clobbers rdx, rsi. */
static void dvec_prepare(int slow) {
  obj_type(RAX, T_ADVEC, RDX, slow);
  alu_mr(A_CMP, RAX, -2 + 8 * (1 + AV_DISP), NILR); jcc(CC_NE, slow);
  ld(R10, RAX, -2 + 8 * (1 + AV_DATA));
  obj_type(R10, T_VECTOR, RDX, slow);
  test_ri(RCX, 7); jcc(CC_NE, slow);
  ld(RSI, R10, -2); shr_i(RSI, 16); mov_rr(RDX, RCX); sar_i(RDX, 3); alu_rr(A_CMP, RDX, RSI); jcc(CC_AE, slow);   /* (unsigned: a negative subscript is huge) */
}
static void emit_dvref(int pc, int next) {                                                /* ( v i -- x ): a float, or the slow path */
  lazy_begin(2);
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  opnd(RCX, 0); opnd(RAX, 1);
  dvec_prepare(slow);
  ldx(R9, R10, RCX, 1, 6);
  flo_check(R9, slow, RDX);
  lazy_push_result(R9, 2);
  bind(cont);
}
static void emit_dvset(int pc, int next) {                                                /* ( v i x -- x ) */
  lazy_begin(3);
  int cont = new_label(), slow = slow_stub(pc, next, cont), etok = new_label();
  opnd(R8, 0); opnd(RCX, 1); opnd(RAX, 2);
  dvec_prepare(slow);
  ld(RSI, RAX, -2 + 8 * (1 + AV_ETYPE));                                                  /* a float array: the store needs no other check */
  alu_ri(A_CMP, RSI, AE_DOUBLE * 8); jcc(CC_E, etok);
  alu_ri(A_CMP, RSI, AE_SINGLE * 8); jcc(CC_NE, slow);
  bind(etok);
  flo_check(R8, slow, RDX);
  stx(R10, RCX, 1, 6, R8);
  mov_rr(RES, R8); mov_rr(RDI, R10); mov_rr(RSI, R8); wb_check();
  lazy_push_result(RES, 3);
  bind(cont);
}
static void emit_aset2(int pc, int next) {                                                /* ( a i j v -- v ) */
  lazy_begin(4);
  int cont = new_label(), slow = slow_stub(pc, next, cont), store = new_label(), chkflo = new_label();
  opnd(R11, 0); opnd(R8, 1); opnd(RCX, 2); opnd(RAX, 3);                                  /* (the value stays in r11 until the store) */
  md2_prepare(slow);
  ld(RSI, RAX, -2 + 8 * (1 + AR_ETYPE));                                                  /* the element type: T, or a flonum type, inline */
  alu_rr(A_CMP, RSI, NILR); jcc(CC_E, store);
  alu_ri(A_CMP, RSI, AE_DOUBLE * 8); jcc(CC_E, chkflo);
  alu_ri(A_CMP, RSI, AE_SINGLE * 8); jcc(CC_NE, slow);
  bind(chkflo); flo_check(R11, slow, RSI);
  bind(store);
  stx(R10, RDX, 8, 6, R11);
  mov_rr(RES, R11); mov_rr(RDI, R10); mov_rr(RSI, R11); wb_check();
  lazy_push_result(RES, 4);
  bind(cont);
}

static void emit_wrap(int k, int pc, int next) {
  if (k == 7) { flush(); step_call(pc, next); return; }            /* u64: a negative fixnum becomes a bignum */
  lazy_begin(1);
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  opnd(RAX, 0); test_ri(RAX, 7); jcc(CC_NE, slow);
  if (k != 6) {                                                    /* WRAP kinds: 0 s8, 1 u8, 2 s16, 3 u16, 4 s32, 5 u32 */
    mov_rr(RCX, RAX); sar_i(RCX, 3); extend(k, RCX, RCX); shl_i(RCX, 3); mov_rr(RAX, RCX);
  }
  lazy_push_result(RAX, 1);
  bind(cont);
}

static int emit_chkundef(const int32_t *ip, int pc, int next) {
  if (npend > 0 && fusible_flocheck(ip, next)) {
    /* CHKUNDEF then CHKTYPE double-float on a pending value: a float is never the marker, so one float check does for both; when it
       fails the interpreter runs both instructions (from this one), with their own errors */
    int bail = add_stub(STUB_BAILSTEP, pc, pc, 0, 0);
    stubs[nstubs - 1].kind = STUB_BAIL;
    opnd(RAX, 0); flo_check(RAX, bail, RDX);
    return 2;
  }
  if (npend > 0) {
    /* the value is a pending entry: compare it where it is and leave it pending.  The slow path (the error) pushes everything, runs the
       instruction and lets the interpreter continue after it, since the value can no longer be described as a slot or a constant. */
    int bail = add_stub(STUB_BAILSTEP, pc, next, 0, 0);
    ld(RAX, KON, ip[pc + 1] * 8); ld(RCX, RAX, -1);
    opnd(RDX, 0); alu_rr(A_CMP, RDX, RCX); jcc(CC_E, bail);
    return 0;
  }
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  ld(RAX, KON, ip[pc + 1] * 8); ld(RCX, RAX, -1);                  /* the marker: CAR of the constant */
  ld(RDX, VSP, -8); alu_rr(A_CMP, RDX, RCX); jcc(CC_E, slow);
  bind(cont);
  return 0;
}

static void emit_ixchk(const int32_t *ip, int pc, int next) {
  lazy_begin(1);
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  opnd(RAX, 0); test_ri(RAX, 7); jcc(CC_NE, slow);
  ld(RCX, KON, ip[pc + 1] * 8);
  ld(RDX, RCX, -1);                                                /* lo */
  ld(RSI, RCX, 7); ld(RDI, RSI, -1);                               /* hi (NIL: no upper bound) */
  alu_rr(A_CMP, RAX, RDX); jcc(CC_L, slow);
  { int nohi = new_label(); alu_rr(A_CMP, RDI, NILR); jcc(CC_E, nohi); alu_rr(A_CMP, RAX, RDI); jcc(CC_G, slow); bind(nohi); }
  mov_rr(R8, RAX); alu_rr(A_SUB, R8, RDX); jcc(CC_O, slow);
  lazy_push_result(R8, 1);
  bind(cont);
}

static void emit_div(int pc, int next) {                            /* ( a b -- a/b ): two flonums, the divisor not zero */
  int cont = new_label(), slow = slow_stub(pc, next, cont), ok = new_label();
  ld(RCX, VSP, -8); ld(RAX, VSP, -16);
  flo_check(RAX, slow, RDX); flo_check(RCX, slow, RDX);
  movsd_ld(0, RAX, 6); movsd_ld(1, RCX, 6); xorpd(2, 2); ucomisd(1, 2); jcc(CC_P, ok); jcc(CC_E, slow);
  bind(ok);
  sse_rr(0xF2, DIVSD, 0, 1);
  vsp_add(-8); flo_alloc(pc, next); st(VSP, -8, RAX);
  bind(cont);
}
static void emit_sqrt(int pc, int next) {                           /* ( x -- r ): a flonum that is not negative (and not a NaN) */
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  ld(RAX, VSP, -8); flo_check(RAX, slow, RDX);
  movsd_ld(0, RAX, 6); xorpd(2, 2); ucomisd(0, 2); jcc(CC_B, slow);   /* below zero, or unordered */
  sse_rr(0xF2, SQRTSD, 0, 0);
  flo_alloc(pc, next); st(VSP, -8, RAX);
  bind(cont);
}
static void emit_zerop(int pc, int next) {                          /* ( x -- bool ): a fixnum, or a flonum that is not a NaN */
  int cont = new_label(), slow = slow_stub(pc, next, cont), notfix = new_label();
  ld(RAX, VSP, -8); test_ri(RAX, 7); jcc(CC_NE, notfix);
  test_rr(RAX, RAX); bool_result(RDX, CC_E); st(VSP, -8, RDX); jmp(cont);
  bind(notfix); flo_check(RAX, slow, RDX);
  movsd_ld(0, RAX, 6); xorpd(2, 2); ucomisd(0, 2); jcc(CC_P, slow);
  bool_result(RDX, CC_E); st(VSP, -8, RDX);
  bind(cont);
}
static void emit_float(int two, int pc, int next) {                 /* ( x -- f ) or ( x proto -- f ): a fixnum is converted, a flonum kept */
  int cont = new_label(), slow = slow_stub(pc, next, cont), notfix = new_label();
  ld(RAX, VSP, -8 - 8 * two); test_ri(RAX, 7); jcc(CC_NE, notfix);
  sar_i(RAX, 3); cvtsi2sd(0, RAX);
  if (two) vsp_add(-8);
  flo_alloc(pc, next); st(VSP, -8, RAX); jmp(cont);
  bind(notfix); flo_check(RAX, slow, RDX);
  if (two) { vsp_add(-8); st(VSP, -8, RAX); }
  bind(cont);
}

static void emit_bind(const int32_t *ip, int pc, int next) {        /* ( v -- ): bind the symbol dynamically */
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  ld(RAX, KON, ip[pc + 1] * 8); ld(RCX, VSP, -8);
  mov_ri(R11, (uint64_t)(uintptr_t)&spsp); ldsx32(RDX, R11, 0);
  mov_ri(R10, (uint64_t)(uintptr_t)&spec_size); ldsx32(RSI, R10, 0); alu_rr(A_CMP, RDX, RSI); jcc(CC_GE, slow);
  mov_ri(R10, (uint64_t)(uintptr_t)&specpdl); ld(RSI, R10, 0);
  mov_rr(RDI, RDX); shl_i(RDI, 4); alu_rr(A_ADD, RSI, RDI);       /* &specpdl[spsp] (16 bytes each) */
  ld(R8, RAX, 14);                                                /* the old value */
  st(RSI, 0, RAX); st(RSI, 8, R8);
  alu_ri(A_ADD, RDX, 1); st32(R11, 0, RDX);
  st(RAX, 14, RCX);
  vsp_add(-8);
  mov_rr(RDI, RAX); mov_rr(RSI, RCX); wb_check();
  bind(cont);
}
/* BINDFL c  ( -- ), c = (SYM1 VALUE . SYM2): bind SYM1 to VALUE and SYM2 to its own current value (two specpdl entries).  Touches nothing on
   the stack.  The tagged cons cells hold their car at -1 and cdr at +7; a symbol's value is at +14 (as in emit_bind). */
static void emit_bindfl(const int32_t *ip, int pc, int next) {
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  ld(RAX, KON, ip[pc + 1] * 8);
  ld(RDI, RAX, -1); ld(RAX, RAX, 7);                              /* rdi = SYM1, rax = (VALUE . SYM2) */
  ld(RCX, RAX, -1); ld(R8, RAX, 7);                               /* rcx = VALUE, r8 = SYM2 */
  mov_ri(R11, (uint64_t)(uintptr_t)&spsp); ldsx32(RDX, R11, 0);
  mov_ri(R10, (uint64_t)(uintptr_t)&spec_size); ldsx32(RSI, R10, 0);
  mov_rr(RAX, RDX); alu_ri(A_ADD, RAX, 2); alu_rr(A_CMP, RAX, RSI); jcc(CC_G, slow);
  mov_ri(R10, (uint64_t)(uintptr_t)&specpdl); ld(RSI, R10, 0);
  mov_rr(RAX, RDX); shl_i(RAX, 4); alu_rr(A_ADD, RSI, RAX);       /* &specpdl[spsp] */
  ld(RAX, RDI, 14);                                               /* SYM1's old value */
  st(RSI, 0, RDI); st(RSI, 8, RAX);
  st(RDI, 14, RCX);                                               /* bind SYM1 (before SYM2 is read, as the interpreter does) */
  ld(RAX, R8, 14);                                                /* SYM2's value, which stays what it is */
  st(RSI, 16, R8); st(RSI, 24, RAX);
  alu_ri(A_ADD, RDX, 2); st32(R11, 0, RDX);
  mov_rr(RSI, RCX); wb_check();                                   /* the value stored into SYM1 (rdi) */
  bind(cont);
}
static void emit_unbind(int n) {
  for (int i = 0; i < n; i++) {
    mov_ri(R11, (uint64_t)(uintptr_t)&spsp); ldsx32(RDX, R11, 0); alu_ri(A_SUB, RDX, 1); st32(R11, 0, RDX);
    mov_ri(R10, (uint64_t)(uintptr_t)&specpdl); ld(RSI, R10, 0); shl_i(RDX, 4); alu_rr(A_ADD, RSI, RDX);
    ld(RDI, RSI, 0); ld(RCX, RSI, 8);
    st(RDI, 14, RCX);
    mov_rr(RSI, RCX); wb_check();
  }
}
static void emit_gset(const int32_t *ip, int pc, int next) {        /* ( v -- ): set the global value; a constant is an error (slow path) */
  int cont = new_label(), slow = slow_stub(pc, next, cont);
  ld(RAX, KON, ip[pc + 1] * 8); ld(RDX, RAX, 46);                 /* S_FLAGS */
  test_ri(RDX, 16); jcc(CC_NE, slow);                             /* SF_CONSTANT */
  pop_reg(RCX);
  st(RAX, 14, RCX);
  mov_rr(RDI, RAX); mov_rr(RSI, RCX); wb_check();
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

/* a binary instruction on two fixnums (trusted), result in rax: CODE emits it from rax = a, rcx = b */
#define FX_BINARY(code) do { lazy_begin(2); opnd(RCX, 0); opnd(RAX, 1); code; lazy_push_result(RAX, 2); } while (0)
#define UNARY(code) do { lazy_begin(1); opnd(RAX, 0); code; lazy_push_result(RAX, 1); } while (0)

static int emit_instruction(const int32_t *ip, int pc, int op, int next) {
  int depth = jit_depth[pc];
  if (!lazy_op(op) || depth < 0) flush();
  switch (op) {
  case OP_BIND: emit_bind(ip, pc, next); break;
  case OP_BINDFL: emit_bindfl(ip, pc, next); break;
  case OP_UNBIND: emit_unbind(ip[pc + 1]); break;
  case OP_GSET: emit_gset(ip, pc, next); break;
  case OP_CONST:
    if (depth < 0) { ld(RAX, KON, ip[pc + 1] * 8); push_reg(RAX); } else defer(PK_CONST, ip[pc + 1]);
    break;
  case OP_LREF:
    if (depth < 0) { ld(RAX, FPR, ip[pc + 1] * 8); push_reg(RAX); break; }
    if (ip[pc + 1] >= depth - npend) flush();                       /* the slot itself is pending (a LET variable just made) */
    defer(PK_LOCAL, ip[pc + 1]);
    break;
  case OP_LSET:
    if (npend > 0) load_pend(RAX, pend[--npend]); else pop_reg(RAX);
    flush();                                                        /* nothing pending may still refer to the slot's old value (rax survives: flush uses r10) */
    st(FPR, ip[pc + 1] * 8, RAX);
    break;
  case OP_FREF: ld(RAX, CTX, OFF(fr)); ld(RAX, RAX, 0); ld(RAX, RAX, -2 + (2 + ip[pc + 1]) * 8); push_reg(RAX); break;
  case OP_POP: if (npend > 0) npend--; else vsp_add(-8); break;
  case OP_DUP: if (npend > 0) defer(pend[npend - 1].kind, pend[npend - 1].val); else { ld(RAX, VSP, -8); push_reg(RAX); } break;
  case OP_SLIDE: ld(RAX, VSP, -8); vsp_add(-ip[pc + 1] * 8); st(VSP, -8, RAX); break;
  case OP_GREF: {
    int cont = new_label(), slow = slow_stub(pc, next, cont);
    ld(RAX, KON, ip[pc + 1] * 8); ld(RCX, RAX, 14); alu_ri(A_CMP, RCX, 11); jcc(CC_E, slow);   /* S_VALUE; UNBOUND */
    push_reg(RCX); bind(cont); break; }
  case OP_GFUN: {
    int cont = new_label(), slow = slow_stub(pc, next, cont);
    ld(RAX, KON, ip[pc + 1] * 8); ld(RCX, RAX, 22);                                              /* S_FUNC */
    alu_rr(A_CMP, RCX, NILR); jcc(CC_E, slow);
    mov32_rr(RDX, RCX); alu32_ri(A_AND, RDX, 7); alu32_ri(A_CMP, RDX, TAG_CONS); jcc(CC_E, slow);   /* a macro */
    push_reg(RCX); bind(cont); break; }
  case OP_JNIL: case OP_JNNIL:
    lazy_begin(1); opnd(RAX, 0); lazy_drop(1);
    alu_rr(A_CMP, RAX, NILR); jcc(op == OP_JNIL ? CC_E : CC_NE, ip[pc + 1]);
    break;
  case OP_JMP: {
    int t = ip[pc + 1];
    if (t <= pc) {                                              /* a backward jump is a safe point */
      int safe = new_label();
      poll_flags(safe);
      jmp(t);
      bind(safe); exit_seq(JIT_EXIT_SAFEPOINT, t, 0);
    } else jmp(t);
    break; }
  case OP_CALL: emit_call(ip[pc + 1], pc, next); break;
  case OP_RET: emit_ret(pc); break;
  case OP_TAILCALL: case OP_RETV: exit_seq(JIT_EXIT_BAIL, pc, 0); break;
  case OP_EQ: FX_BINARY((alu_rr(A_CMP, RAX, RCX), bool_result(RAX, CC_E))); break;
  case OP_NOT: UNARY((alu_rr(A_CMP, RAX, NILR), bool_result(RAX, CC_E))); break;
  case OP_CAR: case OP_CDR: case OP_CARX: case OP_CDRX: {
    lazy_begin(1);
    int cont = new_label(), slow = 0;
    if (op == OP_CAR || op == OP_CDR) slow = slow_stub(pc, next, cont);
    opnd(RAX, 0);
    if (op == OP_CAR || op == OP_CDR) tag_is(RAX, TAG_CONS, RDX, slow);
    ld(RAX, RAX, (op == OP_CAR || op == OP_CARX) ? -1 : 7);
    lazy_push_result(RAX, 1);
    bind(cont); break; }
  case OP_ADD: case OP_SUB: case OP_MUL: case OP_LT: case OP_GT: case OP_LE: case OP_GE: case OP_NUMEQ: return arith_fixnum(ip, op, pc, next);
  case OP_ADDFX: FX_BINARY(alu_rr(A_ADD, RAX, RCX)); break;
  case OP_SUBFX: FX_BINARY(alu_rr(A_SUB, RAX, RCX)); break;
  case OP_MULFX: FX_BINARY((sar_i(RCX, 3), imul_rr(RAX, RCX))); break;
  case OP_INCFX: UNARY(alu_ri(A_ADD, RAX, 8)); break;
  case OP_DECFX: UNARY(alu_ri(A_SUB, RAX, 8)); break;
  case OP_LTFX: case OP_GTFX: case OP_LEFX: case OP_GEFX: case OP_NUMEQFX: {
    int cc = op == OP_LTFX ? CC_L : op == OP_GTFX ? CC_G : op == OP_LEFX ? CC_LE : op == OP_GEFX ? CC_GE : CC_E;
    int jpc = fusible_jump(ip, next);
    lazy_begin(2); opnd(RCX, 0); opnd(RAX, 1); alu_rr(A_CMP, RAX, RCX);
    if (jpc >= 0) {
      int jnil = ip[jpc] == OP_JNIL;
      add_test_stub(jpc, ip[jpc + 1], jpc + 2, jnil);
      lazy_drop(2);
      jcc(jnil ? (cc ^ 1) : cc, ip[jpc + 1]);
      return 2;
    }
    bool_result(RAX, cc); lazy_push_result(RAX, 2); break; }
  case OP_LOGANDFX: FX_BINARY(alu_rr(A_AND, RAX, RCX)); break;
  case OP_LOGIORFX: FX_BINARY(alu_rr(A_OR, RAX, RCX)); break;
  case OP_LOGXORFX: FX_BINARY(alu_rr(A_XOR, RAX, RCX)); break;
  case OP_ADDFL: case OP_SUBFL: case OP_MULFL: case OP_DIVFL: case OP_LTFL: case OP_GTFL: case OP_LEFL: case OP_GEFL: case OP_NUMEQFL:
    return flonum_binary(ip, op, pc, next);
  case OP_FIXTOFL: lazy_begin(1); opnd(RAX, 0); sar_i(RAX, 3); cvtsi2sd(0, RAX); flo_result(1, pc, next); break;
  case OP_ROUND32:                                                  /* ( x -- r ): the flonum x (checked before it by the compiler) rounded to single */
    lazy_begin(1); fopnd(0, 0, RAX);
    sse_rr(0xF2, 0x5A, 0, 0);                                       /* cvtsd2ss xmm0, xmm0 */
    sse_rr(0xF3, 0x5A, 0, 0);                                       /* cvtss2sd xmm0, xmm0 */
    flo_result(1, pc, next); break;
  case OP_SVREF: case OP_SVREFX: case OP_CAREF: case OP_CAREFAGG: return emit_svref(ip, op, pc, next);
  case OP_SVSET: case OP_SVSETX: case OP_CASET: emit_svset(op, pc, next); break;
  case OP_AREF2: emit_aref2(pc, next, 0); break;
  case OP_AREF2F: emit_aref2(pc, next, 1); break;
  case OP_CHKTYPE:
    if (ip[pc + 1] != TC_FLONUM) { flush(); step_call(pc, next); break; }
    if (npend > 0) {                                                /* the value is pending: check it where it is and leave it */
      int bail = add_stub(STUB_BAILSTEP, pc, next, 0, 0);
      opnd(RAX, 0); flo_check(RAX, bail, RDX);
    } else {
      int cont = new_label(), slow = slow_stub(pc, next, cont);
      ld(RAX, VSP, -8); flo_check(RAX, slow, RDX);
      bind(cont);
    }
    break;
  case OP_DVREF: emit_dvref(pc, next); break;
  case OP_DVREFX: {                                                 /* the array trusted: its storage, the subscript checked, the element */
    lazy_begin(2);
    int cont = new_label(), slow = slow_stub(pc, next, cont);
    opnd(RCX, 0); opnd(RAX, 1);
    ld(R10, RAX, -2 + 8 * (1 + AV_DATA)); ld(RSI, R10, -2);
    test_ri(RCX, 7); jcc(CC_NE, slow);
    shr_i(RSI, 16); mov_rr(RDX, RCX); sar_i(RDX, 3); alu_rr(A_CMP, RDX, RSI); jcc(CC_AE, slow);
    ldx(R9, R10, RCX, 1, 6);
    lazy_push_result(R9, 2);
    bind(cont); break; }
  case OP_DVSETX: {
    lazy_begin(3);
    int cont = new_label(), slow = slow_stub(pc, next, cont);
    opnd(R8, 0); opnd(RCX, 1); opnd(RAX, 2);
    ld(R10, RAX, -2 + 8 * (1 + AV_DATA)); ld(RSI, R10, -2);
    test_ri(RCX, 7); jcc(CC_NE, slow);
    shr_i(RSI, 16); mov_rr(RDX, RCX); sar_i(RDX, 3); alu_rr(A_CMP, RDX, RSI); jcc(CC_AE, slow);
    flo_check(R8, slow, RDX);
    stx(R10, RCX, 1, 6, R8);
    mov_rr(RES, R8); mov_rr(RDI, R10); mov_rr(RSI, R8); wb_check();
    lazy_push_result(RES, 3);
    bind(cont); break; }
  case OP_AREF2FX: {                                                /* the array trusted: data[i * d1 + j], the subscripts checked */
    lazy_begin(3);
    int cont = new_label(), slow = slow_stub(pc, next, cont);
    opnd(R8, 0); opnd(RCX, 1); opnd(RAX, 2);
    mov_rr(RDX, RCX); alu_rr(A_OR, RDX, R8); test_ri(RDX, 7); jcc(CC_NE, slow);
    ld(RSI, RAX, -2 + 8 * (1 + AR_DIMS)); ld(RDI, RSI, -1); ld(RSI, RSI, 7); ld(R9, RSI, -1);   /* d0, d1 */
    alu_rr(A_CMP, RCX, RDI); jcc(CC_AE, slow); alu_rr(A_CMP, R8, R9); jcc(CC_AE, slow);          /* (tagged, unsigned) */
    mov_rr(RDX, RCX); sar_i(RDX, 3); mov_rr(RSI, R9); sar_i(RSI, 3); imul_rr(RDX, RSI);
    mov_rr(RSI, R8); sar_i(RSI, 3); alu_rr(A_ADD, RDX, RSI);
    ld(R10, RAX, -2 + 8 * (1 + AR_DATA)); ldx(R9, R10, RDX, 8, 6);
    lazy_push_result(R9, 3);
    bind(cont); break; }
  case OP_DVSET: emit_dvset(pc, next); break;
  case OP_ASET2: emit_aset2(pc, next); break;
  case OP_WRAP: emit_wrap(ip[pc + 1], pc, next); break;
  case OP_CHKUNDEF: return emit_chkundef(ip, pc, next);
  case OP_IXCHK: emit_ixchk(ip, pc, next); break;
  case OP_CHKFIX: { int cont = new_label(), slow = slow_stub(pc, next, cont); ld(RAX, VSP, -8); test_ri(RAX, 7); jcc(CC_NE, slow); bind(cont); break; }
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
  cn = 0; nl = 0; nfx = 0; nstubs = 0;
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
  mov_rr(CTX, RDI);
  ld(VSP, CTX, OFF(sp)); ld(FPR, CTX, OFF(fp)); ld(KON, CTX, OFF(consts)); ld(NILR, CTX, OFF(nil));
  ldsx32(RAX, CTX, OFF(pc));
  mov_ri(RCX, (uint64_t)bound * 8); alu_rr(A_ADD, RCX, VSP); alu_rm(A_CMP, RCX, CTX, OFF(splim)); jcc(CC_A, L_BAILSTACK);
  lea_rip(RCX, L_TABLE); ldx32(RDX, RCX, RAX, 4, 0);
  lea_rip(RCX, L_START); alu_rr(A_ADD, RCX, RDX); jmp_r(RCX);
  bind(L_BAILSTACK); mov32_rr(RCX, RAX); mov_ri(RAX, JIT_EXIT_BAIL); mov_ri(RDX, 0); jmp(L_EXIT);
  bind(L_TRAP); mov_ri(RAX, JIT_EXIT_BAIL); mov_ri(RCX, 0); mov_ri(RDX, 0);
  bind(L_EXIT);
  st(CTX, OFF(sp), VSP); st32(CTX, OFF(pc), RCX); st32(CTX, OFF(reason), RAX); st32(CTX, OFF(arg), RDX);
  emit_epilogue_regs();
  /* the entry for calls from other native code (see emit_call): rax = the closure, its frame already pushed (ctx->fr, ctx->fp, rbx, r12
     are set), execution at pc 0 */
  int L_CALLENTRY = new_label(), L_CALLBAIL = new_label();
  bind(L_CALLENTRY);
  ld(RCX, RAX, 6); ld(RCX, RCX, -2 + 8 * (1 + C_CONSTS)); lea(KON, RCX, 6);
  mov_ri(RCX, (uint64_t)bound * 8); alu_rr(A_ADD, RCX, VSP); alu_rm(A_CMP, RCX, CTX, OFF(splim)); jcc(CC_A, L_CALLBAIL);
  jmp(0);
  bind(L_CALLBAIL); exit_seq(JIT_EXIT_BAIL, 0, 0);
  /* the instructions.  Every jump target is reached with nothing pending: the code falling into it flushes first. */
  npend = 0;
  for (int pc = 0; pc < n; ) {
    int op = ip[pc], len = 1 + vm_op_nargs(op);
    if (targets[pc]) flush();
    bind(pc);
    { int q = pc + len;
      reg_result_ok = q < n && !targets[q] && depths[q] >= 0 && lazy_op(ip[q]); }
    istub0 = nstubs;
    pc += len + emit_instruction(ip, pc, op, pc + len);
  }
  flush();
  npend = 0; reg_result_ok = 0;                                  /* (slow paths never leave results pending) */
  /* out-of-line slow paths */
  for (int i = 0; i < nstubs; i++) {                             /* (the emitters may add stubs: nstubs grows) */
    Stub st = stubs[i];
    bind(st.label);
    if (st.kind == STUB_STEP) {
      flush_list(st.mat, st.nmat); step_call(st.pc, st.next);
      if (st.regres) pop_reg(RES);                                /* the fast path left its result in rbp */
      jmp(st.cont);
    }
    else if (st.kind == STUB_BAILSTEP) { flush_list(st.mat, st.nmat); step_call(st.pc, st.next); exit_seq(JIT_EXIT_BAIL, st.next, 0); }
    else if (st.kind == STUB_BAIL) { flush_list(st.mat, st.nmat); exit_seq(JIT_EXIT_BAIL, st.pc, 0); }
    else if (st.kind == STUB_ALLOC) { call_abs((const void *)make_flonum); jmp(st.cont); }
    else if (st.kind == STUB_TEST) { pop_reg(RAX); alu_rr(A_CMP, RAX, NILR); jcc(st.op ? CC_E : CC_NE, st.pc); jmp(st.cont); }
    else emit_floarith_stub(&st);
    npend = 0;
  }
  /* the table of entry points: 32-bit byte offsets from the start of the blob */
  bind(L_TABLE);
  int table_at = cn;
  for (int i = 0; i < n; i++) D32(0);
  /* resolve the labels */
  for (int i = 0; i < nfx; i++) {
    if (lpos[fxs[i].label] < 0) return NULL;
    int rel = lpos[fxs[i].label] - (fxs[i].at + 4);
    memcpy(cb + fxs[i].at, &rel, 4);
  }
  /* Native code is entered only at jump targets (function entry, loop heads, the points a call returns to): only there is nothing
     pending.  Any other instruction start goes to the interpreter, which runs from there (L_BAILSTACK); other words are a trap. */
  for (int pc = 0; pc < n; pc++) { uint32_t o = (uint32_t)lpos[L_TRAP]; memcpy(cb + table_at + pc * 4, &o, 4); }
  for (int pc = 0, k; pc < n; pc += k) {
    k = 1 + vm_op_nargs(ip[pc]);
    uint32_t o = (uint32_t)(targets[pc] ? lpos[pc] : lpos[L_BAILSTACK]);
    memcpy(cb + table_at + pc * 4, &o, 4);
  }
  /* copy it into executable memory */
  size_t bytes = (size_t)cn;
  if (arena_top + bytes + 16 > arena + ARENA_SIZE) return NULL;
  uint8_t *dst = (uint8_t *)(((uintptr_t)arena_top + 15) & ~(uintptr_t)15);
  jit_write_begin();
  memcpy(dst, cb, bytes);
  jit_write_end(dst, bytes);
  arena_top = dst + bytes;
  if (jit_ncodes == jit_capacity) { jit_capacity = jit_capacity ? jit_capacity * 2 : 256; jit_codes = realloc(jit_codes, (size_t)jit_capacity * sizeof(JitCode)); if (!jit_codes) abort(); }
  jit_codes[jit_ncodes].entry = (int (*)(JitCtx *))dst;
  jit_codes[jit_ncodes].start = dst;
  jit_codes[jit_ncodes].table = (uint32_t *)(dst + (size_t)table_at);
  jit_codes[jit_ncodes].call_entry = dst + (size_t)lpos[L_CALLENTRY];
  jit_codes[jit_ncodes].size = bytes;
  jit_ncodes++;
  SLOT(code, C_JIT) = FIX(((SObj)jit_epoch << 24) | jit_ncodes);
  if (jit_verbose) fprintf(stderr, "; jit: %s: %d words -> %zu bytes\n", SLOT(code, C_NAME) == NIL ? "(anonymous)" : "code", n, bytes);
  if (jit_dump) {
    char path[128]; snprintf(path, sizeof path, "/tmp/jitdump-%d.bin", jit_ncodes);
    FILE *f = fopen(path, "wb"); if (f) { fwrite(cb, 1, (size_t)cn, f); fclose(f); }
  }
  return &jit_codes[jit_ncodes - 1];
}

#ifdef NG_X64_EMU
#include "x64emu.inc"
#endif
