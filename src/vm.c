/* vm.c -- the bytecode virtual machine.
 *
 * A stack machine over the shared value stack.  VM-to-VM calls and returns
 * do not recurse in C; only calls into primitives or stage-0 evaluator
 * closures do.  GC runs only at CALL/TAILCALL safe points, and all VM state
 * lives in rooted memory (vstack, vframes), so the interpreter loop reloads
 * its cached pointers (RELOAD) after anything that may collect.
 *
 * Instruction encoding: an int32 array (stored in a raw string object).
 * See docs/design/vm.md for the instruction set.
 */
#include <math.h>
#include "neogenera.h"

static void vm_enter(int n) {
  STACK_CHECK();
  Obj fn = vstack[vsp - n - 1];
  Obj code = SLOT(fn, 0);
  int nreq = (int)UNFIX(SLOT(code, C_NREQ)), nopt = (int)UNFIX(SLOT(code, C_NOPT));
  int rest = SLOT(code, C_REST) != NIL;
  int fixed = nreq + nopt;
  int base = vsp - n;
  if (n < nreq || (!rest && n > fixed))
    lisp_error("Wrong number of arguments to %s: got %d (takes %d to %s)",
               STR_C(print_to_string(SLOT(code, C_NAME), 1, 0)), n, nreq,
               rest ? "any number" : STR_C(print_to_string(FIX(fixed), 0, 0)));
  if (vfp >= ng_vfp_limit || vsp > ng_vsp_limit) ng_vm_overflow();
  if (n >= fixed) {
    if (rest) {
      Obj l = NIL;
      for (int i = vsp - 1; i >= base + fixed; i--) l = cons(vstack[i], l);
      vsp = base + fixed;
      PUSH(l);
    }
  } else {
    while (n < fixed) { PUSH(UNSUPPLIED); n++; }
    if (rest) PUSH(NIL);
  }
  vframes[vfp].closure = fn;
  vframes[vfp].pc = 0;
  vframes[vfp].base = base;
  vframes[vfp].spsp = spsp;
  vfp++;
}

/* Call the Lisp function NAME (in CL) on the top N stack values, which stay where they are; the result is returned.
   The slow path of the toolkit instructions (WRAP, CAREF ...). */
static Obj slow_call(const char *name, int n) {
  Obj fn = SYM_FUNC(intern(name, PKG_CL));
  PUSH(fn);
  for (int k = 0; k < n; k++) { Obj x = vstack[vsp - n - 1]; PUSH(x); }
  return apply_stack(n);
}

/* the Lisp function that wraps an integer to the C type K (slow path of OP_WRAP) */
static Obj wrap_fn(int k) {
  static const char *const names[] = { "%CR-S8", "%CR-U8", "%CR-S16", "%CR-U16", "%CR-S32", "%CR-U32", "%CR-S64", "%CR-U64" };
  return SYM_FUNC(intern(names[k], PKG_CL));
}

/* ---- quickening: fused instruction sequences ----
   Each code object carries a second instruction array, C_QINSTRS, of the same length as C_INSTRS.  vm_quicken replaces
   the first word of some sequences by one of the internal opcodes below; the words that follow stay as they were, so
   the fused instruction reads its operands from where the originals were and advances PC past the whole sequence.
   Because nothing moves, jump targets and the pcs saved in frames are the same in both arrays, and a jump into the
   middle of a sequence simply runs the original instructions.  The compare-and-jump forms are for JNIL only. */
#define CMPKINDS(X) \
  X(LT, OP_LT, <, 0) X(GT, OP_GT, >, 0) X(LE, OP_LE, <=, 0) X(GE, OP_GE, >=, 0) X(NUMEQ, OP_NUMEQ, ==, 0) \
  X(LTFX, OP_LTFX, <, 1) X(GTFX, OP_GTFX, >, 1) X(LEFX, OP_LEFX, <=, 1) X(GEFX, OP_GEFX, >=, 1) X(NUMEQFX, OP_NUMEQFX, ==, 1) \
  X(LTFL, OP_LTFL, <, 2) X(GTFL, OP_GTFL, >, 2) X(LEFL, OP_LEFL, <=, 2) X(GEFL, OP_GEFL, >=, 2) X(NUMEQFL, OP_NUMEQFL, ==, 2)
enum {
  QLREF2 = OP_COUNT,                                    /* LREF a  LREF b */
  QLREFC,                                               /* LREF a  CONST k */
  QLREFRET,                                             /* LREF a  RET */
  QLK_ADD, QLK_SUB, QLK_ADDFX, QLK_SUBFX,               /* LREF a  CONST k  ADD|SUB|ADDFX|SUBFX */
  QLREF3,                                               /* LREF a  LREF b  LREF c */
  QFRD,                                                 /* LREF a  CONST k  SVREF  CHKUNDEF c: read a storage-vector cell and check it */
  QADDK, QSUBK, QADDFXK, QSUBFXK,                       /* CONST k  ADD|SUB|ADDFX|SUBFX */
  QLLADD, QLLSUB, QLLMUL,                               /* LREF a  LREF b  ADD|SUB|MUL */
  QSVSETPOP,                                            /* SVSET  POP: an array store whose value is not used */
  QSTK,                                                 /* LREF a  CONST k  LREF b  SVSET  POP: a[k] = b (a storage-vector cell) */
  QGSETC,                                               /* CONST k  DUP  GSET s  POP: a global assigned a constant (line tracking) */
  QLREFCHK,                                             /* LREF a  CHKUNDEF c */
  QSETLOC,                                              /* DUP  LSET a  POP: an assignment whose value is not used */
  QCONSTPOP,                                            /* CONST k  POP: nothing */
  QSLIDE_POP, QSLIDE2, QSLIDE3,                         /* SLIDE a  POP | SLIDE a  SLIDE b | SLIDE a  SLIDE b  SLIDE c */
  Q_CMP0,
#define X(name, bop, op, kind) QJ_##name, QJLC_##name, QJLL_##name,
  CMPKINDS(X)                                           /* CMP JNIL | LREF CONST CMP JNIL | LREF LREF CMP JNIL */
#undef X
  Q_COUNT
};
#define SLOW_LT(a, b) (num_cmp(a, b) < 0)
#define SLOW_GT(a, b) (num_cmp(a, b) > 0)
#define SLOW_LE(a, b) (num_cmp(a, b) <= 0)
#define SLOW_GE(a, b) (num_cmp(a, b) >= 0)
#define SLOW_NUMEQ(a, b) num_equal(a, b)
#define CT_0(name, op, a, b) ((FIXP(a) && FIXP(b)) ? ((SObj)(a) op (SObj)(b)) : \
    (FLONUMP(a) && FLONUMP(b) && flonum_value_i(a) == flonum_value_i(a) && flonum_value_i(b) == flonum_value_i(b)) ? \
      (flonum_value_i(a) op flonum_value_i(b)) : (OUT(), SLOW_##name(a, b)))
#define CT_1(name, op, a, b) ((SObj)(a) op (SObj)(b))
#define CT_2(name, op, a, b) (flonum_value_i(a) op flonum_value_i(b))
#define CT(kind, name, op, a, b) CT_##kind(name, op, a, b)

/* The interpreter loop keeps the value-stack pointer (SP), the stack base (STK) and the stack limit in locals: the
   compiler cannot keep the globals VSP/VSTACK in registers, because every store through a pointer might alias them
   (the build uses -fno-strict-aliasing).  Inside this function VSP and VSTACK name the locals.  The rules:
     OUT()   before anything that may read the value stack, signal an error, collect garbage or run Lisp: stores SP
             in the global VSP;
     RELOAD() after such a call (and after a process switch): reloads SP, STK and the frame state from the globals.
   RELOAD_FRAME() reloads only the frame state (code, constants, base, pc); the VM's own call and return use it. */
static inline void vm_store_vsp(int v) { vsp = v; }
static inline int vm_load_vsp(void) { return vsp; }
static inline Obj *vm_load_vstack(void) { return vstack; }
static inline int vm_load_splim(void) { return vstack_size - 8; }
static void vm_exhausted(int sp) { vsp = sp; lisp_error("value stack exhausted"); }

#define vsp sp
#define vstack stk
#undef PUSH
#define PUSH(x) do { if (sp >= splim) vm_exhausted(sp); stk[sp++] = (x); } while (0)
#define OUT() vm_store_vsp(sp)

static Obj vm_execute(int stop_vfp) {
  VFrame *fr;
  Obj closure, code, *consts, *stk;
  int32_t *ip;
  int base, pc, sp, splim;
  Obj r;
  JitCode *jcode = NULL;
  JitCtx jc;

#define RELOAD_FRAME() do { \
    fr = &vframes[vfp - 1]; closure = fr->closure; code = SLOT(closure, 0); \
    ip = (int32_t *)NSTR_DATA(SLOT(code, C_QINSTRS)); consts = &SLOT(SLOT(code, C_CONSTS), 0); \
    base = fr->base; pc = fr->pc; } while (0)
#define RELOAD() do { sp = vm_load_vsp(); stk = vm_load_vstack(); splim = vm_load_splim(); RELOAD_FRAME(); } while (0)
/* native code: when the frame's code has been compiled (or has just become hot), run it from PC instead of interpreting */
#define JIT_RESUME() do { if (__builtin_expect(jit_enabled, 0)) { jcode = jit_fast(code); if (jcode) goto run_jit; } } while (0)
/* a call to a closure that takes exactly N required arguments: push its frame inline (anything else: VM_ENTER) */
#define ENTER_CLOSURE(fnv, n) do { \
    Obj fn_ = (fnv), code_ = SLOT(fn_, 0); \
    if ((n) == UNFIX(SLOT(code_, C_NREQ)) && SLOT(code_, C_NOPT) == FIX(0) && SLOT(code_, C_REST) == NIL \
        && vfp < ng_vfp_limit && sp <= ng_vsp_limit) { \
      VFrame *nf_ = &vframes[vfp++]; nf_->closure = fn_; nf_->pc = 0; nf_->base = sp - (n); nf_->spsp = spsp; \
      RELOAD_FRAME(); JIT_RESUME(); \
    } else { OUT(); vm_enter(n); RELOAD(); JIT_RESUME(); } } while (0)
/* the GC safe point at a call: the profiler, the collector and the process scheduler */
#define SAFEPOINT() do { \
    fr->pc = pc; \
    if (__builtin_expect(prof_pending || gc_pending || ng_attention, 0)) { \
      if (prof_pending) { OUT(); prof_record(); } \
      if (gc_pending && !gc_inhibit) { OUT(); gc(); RELOAD(); } \
      if (ng_attention && !gc_inhibit) { OUT(); proc_attention(); RELOAD(); } } } while (0)

  RELOAD();
  JIT_RESUME();
  for (;;) {
    switch (ip[pc++]) {
#include "vm_dataops.h"
    case OP_JMP: {
      int t = ip[pc], back = t < pc;
      if (back && (prof_pending || gc_pending || ng_attention)) {
        fr->pc = pc;
        if (prof_pending) { OUT(); prof_record(); }
        /* a loop with no calls must still reach a collection point: inline instructions allocate (flonums) */
        if (gc_pending && !gc_inhibit) { OUT(); gc(); RELOAD(); }
        if (ng_attention && !gc_inhibit) { OUT(); proc_attention(); RELOAD(); }
      }
      pc = t;
      if (back) JIT_RESUME();                       /* a hot loop moves into native code here */
      break;
    }
    case OP_JNIL: { int t = ip[pc++]; if (vstack[--vsp] == NIL) pc = t; break; }
    case OP_JNNIL: { int t = ip[pc++]; if (vstack[--vsp] != NIL) pc = t; break; }
    case OP_CALL: {
      int n = ip[pc++];
      SAFEPOINT();
      Obj fn = vstack[vsp - n - 1];
      if (IS_TYPE(fn, T_CLOSURE)) { ENTER_CLOSURE(fn, n); break; }
      OUT();
      r = apply_stack(n);
      RELOAD();
      PUSH(r);
      JIT_RESUME();
      break;
    }
    case OP_TAILCALL: {
      int n = ip[pc++];
      SAFEPOINT();
      Obj fn = vstack[vsp - n - 1];
      if (IS_TYPE(fn, T_CLOSURE)) {
        int dst = base - 1;
        memmove(&vstack[dst], &vstack[vsp - n - 1], (size_t)(n + 1) * sizeof(Obj));
        vsp = dst + n + 1;
        vfp--;
        ENTER_CLOSURE(fn, n);
        break;
      }
      OUT();
      r = apply_stack(n);
      RELOAD();
      goto do_return;                   /* preserves multiple values */
    }
    case OP_RET:
      r = vstack[--vsp];
      mv_count = 1;
    do_return:
      vsp = base - 1;
      vfp--;
      if (vfp == stop_vfp) { OUT(); return r; }
      PUSH(r);
      RELOAD_FRAME();
      JIT_RESUME();
      break;
    case OP_RETV:                       /* return, keeping the multiple values left by the preceding call */
      r = vstack[--vsp];
      goto do_return;
    case QLREF2: { int a = ip[pc], b = ip[pc + 2]; pc += 3; PUSH(stk[base + a]); PUSH(stk[base + b]); break; }
    case QLREFC: { int a = ip[pc], k = ip[pc + 2]; pc += 3; PUSH(stk[base + a]); PUSH(consts[k]); break; }
    case QLREF3: { int a = ip[pc], b = ip[pc + 2], c = ip[pc + 4]; pc += 5;
      PUSH(stk[base + a]); PUSH(stk[base + b]); PUSH(stk[base + c]); break; }
    case QFRD: {
      Obj nv = stk[base + ip[pc]], kk = consts[ip[pc + 2]], c = consts[ip[pc + 5]], v;
      pc += 6;
      if (VECTORP(nv) && (uint64_t)UNFIX(kk) < OBJ_NWORDS(nv)) v = SLOT(nv, UNFIX(kk));
      else { fr->pc = pc; OUT(); v = ng_aref2(nv, kk); }
      PUSH(v);
      if (v == CAR(c)) {
        fr->pc = pc; OUT();
        { Obj fn = SYM_FUNC(CAR(CDR(c))), arg = CDR(CDR(c)); PUSH(fn); PUSH(arg); }
        OUT();
        r = apply_stack(1);
        RELOAD();
        vstack[vsp - 1] = r;
      }
      break;
    }
    case QADDK: {
      Obj a = stk[sp - 1], kk = consts[ip[pc]], res; pc += 2;
      if (FIXP(a) && FIXP(kk) && !__builtin_add_overflow((SObj)a, (SObj)kk, (SObj *)&res)) stk[sp - 1] = res;
      else if (FLONUMP(a) && FLONUMP(kk)) { OUT(); stk[sp - 1] = make_flonum_fast(flonum_value_i(a) + flonum_value_i(kk)); }
      else { OUT(); stk[sp - 1] = num_add(a, kk); }
      break;
    }
    case QSUBK: {
      Obj a = stk[sp - 1], kk = consts[ip[pc]], res; pc += 2;
      if (FIXP(a) && FIXP(kk) && !__builtin_sub_overflow((SObj)a, (SObj)kk, (SObj *)&res)) stk[sp - 1] = res;
      else if (FLONUMP(a) && FLONUMP(kk)) { OUT(); stk[sp - 1] = make_flonum_fast(flonum_value_i(a) - flonum_value_i(kk)); }
      else { OUT(); stk[sp - 1] = num_sub(a, kk); }
      break;
    }
    case QADDFXK: { Obj kk = consts[ip[pc]]; pc += 2; stk[sp - 1] = (Obj)((uint64_t)stk[sp - 1] + (uint64_t)kk); break; }
    case QSUBFXK: { Obj kk = consts[ip[pc]]; pc += 2; stk[sp - 1] = (Obj)((uint64_t)stk[sp - 1] - (uint64_t)kk); break; }
    case QLLADD: {
      Obj a = stk[base + ip[pc]], b = stk[base + ip[pc + 2]], res; pc += 4;
      if (FIXP(a) && FIXP(b) && !__builtin_add_overflow((SObj)a, (SObj)b, (SObj *)&res)) { PUSH(res); }
      else if (FLONUMP(a) && FLONUMP(b)) { OUT(); res = make_flonum_fast(flonum_value_i(a) + flonum_value_i(b)); PUSH(res); }
      else { OUT(); res = num_add(a, b); PUSH(res); }
      break;
    }
    case QLLSUB: {
      Obj a = stk[base + ip[pc]], b = stk[base + ip[pc + 2]], res; pc += 4;
      if (FIXP(a) && FIXP(b) && !__builtin_sub_overflow((SObj)a, (SObj)b, (SObj *)&res)) { PUSH(res); }
      else if (FLONUMP(a) && FLONUMP(b)) { OUT(); res = make_flonum_fast(flonum_value_i(a) - flonum_value_i(b)); PUSH(res); }
      else { OUT(); res = num_sub(a, b); PUSH(res); }
      break;
    }
    case QLLMUL: {
      Obj a = stk[base + ip[pc]], b = stk[base + ip[pc + 2]], res; SObj pr; pc += 4;
      if (FIXP(a) && FIXP(b) && !__builtin_mul_overflow(UNFIX(a), UNFIX(b), &pr) && FIX_FITS(pr)) { PUSH(FIX(pr)); }
      else if (FLONUMP(a) && FLONUMP(b)) { OUT(); res = make_flonum_fast(flonum_value_i(a) * flonum_value_i(b)); PUSH(res); }
      else { OUT(); res = num_mul(a, b); PUSH(res); }
      break;
    }
    case QSVSETPOP: {
      Obj x = stk[sp - 1], i = stk[sp - 2], v = stk[sp - 3];
      if (VECTORP(v) && FIXP(i) && (uint64_t)UNFIX(i) < OBJ_NWORDS(v)) { SLOT(v, UNFIX(i)) = x; WB(v, x); }
      else { OUT(); ng_aset3(v, i, x); }
      sp -= 3; pc += 1;
      break;
    }
    case QSTK: {
      Obj v = stk[base + ip[pc]], i = consts[ip[pc + 2]], x = stk[base + ip[pc + 4]];
      pc += 7;
      if (VECTORP(v) && (uint64_t)UNFIX(i) < OBJ_NWORDS(v)) { SLOT(v, UNFIX(i)) = x; WB(v, x); }
      else { fr->pc = pc; OUT(); ng_aset3(v, i, x); }
      break;
    }
    case QGSETC: {
      Obj v = consts[ip[pc]], sym = consts[ip[pc + 3]];
      pc += 5;
      if (UNFIX(SYM_FLAGS(sym)) & SF_CONSTANT) { OUT(); lisp_error("Cannot assign to the constant %s", STR_C(SYM_NAME(sym))); }
      SYM_VALUE(sym) = v; WB(sym, v);
      break;
    }
    case QLREFCHK: {
      Obj v = stk[base + ip[pc]], c = consts[ip[pc + 2]];
      pc += 3;
      PUSH(v);
      if (v == CAR(c)) {
        fr->pc = pc; OUT();
        { Obj fn = SYM_FUNC(CAR(CDR(c))), arg = CDR(CDR(c)); PUSH(fn); PUSH(arg); }
        OUT();
        r = apply_stack(1);
        RELOAD();
        vstack[vsp - 1] = r;
      }
      break;
    }
    case QSETLOC: { stk[base + ip[pc + 1]] = stk[sp - 1]; sp--; pc += 3; break; }
    case QCONSTPOP: pc += 2; break;
    case QSLIDE_POP: sp -= ip[pc] + 1; pc += 2; break;
    case QSLIDE2: { Obj top = stk[sp - 1]; sp -= ip[pc] + ip[pc + 2]; stk[sp - 1] = top; pc += 3; break; }
    case QSLIDE3: { Obj top = stk[sp - 1]; sp -= ip[pc] + ip[pc + 2] + ip[pc + 4]; stk[sp - 1] = top; pc += 5; break; }
    case QLREFRET: r = stk[base + ip[pc]]; mv_count = 1; goto do_return;
    case QLK_ADD: {
      Obj x = stk[base + ip[pc]], kk = consts[ip[pc + 2]], res; pc += 4;
      if (FIXP(x) && FIXP(kk) && !__builtin_add_overflow((SObj)x, (SObj)kk, (SObj *)&res)) { PUSH(res); }
      else { OUT(); res = num_add(x, kk); PUSH(res); }
      break;
    }
    case QLK_SUB: {
      Obj x = stk[base + ip[pc]], kk = consts[ip[pc + 2]], res; pc += 4;
      if (FIXP(x) && FIXP(kk) && !__builtin_sub_overflow((SObj)x, (SObj)kk, (SObj *)&res)) { PUSH(res); }
      else { OUT(); res = num_sub(x, kk); PUSH(res); }
      break;
    }
    case QLK_ADDFX: { Obj x = stk[base + ip[pc]], kk = consts[ip[pc + 2]]; pc += 4; PUSH((Obj)((uint64_t)x + (uint64_t)kk)); break; }
    case QLK_SUBFX: { Obj x = stk[base + ip[pc]], kk = consts[ip[pc + 2]]; pc += 4; PUSH((Obj)((uint64_t)x - (uint64_t)kk)); break; }
#define X(name, bop, op, kind) \
    case QJ_##name: { Obj b = stk[--sp]; Obj a = stk[--sp]; int t = ip[pc + 1]; \
      if (!CT(kind, name, op, a, b)) pc = t; else pc += 2; break; } \
    case QJLC_##name: { Obj a = stk[base + ip[pc]], b = consts[ip[pc + 2]]; int t = ip[pc + 5]; \
      if (!CT(kind, name, op, a, b)) pc = t; else pc += 6; break; } \
    case QJLL_##name: { Obj a = stk[base + ip[pc]], b = stk[base + ip[pc + 2]]; int t = ip[pc + 5]; \
      if (!CT(kind, name, op, a, b)) pc = t; else pc += 6; break; }
    CMPKINDS(X)
#undef X
    default:
      OUT(); lisp_error("VM: bad opcode %d", ip[pc - 1]);
    }
    continue;
  run_jit: {                                       /* run the frame's native code from PC (see jit.c) */
      jc.sp = stk + sp; jc.fp = stk + base; jc.consts = consts; jc.stk = stk; jc.splim = stk + splim;
      jc.ip = (int32_t *)NSTR_DATA(SLOT(code, C_INSTRS)); jc.fr = fr; jc.closure = closure; jc.nil = NIL; jc.tt = TT; jc.pc = pc;
      jc.stop_vfp = stop_vfp;
      JIT_RUN(jcode, &jc);
      sp = (int)(jc.sp - stk); pc = jc.pc;
      if (jc.reason == JIT_EXIT_RETURN) { OUT(); return jc.retval; }    /* the run's outermost frame returned */
      /* native code pushes and pops VM frames itself, and a helper it called may have run Lisp and collected garbage (the code
         object may have moved): re-derive everything from the frame stack */
      fr = &vframes[vfp - 1]; closure = fr->closure; code = SLOT(closure, 0); base = fr->base;
      ip = (int32_t *)NSTR_DATA(SLOT(code, C_QINSTRS)); consts = &SLOT(SLOT(code, C_CONSTS), 0);
      if (jc.reason == JIT_EXIT_RESUME) { JIT_RESUME(); }               /* a frame returned into one that is not compiled: continue it */
      if (jc.reason == JIT_EXIT_SAFEPOINT) {       /* a backward jump with a collection, interrupt or sample pending: as OP_JMP does */
        fr->pc = pc;
        if (prof_pending) { OUT(); prof_record(); }
        if (gc_pending && !gc_inhibit) { OUT(); gc(); RELOAD(); }
        if (ng_attention && !gc_inhibit) { OUT(); proc_attention(); RELOAD(); }
        JIT_RESUME();
      }
      /* JIT_EXIT_BAIL: the interpreter executes the instruction at PC */
    }
  }
}

/* One data instruction executed on behalf of native code: the same handlers as the interpreter loop (vm_dataops.h), working on
   the stack in memory.  Returns the new stack pointer.  Errors unwind with longjmp as everywhere else. */
#undef RELOAD
#define RELOAD() do { sp = vm_load_vsp(); stk = vm_load_vstack(); splim = vm_load_splim(); } while (0)
unsigned long long jit_step_counts[OP_COUNT];       /* how often native code used the interpreter's handler, by opcode (NG_JIT_STATS) */
Obj *vm_step(Obj *spp, JitCtx *ctx, int pc0) {
  jit_step_counts[NSTR_DATA(SLOT(SLOT(ctx->fr->closure, 0), C_INSTRS)) ? ((int32_t *)NSTR_DATA(SLOT(SLOT(ctx->fr->closure, 0), C_INSTRS)))[pc0] : 0]++;
  Obj *stk = ctx->stk, r = NIL;
  VFrame *fr = ctx->fr;
  Obj closure = fr->closure;                       /* not the context's copies: a collection since native code started may have moved them */
  Obj code = SLOT(closure, 0);
  Obj *consts = &SLOT(SLOT(code, C_CONSTS), 0);
  int32_t *ip = (int32_t *)NSTR_DATA(SLOT(code, C_INSTRS));
  int sp = (int)(spp - stk), base = (int)(ctx->fp - stk), splim = vm_load_splim(), pc = pc0;
  (void)r; (void)fr; (void)base; (void)closure; (void)consts; (void)code;
  switch (ip[pc++]) {
#include "vm_dataops.h"
  default:
    OUT(); lisp_error("JIT: no single-step for opcode %d", ip[pc - 1]);
  }
  return stk + sp;
}

#undef vsp
#undef vstack
#undef PUSH
#define PUSH(x) do { if (vsp >= vstack_size - 8) lisp_error("value stack exhausted"); vstack[vsp++] = (x); } while (0)
#undef OUT
#undef RELOAD
#undef RELOAD_FRAME
#undef ENTER_CLOSURE
#undef SAFEPOINT
#undef JIT_RESUME
#undef CT

/* ---- returning from and restarting frames (the debugger) ----
   Every nested VM run has an F_VMENTRY frame.  Frames within one run are flat (no C between them), so to return
   from frame K, or to run it again, the stack is unwound -- UNWIND-PROTECT cleanups run, special bindings are
   undone -- to the run that holds K, which then resumes: in K's caller with the given values, or at the start of
   K with its arguments as they are now. */
static SObj need_fix(Obj o) { if (!FIXP(o)) type_error("FIXNUM", o); return UNFIX(o); }
static Obj frame_resume_values;
static int frame_resume_kind, frame_resume_k;      /* 1: return, 2: restart */

static int frame_nparams(int k) {
  Obj code = SLOT(vframes[k].closure, 0);
  return (int)UNFIX(SLOT(code, C_NREQ)) + (int)UNFIX(SLOT(code, C_NOPT)) + (SLOT(code, C_REST) != NIL ? 1 : 0);
}

static const int op_nargs[OP_COUNT] = {
  [OP_CONST] = 1, [OP_LREF] = 1, [OP_LSET] = 1, [OP_FREF] = 1, [OP_GREF] = 1, [OP_GSET] = 1, [OP_GFUN] = 1,
  [OP_JMP] = 1, [OP_JNIL] = 1, [OP_JNNIL] = 1, [OP_CALL] = 1, [OP_TAILCALL] = 1, [OP_CLOSURE] = 2,
  [OP_BIND] = 1, [OP_UNBIND] = 1, [OP_SLIDE] = 1, [OP_ASHFX] = 1, [OP_CHKTYPE] = 1, [OP_CHKRANGE] = 1,
  [OP_WRAP] = 1, [OP_CHKUNDEF] = 1, [OP_IXCHK] = 1, [OP_BINDFL] = 1
};

int vm_op_nargs(int op) { return op < 0 || op >= OP_COUNT ? -1 : op_nargs[op]; }

/* the length in words of the instruction with opcode OP (huge for a bad opcode, so that sequence matching stops) */
static size_t ilen(int op) { return op >= 0 && op < OP_COUNT ? 1 + (size_t)op_nargs[op] : (size_t)1 << 30; }

/* index (in CMPKINDS order) of a comparison opcode, or -1 */
static int cmp_index(int op) {
  switch (op) {
#define X(name, bop, o, kind) case bop: return (int)(QJ_##name - Q_CMP0 - 1) / 3;
  CMPKINDS(X)
#undef X
  default: return -1;
  }
}

/* Build the quickened copy of the instructions of the new code object CODE (see the comment on QLREF2). */
void vm_quicken(Obj code) {
  Obj instrs = SLOT(code, C_INSTRS);
  size_t nbytes = NSTR_LEN(instrs), n = nbytes / 4;
  Obj q = make_string(NULL, nbytes);
  const int32_t *ip = (const int32_t *)NSTR_DATA(instrs);
  int32_t *qp = (int32_t *)NSTR_DATA(q);
  memcpy(qp, ip, nbytes);
  for (size_t p = 0; p < n; p += ilen(ip[p])) {
    int op = ip[p], fused = 0, ci;
    size_t p2 = p + ilen(op);
    if (p2 >= n) break;
    if (op == OP_LREF) {
      int op2 = ip[p2];
      size_t p3 = p2 + ilen(op2);
      if (op2 == OP_RET) fused = QLREFRET;
      else if (op2 == OP_CHKUNDEF) fused = QLREFCHK;
      else if ((op2 == OP_CONST || op2 == OP_LREF) && p3 < n) {
        int op3 = ip[p3];
        size_t p4 = p3 + ilen(op3);
        Obj cv = SLOT(code, C_CONSTS);
        if (op2 == OP_CONST && op3 == OP_LREF && p4 + 1 < n && ip[p4] == OP_SVSET && ip[p4 + 1] == OP_POP && VECTORP(cv) &&
            ip[p2 + 1] >= 0 && (size_t)ip[p2 + 1] < OBJ_NWORDS(cv) && FIXP(SLOT(cv, ip[p2 + 1])) && UNFIX(SLOT(cv, ip[p2 + 1])) >= 0)
          fused = QSTK;
        else if (op2 == OP_CONST && op3 == OP_SVREF && p4 + 1 < n && ip[p4] == OP_CHKUNDEF && VECTORP(cv) &&
            ip[p2 + 1] >= 0 && (size_t)ip[p2 + 1] < OBJ_NWORDS(cv) && FIXP(SLOT(cv, ip[p2 + 1])) && UNFIX(SLOT(cv, ip[p2 + 1])) >= 0)
          fused = QFRD;
        else if (op2 == OP_LREF && (op3 == OP_ADD || op3 == OP_SUB || op3 == OP_MUL))
          fused = op3 == OP_ADD ? QLLADD : op3 == OP_SUB ? QLLSUB : QLLMUL;
        else if ((ci = cmp_index(op3)) >= 0 && p4 < n && ip[p4] == OP_JNIL) fused = Q_CMP0 + 1 + 3 * ci + (op2 == OP_CONST ? 1 : 2);
        else if (op2 == OP_CONST && op3 == OP_ADD) fused = QLK_ADD;
        else if (op2 == OP_CONST && op3 == OP_SUB) fused = QLK_SUB;
        else if (op2 == OP_CONST && op3 == OP_ADDFX) fused = QLK_ADDFX;
        else if (op2 == OP_CONST && op3 == OP_SUBFX) fused = QLK_SUBFX;
        else if (op2 == OP_LREF && op3 == OP_LREF) fused = QLREF3;
        else fused = op2 == OP_CONST ? QLREFC : QLREF2;
      }
    } else if ((ci = cmp_index(op)) >= 0 && ip[p2] == OP_JNIL) {
      fused = Q_CMP0 + 1 + 3 * ci;
    } else if (op == OP_DUP && ip[p2] == OP_LSET && p2 + 2 < n && ip[p2 + 2] == OP_POP) {
      fused = QSETLOC;
    } else if (op == OP_CONST && ip[p2] == OP_DUP && p2 + 3 < n && ip[p2 + 1] == OP_GSET && ip[p2 + 3] == OP_POP) {
      fused = QGSETC;
    } else if (op == OP_SVSET && ip[p2] == OP_POP) {
      fused = QSVSETPOP;
    } else if (op == OP_CONST && (ip[p2] == OP_ADD || ip[p2] == OP_SUB || ip[p2] == OP_ADDFX || ip[p2] == OP_SUBFX)) {
      fused = ip[p2] == OP_ADD ? QADDK : ip[p2] == OP_SUB ? QSUBK : ip[p2] == OP_ADDFX ? QADDFXK : QSUBFXK;
    } else if (op == OP_CONST && ip[p2] == OP_POP) {
      fused = QCONSTPOP;
    } else if (op == OP_SLIDE) {
      size_t p3 = p2 + ilen(ip[p2]);
      if (ip[p2] == OP_POP) fused = QSLIDE_POP;
      else if (ip[p2] == OP_SLIDE && p3 < n && ip[p3] == OP_SLIDE) fused = QSLIDE3;
      else if (ip[p2] == OP_SLIDE) fused = QSLIDE2;
    }
    if (fused) qp[p] = fused;
  }
  SLOT(code, C_QINSTRS) = q;
  SLOT(code, C_JITCNT) = FIX(0);
  SLOT(code, C_JIT) = FIX(0);
}

/* Check an instruction stream that came from outside (a fasl file) so that the interpreter loop cannot run off its
   code or index its constants out of range.  It does not check stack depth or local slots: a fasl file is code, and
   loading one is as trusted as loading source (docs/SECURITY.md). */
const char *vm_validate_code(const int32_t *ip, size_t n, size_t nconsts) {
  if (n == 0) return "empty code";
  unsigned char *start = calloc(n + 1, 1);
  if (!start) return "out of memory";
  const char *err = NULL;
  size_t pc = 0;
  while (pc < n) {
    int na = vm_op_nargs(ip[pc]);
    if (na < 0) { err = "bad opcode"; break; }
    if (pc + 1 + (size_t)na > n) { err = "truncated instruction"; break; }
    start[pc] = 1;
    switch (ip[pc]) {
    case OP_CONST: case OP_GREF: case OP_GSET: case OP_GFUN: case OP_BIND: case OP_CHKRANGE: case OP_CHKUNDEF: case OP_IXCHK: case OP_BINDFL:
      if (ip[pc + 1] < 0 || (size_t)ip[pc + 1] >= nconsts) err = "constant index out of range";
      break;
    case OP_WRAP:
      if (ip[pc + 1] < 0 || ip[pc + 1] > 7) err = "bad wrap kind";
      break;
    case OP_CLOSURE:
      if (ip[pc + 1] < 0 || (size_t)ip[pc + 1] >= nconsts) err = "constant index out of range";
      else if (ip[pc + 2] < 0) err = "bad closure size";
      break;
    case OP_LREF: case OP_LSET: case OP_FREF: case OP_UNBIND: case OP_SLIDE: case OP_CALL: case OP_TAILCALL:
      if (ip[pc + 1] < 0) err = "negative operand";
      break;
    case OP_CHKTYPE:
      if (ip[pc + 1] < 0 || ip[pc + 1] >= TC_COUNT) err = "bad type code";
      break;
    default: break;
    }
    if (err) break;
    pc += 1 + (size_t)na;
  }
  if (!err) {
    int last = 0;
    for (size_t p = 0; p < n; ) { last = ip[p]; p += 1 + (size_t)op_nargs[ip[p]]; }
    if (last != OP_RET && last != OP_RETV && last != OP_TAILCALL && last != OP_JMP) err = "code can fall off its end";
    for (size_t p = 0; !err && p < n; p += 1 + (size_t)op_nargs[ip[p]]) {
      int op = ip[p];
      if ((op == OP_JMP || op == OP_JNIL || op == OP_JNNIL) && (ip[p + 1] < 0 || (size_t)ip[p + 1] >= n || !start[ip[p + 1]]))
        err = "jump target is not an instruction";
    }
  }
  free(start);
  return err;
}

/* parameters boxed in place (LREF i BOX LSET i) before PC hold boxes now: take their values out again */
static void unbox_params(int k) {
  Obj code = SLOT(vframes[k].closure, 0);
  Obj instrs = SLOT(code, C_INSTRS);
  const int32_t *ip = (const int32_t *)NSTR_DATA(instrs);
  int n = (int)(NSTR_LEN(instrs) / sizeof(int32_t)), np = frame_nparams(k), stop = vframes[k].pc;
  for (int pc = 0; pc < n && pc < stop; ) {
    int op = ip[pc];
    if (op < 0 || op >= OP_COUNT) return;
    if (op == OP_LREF && pc + 4 < n && ip[pc + 2] == OP_BOX && ip[pc + 3] == OP_LSET && ip[pc + 4] == ip[pc + 1]
        && ip[pc + 1] < np && pc + 4 < stop) {
      Obj *slot = &vstack[vframes[k].base + ip[pc + 1]];
      if (CONSP(*slot)) *slot = CAR(*slot);
      pc += 5;
      continue;
    }
    pc += 1 + op_nargs[op];
  }
}

static void frame_resume(int kind, int k, Obj values) __attribute__((noreturn));
static void frame_resume(int kind, int k, Obj values) {
  if (k < 0 || k >= vfp) lisp_error("There is no frame %d", k);
  Frame *e = NULL;
  for (Frame *f = frame_top; f; f = f->prev) if (f->kind == F_VMENTRY && f->vfp <= k) { e = f; break; }
  if (!e) lisp_error("Frame %d is not in a nested VM run, so it cannot be resumed", k);
  frame_resume_values = values; frame_resume_kind = kind; frame_resume_k = k;
  while (frame_top != e) {                         /* run the cleanups on the way */
    Frame *f = frame_top;
    frame_top = f->prev;
    if (f->kind == F_UNWIND) {
      unbind_to(f->spsp); vsp = f->vsp; vfp = f->vfp; nroots = f->nroots; eval_depth = f->eval_depth; gc_inhibit = f->gci;
      PUSH(f->cleanup);
      apply_stack(0);
    }
  }
  siglongjmp(e->sjb, 1);
}

PRIM(p_frame_return) {
  /* (%frame-return k values): make VM frame K return VALUES (a list) */
  UNUSED_ARGS;
  frame_resume(1, (int)need_fix(argv[0]), argv[1]);
}
PRIM(p_frame_restart) {
  /* (%frame-restart k): run VM frame K again from its start, with its arguments as they are now */
  UNUSED_ARGS;
  frame_resume(2, (int)need_fix(argv[0]), NIL);
}
PRIM(p_frame_resumable) {
  /* (%frame-resumable-p k): whether frame K can be returned from or restarted */
  UNUSED_ARGS;
  int k = (int)need_fix(argv[0]);
  if (k < 0 || k >= vfp) return NIL;
  for (Frame *f = frame_top; f; f = f->prev) if (f->kind == F_VMENTRY && f->vfp <= k) return TT;
  return NIL;
}

Obj vm_apply_closure(int n) {
  int stop = vfp;
  if (++eval_depth > 60000) { eval_depth = 0; lisp_error("Control stack exhausted (nested VM)"); }
  vm_enter(n);
  Frame f;
  frame_push(&f, F_VMENTRY, NIL);
  f.vfp = stop;
  if (sigsetjmp(f.sjb, 0) != 0) {                  /* a frame of this run is being returned from or restarted */
    reset_stack_limits();
    frame_top = &f; nroots = f.nroots; eval_depth = f.eval_depth; gc_inhibit = f.gci;
    int k = frame_resume_k;
    unbind_to(vframes[k].spsp);
    if (frame_resume_kind == 1) {
      Obj vals = frame_resume_values; frame_resume_values = NIL;
      vsp = vframes[k].base - 1; vfp = k;
      Obj r = values_list(vals);
      if (k == stop) { frame_pop(&f); eval_depth--; return r; }
      PUSH(r);
    } else {
      unbox_params(k);
      vfp = k + 1; vsp = vframes[k].base + frame_nparams(k); vframes[k].pc = 0;
    }
  }
  Obj r = vm_execute(stop);
  frame_pop(&f);
  eval_depth--;
  return r;
}

/* (%jit-configure enabled threshold): native code on or off from now on; a function is compiled the THRESHOLD-th time it is entered or
   looped.  Returns the previous state: T (on), 0 (off) or NIL (native code is not available here).  (%jit-info) is the number of
   functions compiled so far, or NIL; (%jit-float-variables) the number of float variables kept in registers by them (NIL where there is no such
   thing). */
PRIM(p_jit_configure) {
  UNUSED_ARGS;
  int prev = jit_configure(argv[0] != NIL, FIXP(argv[1]) ? (int)UNFIX(argv[1]) : 200);
  return prev < 0 ? NIL : prev ? TT : FIX(0);          /* NIL: not available; T: it was on; 0: it was off */
}
PRIM(p_jit_info) { UNUSED_ARGS; return NG_JIT_AVAILABLE ? FIX(jit_ncodes) : NIL; }
PRIM(p_jit_fvars) { UNUSED_ARGS; return NG_JIT_A64 ? FIX(jit_fvars) : NIL; }   /* float variables placed in registers so far (aarch64 only) */
PRIM(p_jit_shadows) { UNUSED_ARGS; return NG_JIT_A64 ? FIX(jit_shadows) : NIL; }   /* stack slots left as placeholders for such a variable's value so far */
PRIM(p_jit_state) { UNUSED_ARGS; return !NG_JIT_AVAILABLE ? NIL : jit_enabled ? TT : FIX(0); }   /* NIL: not available; T: on; 0: off */

void init_vm(void) {
  jit_init();
  defprim("%JIT-CONFIGURE", p_jit_configure, 2, 2);
  defprim("%JIT-INFO", p_jit_info, 0, 0);
  defprim("%JIT-STATE", p_jit_state, 0, 0);
  defprim("%JIT-FLOAT-VARIABLES", p_jit_fvars, 0, 0);
  defprim("%JIT-SHADOW-SLOTS", p_jit_shadows, 0, 0);
  add_root(&frame_resume_values); frame_resume_values = NIL;
  defprim("%FRAME-RETURN", p_frame_return, 2, 2);
  defprim("%FRAME-RESTART", p_frame_restart, 1, 1);
  defprim("%FRAME-RESUMABLE-P", p_frame_resumable, 1, 1);
}
