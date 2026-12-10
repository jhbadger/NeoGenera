/* neogenera.h -- shared declarations for the NeoGenera C kernel.
 *
 * See docs/design/object-model.md for the representation rules implemented
 * here.  Every Lisp value is a machine word (Obj) whose low 3 bits are a tag.
 */
#ifndef NEOGENERA_H
#define NEOGENERA_H

#include <stdint.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <setjmp.h>
#include <signal.h>
#include <stdarg.h>

typedef struct { char *buf; size_t len, cap; } Buf;
typedef uintptr_t Obj;
typedef intptr_t SObj;

/* ---- tags ------------------------------------------------------------- */
#define TAG_MASK 7
#define TAG_FIX  0   /* fixnum: value << 3                                  */
#define TAG_CONS 1   /* pointer to a 2-word cons cell (in the cons space)   */
#define TAG_OBJ  2   /* pointer to a header-prefixed object                 */
#define TAG_IMM  3   /* immediate: character or special marker              */
#define TAG_HDR  7   /* appears only in header words, never in values       */

#define FIX(n)     ((Obj)((SObj)(n) * 8))
#define UNFIX(o)   ((SObj)(o) >> 3)
#define FIXP(o)    (((o) & TAG_MASK) == TAG_FIX)
#define FIX_MAX    (((SObj)1 << 60) - 1)
#define FIX_MIN    (-((SObj)1 << 60))
#define FIX_FITS(n) ((n) >= FIX_MIN && (n) <= FIX_MAX)

#define IMM_CHAR 0
#define IMM_SPEC 1
#define MK_IMM(k, p)  (((Obj)(p) << 8) | ((Obj)(k) << 3) | TAG_IMM)
#define MK_CHAR(c)    MK_IMM(IMM_CHAR, (c))
#define CHARP(o)      (((o) & 0xff) == TAG_IMM)
#define CHAR_CODE(o)  ((int)((o) >> 8))
#define UNBOUND       MK_IMM(IMM_SPEC, 0)
#define EOF_OBJ       MK_IMM(IMM_SPEC, 1)
#define UNSUPPLIED    MK_IMM(IMM_SPEC, 2)
#define FWD_MARK      MK_IMM(IMM_SPEC, 3)
#define NOVALUE       MK_IMM(IMM_SPEC, 9)      /* the reader read a comment or a macro that returned no values */

/* ---- heap objects ----------------------------------------------------- */
enum {
  T_SYMBOL = 1, T_STRING, T_VECTOR, T_FLONUM, T_EVALFN, T_CLOSURE, T_CODE,
  T_PRIM, T_STREAM, T_PACKAGE, T_STRUCT, T_ADVEC, T_BIGNUM, T_RATIO, T_COMPLEX, T_MDARRAY, T_WSTRING, T_STRBOX, T_WEAK
};

#define HDR(n, t)      (((Obj)(n) << 16) | ((Obj)(t) << 8) | TAG_HDR)
#define PTR(o)         ((Obj *)((o) & ~(Obj)TAG_MASK))
#define OBJP(o)        (((o) & TAG_MASK) == TAG_OBJ)
#define OBJ_TYPE(o)    ((int)((PTR(o)[0] >> 8) & 0xff))
#define OBJ_NWORDS(o)  ((size_t)(PTR(o)[0] >> 16))
#define IS_TYPE(o, t)  (OBJP(o) && OBJ_TYPE(o) == (t))
#define MK_OBJ(p)      ((Obj)(p) | TAG_OBJ)
#define SLOT(o, i)     (PTR(o)[1 + (i)])

#define CONSP(o)  (((o) & TAG_MASK) == TAG_CONS)
#define CAR(o)    (((Obj *)((o) - TAG_CONS))[0])
#define CDR(o)    (((Obj *)((o) - TAG_CONS))[1])

extern Obj NIL;   /* the symbol NIL (statically allocated, never moves) */
extern Obj TT;    /* the symbol T */

#define SYMBOLP(o)  IS_TYPE(o, T_SYMBOL)
#define STRINGP(o)  (OBJP(o) && (OBJ_TYPE(o) == T_STRING || OBJ_TYPE(o) == T_WSTRING || OBJ_TYPE(o) == T_STRBOX))
#define VECTORP(o)  IS_TYPE(o, T_VECTOR)
#define FLONUMP(o)  IS_TYPE(o, T_FLONUM)
#define LISTP(o)    ((o) == NIL || CONSP(o))
#define BOOL(x)     ((x) ? TT : NIL)

/* symbols */
enum { S_NAME, S_VALUE, S_FUNC, S_PLIST, S_PKG, S_FLAGS, SYM_SLOTS };
#define SYM_NAME(s)   SLOT(s, S_NAME)
#define SYM_VALUE(s)  SLOT(s, S_VALUE)
#define SYM_FUNC(s)   SLOT(s, S_FUNC)
#define SYM_PLIST(s)  SLOT(s, S_PLIST)
#define SYM_PKG(s)    SLOT(s, S_PKG)
#define SYM_FLAGS(s)  SLOT(s, S_FLAGS)
#define SF_SPECIAL  1
#define SF_CONSTANT 2
#define SYM_SFID(s)   ((int)(UNFIX(SYM_FLAGS(s)) >> 8))

/* strings: payload[0] = byte length (raw), bytes follow, NUL terminated */
/* strings (src/strings.c): narrow (T_STRING, a byte per character), wide (T_WSTRING, 32 bits per character), or a
   box (T_STRBOX) around a wide string.  NSTR_ and WSTR_ access the first two directly; anything that may hold any
   string uses str_len, str_ref, str_set, or str_c for its UTF-8 text. */
#define NSTR_LEN(o)  ((size_t)SLOT(o, 0))
#define NSTR_DATA(o) ((char *)&SLOT(o, 1))
#define WSTR_LEN(o)  ((size_t)SLOT(o, 0))
#define WSTR_DATA(o) ((uint32_t *)&SLOT(o, 1))

/* evaluator closures */
enum { EF_NAME, EF_LAMBDA, EF_BODY, EF_VARS, EF_FUNS, EF_SIMPLE, EF_SLOTS };
/* bytecode code objects */
/* C_QINSTRS: the "quickened" copy of C_INSTRS the interpreter runs: the same words, except that the first word of some
   instruction sequences is replaced by a fused internal opcode (vm_quicken in vm.c).  Nothing else ever sees it. */
/* C_JITCNT, C_JIT: the native-code compiler's bookkeeping (jit.c): a hotness counter (-1: never compile), and the handle of the
   compiled code (0: none).  Both are always fixnums, so the collector ignores them; the handle carries a per-process epoch so
   that one restored from a heap image is not mistaken for code of this process. */
enum { C_NAME, C_NREQ, C_NOPT, C_REST, C_INSTRS, C_CONSTS, C_ARGLIST, C_QINSTRS, C_JITCNT, C_JIT, C_SLOTS };
/* primitives */
enum { PR_INDEX, PR_NAME, PR_MIN, PR_MAX, PR_SLOTS };
/* streams */
enum { ST_KIND, ST_FILE, ST_BUF, ST_LEN, ST_POS, ST_COL, ST_PEEK, ST_LASTOP, ST_SLOTS };   /* ST_LASTOP: 1 read, 2 write (SK_FILE_IO) */
enum { SK_STDIN, SK_STDOUT, SK_STDERR, SK_FILE_IN, SK_FILE_OUT, SK_STR_IN, SK_STR_OUT, SK_CLOSED, SK_FILE_IO };
/* packages */
enum { PK_NAME, PK_NICK, PK_INTERNAL, PK_EXTERNAL, PK_USES, PK_USEDBY, PK_SHADOW, PK_LOCK, PK_SLOTS };
/* non-simple vectors: adjustable vectors, fill-pointer vectors, specialised vectors and displaced vectors.
   AV_DATA is the storage (a simple vector or a string), or NIL for a displaced vector; AV_FILL the number of active elements
   (the length -- for a vector without a fill pointer the whole dimension); AV_FLAGS (a fixnum or NIL, meaning 0) holds
   AVF_ bits; AV_ETYPE is NIL (element type T) or an AE_ code; AV_DISP the array this one is displaced to (or NIL), AV_OFF the
   index offset into it and AV_DIM the dimension of a displaced vector. */
enum { AV_DATA, AV_FILL, AV_FLAGS, AV_ETYPE, AV_DISP, AV_OFF, AV_DIM, AV_SLOTS };
#define AVF_NOFP  1    /* no fill pointer (a plain specialised or displaced vector) */
#define AVF_FIXED 2    /* not adjustable */
/* a multi-dimensional array: its elements in row-major order (a simple vector, or a string for characters) and its
   dimensions (a list of fixnums; rank 0 has one element).  AR_OFFSET is NIL, or -- for a displaced array -- the index
   offset into the array AR_DATA is then (any kind of array).  AR_ETYPE is NIL or an AE_ code. */
enum { AR_DATA, AR_DIMS, AR_OFFSET, AR_ETYPE, AR_SLOTS };
/* specialised element types (the codes stored in AV_ETYPE / AR_ETYPE; array storage is still one word per element, but
   stores are checked against the type) */
enum { AE_BIT = 1, AE_UB2, AE_UB4, AE_UB8, AE_UB16, AE_UB32, AE_UB64, AE_SB8, AE_SB16, AE_SB32, AE_SB64, AE_FIXNUM,
       AE_SINGLE, AE_DOUBLE, AE_CHAR, AE_LAST = AE_CHAR };
int   ng_etype_ok(Obj etype, Obj v);       /* may V be stored in an array whose AR_ETYPE / AV_ETYPE is ETYPE? */
/* The index into the storage of the element (I, J) of the two-dimensional array A, or -1 when the fast path of AREF2 / ASET2 does not
   apply: A must be a non-displaced array of exactly two dimensions with a plain vector as storage, and the subscripts fixnums in range. */
static inline SObj md2_index(Obj a, Obj i, Obj j) {
  if (!IS_TYPE(a, T_MDARRAY) || SLOT(a, AR_OFFSET) != NIL) return -1;
  Obj dims = SLOT(a, AR_DIMS);
  if (!CONSP(dims) || !CONSP(CDR(dims)) || CDR(CDR(dims)) != NIL) return -1;
  Obj d0 = CAR(dims), d1 = CAR(CDR(dims)), data = SLOT(a, AR_DATA);
  if (!FIXP(i) || !FIXP(j) || !FIXP(d0) || !FIXP(d1) || !VECTORP(data)) return -1;
  SObj si = UNFIX(i), sj = UNFIX(j);
  if (si < 0 || si >= UNFIX(d0) || sj < 0 || sj >= UNFIX(d1)) return -1;
  SObj idx = si * UNFIX(d1) + sj;
  return (size_t)idx < OBJ_NWORDS(data) ? idx : -1;
}
/* a simple float vector: specialised to double- or single-float, no fill pointer, not adjustable, not displaced, plain-vector storage */
static inline int simple_dvec_p(Obj v) {
  return IS_TYPE(v, T_ADVEC) && SLOT(v, AV_DISP) == NIL && SLOT(v, AV_FLAGS) == FIX(AVF_NOFP | AVF_FIXED) &&
         (SLOT(v, AV_ETYPE) == FIX(AE_DOUBLE) || SLOT(v, AV_ETYPE) == FIX(AE_SINGLE)) && VECTORP(SLOT(v, AV_DATA));
}
/* a simple two-dimensional float array */
static inline int simple_dmat_p(Obj a) {
  if (!IS_TYPE(a, T_MDARRAY) || SLOT(a, AR_OFFSET) != NIL || !VECTORP(SLOT(a, AR_DATA))) return 0;
  if (SLOT(a, AR_ETYPE) != FIX(AE_DOUBLE) && SLOT(a, AR_ETYPE) != FIX(AE_SINGLE)) return 0;
  Obj d = SLOT(a, AR_DIMS);
  return CONSP(d) && CONSP(CDR(d)) && CDR(CDR(d)) == NIL;
}
long  arr_total(Obj a);                  /* the total size of any array (vector, string, adjustable vector, md array) */
Obj   arr_rm_ref(Obj a, long i);         /* the element at row-major index I (bounds checked) */
void  arr_rm_set(Obj a, long i, Obj v);  /* store it (bounds and element type checked) */
long  av_length(Obj v);                  /* the active length of an adjustable vector */
Obj   av_ref(Obj v, long i);             /* element I (< the length) of an adjustable vector */
Obj   av_to_string(Obj v);               /* a character vector as a string (NIL when it is not one) */
int   av_char_p(Obj v);                  /* whether an adjustable vector holds characters */
Obj   simple_str(Obj o);                 /* a non-simple string as a (fresh) simple string; anything else unchanged */
Obj   av_copy(Obj v, long start, long end, int reversed);  /* a fresh copy of part of an adjustable vector */
Obj   arr_etype(Obj a);                  /* the AE_ code (a fixnum) or NIL */

/* ---- memory ----------------------------------------------------------- */
void  init_memory(void);
Obj   cons(Obj a, Obj d);
Obj   make_obj(int type, size_t nslots);        /* slots initialised to NIL */
Obj   make_raw(int type, size_t nwords);        /* zeroed raw payload       */
Obj   make_string(const char *s, size_t len);   /* a narrow string of these bytes (Latin-1 characters) */
Obj   make_string_utf8(const char *s, size_t len); /* the characters of UTF-8 text (narrow when it can be) */
Obj   make_string_codes(const uint32_t *codes, size_t n);
Obj   make_wstring(size_t n);
Obj   str_resolve(Obj o);
size_t str_len(Obj o);
int   str_ref(Obj o, size_t i);
void  str_set(Obj o, size_t i, int c);          /* a wide character makes a narrow string a box around a wide copy */
int   str_wide_p(Obj o);
Obj   substring(Obj o, size_t start, size_t end);
Obj   str_narrow(Obj o);                        /* a narrow version of O, or NIL */
Obj   need_narrow(Obj o);                       /* the same, or an error */
const char *str_c(Obj o, size_t *len);          /* UTF-8 text, NUL-terminated (see strings.c for its lifetime) */
#define STR_C(o) str_c((o), NULL)
int   str_equal(Obj a, Obj b);
int   str_equal_c(Obj a, const char *s, size_t n);
uint64_t str_hash(Obj o);
uint64_t str_hash_c(const char *s, size_t n);
int   utf8_decode(const unsigned char *s, size_t n, size_t *i);
int   cp_upcase(int c);
int   cp_downcase(int c);
Obj   make_cstring(const char *s);
Obj   make_flonum(double d);
Obj   make_vector(size_t n, Obj init);
Obj   make_symbol_obj(Obj name);                /* uninterned symbol        */
double flonum_value(Obj o);
/* Inline flonum access and allocation for the interpreter loop: the nursery bump allocator of memory.c, open-coded.
   (Under AddressSanitizer the real functions are used, which also unpoison the new object.) */
extern Obj *n_o_hp; extern char *n_o_limit;
static inline double flonum_value_i(Obj o) { double d; memcpy(&d, &SLOT(o, 0), sizeof d); return d; }
#if defined(__SANITIZE_ADDRESS__)
#define make_flonum_fast make_flonum
#else
static inline Obj make_flonum_fast(double d) {
  Obj *p = n_o_hp;
  if (__builtin_expect((char *)(p + 2) <= n_o_limit, 1)) {
    n_o_hp = p + 2;
    p[0] = HDR(1, T_FLONUM);
    memcpy(&p[1], &d, sizeof d);
    return MK_OBJ(p);
  }
  return make_flonum(d);
}
#endif
void  add_root(Obj *p);
void  gc(void);                                 /* collect at a safe point (minor, or major when due) */
void  gc_full(void);                            /* a full (major) collection */
void  gc_check(void);                           /* safe point: a minor collection when the nursery is full */
extern int    gc_stress, gc_verbose, gc_verify;
/* the three safe-point flags (a collection is wanted, an interrupt or process switch is pending, a profile sample is due) live in one
   struct so that native code can test them with one base address; the old names are macros for its members */
typedef struct { int gc; volatile int attention; volatile sig_atomic_t prof; } NgPoll;
extern NgPoll ng_poll;
#define gc_pending ng_poll.gc
#define ng_attention ng_poll.attention
#define prof_pending ng_poll.prof
extern size_t gc_count, gc_minor_count, gc_major_count;
/* GC statistics: every collection is timed; the last GC_RING are kept (see %GC-STATS, %GC-HISTORY) */
#define GC_RING 64
typedef struct { int major; double ms, end_ms; size_t before, after; } GcEvent;   /* end_ms: monotonic clock */
void  gc_stats(double *minor_ms, double *major_ms, double *max_ms);
int   gc_history(GcEvent *out, int max, double *now_ms);
/* Weak objects (T_WEAK): slots (mode key value).  The collector does not trace KEY and VALUE; after each collection
   it decides, by MODE, which to keep (an ephemeron keeps VALUE only while KEY is otherwise reachable) and breaks the
   rest: a broken object's mode becomes WK_BROKEN (or WK_FIRED for a finalizer) and its key NIL. */
enum { WK_MODE, WK_KEY, WK_VALUE, WK_SLOTS };
enum {
  WKM_POINTER,      /* a weak pointer to KEY (VALUE unused) */
  WKM_KEY,          /* VALUE is held while KEY lives */
  WKM_VALUE,        /* KEY is held while VALUE lives */
  WKM_AND,          /* broken when either dies */
  WKM_OR,           /* both held while either lives */
  WKM_FINAL,        /* KEY weak, VALUE (the finalizer) strong; when KEY dies it becomes WKM_FIRED */
  WKM_FIRED,
  WKM_BROKEN
};
extern volatile int finalizers_pending;       /* a finalizer fired at the last collection */

/* ---- the write barrier (generational GC, docs/design/gc.md) ----
 * Storing a pointer to a nursery object into an object outside the nursery must record that object, so the next
 * minor collection treats its slots as roots.  WB(container, value) does that; call it after every store of a
 * Lisp value into an object that may not have been allocated since the last safe point. */
extern char *ng_old_lo, *ng_old_hi, *ng_nur_lo, *ng_nur_hi;
void  wb_record(Obj container);
static inline int ng_heap_ptr(Obj v) { int t = (int)(v & 7); return t == 1 || t == 2; }
#define WB(container, value) do { Obj wb_v_ = (value), wb_c_ = (container); \
    if (ng_heap_ptr(wb_v_) && (char *)(wb_v_ & ~(Obj)7) >= ng_nur_lo && (char *)(wb_v_ & ~(Obj)7) < ng_nur_hi && \
        (char *)(wb_c_ & ~(Obj)7) >= ng_old_lo && (char *)(wb_c_ & ~(Obj)7) < ng_old_hi) wb_record(wb_c_); } while (0)
extern int    heap_fixed;
size_t heap_bytes_used(void);
void  heap_info(size_t *obj_used, size_t *cons_used, size_t *semispace);
int   save_image(const char *path);
int   request_save(const char *path);            /* save at the next safe point */
int   save_result(void);
int   load_image(const char *path);

/* root stack for C locals */
#define MAX_ROOTS (1 << 20)       /* well above what the evaluator depth limit (60000 levels) can use */
extern Obj **root_stack;          /* the running process's root stack (MAX_ROOTS entries for the initial process) */
extern int  nroots, root_stack_size;
extern int  ng_root_limit;        /* MAX_ROOTS minus a reserve for error handling; the reserve opens after an overflow */
void ng_root_overflow(void) __attribute__((noreturn));
extern int ng_vfp_limit, ng_vsp_limit;       /* VM frame and value-stack limits; a reserve above them opens after an overflow */
void ng_vm_overflow(void) __attribute__((noreturn));
void gc_forward_roots(Obj (*fwd)(Obj));        /* proc.c: roots held by processes that are not running */
#define PROTECT(v)   do { if (nroots >= ng_root_limit) ng_root_overflow(); root_stack[nroots++] = &(v); } while (0)
#define UNPROTECT(n) (nroots -= (n))

/* ---- symbols & packages ----------------------------------------------- */
void  init_symbols(void);
Obj   intern(const char *name, Obj pkg);        /* exact-case name          */
Obj   intern_cl(const char *name);              /* upcases, interns in CL   */
Obj   intern_kw(const char *name);              /* upcases, in KEYWORD      */
Obj   intern_obj(Obj namestr, Obj pkg, int *status);
Obj   find_symbol_in(Obj namestr, Obj pkg, int *status);
Obj   find_package(Obj designator);
Obj   find_package_c(const char *name);
Obj   make_package(Obj name, Obj nicks, Obj uses);
void  export_symbol(Obj sym, Obj pkg);
void  use_package(Obj pkg, Obj used);
void  unuse_package(Obj pkg, Obj used);
int   unexport_symbol(Obj sym, Obj pkg);
int   unintern_symbol(Obj sym, Obj pkg);
Obj   shadow_name(Obj namestr, Obj pkg);
void  shadowing_import_symbol(Obj sym, Obj pkg);
void  import_symbol(Obj sym, Obj pkg);
int   delete_package(Obj pkg);
void  rename_package(Obj pkg, Obj newname, Obj nicks);
int   package_shadows_p(Obj pkg, Obj sym);
/* package locks: the check functions signal a PACKAGE-LOCK-VIOLATION unless the package is unlocked or
   *PACKAGE-LOCKS-DISABLED* is true.  OP is a verb phrase for the message ("define a function on"). */
int   pkg_locked(Obj pkg);
void  pkg_lock_check(Obj pkg, const char *op);
void  sym_lock_check(Obj sym, const char *op);
Obj   current_package(void);
extern Obj PKG_CL, PKG_KEYWORD, PKG_USER, all_packages;
extern int export_all_cl;                       /* boot flag                */
Obj   fn_symbol(Obj name);                      /* (setf x) -> symbol       */

#define SYMBOL_LIST(X) \
  X(quote,"QUOTE") X(function,"FUNCTION") X(lambda,"LAMBDA") X(if_,"IF") \
  X(progn,"PROGN") X(let,"LET") X(letstar,"LET*") X(setq,"SETQ") \
  X(flet,"FLET") X(labels,"LABELS") X(macrolet,"MACROLET") X(block,"BLOCK") \
  X(return_from,"RETURN-FROM") X(tagbody,"TAGBODY") X(go,"GO") \
  X(catch,"CATCH") X(unwind_protect,"UNWIND-PROTECT") \
  X(mv_call,"MULTIPLE-VALUE-CALL") X(mv_prog1,"MULTIPLE-VALUE-PROG1") \
  X(defun,"DEFUN") X(defmacro,"DEFMACRO") X(defvar,"DEFVAR") \
  X(defparameter,"DEFPARAMETER") X(defconstant,"DEFCONSTANT") \
  X(declare,"DECLARE") X(eval_when,"EVAL-WHEN") X(the,"THE") \
  X(locally,"LOCALLY") X(and_,"AND") X(or_,"OR") X(cond,"COND") \
  X(when,"WHEN") X(unless,"UNLESS") X(progv,"PROGV") X(ltv,"LOAD-TIME-VALUE") \
  X(special,"SPECIAL") X(optional,"&OPTIONAL") X(rest,"&REST") X(body,"&BODY") \
  X(key,"&KEY") X(aux,"&AUX") X(allow,"&ALLOW-OTHER-KEYS") X(whole,"&WHOLE") \
  X(environment,"&ENVIRONMENT") X(list,"LIST") X(cons,"CONS") X(append,"APPEND") \
  X(list_to_vector,"%LIST-TO-VECTOR") X(quasiquote,"QUASIQUOTE") \
  X(unquote,"UNQUOTE") X(unquote_splicing,"UNQUOTE-SPLICING") \
  X(macro_marker,"%MACRO") X(setf,"SETF") X(execute,":EXECUTE") \
  X(package,"*PACKAGE*") X(stdout,"*STANDARD-OUTPUT*") X(stdin,"*STANDARD-INPUT*") \
  X(stderr,"*ERROR-OUTPUT*") X(features,"*FEATURES*") X(signal_error,"%SIGNAL-ERROR") \
  X(sf_eval,"EVAL") X(print_pkg,"*PRINT-PACKAGES*") X(read_eval,"*READ-EVAL*") \
  X(in_signal,"*IN-ERROR-SIGNAL*") X(print_hook,"%PRINT-HOOK") X(struct_parent,"%STRUCT-PARENT") \
  X(readtable,"*READTABLE*") X(print_base,"*PRINT-BASE*") X(print_radix,"*PRINT-RADIX*") \
  X(print_pretty,"*PRINT-PRETTY*") X(pp_hook,"%PP-HOOK") X(pkg_locks_off,"*PACKAGE-LOCKS-DISABLED*") \
  X(print_level,"*PRINT-LEVEL*") X(print_length,"*PRINT-LENGTH*") X(print_circle,"*PRINT-CIRCLE*") X(print_case,"*PRINT-CASE*") \
  X(read_suppress,"*READ-SUPPRESS*") X(read_base,"*READ-BASE*") X(print_array,"*PRINT-ARRAY*") X(print_readably,"*PRINT-READABLY*") X(pp_dispatch_on,"%PPRINT-DISPATCH-ON") \
  X(funcall_instance,"%FUNCALL-INSTANCE") X(funcallable_p,"%FUNCALLABLE-INSTANCE-P")
#define X(id, str) extern Obj Q_##id;
SYMBOL_LIST(X)
#undef X

enum {
  SFID_NONE = 0, SFID_QUOTE, SFID_FUNCTION, SFID_LAMBDA, SFID_IF, SFID_PROGN,
  SFID_LET, SFID_LETSTAR, SFID_SETQ, SFID_FLET, SFID_LABELS, SFID_MACROLET,
  SFID_BLOCK, SFID_RETURN_FROM, SFID_TAGBODY, SFID_GO, SFID_CATCH,
  SFID_UNWIND_PROTECT, SFID_MV_CALL, SFID_MV_PROG1, SFID_DEFUN, SFID_DEFMACRO,
  SFID_DEFVAR, SFID_DEFPARAMETER, SFID_DEFCONSTANT, SFID_DECLARE,
  SFID_EVAL_WHEN, SFID_THE, SFID_LOCALLY, SFID_AND, SFID_OR, SFID_COND,
  SFID_WHEN, SFID_UNLESS, SFID_PROGV, SFID_LTV
};

/* ---- list helpers ----------------------------------------------------- */
Obj   list1(Obj a);
Obj   list2(Obj a, Obj b);
Obj   list3(Obj a, Obj b, Obj c);
Obj   car_of(Obj o);                           /* checked */
Obj   cdr_of(Obj o);
long  list_length(Obj l);                      /* -1 if improper/circular */
Obj   nreverse_list(Obj l);
Obj   plist_get(Obj plist, Obj key, Obj dflt);
Obj   plist_put(Obj plist, Obj key, Obj val);
int   eql(Obj a, Obj b);
int   equal(Obj a, Obj b);
int   equalp(Obj a, Obj b);
uint64_t sxhash(Obj o, int depth);

/* ---- errors, dynamic state, non-local exit ---------------------------- */
void  lisp_error(const char *fmt, ...) __attribute__((noreturn, format(printf, 1, 2)));
void  type_error(const char *what, Obj got) __attribute__((noreturn));

/* Guard against overflowing the C stack in recursive kernel code (evaluator, VM calls, reader, printer, EQUAL):
   NG_STACK_LIMIT is a safe distance above the end of the kernel thread's stack; crossing it signals a Lisp error. */
extern char *ng_stack_limit;
void ng_stack_overflow(void) __attribute__((noreturn));
#define STACK_CHECK() do { char c_probe_; if ((char *)&c_probe_ < ng_stack_limit) ng_stack_overflow(); } while (0)

#define VSTACK_SIZE (8 * 1024 * 1024)
#define SPEC_SIZE   (1024 * 1024)
#define VFRAME_SIZE (1024 * 1024)
/* The interpreter stacks belong to the running process: these globals point at its arrays (the initial process
   uses static arrays of the sizes above; other processes get smaller ones).  See proc.c. */
extern Obj *vstack;
extern int vsp, vstack_size;
typedef struct { Obj sym; Obj old; } SpecBind;
extern SpecBind *specpdl;
extern int spsp, spec_size;
typedef struct { Obj closure; int pc; int base; int spsp; } VFrame;   /* SPSP: the binding depth at entry */

/* The state native code (jit.c) shares with the interpreter loop for the duration of one run of one frame.  The field
   offsets are used by the code generator (offsetof), so order does not matter; everything is filled in by vm_execute. */
typedef struct JitCtx {
  Obj *sp;            /* next free value-stack slot (in and out) */
  Obj *fp;            /* &stack[base]: the frame's locals */
  Obj *consts;        /* the code object's constants */
  Obj *stk;           /* the value stack */
  Obj *splim;         /* the last slot native code may push into without a check */
  int32_t *ip;        /* the canonical instructions (C_INSTRS) */
  VFrame *fr;         /* the frame */
  Obj closure;        /* the running closure */
  Obj nil, tt;
  Obj retval;         /* out (JIT_EXIT_RETURN): the value the run returns */
  int stop_vfp;       /* the frame depth at which this run of the interpreter returns to its caller */
  int pc;             /* in: where to start; out: where the interpreter continues */
  int reason;         /* out: why native code returned (JIT_EXIT_*) */
  int arg;
} JitCtx;
Obj *vm_step(Obj *sp, JitCtx *ctx, int pc);

/* ---- native code (jit.c; the x86-64 back end is jit_x64.inc) ----
   Exactly one code generator is compiled in.  NG_X64_EMU (make jit-x64-emu) is a test build for any other 64-bit host: it uses the x86-64
   code generator and runs the code it emits in a small x86-64 interpreter (x64emu.inc), so the generator can be tested without an x86-64 CPU. */
#if defined(NG_X64_EMU) || (defined(__x86_64__) && (defined(__linux__) || defined(__APPLE__)))
#define NG_JIT_X64 1
#define NG_JIT_A64 0
#elif defined(__aarch64__) && (defined(__APPLE__) || defined(__linux__))
#define NG_JIT_X64 0
#define NG_JIT_A64 1
#else
#define NG_JIT_X64 0
#define NG_JIT_A64 0
#endif
#define NG_JIT_AVAILABLE (NG_JIT_A64 || NG_JIT_X64)
#ifdef NG_X64_EMU
struct JitCtx;
int jit_x64_emu_run(void *entry, struct JitCtx *ctx);
#define JIT_RUN(jcode, ctx) jit_x64_emu_run((void *)(jcode)->entry, (ctx))
#else
#define JIT_RUN(jcode, ctx) ((jcode)->entry(ctx))
#endif
enum { JIT_EXIT_BAIL = 1,      /* the interpreter executes the instruction at PC (tail calls, ...) */
       JIT_EXIT_SAFEPOINT,     /* a backward jump to PC with a collection, interrupt or profile sample pending */
       JIT_EXIT_RETURN,        /* the run's outermost frame returned RETVAL */
       JIT_EXIT_RESUME };      /* a frame returned into one that is not compiled: the interpreter continues it at PC */
typedef struct JitCode {
  int (*entry)(JitCtx *);      /* full entry: starts at ctx->pc through the table */
  uint8_t *start;              /* the blob's first byte (the table's offsets are relative to it) */
  uint32_t *table;             /* byte offset from START of the native code of each bytecode word that starts an instruction */
  void *call_entry;            /* entry for a call made by other native code: x0 = the closure, the frame already pushed, pc 0 */
  size_t size;
  int32_t arity;               /* the number of required arguments when the function takes exactly that many (no &optional, no &rest), else -1: a native call tests it */
  char pad[20];                /* 64 bytes: the native code indexes the array with a shift */
} JitCode;
extern int jit_enabled, jit_epoch, jit_ncodes, jit_fvars, jit_shadows;
extern JitCode *jit_codes;
void     jit_init(void);
int      jit_configure(int enabled, int threshold);   /* switch native code on or off at run time; the previous state (1 or 0), -1 if it is not available */
extern unsigned long long jit_step_counts[];
JitCode *jit_lookup(Obj code);        /* the native code of CODE, compiling it once it is hot; NULL: interpret */
/* The same, quickly, for code that is already compiled. */
static inline JitCode *jit_fast(Obj code) {
  Obj h = SLOT(code, C_JIT);
  if (h != FIX(0)) {
    SObj v = UNFIX(h);
    if ((v >> 24) == jit_epoch && (v & 0xFFFFFF) - 1 < jit_ncodes) return &jit_codes[(v & 0xFFFFFF) - 1];
  }
  return jit_lookup(code);
}   /* execute the data instruction at PC with the stack in memory; returns the new SP */
extern VFrame *vframes;
extern int vfp, vframe_size;
void reset_stack_limits(void);                 /* close the error-handling reserves of the current stacks */

#define MAX_MV 256
extern Obj mv_vals[MAX_MV];
extern int mv_count;

#define PUSH(x) do { if (vsp >= vstack_size - 8) lisp_error("value stack exhausted"); vstack[vsp++] = (x); } while (0)

void  dynbind(Obj sym, Obj val);
void  unbind_to(int height);

enum { F_TOP, F_CATCH, F_BLOCK, F_TAGBODY, F_UNWIND, F_VMENTRY };   /* F_VMENTRY: a nested VM run (debugger frame return) */
typedef struct Frame {
  struct Frame *prev;
  int kind;
  Obj tag, value, cleanup, mvlist;
  int spsp, vsp, vfp, nroots, eval_depth, gci;
  jmp_buf jb;
  sigjmp_buf sjb;                              /* F_VMENTRY only (sigsetjmp without the signal mask: no system call) */
} Frame;
extern Frame *frame_top;
extern int eval_depth;
void  frame_push(Frame *f, int kind, Obj tag);
void  frame_pop(Frame *f);
void  throw_to(Frame *target, Obj value) __attribute__((noreturn));
void  throw_values(Frame *target, Obj value) __attribute__((noreturn)); /* carries MV state */
Obj   frame_result(Frame *f);                  /* value (and MV) after a catch */
Frame *find_frame(int kind, Obj tag);

/* ---- evaluator, application, VM --------------------------------------- */
Obj   eval(Obj form, Obj vars, Obj funs);
Obj   apply_stack(int n);                      /* stack: fn a1..an -> result */
Obj   call0(Obj fn);
Obj   call1(Obj fn, Obj a);
Obj   call2(Obj fn, Obj a, Obj b);
Obj   call3(Obj fn, Obj a, Obj b, Obj c);
Obj   apply_list(Obj fn, Obj args);
Obj   resolve_function(Obj f);
Obj   vm_apply_closure(int n);                 /* closure on stack, run it */
void  init_eval(void);
void  init_vm(void);
/* numbers (bignum.c) */
int   is_integer(Obj o);
Obj   int_from_i64(int64_t v);
int   int_sign(Obj a); Obj int_neg(Obj a); Obj int_abs(Obj a); int int_even(Obj a);
int   int_cmp(Obj a, Obj b);
Obj   int_add(Obj a, Obj b); Obj int_sub(Obj a, Obj b); Obj int_mul(Obj a, Obj b);
void  int_divmod(Obj a, Obj b, int mode, Obj *q, Obj *r);   /* 0 floor 1 ceiling 2 truncate 3 round */
Obj   int_gcd(Obj a, Obj b); Obj int_pow(Obj base, int64_t e); Obj int_ash(Obj a, int64_t s);
Obj   int_isqrt(Obj n); Obj int_logop(int op, Obj a, Obj b); int64_t int_length(Obj a);
double int_to_double(Obj a); Obj int_from_double(double d);
uint64_t int_hash(Obj a); int int_eql(Obj a, Obj b);
void  int_print(Buf *b, Obj a, int radix);
Obj   int_parse(const char *s, size_t len, int radix);       /* UNBOUND if invalid */
Obj   make_complex(Obj re, Obj im);
int   num_equal(Obj a, Obj b);
Obj   make_ratio(Obj n, Obj d); Obj ratio_numerator(Obj o); Obj ratio_denominator(Obj o);
Obj   float_to_rational(double d);
int   num_sign(Obj a); int num_eql(Obj a, Obj b); uint64_t num_hash(Obj a);
void  number_print(Buf *b, Obj o, int radix);
Obj   num_div(Obj a, Obj b);
extern int gc_inhibit;
Obj   num_add(Obj a, Obj b);
Obj   num_sub(Obj a, Obj b);
Obj   num_mul(Obj a, Obj b);
int   num_cmp(Obj a, Obj b);                   /* -1 0 1                    */
int   is_number(Obj o);
double num_to_double(Obj o);
enum {
  OP_CONST, OP_LREF, OP_LSET, OP_FREF, OP_GREF, OP_GSET, OP_GFUN, OP_POP,
  OP_DUP, OP_JMP, OP_JNIL, OP_JNNIL, OP_CALL, OP_TAILCALL, OP_RET, OP_CLOSURE,
  OP_BOX, OP_UNBOX, OP_BOXSET, OP_BIND, OP_UNBIND, OP_SLIDE, OP_CAR, OP_CDR,
  OP_CONS, OP_EQ, OP_NOT, OP_ADD, OP_SUB, OP_LT, OP_GT, OP_LE, OP_GE, OP_NUMEQ, OP_RETV,
  /* specialised by declarations (docs/design/compiler.md, "Type specialisation"): the FX forms assume both operands
     are fixnums and wrap modulo 2^61 instead of overflowing, the FL forms assume flonums, CARX/CDRX a cons,
     SVREFX/SVSETX a simple vector and an in-range index; the compiler emits them only when the operand types are
     established (by an inserted check, or by a declaration under (safety 0)) */
  OP_MUL, OP_ADDFX, OP_SUBFX, OP_MULFX, OP_INCFX, OP_DECFX, OP_LTFX, OP_GTFX, OP_LEFX, OP_GEFX, OP_NUMEQFX,
  OP_LOGANDFX, OP_LOGIORFX, OP_LOGXORFX, OP_REMFX, OP_MODFX, OP_ASHFX,
  OP_ADDFL, OP_SUBFL, OP_MULFL, OP_DIVFL, OP_LTFL, OP_GTFL, OP_LEFL, OP_GEFL, OP_NUMEQFL, OP_FIXTOFL,
  OP_CARX, OP_CDRX, OP_SVREF, OP_SVREFX, OP_SVSET, OP_SVSETX, OP_SCHAR,
  OP_CHKFIX, OP_CHKTYPE, OP_CHKRANGE,
  /* used by the C/Pascal/Fortran toolkits' generated code.  WRAP k wraps the integer on top of the stack to a C integer
     type (k: 0 s8, 1 u8, 2 s16, 3 u16, 4 s32, 5 u32, 6 s64, 7 u64) -- a fixnum is converted inline, anything else
     (a bignum, or a non-integer) calls %CR-S8 ... %CR-U64.  CHKUNDEF c: c is (MARKER FUNCTION . NAME); if the top of the
     stack is MARKER (a toolkit's "uninitialised" symbol), call FUNCTION with NAME (it signals the error).  CAREF,
     CAREFAGG and CASET are the C toolkit's checked array reads and writes (%CR-AREF, %CR-AREF-AGG, %CR-ASET) and CDIV
     and CREM its integer / and % (%CR-DIV, %CR-REM): the common case is done inline and every other case -- including
     every error -- calls the Lisp function of that name, so behaviour and messages are those of the function. */
  OP_WRAP, OP_CHKUNDEF, OP_CAREF, OP_CAREFAGG, OP_CASET, OP_CDIV, OP_CREM,
  /* IXCHK c: c is (LO HI FUNCTION . NAME); a subscript on top of the stack that is a fixnum in LO..HI (HI NIL: no upper
     bound) becomes its zero-based offset X-LO, anything else is replaced by (FUNCTION X LO HI NAME) -- the Pascal and
     Fortran toolkits' array subscript check, whose function signals the error */
  OP_IXCHK,
  /* AREF2 ( a i j -- x ) and ASET2 ( a i j v -- v ): a two-dimensional array.  A non-displaced array with plain-vector storage and
     fixnum subscripts in range is read or written inline (a store checks the element type); everything else calls AREF / %ASET,
     so the errors are theirs. */
  OP_AREF2, OP_ASET2,
  /* the generic numeric functions / sqrt zerop float, open-coded with an inline fast path for flonums (and fixnums for ZEROP and FLOAT)
     and the function itself as the fallback: DIV ( a b -- a/b ), SQRT ( x -- r ), ZEROP ( x -- bool ), FLOAT1 ( x -- f ),
     FLOAT2 ( x proto -- f ) (the library ignores the prototype) */
  OP_DIV, OP_SQRT, OP_ZEROP, OP_FLOAT1, OP_FLOAT2,
  /* specialised float arrays (the compiler emits them for arrays declared (SIMPLE-ARRAY DOUBLE-FLOAT (*)) / (* *)): DVREF ( v i -- x ),
     DVSET ( v i x -- x ), AREF2F ( a i j -- x ).  The fast path is a simple float array and a subscript in range; everything else calls
     AREF / %ASET.  A read always yields a float -- an element that is not one is a type error -- so the compiler may type the result. */
  OP_DVREF, OP_DVSET, OP_AREF2F,
  /* their trusted forms (SAFETY 0 with the array declared): the array is trusted to be a simple float array; the subscripts are still
     checked (a fixnum in range) and so is a stored value (a float), and anything else takes the slow path of the checked form */
  OP_DVREFX, OP_DVSETX, OP_AREF2FX,
  /* ROUND32 ( x -- r ): the flonum x rounded to the nearest single-precision value (and widened again): (double)(float)x.  The Oberon toolkit's
     REAL arithmetic uses it after every operation.  A flonum is rounded inline; anything else calls %ROUND32.  In native code the typed form
     takes and leaves an unboxed double like the other typed float instructions. */
  OP_ROUND32,
  /* BINDFL c: c is (SYM1 VALUE . SYM2); bind SYM1 dynamically to VALUE and SYM2 dynamically to its own current value (two
     bindings, undone by UNBIND 2).  The toolkits' function entry -- *C-FUNCTION* := the name, *C-LINE* kept so that it is
     restored on return -- in one dispatch instead of eight. */
  OP_BINDFL,
  OP_COUNT
};
/* operand of CHKTYPE */
enum { TC_FIXNUM, TC_INTEGER, TC_FLONUM, TC_REAL, TC_NUMBER, TC_CONS, TC_LIST, TC_SYMBOL, TC_NULL, TC_STRING, TC_SVEC,
       TC_CHAR, TC_DVEC, TC_DMAT, TC_COUNT };   /* TC_DVEC / TC_DMAT: (SIMPLE-ARRAY DOUBLE-FLOAT (*)) / (* *) */
Obj   ng_aref2(Obj a, Obj i);                                /* (aref a i) and (%aset a i v) for the VM's open-coded forms */
Obj   ng_aset3(Obj a, Obj i, Obj v);
void  vm_quicken(Obj code);                                /* build C_QINSTRS of a new code object */
int   vm_op_nargs(int op);                                 /* operand words of OP, or -1 for a bad opcode */
const char *vm_validate_code(const int32_t *ip, size_t n, size_t nconsts);   /* NULL if sound, else a reason */

/* ---- primitives ------------------------------------------------------- */
typedef Obj (*PrimFn)(int argc, Obj *argv);
typedef struct { const char *name; PrimFn fn; int min, max, mv; Obj obj; } PrimEntry;
#define MAX_PRIMS 2048
extern PrimEntry prim_table[MAX_PRIMS];
extern int nprims;
Obj   defprim(const char *name, PrimFn fn, int min, int max);
Obj   defprim_mv(const char *name, PrimFn fn, int min, int max);
void  init_prims_core(void);
void  init_prims_data(void);
void  init_prims_num(void);
void  init_prims_bio(void);
void  init_prims_term(void);
void  init_prims_sys(void);
void  prof_record(void);
void  term_cleanup(void);
void  init_prims_io(void);
void  init_fasl(void);
Obj   values_list(Obj list);
#define PRIM(name) static Obj name(int argc, Obj *argv)
#define UNUSED_ARGS (void)argc; (void)argv

/* ---- streams, reader, printer ----------------------------------------- */
extern Obj stream_stdin, stream_stdout, stream_stderr;
Obj   make_stream(int kind, int file);
Obj   make_string_in_stream(Obj str);
Obj   make_string_out_stream(void);
void  stream_write_str(Obj s, Obj str, size_t start, size_t end);
Obj   stream_output_string(Obj s);
Obj   designate_out(Obj s);
Obj   designate_in(Obj s);
void  stream_write(Obj s, const char *buf, size_t n);
void  stream_putc(Obj s, int c);
int   stream_getc(Obj s);
int   stream_peekc(Obj s);
void  stream_ungetc(Obj s, int c);
void  stream_flush(Obj s);
long  stream_position(Obj s);
extern long last_read_start;
int   stream_close(Obj s);
int   stream_kind(Obj s);
long  stream_file_position(Obj s);                 /* -1 when the stream has no position */
int   stream_set_file_position(Obj s, long pos);   /* 0 when it cannot be set */
long  stream_file_length(Obj s);                   /* -1 for a stream that is not a file */
int   stream_read_byte(Obj s);                     /* -1 at end of file */
void  stream_write_byte(Obj s, int b);
Obj   open_file_stream(const char *path, int output, int append);
const char *expand_tilde(const char *path);        /* "~" "~/x" "~user/x" -> home directory form; else PATH itself.  Rotating static buffers. */
extern Obj error_stream;   /* the stream a reader or end-of-file error is about (STREAM-ERROR-STREAM) */
Obj   open_file_stream_mode(const char *path, const char *mode);   /* fopen MODE: rb wb ab r+b w+b */
void  init_streams(void);

Obj   read_form(Obj stream, int *eof);          /* sets *eof=1 at EOF       */
int   reader_whitespace_p(int c);               /* whitespace[2] in the current readtable */
void  init_reader_prims(void);
Obj   read_form_recursive(Obj stream, int *eof); /* from a reader macro: keeps the backquote depth */
Obj   read_from_cstring(const char *s);

void  buf_init(Buf *b);
void  buf_free(Buf *b);
void  buf_put(Buf *b, const char *s, size_t n);
void  buf_put_cp(Buf *b, int c);                  /* a code point, as UTF-8 */
void  buf_put_str(Buf *b, Obj s);                 /* a string's characters, as UTF-8 */
void  buf_puts(Buf *b, const char *s);
void  buf_putc(Buf *b, int c);
void  print_to_buf(Buf *b, Obj o, int escape, int readable);
Obj   print_to_string(Obj o, int escape, int readable);
void  print_obj(Obj stream, Obj o, int escape);
void  format_double(Buf *b, double d);

/* ---- processes (proc.c) ------------------------------------------------ */
/* Lisp processes are threads that take turns holding one interpreter lock.  A process gives up the lock only
   at a VM safe point (CALL, TAILCALL, backward JMP: when NG_ATTENTION is set) or around a blocking system call
   (PROC_BLOCKING_BEGIN/END), so the GC's rules are unchanged: every live Obj is in rooted memory there. */
void  init_proc(void);
void  proc_attention(void);                    /* called by the VM at a safe point when ng_attention is set */
int   proc_blocking_begin(void);               /* release the lock for a blocking call (no unprotected Objs!) */
void  proc_blocking_end(int token);
void  init_prims_proc(void);
void  init_prims_gfx(void);

/* ---- repl ------------------------------------------------------------- */
int   run_toplevel(const char *name);
void  print_error_message(Obj msg);
int   load_file(const char *path, int verbose);
extern int  quit_requested;
extern int  quit_code;

#endif
