/* vm_dataops.h -- the VM's data instructions: everything except calls, jumps and returns.
 *
 * Included inside the instruction switch of vm_execute (the interpreter loop) and of vm_step (one instruction executed on
 * behalf of native code, see jit.c), so the two cannot disagree.  The including function provides the locals sp, stk,
 * splim, base, consts, closure, fr, ip, pc and r, and the macros PUSH, OUT (store the stack pointer in the global VSP:
 * before anything that may read the stack, signal an error or allocate) and RELOAD (reload the stack pointer after Lisp
 * code may have run).  VSP and VSTACK name the locals sp and stk here (see vm.c). */
    case OP_CONST: { int k = ip[pc++]; PUSH(consts[k]); break; }
    case OP_LREF: { int i = ip[pc++]; PUSH(vstack[base + i]); break; }
    case OP_LSET: { int i = ip[pc++]; vstack[base + i] = vstack[--vsp]; break; }
    case OP_FREF: { int i = ip[pc++]; PUSH(SLOT(closure, 1 + i)); break; }
    case OP_GREF: {
      Obj s = consts[ip[pc++]];
      Obj v = SYM_VALUE(s);
      if (v == UNBOUND) { OUT(); lisp_error("The variable %s is unbound", STR_C(SYM_NAME(s))); }
      PUSH(v);
      break;
    }
    case OP_GSET: {
      Obj s = consts[ip[pc++]];
      if (UNFIX(SYM_FLAGS(s)) & SF_CONSTANT) { OUT(); lisp_error("Cannot assign to the constant %s", STR_C(SYM_NAME(s))); }
      SYM_VALUE(s) = vstack[--vsp]; WB(s, SYM_VALUE(s));
      break;
    }
    case OP_GFUN: {
      Obj s = consts[ip[pc++]];
      Obj f = SYM_FUNC(s);
      if (f == NIL) { OUT(); lisp_error("The function %s is undefined", STR_C(SYM_NAME(s))); }
      if (CONSP(f)) { OUT(); lisp_error("%s is a macro, not a function", STR_C(SYM_NAME(s))); }
      PUSH(f);
      break;
    }
    case OP_POP: vsp--; break;
    case OP_DUP: { Obj v = vstack[vsp - 1]; PUSH(v); break; }
    case OP_CLOSURE: {
      int k = ip[pc++], n = ip[pc++];
      OUT();
      Obj c = make_obj(T_CLOSURE, (size_t)(1 + n));
      SLOT(c, 0) = consts[k];
      for (int i = 0; i < n; i++) SLOT(c, 1 + i) = vstack[vsp - n + i];
      vsp -= n;
      PUSH(c);
      break;
    }
    case OP_BOX: OUT(); vstack[vsp - 1] = cons(vstack[vsp - 1], NIL); break;
    case OP_UNBOX: vstack[vsp - 1] = CAR(vstack[vsp - 1]); break;
    case OP_BOXSET: { Obj v = vstack[--vsp]; Obj b = vstack[vsp - 1]; CAR(b) = v; WB(b, v); vstack[vsp - 1] = v; break; }
    case OP_BIND: {
      Obj sym = consts[ip[pc++]], v = vstack[--vsp];
      if (spsp >= spec_size) { OUT(); lisp_error("special binding stack exhausted"); }
      specpdl[spsp].sym = sym; specpdl[spsp].old = SYM_VALUE(sym); spsp++;
      SYM_VALUE(sym) = v; WB(sym, v);
      break;
    }
    case OP_BINDFL: {
      Obj c = consts[ip[pc++]], s1 = CAR(c), v1 = CAR(CDR(c)), s2 = CDR(CDR(c));
      if (spsp + 2 > spec_size) { OUT(); lisp_error("special binding stack exhausted"); }
      specpdl[spsp].sym = s1; specpdl[spsp].old = SYM_VALUE(s1); spsp++;
      SYM_VALUE(s1) = v1; WB(s1, v1);
      Obj v2 = SYM_VALUE(s2);                    /* (s1 and s2 may be the same symbol: read after the first binding) */
      specpdl[spsp].sym = s2; specpdl[spsp].old = v2; spsp++;
      break;
    }
    case OP_UNBIND: {
      int n = ip[pc++];
      while (n-- > 0) { spsp--; Obj sym = specpdl[spsp].sym, old = specpdl[spsp].old; SYM_VALUE(sym) = old; WB(sym, old); }
      break;
    }
    case OP_SLIDE: { int n = ip[pc++]; Obj top = vstack[vsp - 1]; vsp -= n; vstack[vsp - 1] = top; break; }
    case OP_CAR: { Obj v = vstack[vsp - 1]; if (CONSP(v)) vstack[vsp - 1] = CAR(v); else { OUT(); vstack[vsp - 1] = car_of(v); } break; }
    case OP_CDR: { Obj v = vstack[vsp - 1]; if (CONSP(v)) vstack[vsp - 1] = CDR(v); else { OUT(); vstack[vsp - 1] = cdr_of(v); } break; }
    case OP_CONS: { Obj d = vstack[--vsp]; OUT(); vstack[vsp - 1] = cons(vstack[vsp - 1], d); break; }
    case OP_EQ: { Obj b = vstack[--vsp]; vstack[vsp - 1] = BOOL(vstack[vsp - 1] == b); break; }
    case OP_NOT: vstack[vsp - 1] = BOOL(vstack[vsp - 1] == NIL); break;
    case OP_ADD: {
      Obj b = vstack[--vsp], a = vstack[vsp - 1], s;
      if (FIXP(a) && FIXP(b) && !__builtin_add_overflow((SObj)a, (SObj)b, (SObj *)&s)) vstack[vsp - 1] = s;
      else if (FLONUMP(a) && FLONUMP(b)) { OUT(); vstack[vsp - 1] = make_flonum_fast(flonum_value_i(a) + flonum_value_i(b)); }
      else { OUT(); vstack[vsp - 1] = num_add(a, b); }
      break;
    }
    case OP_SUB: {
      Obj b = vstack[--vsp], a = vstack[vsp - 1], s;
      if (FIXP(a) && FIXP(b) && !__builtin_sub_overflow((SObj)a, (SObj)b, (SObj *)&s)) vstack[vsp - 1] = s;
      else if (FLONUMP(a) && FLONUMP(b)) { OUT(); vstack[vsp - 1] = make_flonum_fast(flonum_value_i(a) - flonum_value_i(b)); }
      else { OUT(); vstack[vsp - 1] = num_sub(a, b); }
      break;
    }
#define CMPOP(OPC, OP) \
    case OPC: { Obj b = vstack[--vsp], a = vstack[vsp - 1]; \
      if (FIXP(a) && FIXP(b)) { vstack[vsp - 1] = BOOL((SObj)a OP (SObj)b); } \
      else if (FLONUMP(a) && FLONUMP(b) && flonum_value_i(a) == flonum_value_i(a) && flonum_value_i(b) == flonum_value_i(b)) \
        { vstack[vsp - 1] = BOOL(flonum_value_i(a) OP flonum_value_i(b)); }       /* (not a NaN: the library treats a NaN as equal to anything) */ \
      else { OUT(); vstack[vsp - 1] = BOOL(num_cmp(a, b) OP 0); } \
      break; }
    CMPOP(OP_LT, <)
    CMPOP(OP_GT, >)
    CMPOP(OP_LE, <=)
    CMPOP(OP_GE, >=)
    case OP_NUMEQ: { Obj b = vstack[--vsp], a = vstack[vsp - 1];
      if (FIXP(a) && FIXP(b)) vstack[vsp - 1] = BOOL(a == b); else { OUT(); vstack[vsp - 1] = BOOL(num_equal(a, b)); }
      break; }
    case OP_MUL: {
      Obj b = vstack[--vsp], a = vstack[vsp - 1]; SObj p;
      if (FIXP(a) && FIXP(b) && !__builtin_mul_overflow(UNFIX(a), UNFIX(b), &p) && FIX_FITS(p)) vstack[vsp - 1] = FIX(p);
      else if (FLONUMP(a) && FLONUMP(b)) { OUT(); vstack[vsp - 1] = make_flonum_fast(flonum_value_i(a) * flonum_value_i(b)); }
      else { OUT(); vstack[vsp - 1] = num_mul(a, b); }
      break;
    }
    /* ---- specialised operations (operand types established by the compiler) ---- */
    case OP_ADDFX: { Obj b = vstack[--vsp]; vstack[vsp - 1] = (Obj)((uint64_t)vstack[vsp - 1] + (uint64_t)b); break; }
    case OP_SUBFX: { Obj b = vstack[--vsp]; vstack[vsp - 1] = (Obj)((uint64_t)vstack[vsp - 1] - (uint64_t)b); break; }
    case OP_MULFX: { Obj b = vstack[--vsp]; vstack[vsp - 1] = (Obj)((uint64_t)vstack[vsp - 1] * (uint64_t)((SObj)b >> 3)); break; }
    case OP_INCFX: vstack[vsp - 1] = (Obj)((uint64_t)vstack[vsp - 1] + 8); break;
    case OP_DECFX: vstack[vsp - 1] = (Obj)((uint64_t)vstack[vsp - 1] - 8); break;
#define CMPFX(OPC, OP) case OPC: { Obj b = vstack[--vsp]; vstack[vsp - 1] = BOOL((SObj)vstack[vsp - 1] OP (SObj)b); break; }
    CMPFX(OP_LTFX, <) CMPFX(OP_GTFX, >) CMPFX(OP_LEFX, <=) CMPFX(OP_GEFX, >=) CMPFX(OP_NUMEQFX, ==)
    case OP_LOGANDFX: { Obj b = vstack[--vsp]; vstack[vsp - 1] &= b; break; }
    case OP_LOGIORFX: { Obj b = vstack[--vsp]; vstack[vsp - 1] |= b; break; }
    case OP_LOGXORFX: { Obj b = vstack[--vsp]; vstack[vsp - 1] ^= b; break; }
    case OP_REMFX: {
      SObj y = UNFIX(vstack[--vsp]);
      if (y == 0) { OUT(); lisp_error("Division by zero"); }
      vstack[vsp - 1] = FIX(UNFIX(vstack[vsp - 1]) % y);
      break;
    }
    case OP_MODFX: {
      SObj y = UNFIX(vstack[--vsp]);
      if (y == 0) { OUT(); lisp_error("Division by zero"); }
      SObj r = UNFIX(vstack[vsp - 1]) % y;
      if (r != 0 && ((r < 0) != (y < 0))) r += y;
      vstack[vsp - 1] = FIX(r);
      break;
    }
    case OP_ASHFX: {
      int k = ip[pc++];
      uint64_t w = (uint64_t)vstack[vsp - 1];
      if (k >= 0) vstack[vsp - 1] = (Obj)(k >= 64 ? 0 : w << k);
      else { int s = -k > 63 ? 63 : -k; vstack[vsp - 1] = (Obj)((uint64_t)((SObj)w >> s) & ~(uint64_t)7); }
      break;
    }
    case OP_ADDFL: { Obj b = vstack[--vsp]; OUT(); vstack[vsp - 1] = make_flonum_fast(flonum_value_i(vstack[vsp - 1]) + flonum_value_i(b)); break; }
    case OP_SUBFL: { Obj b = vstack[--vsp]; OUT(); vstack[vsp - 1] = make_flonum_fast(flonum_value_i(vstack[vsp - 1]) - flonum_value_i(b)); break; }
    case OP_MULFL: { Obj b = vstack[--vsp]; OUT(); vstack[vsp - 1] = make_flonum_fast(flonum_value_i(vstack[vsp - 1]) * flonum_value_i(b)); break; }
    case OP_DIVFL: {
      double d = flonum_value_i(vstack[--vsp]);
      if (d == 0.0) { OUT(); lisp_error("Division by zero"); }
      OUT(); vstack[vsp - 1] = make_flonum_fast(flonum_value_i(vstack[vsp - 1]) / d);
      break;
    }
#define CMPFL(OPC, OP) case OPC: { double b = flonum_value_i(vstack[--vsp]); vstack[vsp - 1] = BOOL(flonum_value_i(vstack[vsp - 1]) OP b); break; }
    CMPFL(OP_LTFL, <) CMPFL(OP_GTFL, >) CMPFL(OP_LEFL, <=) CMPFL(OP_GEFL, >=) CMPFL(OP_NUMEQFL, ==)
    case OP_FIXTOFL: OUT(); vstack[vsp - 1] = make_flonum_fast((double)UNFIX(vstack[vsp - 1])); break;
    case OP_CARX: vstack[vsp - 1] = CAR(vstack[vsp - 1]); break;
    case OP_CDRX: vstack[vsp - 1] = CDR(vstack[vsp - 1]); break;
    case OP_SVREF: {                    /* AREF / SVREF on one subscript; anything but a simple vector goes the generic way */
      Obj i = vstack[--vsp], x = vstack[vsp - 1];
      if (VECTORP(x) && FIXP(i) && (uint64_t)UNFIX(i) < OBJ_NWORDS(x)) vstack[vsp - 1] = SLOT(x, UNFIX(i));
      else { OUT(); vstack[vsp - 1] = ng_aref2(x, i); }
      break;
    }
    case OP_SVREFX: { Obj i = vstack[--vsp]; vstack[vsp - 1] = SLOT(vstack[vsp - 1], UNFIX(i)); break; }
    case OP_SVSET: {
      Obj x = vstack[--vsp], i = vstack[vsp - 1], v = vstack[vsp - 2];
      if (VECTORP(v) && FIXP(i) && (uint64_t)UNFIX(i) < OBJ_NWORDS(v)) { SLOT(v, UNFIX(i)) = x; WB(v, x); }
      else { OUT(); x = ng_aset3(v, i, x); }
      vsp--; vstack[vsp - 1] = x;
      break;
    }
    case OP_SVSETX: {
      Obj x = vstack[--vsp], i = vstack[vsp - 1], v = vstack[vsp - 2];
      SLOT(v, UNFIX(i)) = x; WB(v, x);
      vsp--; vstack[vsp - 1] = x;
      break;
    }
    case OP_SCHAR: {
      Obj i = vstack[--vsp], s = vstack[vsp - 1];
      if (STRINGP(s) && FIXP(i) && (uint64_t)UNFIX(i) < str_len(s)) vstack[vsp - 1] = MK_CHAR(str_ref(s, (size_t)UNFIX(i)));
      else { OUT(); vstack[vsp - 1] = ng_aref2(s, i); }
      break;
    }
    case OP_CHKFIX: if (!FIXP(vstack[vsp - 1])) { OUT(); type_error("FIXNUM", vstack[vsp - 1]); } break;
    case OP_CHKRANGE: {
      Obj c = consts[ip[pc++]], x = vstack[vsp - 1];
      if (!FIXP(x) || (SObj)x < (SObj)CAR(c) || (SObj)x > (SObj)CDR(c)) {
        char what[96];
        snprintf(what, sizeof what, "(INTEGER %ld %ld)", (long)UNFIX(CAR(c)), (long)UNFIX(CDR(c)));
        OUT(); type_error(what, x);
      }
      break;
    }
    case OP_CHKTYPE: {
      int tc = ip[pc++]; Obj v = vstack[vsp - 1]; int ok;
      switch (tc) {
      case TC_FIXNUM: ok = FIXP(v); break;
      case TC_INTEGER: ok = is_integer(v); break;
      case TC_FLONUM: ok = FLONUMP(v); break;
      case TC_REAL: ok = FIXP(v) || FLONUMP(v) || IS_TYPE(v, T_BIGNUM) || IS_TYPE(v, T_RATIO); break;
      case TC_NUMBER: ok = is_number(v); break;
      case TC_CONS: ok = CONSP(v); break;
      case TC_LIST: ok = LISTP(v); break;
      case TC_SYMBOL: ok = SYMBOLP(v); break;
      case TC_NULL: ok = v == NIL; break;
      case TC_STRING: ok = STRINGP(v); break;
      case TC_SVEC: ok = VECTORP(v); break;
      case TC_CHAR: ok = CHARP(v); break;
      case TC_DVEC: ok = simple_dvec_p(v); break;
      case TC_DMAT: ok = simple_dmat_p(v); break;
      default: ok = 0;
      }
      if (!ok) {
        static const char *const names[] = { "FIXNUM", "INTEGER", "DOUBLE-FLOAT", "REAL", "NUMBER", "CONS", "LIST", "SYMBOL",
                                             "NULL", "STRING", "SIMPLE-VECTOR", "CHARACTER",
                                             "(SIMPLE-ARRAY DOUBLE-FLOAT (*))", "(SIMPLE-ARRAY DOUBLE-FLOAT (* *))" };
        OUT(); type_error(tc >= 0 && tc < TC_COUNT ? names[tc] : "?", v);
      }
      break;
    }
    case OP_WRAP: {
      int k = ip[pc++]; Obj x = vstack[vsp - 1];
      if (FIXP(x)) {
        SObj v = UNFIX(x);
        switch (k) {
        case 0: vstack[vsp - 1] = FIX((int8_t)v); goto wrap_done;
        case 1: vstack[vsp - 1] = FIX((uint8_t)v); goto wrap_done;
        case 2: vstack[vsp - 1] = FIX((int16_t)v); goto wrap_done;
        case 3: vstack[vsp - 1] = FIX((uint16_t)v); goto wrap_done;
        case 4: vstack[vsp - 1] = FIX((int32_t)v); goto wrap_done;
        case 5: vstack[vsp - 1] = FIX((uint32_t)v); goto wrap_done;
        case 6: goto wrap_done;                         /* every fixnum is a valid signed 64-bit value */
        case 7: if (v >= 0) goto wrap_done; break;      /* a negative fixnum becomes a bignum: slow path */
        }
      }
      fr->pc = pc; OUT();
      { Obj fn = wrap_fn(k); PUSH(fn); PUSH(x); }
      OUT();
      r = apply_stack(1);
      RELOAD();
      vstack[vsp - 1] = r;
    wrap_done:
      break;
    }
    case OP_CHKUNDEF: {
      Obj c = consts[ip[pc++]];
      if (vstack[vsp - 1] == CAR(c)) {
        fr->pc = pc; OUT();
        { Obj fn = SYM_FUNC(CAR(CDR(c))), arg = CDR(CDR(c)); PUSH(fn); PUSH(arg); }
        OUT();
        r = apply_stack(1);
        RELOAD();
        vstack[vsp - 1] = r;
      }
      break;
    }
    case OP_IXCHK: {                                    /* ( subscript -- offset ) */
      Obj c = consts[ip[pc++]], x = vstack[vsp - 1], rest = CDR(c), hi = CAR(rest);
      if (FIXP(x) && (SObj)x >= (SObj)CAR(c) && (hi == NIL || (SObj)x <= (SObj)hi)) {
        SObj off;                                       /* X-LO of two tagged fixnums */
        if (!__builtin_sub_overflow((SObj)x, (SObj)CAR(c), &off)) vstack[vsp - 1] = (Obj)off;
        else { OUT(); vstack[vsp - 1] = num_sub(x, CAR(c)); }   /* in range but too big for a fixnum: a bignum offset */
        break;
      }
      fr->pc = pc; OUT();
      { Obj fn = SYM_FUNC(CAR(CDR(rest))), lo = CAR(c), name = CDR(CDR(rest)); PUSH(fn); PUSH(x); PUSH(lo); PUSH(hi); PUSH(name); }
      OUT();
      r = apply_stack(4);
      RELOAD();
      vstack[vsp - 1] = r;
      break;
    }
    case OP_DIV: {                                      /* ( a b -- a/b ): two flonums and a non-zero divisor inline, else the function */
      Obj b = vstack[vsp - 1], a = vstack[vsp - 2];
      if (FLONUMP(a) && FLONUMP(b) && flonum_value_i(b) != 0.0) {
        vsp--; OUT(); vstack[vsp - 1] = make_flonum_fast(flonum_value_i(a) / flonum_value_i(b));
        break;
      }
      fr->pc = pc; OUT();
      r = slow_call("/", 2);
      RELOAD();
      vsp--; vstack[vsp - 1] = r;
      break;
    }
    case OP_SQRT: {                                     /* ( x -- r ): a non-negative flonum inline (a negative one is a complex number) */
      Obj x = vstack[vsp - 1];
      if (FLONUMP(x) && flonum_value_i(x) >= 0.0) { OUT(); vstack[vsp - 1] = make_flonum_fast(sqrt(flonum_value_i(x))); break; }
      fr->pc = pc; OUT();
      r = slow_call("SQRT", 1);
      RELOAD();
      vstack[vsp - 1] = r;
      break;
    }
    case OP_ROUND32: {                                  /* ( x -- r ): a flonum rounded to single precision */
      Obj x = vstack[vsp - 1];
      if (FLONUMP(x)) { OUT(); vstack[vsp - 1] = make_flonum_fast((double)(float)flonum_value_i(x)); break; }
      fr->pc = pc; OUT();
      r = slow_call("%ROUND32", 1);
      RELOAD();
      vstack[vsp - 1] = r;
      break;
    }
    case OP_ZEROP: {                                    /* ( x -- bool ) */
      Obj x = vstack[vsp - 1];
      if (FIXP(x)) { vstack[vsp - 1] = BOOL(x == FIX(0)); break; }
      if (FLONUMP(x)) {
        double d = flonum_value_i(x);
        if (d == 0.0) { vstack[vsp - 1] = TT; break; }
        if (d != 0.0) { vstack[vsp - 1] = NIL; break; }   /* (a NaN falls through to the function) */
      }
      fr->pc = pc; OUT();
      r = slow_call("ZEROP", 1);
      RELOAD();
      vstack[vsp - 1] = r;
      break;
    }
    case OP_FLOAT1: case OP_FLOAT2: {                   /* ( x -- f ) and ( x proto -- f ) */
      int two = ip[pc - 1] == OP_FLOAT2;
      Obj x = vstack[vsp - 1 - two];
      if (FLONUMP(x)) { vsp -= two; break; }
      if (FIXP(x)) { vsp -= two; OUT(); vstack[vsp - 1] = make_flonum_fast((double)UNFIX(x)); break; }
      fr->pc = pc; OUT();
      r = slow_call("FLOAT", 1 + two);
      RELOAD();
      vsp -= two; vstack[vsp - 1] = r;
      break;
    }
    case OP_DVREF: {                                    /* ( v i -- x ): a float, or a type error */
      Obj i = vstack[vsp - 1], v = vstack[vsp - 2];
      if (IS_TYPE(v, T_ADVEC) && SLOT(v, AV_DISP) == NIL && VECTORP(SLOT(v, AV_DATA)) && FIXP(i) &&
          (uint64_t)UNFIX(i) < OBJ_NWORDS(SLOT(v, AV_DATA))) {
        Obj e = SLOT(SLOT(v, AV_DATA), UNFIX(i));
        if (FLONUMP(e)) { vsp--; vstack[vsp - 1] = e; break; }
      }
      fr->pc = pc; OUT();
      r = slow_call("AREF", 2);
      RELOAD();
      if (!FLONUMP(r)) { OUT(); type_error("DOUBLE-FLOAT", r); }
      vsp--; vstack[vsp - 1] = r;
      break;
    }
    case OP_DVSET: {                                    /* ( v i x -- x ) */
      Obj x = vstack[vsp - 1], i = vstack[vsp - 2], v = vstack[vsp - 3];
      if (IS_TYPE(v, T_ADVEC) && SLOT(v, AV_DISP) == NIL && VECTORP(SLOT(v, AV_DATA)) && FIXP(i) && FLONUMP(x) &&
          (SLOT(v, AV_ETYPE) == FIX(AE_DOUBLE) || SLOT(v, AV_ETYPE) == FIX(AE_SINGLE)) && (uint64_t)UNFIX(i) < OBJ_NWORDS(SLOT(v, AV_DATA))) {
        Obj d = SLOT(v, AV_DATA);
        SLOT(d, UNFIX(i)) = x; WB(d, x);
        vsp -= 2; vstack[vsp - 1] = x;
        break;
      }
      fr->pc = pc; OUT();
      r = slow_call("%ASET", 3);
      RELOAD();
      vsp -= 2; vstack[vsp - 1] = r;
      break;
    }
    case OP_AREF2F: {                                   /* ( a i j -- x ): AREF2 whose result is a float, or a type error */
      Obj j = vstack[vsp - 1], i = vstack[vsp - 2], a = vstack[vsp - 3];
      SObj idx = md2_index(a, i, j);
      if (idx >= 0) {
        Obj e = SLOT(SLOT(a, AR_DATA), idx);
        if (FLONUMP(e)) { vsp -= 2; vstack[vsp - 1] = e; break; }
      }
      fr->pc = pc; OUT();
      r = slow_call("AREF", 3);
      RELOAD();
      if (!FLONUMP(r)) { OUT(); type_error("DOUBLE-FLOAT", r); }
      vsp -= 2; vstack[vsp - 1] = r;
      break;
    }
    case OP_DVREFX: {                                   /* the array trusted; the subscript checked */
      Obj i = vstack[vsp - 1], d = SLOT(vstack[vsp - 2], AV_DATA);
      if (FIXP(i) && (uint64_t)UNFIX(i) < OBJ_NWORDS(d)) { vsp--; vstack[vsp - 1] = SLOT(d, UNFIX(i)); break; }
      fr->pc = pc; OUT();
      r = slow_call("AREF", 2);
      RELOAD();
      if (!FLONUMP(r)) { OUT(); type_error("DOUBLE-FLOAT", r); }
      vsp--; vstack[vsp - 1] = r;
      break;
    }
    case OP_DVSETX: {                                   /* the array trusted; the subscript and the value checked */
      Obj x = vstack[vsp - 1], i = vstack[vsp - 2], d = SLOT(vstack[vsp - 3], AV_DATA);
      if (FIXP(i) && FLONUMP(x) && (uint64_t)UNFIX(i) < OBJ_NWORDS(d)) {
        SLOT(d, UNFIX(i)) = x; WB(d, x);
        vsp -= 2; vstack[vsp - 1] = x;
        break;
      }
      fr->pc = pc; OUT();
      r = slow_call("%ASET", 3);
      RELOAD();
      vsp -= 2; vstack[vsp - 1] = r;
      break;
    }
    case OP_AREF2FX: {                                  /* the array trusted; the subscripts checked */
      Obj j = vstack[vsp - 1], i = vstack[vsp - 2], a = vstack[vsp - 3];
      Obj dims = SLOT(a, AR_DIMS), d0 = CAR(dims), d1 = CAR(CDR(dims));
      if (FIXP(i) && FIXP(j) && (uint64_t)UNFIX(i) < (uint64_t)UNFIX(d0) && (uint64_t)UNFIX(j) < (uint64_t)UNFIX(d1)) {
        vsp -= 2; vstack[vsp - 1] = SLOT(SLOT(a, AR_DATA), UNFIX(i) * UNFIX(d1) + UNFIX(j));
        break;
      }
      fr->pc = pc; OUT();
      r = slow_call("AREF", 3);
      RELOAD();
      if (!FLONUMP(r)) { OUT(); type_error("DOUBLE-FLOAT", r); }
      vsp -= 2; vstack[vsp - 1] = r;
      break;
    }
    case OP_AREF2: {                                    /* ( a i j -- x ) */
      Obj j = vstack[vsp - 1], i = vstack[vsp - 2], a = vstack[vsp - 3];
      SObj idx = md2_index(a, i, j);
      if (idx >= 0) { vsp -= 2; vstack[vsp - 1] = SLOT(SLOT(a, AR_DATA), idx); break; }
      fr->pc = pc; OUT();
      r = slow_call("AREF", 3);
      RELOAD();
      vsp -= 2; vstack[vsp - 1] = r;
      break;
    }
    case OP_ASET2: {                                    /* ( a i j v -- v ) */
      Obj v = vstack[vsp - 1], j = vstack[vsp - 2], i = vstack[vsp - 3], a = vstack[vsp - 4];
      SObj idx = md2_index(a, i, j);
      if (idx >= 0 && ng_etype_ok(SLOT(a, AR_ETYPE), v)) {
        Obj d = SLOT(a, AR_DATA);
        SLOT(d, idx) = v; WB(d, v);
        vsp -= 3; vstack[vsp - 1] = v;
        break;
      }
      fr->pc = pc; OUT();
      r = slow_call("%ASET", 4);
      RELOAD();
      vsp -= 3; vstack[vsp - 1] = r;
      break;
    }
    case OP_CAREF: case OP_CAREFAGG: {                  /* ( array index -- element ) */
      Obj i = vstack[vsp - 1], a = vstack[vsp - 2];
      if (VECTORP(a) && FIXP(i) && UNFIX(i) >= 0 && UNFIX(i) < (SObj)OBJ_NWORDS(a) - 1) {
        Obj e = SLOT(a, UNFIX(i));
        if (!SYMBOLP(e)) { vsp--; vstack[vsp - 1] = e; break; }
      }
      fr->pc = pc; OUT();
      r = slow_call(ip[pc - 1] == OP_CAREF ? "%CR-AREF" : "%CR-AREF-AGG", 2);
      RELOAD();
      vsp--; vstack[vsp - 1] = r;
      break;
    }
    case OP_CASET: {                                    /* ( array index value -- value ) */
      Obj v = vstack[vsp - 1], i = vstack[vsp - 2], a = vstack[vsp - 3];
      if (VECTORP(a) && FIXP(i) && UNFIX(i) >= 0 && UNFIX(i) < (SObj)OBJ_NWORDS(a) - 1 && !SYMBOLP(SLOT(a, UNFIX(i)))) {
        SLOT(a, UNFIX(i)) = v; WB(a, v);
        vsp -= 2; vstack[vsp - 1] = v;
        break;
      }
      fr->pc = pc; OUT();
      r = slow_call("%CR-ASET", 3);
      RELOAD();
      vsp -= 2; vstack[vsp - 1] = r;
      break;
    }
    case OP_CDIV: case OP_CREM: {                       /* ( a b -- quotient-or-remainder ), truncating */
      Obj b = vstack[vsp - 1], a = vstack[vsp - 2];
      if (FIXP(a) && FIXP(b) && b != FIX(0)) {
        SObj x = UNFIX(a), y = UNFIX(b);
        if (ip[pc - 1] == OP_CREM) { vsp--; vstack[vsp - 1] = FIX(x % y); break; }
        SObj q = x / y;                                 /* most-negative-fixnum / -1 is 2^60: a bignum, so slow path */
        if (FIX_FITS(q)) { vsp--; vstack[vsp - 1] = FIX(q); break; }
      }
      fr->pc = pc; OUT();
      r = slow_call(ip[pc - 1] == OP_CDIV ? "%CR-DIV" : "%CR-REM", 2);
      RELOAD();
      vsp--; vstack[vsp - 1] = r;
      break;
    }
#undef CMPOP
#undef CMPFX
#undef CMPFL
