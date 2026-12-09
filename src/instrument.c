// Instrumenting parsed code: before every statement of every `{` (and of every function body, and
// every top-level expression) goes a probe, .External2(<rdap_probe>, <id>), whose id says where the
// statement is. The probe is where breakpoints, stepping and pausing stop the program. The
// statements keep their srcrefs (the probe gets its statement's), so printed functions, R's
// srcref tracking and tracebacks are unchanged.
#include "rdap.h"

#include <string.h>

static SEXP s_brace, s_function, s_srcref, s_srcfile, s_whole, s_dcolon, s_tcolon;
static SEXP s_if, s_for, s_while, s_repeat, s_parse_data, s_tokens;
static SEXP fn_external2, probe_symbol;
static int cur_file;

// calls whose arguments are code as data: left alone
static const char *quoting[] = {"quote", "bquote", "expression", "substitute", "alist", "~",
                                "expr", "exprs", "quo", "quos", "enquo", "enquos", "Quote"};
static SEXP s_quoting[sizeof quoting / sizeof *quoting];

void instrument_init(SEXP sym) {
  probe_symbol = sym;
  R_PreserveObject(sym);
  fn_external2 = Rf_findFun(Rf_install(".External2"), R_BaseEnv);
  s_brace = Rf_install("{");
  s_function = Rf_install("function");
  s_srcref = Rf_install("srcref");
  s_srcfile = Rf_install("srcfile");
  s_whole = Rf_install("wholeSrcref");
  s_dcolon = Rf_install("::");
  s_tcolon = Rf_install(":::");
  s_if = Rf_install("if");
  s_for = Rf_install("for");
  s_while = Rf_install("while");
  s_repeat = Rf_install("repeat");
  s_parse_data = Rf_install("parseData");
  s_tokens = Rf_install("tokens");
  for (size_t i = 0; i < sizeof quoting / sizeof *quoting; i++) s_quoting[i] = Rf_install(quoting[i]);
}

static bool is_quoting(SEXP head) {
  if (TYPEOF(head) == LANGSXP && (CAR(head) == s_dcolon || CAR(head) == s_tcolon) && Rf_length(head) == 3)
    head = CADDR(head); // rlang::expr
  if (TYPEOF(head) != SYMSXP) return false;
  for (size_t i = 0; i < sizeof s_quoting / sizeof *s_quoting; i++)
    if (head == s_quoting[i]) return true;
  return false;
}

static bool valid_srcref(SEXP ref) { return TYPEOF(ref) == INTSXP && XLENGTH(ref) >= 6; }

static SEXP mk_probe(SEXP ref) {
  const int *r = INTEGER(ref);
  int id = probe_new(cur_file, r[0], r[4], r[2], r[5]);
  SEXP sid = PROTECT(Rf_ScalarInteger(id));
  SEXP call = Rf_lang3(fn_external2, probe_symbol, sid);
  UNPROTECT(1);
  return call;
}

// { <probe for ref>; e }, with srcrefs
static SEXP probed_block(SEXP e, SEXP ref) {
  PROTECT(e);
  SEXP blk = PROTECT(Rf_allocLang(3));
  SETCAR(blk, s_brace);
  SETCADR(blk, mk_probe(ref));
  SETCADDR(blk, e);
  probe_set_expr(INTEGER(CADDR(CADR(blk)))[0], e);
  SEXP refs = PROTECT(Rf_allocVector(VECSXP, 3));
  for (int i = 0; i < 3; i++) SET_VECTOR_ELT(refs, i, ref);
  Rf_setAttrib(blk, s_srcref, refs);
  Rf_setAttrib(blk, s_srcfile, Rf_getAttrib(ref, s_srcfile));
  UNPROTECT(3);
  return blk;
}

static SEXP instr(SEXP e, SEXP ref);

static SEXP instr_args(SEXP e) {
  for (SEXP a = CDR(e); a != R_NilValue; a = CDR(a))
    if (TYPEOF(CAR(a)) == LANGSXP) SETCAR(a, instr(CAR(a), R_NilValue));
  return e;
}

// The parse data (getParseData()) of the file `ref` is in, if R kept it: where the parts of a statement
// are, which srcrefs don't say (only `{`'s statements have their own). An entry: line1, col1, line2,
// col2, terminal, token, id, parent.
static bool expr_token(const char *t) {
  return strcmp(t, "expr") == 0 || strcmp(t, "equal_assign") == 0 || strcmp(t, "expr_or_assign_or_help") == 0;
}

// the srcref of the k-th expression (from 1; -1: the last) of the statement `ref` spans, which starts
// with the keyword `kw` (if, for, function, ...); NULL if the parse data doesn't say
static SEXP part_ref(SEXP ref, int k, const char *kw) {
  SEXP srcfile = Rf_getAttrib(ref, s_srcfile);
  if (TYPEOF(srcfile) != ENVSXP) return NULL;
  SEXP pd = Rf_findVarInFrame3(srcfile, s_parse_data, TRUE);
  if (TYPEOF(pd) != INTSXP || XLENGTH(pd) % 8) return NULL;
  SEXP tokens = Rf_getAttrib(pd, s_tokens);
  R_xlen_t n = XLENGTH(pd) / 8;
  if (TYPEOF(tokens) != STRSXP || XLENGTH(tokens) != n) return NULL;
  const int *d = INTEGER(pd), *r = INTEGER(ref);
#define PD(i, f) d[8 * (i) + (f)]
  for (R_xlen_t i = 0; i < n; i++) { // the statement: an expression of that span...
    if (PD(i, 4) || PD(i, 0) != r[0] || PD(i, 1) != r[4] || PD(i, 2) != r[2] || PD(i, 3) != r[5]) continue;
    int id = PD(i, 6), nparts = 0;
    R_xlen_t first = -1, parts[64]; // ... its first token (kw), its expressions, in order
    for (R_xlen_t j = 0; j < n; j++) {
      if (PD(j, 7) != id) continue;
#define BEFORE(a, b) (PD(a, 0) < PD(b, 0) || (PD(a, 0) == PD(b, 0) && PD(a, 1) < PD(b, 1)))
      if (first < 0 || BEFORE(j, first)) first = j;
      if (PD(j, 4) || !expr_token(CHAR(STRING_ELT(tokens, j))) || nparts == 64) continue;
      int at = nparts++;
      for (; at > 0 && BEFORE(j, parts[at - 1]); at--) parts[at] = parts[at - 1];
      parts[at] = j;
#undef BEFORE
    }
    int which = k > 0 ? k - 1 : nparts - 1;
    R_xlen_t part = which >= 0 && which < nparts ? parts[which] : -1;
    if (first < 0 || part < 0 || !PD(first, 4) || strcmp(CHAR(STRING_ELT(tokens, first)), kw) != 0) continue;
    SEXP out = PROTECT(Rf_allocVector(INTSXP, 8));
    int *o = INTEGER(out); // (bytes: taken to be the columns)
    o[0] = o[6] = PD(part, 0);
    o[1] = o[4] = PD(part, 1);
    o[2] = o[7] = PD(part, 2);
    o[3] = o[5] = PD(part, 3);
    Rf_setAttrib(out, s_srcfile, srcfile);
    Rf_setAttrib(out, R_ClassSymbol, Rf_getAttrib(ref, R_ClassSymbol));
    UNPROTECT(1);
    return out;
  }
#undef PD
  return NULL;
}

// if/for/while/repeat whose body isn't a `{`: the body becomes { <probe>; body }, so that a loop like
// while (TRUE) i <- i + 1 can be paused, and a body on a line of its own can have breakpoints. Its
// srcref: from the parse data (else the statement's own). `ref`: the statement's srcref
static SEXP instr_control(SEXP e, SEXP ref) {
  SEXP head = CAR(e);
  const char *kw = head == s_if ? "IF" : head == s_for ? "FOR" : head == s_while ? "WHILE" : "REPEAT";
  int nargs = Rf_length(e) - 1, first_body = head == s_if ? 2 : nargs; // (if: then [, else])
  int i = 1;
  for (SEXP a = CDR(e); a != R_NilValue; a = CDR(a), i++) {
    SEXP x = CAR(a);
    if (i < first_body || (head == s_for && i < 3)) { // the condition, the loop's variable and sequence
      if (TYPEOF(x) == LANGSXP) SETCAR(a, instr(x, R_NilValue));
      continue;
    }
    if (TYPEOF(x) == LANGSXP && CAR(x) == s_brace) {
      SETCAR(a, instr(x, R_NilValue));
      continue;
    }
    SEXP part = part_ref(ref, head == s_if ? i : -1, kw);
    PROTECT(part ? part : R_NilValue);
    SETCAR(a, probed_block(instr(x, part ? part : R_NilValue), part ? part : ref));
    UNPROTECT(1);
  }
  return e;
}

static SEXP instr_block(SEXP e) {
  SEXP refs = Rf_getAttrib(e, s_srcref);
  int n = Rf_length(e) - 1; // statements
  if (n <= 0 || TYPEOF(refs) != VECSXP || XLENGTH(refs) != n + 1) return instr_args(e);
  PROTECT(refs);
  SEXP out = PROTECT(Rf_allocLang(1 + 2 * n));
  SEXP out_refs = PROTECT(Rf_allocVector(VECSXP, 1 + 2 * n));
  SETCAR(out, s_brace);
  SET_VECTOR_ELT(out_refs, 0, VECTOR_ELT(refs, 0));
  SEXP p = CDR(out), s = CDR(e);
  for (int k = 1; k <= n; k++, s = CDR(s)) {
    SEXP ref = VECTOR_ELT(refs, k);
    SETCAR(p, valid_srcref(ref) ? mk_probe(ref) : R_NilValue);
    SET_VECTOR_ELT(out_refs, 2 * k - 1, ref);
    int id = valid_srcref(ref) ? INTEGER(CADDR(CAR(p)))[0] : 0;
    p = CDR(p);
    SETCAR(p, instr(CAR(s), valid_srcref(ref) ? ref : R_NilValue));
    if (id) probe_set_expr(id, CAR(p));
    SET_VECTOR_ELT(out_refs, 2 * k, ref);
    p = CDR(p);
  }
  Rf_setAttrib(out, s_srcref, out_refs);
  Rf_setAttrib(out, s_srcfile, Rf_getAttrib(e, s_srcfile));
  Rf_setAttrib(out, s_whole, Rf_getAttrib(e, s_whole));
  UNPROTECT(3);
  return out;
}

// function(<formals>, <body>, <srcref>)
static SEXP instr_function(SEXP e) {
  SEXP body_cell = CDR(e) != R_NilValue ? CDDR(e) : R_NilValue;
  if (body_cell == R_NilValue) return e;
  SEXP body = CAR(body_cell);
  SEXP ref = CDR(body_cell) != R_NilValue ? CADR(body_cell) : R_NilValue;
  if (TYPEOF(body) == LANGSXP && CAR(body) == s_brace) {
    SETCAR(body_cell, instr(body, R_NilValue));
  } else if (valid_srcref(ref)) { // function(x) x + 1: { <probe>; x + 1 }
    SEXP part = part_ref(ref, -1, "FUNCTION");
    PROTECT(part ? part : R_NilValue);
    SETCAR(body_cell, probed_block(instr(body, part ? part : R_NilValue), ref));
    UNPROTECT(1);
  } else if (TYPEOF(body) == LANGSXP) {
    SETCAR(body_cell, instr(body, R_NilValue));
  }
  return e;
}

// `ref`: e's srcref, if it has one (a statement), else R_NilValue
static SEXP instr(SEXP e, SEXP ref) {
  if (TYPEOF(e) != LANGSXP) return e;
  SEXP head = CAR(e);
  if (is_quoting(head)) return e;
  if (head == s_brace) return instr_block(e);
  if (head == s_function) return instr_function(e);
  if (valid_srcref(ref) && (head == s_if || head == s_for || head == s_while || head == s_repeat))
    return instr_control(e, ref);
  if (TYPEOF(head) == LANGSXP) SETCAR(e, instr(head, R_NilValue)); // (function(x) {...})(1)
  return instr_args(e);
}

SEXP instrument_exprs(SEXP exprs, int file) {
  cur_file = file;
  R_xlen_t n = XLENGTH(exprs);
  SEXP refs = PROTECT(Rf_getAttrib(exprs, s_srcref));
  SEXP out = PROTECT(Rf_allocVector(EXPRSXP, n));
  for (R_xlen_t i = 0; i < n; i++) {
    SEXP ref = TYPEOF(refs) == VECSXP && i < XLENGTH(refs) ? VECTOR_ELT(refs, i) : R_NilValue;
    SEXP e = instr(VECTOR_ELT(exprs, i), valid_srcref(ref) ? ref : R_NilValue);
    SEXP blk = valid_srcref(ref) ? probed_block(e, ref) : e;
    SET_VECTOR_ELT(out, i, blk);
    if (blk != e) probe_set_toplevel(INTEGER(CADDR(CADR(blk)))[0]); // (a script's statement)
  }
  UNPROTECT(2);
  return out;
}

// a closure's body (with srcrefs: a function loaded from a file), instrumented; its probes in `file`
SEXP instrument_body(SEXP body, SEXP fn_srcref, int file) {
  cur_file = file;
  if (TYPEOF(body) == LANGSXP && CAR(body) == s_brace) return instr(body, R_NilValue);
  if (valid_srcref(fn_srcref)) { // function(x) x + 1
    SEXP part = part_ref(fn_srcref, -1, "FUNCTION");
    PROTECT(part ? part : R_NilValue);
    SEXP out = probed_block(instr(body, part ? part : R_NilValue), fn_srcref);
    UNPROTECT(1);
    return out;
  }
  return instr(body, R_NilValue);
}

// one parsed expression (a function(...) call, say), instrumented in place; its probes in `file`
SEXP instrument_call(SEXP e, int file) {
  cur_file = file;
  return instr(e, R_NilValue);
}

// .Call(rdap_instrument, <parsed file>, <its normalized path>)
SEXP rdap_instrument(SEXP exprs, SEXP path) {
  if (TYPEOF(exprs) != EXPRSXP || !Rf_isString(path) || XLENGTH(path) != 1)
    Rf_error("rdap_instrument: expected parsed code and a path");
  int file = file_register(CHAR(STRING_ELT(path, 0)));
  exprs = PROTECT(Rf_duplicate(exprs)); // (the program's own, from source(exprs = ...): left as they are)
  SEXP srcfile = Rf_getAttrib(exprs, s_srcfile);
  if (TYPEOF(srcfile) != ENVSXP) { // (source(exprs = ...): the srcrefs' srcfile)
    SEXP refs = Rf_getAttrib(exprs, s_srcref);
    if (TYPEOF(refs) == VECSXP && XLENGTH(refs) > 0) srcfile = Rf_getAttrib(VECTOR_ELT(refs, 0), s_srcfile);
  }
  if (TYPEOF(srcfile) == ENVSXP) Rf_defineVar(Rf_install("rdap_path"), path, srcfile); // (stack())
  SEXP out = PROTECT(instrument_exprs(exprs, file));
  file_instrumented(file);
  UNPROTECT(2);
  return out;
}
