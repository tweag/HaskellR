// Copyright: (C) 2013 Amgen, Inc.

#include "missing_r.h"
#include <R.h>
#include <R_ext/Rdynload.h>

R_xlen_t inline_r_truelength(SEXP x)
{
#if R_VERSION >= R_Version(4, 6, 0)
	return R_isResizable(x) ? R_maxLength(x) : 0;
#else
	return TRUELENGTH(x);
#endif
}

SEXP inline_r_findvar(SEXP sym, SEXP env)
{
#if R_VERSION >= R_Version(4, 6, 0)
	return R_getVarEx(sym, env, TRUE, R_UnboundValue);
#else
	return Rf_findVar(sym, env);
#endif
}

void *inline_r_dataptr(SEXP x)
{
	switch (TYPEOF(x)) {
	case LGLSXP:  return LOGICAL(x);
	case INTSXP:  return INTEGER(x);
	case REALSXP: return REAL(x);
	case CPLXSXP: return COMPLEX(x);
	case RAWSXP:  return RAW(x);
	default:      return (void *) DATAPTR_RO(x);
	}
}

static void freeHsSEXP(SEXP extPtr)
{
	hs_free_fun_ptr(R_ExternalPtrAddr(extPtr));
}

SEXP funPtrToSEXP(DL_FUNC pf)
{
	static SEXP callsym, functionsym, nativesym;
	if(!callsym) callsym = install(".Call");
	if(!functionsym) functionsym = install("function");
	if(!nativesym) nativesym = install("native symbol");
	SEXP value, formals;

	PROTECT(value = R_MakeExternalPtr(pf, nativesym, R_NilValue));
	R_RegisterCFinalizerEx(value, freeHsSEXP, TRUE);
	PROTECT(value = lang3(callsym, value, R_DotsSymbol));
	PROTECT(formals = CONS(R_MissingArg, R_NilValue));
	SET_TAG(formals, R_DotsSymbol);
	PROTECT(value = lang4(functionsym, formals, value, R_NilValue));
	UNPROTECT(4);
	return value;
}

// XXX Initializing isRInitialized to 0 here causes GHCi to fail with
// a linking error in Windows x64. But initializing to 2 poses no
// problem!
int isRInitialized = 2;

HsStablePtr rVariables;


// List the prototypes of functions and variables that inline-r
// uses from R. The purpose of this is to catch changes in the
// C interface when upgrading R.
#include <Rembedded.h>
int Rf_initEmbeddedR(int, char**);
void Rf_endEmbeddedR(int);

#ifndef mingw32_HOST_OS
#include <R_ext/eventloop.h>
static void test_R_PolledEvents(){ void (*a)(void) = R_PolledEvents; };
static void test_R_wait_usec(){ int *a = &R_wait_usec; };

static void test_R_InputHandlers(){ InputHandler *a = R_InputHandlers; };
fd_set *R_checkActivity(int usec, int ignore_stdin);
void R_runHandlers(InputHandler *handlers, fd_set *mask);
InputHandler *addInputHandler(InputHandler *handlers, int fd, InputHandlerProc handler, int activity);
int removeInputHandler(InputHandler **handlers, InputHandler *it);

#include <Rinterface.h>
static void test_R_Interactive(){
    Rboolean *a = &R_Interactive;
    int i=0;
    *a=i;
};
static void test_R_SignalHandlers(){ int *a = &R_SignalHandlers; };
#endif

int TYPEOF(SEXP x);
static void test_R_NilValue(){ SEXP *a = &R_NilValue; };
static void test_R_UnboundValue(){ SEXP *a = &R_UnboundValue; };
static void test_R_MissingArg(){ SEXP *a = &R_MissingArg; };
static void test_R_BaseEnv(){ SEXP *a = &R_BaseEnv; };
static void test_R_EmptyEnv(){ SEXP *a = &R_EmptyEnv; };
static void test_R_GlobalEnv(){ SEXP *a = &R_GlobalEnv; };

#include <R_ext/GraphicsEngine.h>
static void test_R_interrupts_pending(){ int *a = &R_interrupts_pending; };
int OBJECT(SEXP x);
int NAMED(SEXP x);
int LEVELS(SEXP x);
int RDEBUG(SEXP x);
SEXP ATTRIB(SEXP x);
void SET_ATTRIB(SEXP, SEXP);
SEXP Rf_getAttrib(SEXP, SEXP);
Rboolean Rf_isS4(SEXP x);

#include <R_ext/Parse.h>
static void test_ParseStatus() { ParseStatus a = (int)0; };
SEXP R_ParseVector(SEXP, int, ParseStatus*, SEXP);

// These variables are not in header files!
extern void (*Rg_PolledEvents)(void);
static void test_Rg_PolledEvents(){ void (*a)(void) = Rg_PolledEvents; };
extern int Rg_wait_usec;
static void test_Rg_wait_usec(){ int *a = &Rg_wait_usec; };
extern int R_PPStackTop;
static void test_R_PPStackTop(){ int *a = &R_PPStackTop; };

/* ---------------------------------------------------------------------------
 * Fallible R API calls.
 *
 * R signals errors by longjmp. Calling such an API directly from Haskell would
 * unwind through GHC stack frames and corrupt the RTS, so these wrappers run
 * each operation inside R_ToplevelExec. Failures are reported through *failed
 * and the error message is left in R's error buffer (R_curErrorBuf).
 *
 * Trampoline pattern: C has no closures, so each call shape uses a
 * stack-allocated context struct holding a function pointer, the arguments and
 * a result slot. R_ToplevelExec invokes a void (*)(void *) thunk (the *_body
 * function) with a pointer to that context; the thunk calls the R API through
 * the function pointer and stores the result. The accompanying *_run or public
 * wrapper then extracts the result and returns the failure status. An R error
 * longjmps back to R_ToplevelExec inside the C frame, rather than through
 * Haskell frames. Helpers such as inline_r_sexp2_* and inline_r_sexp3_* are
 * instantiations of this pattern for common argument shapes.
 * ------------------------------------------------------------------------- */

static int inline_r_toplevel_call(void (*fun)(void *), void *data)
{
	return R_ToplevelExec(fun, data) ? 0 : 1;
}

typedef SEXP (*inline_r_sexp2_fn)(SEXP, SEXP);
struct inline_r_sexp2_call { inline_r_sexp2_fn fn; SEXP a; SEXP b; SEXP result; };

static void inline_r_sexp2_body(void *data)
{
	struct inline_r_sexp2_call *c = (struct inline_r_sexp2_call *) data;
	c->result = c->fn(c->a, c->b);
}

static int inline_r_sexp2_run(inline_r_sexp2_fn fn, SEXP a, SEXP b, SEXP *result)
{
	struct inline_r_sexp2_call c = { fn, a, b, R_NilValue };
	int failed = inline_r_toplevel_call(inline_r_sexp2_body, &c);
	*result = c.result;
	return failed;
}

typedef SEXP (*inline_r_sexp3_fn)(SEXP, SEXP, SEXP);
struct inline_r_sexp3_call { inline_r_sexp3_fn fn; SEXP a; SEXP b; SEXP c; SEXP result; };

static void inline_r_sexp3_body(void *data)
{
	struct inline_r_sexp3_call *c = (struct inline_r_sexp3_call *) data;
	c->result = c->fn(c->a, c->b, c->c);
}

static int inline_r_sexp3_run(inline_r_sexp3_fn fn, SEXP a, SEXP b, SEXP c, SEXP *result)
{
	struct inline_r_sexp3_call call = { fn, a, b, c, R_NilValue };
	int failed = inline_r_toplevel_call(inline_r_sexp3_body, &call);
	*result = call.result;
	return failed;
}

SEXP inline_r_setAttrib(SEXP x, SEXP name, SEXP value, int *failed)
{
	SEXP result = R_NilValue;
	*failed = inline_r_sexp3_run(Rf_setAttrib, x, name, value, &result);
	return result;
}

SEXP inline_r_findFun(SEXP sym, SEXP env, int *failed)
{
	SEXP result = R_NilValue;
	*failed = inline_r_sexp2_run(Rf_findFun, sym, env, &result);
	return result;
}

/* 5. Special case: protect.
 *
 * Rf_protect increases R's protection stack. R_ToplevelExec's own cleanup
 * removes the top entries of that stack, so a successful protect inside it
 * would be undone. Probe whether one slot is available inside R_ToplevelExec
 * (balancing the probe), then perform the real protect once safely outside.
 * This preserves the protection while still catching a stack-overflow error. */
struct inline_r_protect_call { SEXP x; };

static void inline_r_protect_body(void *data)
{
	struct inline_r_protect_call *c = (struct inline_r_protect_call *) data;
	Rf_protect(c->x);
	Rf_unprotect(1);
}

SEXP inline_r_protect(SEXP x, int *failed)
{
	struct inline_r_protect_call c = { x };
	*failed = inline_r_toplevel_call(inline_r_protect_body, &c);
	if (*failed)
		return R_NilValue;
	return Rf_protect(x);
}

struct inline_r_allocVector_call { SEXPTYPE type; R_xlen_t n; SEXP result; };

static void inline_r_allocVector_body(void *data)
{
	struct inline_r_allocVector_call *c = (struct inline_r_allocVector_call *) data;
	c->result = Rf_allocVector(c->type, c->n);
}

SEXP inline_r_allocVector(SEXPTYPE type, int n, int *failed)
{
	struct inline_r_allocVector_call c = { type, (R_xlen_t) n, R_NilValue };
	*failed = inline_r_toplevel_call(inline_r_allocVector_body, &c);
	return c.result;
}

struct inline_r_mkCharCE_call { const char *value; cetype_t ce; SEXP result; };

static void inline_r_mkCharCE_body(void *data)
{
	struct inline_r_mkCharCE_call *c = (struct inline_r_mkCharCE_call *) data;
	c->result = Rf_mkCharCE(c->value, c->ce);
}

SEXP inline_r_mkCharCE(const char *value, cetype_t ce, int *failed)
{
	struct inline_r_mkCharCE_call c = { value, ce, R_NilValue };
	*failed = inline_r_toplevel_call(inline_r_mkCharCE_body, &c);
	return c.result;
}

struct inline_r_mkCharLenCE_call { const char *value; int len; cetype_t ce; SEXP result; };

static void inline_r_mkCharLenCE_body(void *data)
{
	struct inline_r_mkCharLenCE_call *c = (struct inline_r_mkCharLenCE_call *) data;
	c->result = Rf_mkCharLenCE(c->value, c->len, c->ce);
}

SEXP inline_r_mkCharLenCE(const char *value, int len, cetype_t ce, int *failed)
{
	struct inline_r_mkCharLenCE_call c = { value, len, ce, R_NilValue };
	*failed = inline_r_toplevel_call(inline_r_mkCharLenCE_body, &c);
	return c.result;
}

struct inline_r_readVector_call { SEXP x; int i; SEXP result; };

static void inline_r_readVector_body(void *data)
{
	struct inline_r_readVector_call *c = (struct inline_r_readVector_call *) data;
	c->result = VECTOR_ELT(c->x, (R_xlen_t) c->i);
}

SEXP inline_r_readVector(SEXP x, int i, int *failed)
{
	struct inline_r_readVector_call c = { x, i, R_NilValue };
	*failed = inline_r_toplevel_call(inline_r_readVector_body, &c);
	return c.result;
}

struct inline_r_writeVector_call { SEXP x; int i; SEXP value; SEXP result; };

static void inline_r_writeVector_body(void *data)
{
	struct inline_r_writeVector_call *c = (struct inline_r_writeVector_call *) data;
	c->result = SET_VECTOR_ELT(c->x, (R_xlen_t) c->i, c->value);
}

SEXP inline_r_writeVector(SEXP x, int i, SEXP value, int *failed)
{
	struct inline_r_writeVector_call c = { x, i, value, R_NilValue };
	*failed = inline_r_toplevel_call(inline_r_writeVector_body, &c);
	return c.result;
}

struct inline_r_writeString_call { SEXP x; int i; SEXP value; };

static void inline_r_writeString_body(void *data)
{
	struct inline_r_writeString_call *c = (struct inline_r_writeString_call *) data;
	SET_STRING_ELT(c->x, (R_xlen_t) c->i, c->value);
}

void inline_r_writeString(SEXP x, int i, SEXP value, int *failed)
{
	struct inline_r_writeString_call c = { x, i, value };
	*failed = inline_r_toplevel_call(inline_r_writeString_body, &c);
}

struct inline_r_length_call { SEXP x; int result; };

static void inline_r_length_body(void *data)
{
	struct inline_r_length_call *c = (struct inline_r_length_call *) data;
	c->result = LENGTH(c->x);
}

int inline_r_length(SEXP x, int *failed)
{
	struct inline_r_length_call c = { x, 0 };
	*failed = inline_r_toplevel_call(inline_r_length_body, &c);
	return c.result;
}
