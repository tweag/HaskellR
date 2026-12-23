// Copyright: (C) 2013 Amgen, Inc.

#include "missing_r.h"
#include <R.h>
#include <R_ext/Rdynload.h>
#include <stdio.h>
#include <string.h>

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


// States: 2 = never initialized, 1 = initialized, 0 = finalized. A finalized
// interpreter cannot be reinitialized, and R calls are rejected after
// finalization.
//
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


/* ---------------------------------------------------------------------------
 * Haskell callbacks invoked from R.
 *
 * Each Haskell callback is called through a C trampoline. The trampoline runs
 * the Haskell function, then checks whether the Haskell side caught an
 * exception. If so, it raises an R error after the Haskell callback has
 * returned, so the longjmp never unwinds Haskell stack frames.
 *
 * The fast path supports arities up to INLINE_R_FAST_MAX_ARITY with one C
 * trampoline per arity. Its R-side function has exactly that arity, so R
 * itself rejects calls with too few or too many arguments before the trampoline
 * is reached. For higher arities the R wrapper is variadic and passes all
 * arguments as one R list to inline_r_trampoline_list; the Haskell decoder
 * checks the count and raises an R error when it does not match.
 * ------------------------------------------------------------------------- */

#define INLINE_R_FAST_MAX_ARITY 12

static char inline_r_callback_error_message[4096];
static int inline_r_callback_failed = 0;

SEXP inline_r_set_callback_error(const char *message)
{
	size_t len;

	if (message == NULL || message[0] == '\0')
		message = "Haskell exception";
	len = strlen(message);
	if (len >= sizeof inline_r_callback_error_message)
		len = sizeof inline_r_callback_error_message - 1;
	memcpy(inline_r_callback_error_message, message, len);
	inline_r_callback_error_message[len] = '\0';
	inline_r_callback_failed = 1;
	return R_NilValue;
}

static void inline_r_callback_begin(void)
{
	inline_r_callback_failed = 0;
	inline_r_callback_error_message[0] = '\0';
}

static void inline_r_callback_end(void)
{
	char message[sizeof inline_r_callback_error_message];

	if (!inline_r_callback_failed)
		return;
	memcpy(message, inline_r_callback_error_message, sizeof message);
	message[sizeof message - 1] = '\0';
	inline_r_callback_failed = 0;
	inline_r_callback_error_message[0] = '\0';
	Rf_error("%s", message);
}

typedef SEXP (*inline_r_hs0)(void);
typedef SEXP (*inline_r_hs1)(SEXP);
typedef SEXP (*inline_r_hs2)(SEXP, SEXP);
typedef SEXP (*inline_r_hs3)(SEXP, SEXP, SEXP);
typedef SEXP (*inline_r_hs4)(SEXP, SEXP, SEXP, SEXP);
typedef SEXP (*inline_r_hs5)(SEXP, SEXP, SEXP, SEXP, SEXP);
typedef SEXP (*inline_r_hs6)(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
typedef SEXP (*inline_r_hs7)(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
typedef SEXP (*inline_r_hs8)(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
typedef SEXP (*inline_r_hs9)(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
typedef SEXP (*inline_r_hs10)(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
typedef SEXP (*inline_r_hs11)(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);
typedef SEXP (*inline_r_hs12)(SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP, SEXP);

#define INLINE_R_TRAMPOLINE(N, PARAMS, CALL_ARGS) \
SEXP inline_r_trampoline##N PARAMS { \
	inline_r_hs##N fn = (inline_r_hs##N) R_ExternalPtrAddr(fnptr); \
	SEXP result; \
	inline_r_callback_begin(); \
	result = fn CALL_ARGS; \
	inline_r_callback_end(); \
	return result; \
}

INLINE_R_TRAMPOLINE(0, (SEXP fnptr), ())
INLINE_R_TRAMPOLINE(1, (SEXP fnptr, SEXP a1), (a1))
INLINE_R_TRAMPOLINE(2, (SEXP fnptr, SEXP a1, SEXP a2), (a1, a2))
INLINE_R_TRAMPOLINE(3, (SEXP fnptr, SEXP a1, SEXP a2, SEXP a3), (a1, a2, a3))
INLINE_R_TRAMPOLINE(4, (SEXP fnptr, SEXP a1, SEXP a2, SEXP a3, SEXP a4), (a1, a2, a3, a4))
INLINE_R_TRAMPOLINE(5, (SEXP fnptr, SEXP a1, SEXP a2, SEXP a3, SEXP a4, SEXP a5), (a1, a2, a3, a4, a5))
INLINE_R_TRAMPOLINE(6, (SEXP fnptr, SEXP a1, SEXP a2, SEXP a3, SEXP a4, SEXP a5, SEXP a6), (a1, a2, a3, a4, a5, a6))
INLINE_R_TRAMPOLINE(7, (SEXP fnptr, SEXP a1, SEXP a2, SEXP a3, SEXP a4, SEXP a5, SEXP a6, SEXP a7), (a1, a2, a3, a4, a5, a6, a7))
INLINE_R_TRAMPOLINE(8, (SEXP fnptr, SEXP a1, SEXP a2, SEXP a3, SEXP a4, SEXP a5, SEXP a6, SEXP a7, SEXP a8), (a1, a2, a3, a4, a5, a6, a7, a8))
INLINE_R_TRAMPOLINE(9, (SEXP fnptr, SEXP a1, SEXP a2, SEXP a3, SEXP a4, SEXP a5, SEXP a6, SEXP a7, SEXP a8, SEXP a9), (a1, a2, a3, a4, a5, a6, a7, a8, a9))
INLINE_R_TRAMPOLINE(10, (SEXP fnptr, SEXP a1, SEXP a2, SEXP a3, SEXP a4, SEXP a5, SEXP a6, SEXP a7, SEXP a8, SEXP a9, SEXP a10), (a1, a2, a3, a4, a5, a6, a7, a8, a9, a10))
INLINE_R_TRAMPOLINE(11, (SEXP fnptr, SEXP a1, SEXP a2, SEXP a3, SEXP a4, SEXP a5, SEXP a6, SEXP a7, SEXP a8, SEXP a9, SEXP a10, SEXP a11), (a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11))
INLINE_R_TRAMPOLINE(12, (SEXP fnptr, SEXP a1, SEXP a2, SEXP a3, SEXP a4, SEXP a5, SEXP a6, SEXP a7, SEXP a8, SEXP a9, SEXP a10, SEXP a11, SEXP a12), (a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12))

/* Generic fallback trampoline. The R-side wrapper passes a single R list
 * containing all user arguments; the Haskell callback decodes and applies the
 * function according to its type and checks the argument count. */
SEXP inline_r_trampoline_list(SEXP fnptr, SEXP argsList)
{
	inline_r_hs1 fn = (inline_r_hs1) R_ExternalPtrAddr(fnptr);
	SEXP result;
	inline_r_callback_begin();
	result = fn(argsList);
	inline_r_callback_end();
	return result;
}

static DL_FUNC inline_r_trampoline_for_arity(int arity)
{
	switch (arity) {
	case 0: return (DL_FUNC) inline_r_trampoline0;
	case 1: return (DL_FUNC) inline_r_trampoline1;
	case 2: return (DL_FUNC) inline_r_trampoline2;
	case 3: return (DL_FUNC) inline_r_trampoline3;
	case 4: return (DL_FUNC) inline_r_trampoline4;
	case 5: return (DL_FUNC) inline_r_trampoline5;
	case 6: return (DL_FUNC) inline_r_trampoline6;
	case 7: return (DL_FUNC) inline_r_trampoline7;
	case 8: return (DL_FUNC) inline_r_trampoline8;
	case 9: return (DL_FUNC) inline_r_trampoline9;
	case 10: return (DL_FUNC) inline_r_trampoline10;
	case 11: return (DL_FUNC) inline_r_trampoline11;
	case 12: return (DL_FUNC) inline_r_trampoline12;
	default: return NULL;
	}
}

static SEXP inline_r_make_function(DL_FUNC pf, int arity)
{
	static SEXP callsym, functionsym, nativesym;
	SEXP hsPtr, trampPtr, formals, body, value;
	SEXP syms[INLINE_R_FAST_MAX_ARITY];
	DL_FUNC trampoline;
	int i, nprotect = 0;

	if (!callsym) callsym = install(".Call");
	if (!functionsym) functionsym = install("function");
	if (!nativesym) nativesym = install("native symbol");

	if (arity < 0 || arity > INLINE_R_FAST_MAX_ARITY)
		return R_NilValue;

	trampoline = inline_r_trampoline_for_arity(arity);
	if (trampoline == NULL)
		return R_NilValue;

	hsPtr = PROTECT(R_MakeExternalPtr(pf, R_NilValue, R_NilValue));
	nprotect++;
	R_RegisterCFinalizerEx(hsPtr, freeHsSEXP, FALSE);

	trampPtr = PROTECT(R_MakeExternalPtr(trampoline, nativesym, R_NilValue));
	nprotect++;

	for (i = 0; i < arity; i++) {
		char name[16];
		snprintf(name, sizeof name, "a%d", i + 1);
		syms[i] = PROTECT(Rf_install(name));
		nprotect++;
	}

	formals = R_NilValue;
	for (i = arity - 1; i >= 0; i--) {
		SEXP node = PROTECT(CONS(R_MissingArg, formals));
		nprotect++;
		SET_TAG(node, syms[i]);
		formals = node;
	}

	body = R_NilValue;
	for (i = arity - 1; i >= 0; i--) {
		body = PROTECT(LCONS(syms[i], body));
		nprotect++;
	}
	body = PROTECT(LCONS(hsPtr, body));
	nprotect++;
	body = PROTECT(LCONS(trampPtr, body));
	nprotect++;
	body = PROTECT(LCONS(callsym, body));
	nprotect++;

	value = PROTECT(lang4(functionsym, formals, body, R_NilValue));
	nprotect++;
	UNPROTECT(nprotect);
	return value;
}

struct inline_r_make_function_call { DL_FUNC pf; int arity; SEXP result; };

static void inline_r_make_function_body(void *data)
{
	struct inline_r_make_function_call *c =
		(struct inline_r_make_function_call *) data;
	c->result = inline_r_make_function(c->pf, c->arity);
}

SEXP inline_r_funPtrToSEXP(DL_FUNC pf, int arity, int *failed)
{
	struct inline_r_make_function_call c = { pf, arity, R_NilValue };
	*failed = inline_r_toplevel_call(inline_r_make_function_body, &c);
	return c.result;
}

static SEXP inline_r_make_list_function(DL_FUNC pf)
{
	static SEXP callsym, functionsym, nativesym, listsym;
	SEXP hsPtr, trampPtr, formals, listCall, body, value;
	int nprotect = 0;

	if (!callsym) callsym = install(".Call");
	if (!functionsym) functionsym = install("function");
	if (!nativesym) nativesym = install("native symbol");
	if (!listsym) listsym = install("list");

	hsPtr = PROTECT(R_MakeExternalPtr(pf, R_NilValue, R_NilValue));
	nprotect++;
	R_RegisterCFinalizerEx(hsPtr, freeHsSEXP, FALSE);

	trampPtr = PROTECT(R_MakeExternalPtr((DL_FUNC) inline_r_trampoline_list,
	                                    nativesym, R_NilValue));
	nprotect++;

	formals = PROTECT(CONS(R_MissingArg, R_NilValue));
	nprotect++;
	SET_TAG(formals, R_DotsSymbol);

	listCall = PROTECT(lang2(Rf_findFun(listsym,R_BaseEnv), R_DotsSymbol));
	nprotect++;

	body = PROTECT(lang4(callsym, trampPtr, hsPtr, listCall));
	nprotect++;

	value = PROTECT(lang4(functionsym, formals, body, R_NilValue));
	nprotect++;
	UNPROTECT(nprotect);
	return value;
}

struct inline_r_make_list_function_call { DL_FUNC pf; SEXP result; };

static void inline_r_make_list_function_body(void *data)
{
	struct inline_r_make_list_function_call *c =
		(struct inline_r_make_list_function_call *) data;
	c->result = inline_r_make_list_function(c->pf);
}

SEXP inline_r_funPtrToSEXPList(DL_FUNC pf, int *failed)
{
	struct inline_r_make_list_function_call c = { pf, R_NilValue };
	*failed = inline_r_toplevel_call(inline_r_make_list_function_body, &c);
	return c.result;
}
