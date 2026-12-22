// Copyright: (C) 2013 Amgen, Inc.

#ifndef MISSING_R__H
#define MISSING_R__H

#include "HsFFI.h"
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <Rversion.h>

/* Non-API entry points that newer versions of R (4.5+) no longer declare in
 * Rinternals.h, and for which R provides no API replacement. They are still
 * exported by libR, so declare them here. Redeclaring them is harmless with
 * older R versions that still declare them. */
SEXP (FRAME)(SEXP x);
SEXP (HASHTAB)(SEXP x);
SEXP (PRCODE)(SEXP x);
SEXP (PRENV)(SEXP x);
SEXP (PRVALUE)(SEXP x);
SEXP (SYMVALUE)(SEXP x);
SEXP (INTERNAL)(SEXP x);
SEXP Rf_allocSExp(SEXPTYPE);

/* Backports of API entry points added in recent versions of R, following
 * "Some backports" in Writing R Extensions. */
#if R_VERSION < R_Version(4, 5, 0)
# define R_ClosureFormals(x) FORMALS(x)
# define R_ClosureBody(x) BODY(x)
# define R_ClosureEnv(x) CLOENV(x)
# define R_ParentEnv(x) ENCLOS(x)
#endif

/* Look up a variable, returning R_UnboundValue if it is not found. Uses
 * R_getVarEx where available, and Rf_findVar otherwise. */
SEXP inline_r_findvar(SEXP sym, SEXP env);

/* Writable pointer to the data of a vector. Uses the type-specific accessors
 * for atomic vectors and DATAPTR_RO otherwise. */
void *inline_r_dataptr(SEXP x);

/* TRUELENGTH is no longer exported by libR as of R 4.6. */
R_xlen_t inline_r_truelength(SEXP x);

/* Fallible R API calls, run under R_ToplevelExec so that R errors do not
 * longjmp through Haskell stack frames. Each sets *failed to a non-zero value
 * and leaves the error message available through R_curErrorBuf when the R call
 * fails. */
SEXP inline_r_allocVector(SEXPTYPE type, int n, int *failed);
SEXP inline_r_mkCharCE(const char *value, cetype_t ce, int *failed);
SEXP inline_r_mkCharLenCE(const char *value, int len, cetype_t ce, int *failed);
SEXP inline_r_setAttrib(SEXP x, SEXP name, SEXP value, int *failed);
SEXP inline_r_findFun(SEXP sym, SEXP env, int *failed);
SEXP inline_r_protect(SEXP x, int *failed);
SEXP inline_r_readVector(SEXP x, int i, int *failed);
SEXP inline_r_writeVector(SEXP x, int i, SEXP value, int *failed);
void inline_r_writeString(SEXP x, int i, SEXP value, int *failed);
int inline_r_length(SEXP x, int *failed);

/* Create an R function of the given arity that calls the Haskell function
 * pointer pf. The call is guarded so R API errors do not cross Haskell frames. */
SEXP inline_r_funPtrToSEXP(DL_FUNC pf, int arity, int *failed);

/* Create a variadic R function that passes all arguments as one R list to the
 * Haskell function pointer pf. Used for callback arities above the fast-path
 * bound. */
SEXP inline_r_funPtrToSEXPList(DL_FUNC pf, int *failed);

/* Record an exception raised by a Haskell callback. The C trampoline checks
 * this state after the callback returns and raises an R error. */
SEXP inline_r_set_callback_error(const char *message);

/* Indicates whether R has been initialized. */
extern int isRInitialized;

/* R global variables for GHCi. */
extern HsStablePtr rVariables;

#endif
