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

/* Create a variadic R function given any function pointer. */
SEXP funPtrToSEXP(DL_FUNC pf);

/* Indicates whether R has been initialized. */
extern int isRInitialized;

/* R global variables for GHCi. */
extern HsStablePtr rVariables;

#endif
