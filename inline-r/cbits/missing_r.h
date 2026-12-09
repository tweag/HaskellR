// Copyright: (C) 2013 Amgen, Inc.

#ifndef MISSING_R__H
#define MISSING_R__H

#include "HsFFI.h"
#include <Rinternals.h>
#include <R_ext/Rdynload.h>
#include <Rversion.h>

/* Entry points that newer versions of R (4.5+) no longer declare in
 * Rinternals.h because they are not part of the public API. They are still
 * exported by libR, so declare them here. Redeclaring them is harmless with
 * older R versions that still declare them. */
SEXP (FRAME)(SEXP x);
SEXP (ENCLOS)(SEXP x);
SEXP (HASHTAB)(SEXP x);
SEXP (FORMALS)(SEXP x);
SEXP (BODY)(SEXP x);
SEXP (CLOENV)(SEXP x);
SEXP (PRCODE)(SEXP x);
SEXP (PRENV)(SEXP x);
SEXP (PRVALUE)(SEXP x);
SEXP (SYMVALUE)(SEXP x);
SEXP (INTERNAL)(SEXP x);
SEXP *(STRING_PTR)(SEXP x);
void *(DATAPTR)(SEXP x);
SEXP Rf_allocSExp(SEXPTYPE);
SEXP Rf_findVar(SEXP, SEXP);

/* TRUELENGTH is no longer exported by libR as of R 4.6. */
R_xlen_t inline_r_truelength(SEXP x);

/* Create a variadic R function given any function pointer. */
SEXP funPtrToSEXP(DL_FUNC pf);

/* Indicates whether R has been initialized. */
extern int isRInitialized;

/* R global variables for GHCi. */
extern HsStablePtr rVariables;

#endif
