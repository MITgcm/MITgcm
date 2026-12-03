CBOP
C !ROUTINE: TAPENADE_OPTIONS.h
C !INTERFACE:
C #include "TAPENADE_OPTIONS.h"

C !DESCRIPTION:
C *==================================================================*
C | CPP options file for Tapenade (tapenade) package:
C | Control which optional features to compile in this package code.
C *==================================================================*
CEOP

#ifndef TAPENADE_OPTIONS_H
#define TAPENADE_OPTIONS_H
#include "PACKAGES_CONFIG.h"
#include "CPP_OPTIONS.h"

#ifdef ALLOW_TAPENADE

#define ALLOW_TAPENADE_ACTIVE_READ_XYZ
#define ALLOW_TAPENADE_ACTIVE_READ_XY
#undef ALLOW_TAPENADE_ACTIVE_WRITE

C o Use binomial (Griewank-Walther "revolve") checkpointing for the adjoint
C   of the main time-stepping loop (in the_main_loop.F). Without it, Tapenade
C   stores one snapshot of the model state per time-step, so that the memory
C   used by the adjoint grows linearly with nTimeSteps. With it, at most
C   TAP_BINOMIAL_NSNAP snapshots are kept at any time, at the cost of
C   re-computing some of the forward time-steps (which also repeats their
C   output, e.g., monitor). No re-computation occurs as long as
C   nTimeSteps <= TAP_BINOMIAL_NSNAP + 1.
C   Note: Tapenade support code (adBinomial.c) limits TAP_BINOMIAL_NSNAP
C   to 98 at most.
#undef ALLOW_TAPENADE_BINOMIAL_CKP
#ifndef TAP_BINOMIAL_NSNAP
# define TAP_BINOMIAL_NSNAP 40
#endif

#endif /* ALLOW_TAPENADE */
#endif /* TAPENADE_OPTIONS_H */
