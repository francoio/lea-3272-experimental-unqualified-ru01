#ifndef LEA_RNG_RUN_H
#define LEA_RNG_RUN_H

#include <Rinternals.h>
#include "native_status.h"

typedef struct {
    LeaScope *scope;
    void (*body)(void *);
    void *data;
} LeaRngRun;

static SEXP run_rng_scope(void *data)
{
    LeaRngRun *run = data;
    lea_run(run->scope, run->body, run->data);
    return R_NilValue;
}

/* R may defer constructing a simpleError until after the unwind. A failed
   PutRNGstate can then replace its message. Pass the calling handler's
   complete condition to the outer handlers while its original call is live.
   R removes this handler before invoking it. Both cleanup frames still see
   the jump and R roots the condition in the exiting handler's result. */
static SEXP preserve_rng_error(SEXP condition, void *data)
{
    LeaScope *scope = data;
    if (scope->rng_state != LEA_RNG_ACQUIRED ||
        !Rf_inherits(condition, "simpleError"))
        return R_NilValue;

    PROTECT(condition);
    SEXP call = PROTECT(Rf_lang2(Rf_install("stop"), condition));
    Rf_eval(call, R_BaseEnv);
    UNPROTECT(2);
    return R_NilValue;
}

static void lea_run_rng(LeaScope *scope, void (*body)(void *), void *data)
{
    LeaRngRun run = {scope, body, data};
    R_withCallingErrorHandler(run_rng_scope, &run, preserve_rng_error, scope);
}

#endif
