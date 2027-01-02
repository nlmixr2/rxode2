#ifndef RXODE2DATAERR_H
#define RXODE2DATAERR_H

#define rxErrCorruptETSort    1
#define rxErrRate0            2
#define rxErrModelRateAbsent  4
#define rxErrCorruptETSort2   8
#define rxErrDurNeg0          16
#define rxErrModelDurAbsent   32
#define rxErrModelData686     64
#define rxErrModelDataNeg6    128
#define rxErrModelDataErr8    256
#define rxErrModelDataErr886  512
#define rxErrModelDataErr797  1024
#define rxErrModelDataNeg7    2048
#define rxErrModelDataErr9    4096
#define rxErrModelDataErr997  8192
#define rxErrCorruptETSort3   16384
#define rxErrCorruptET        32768
#define rxErrNegCmt           65536
#define rxErrCorruptET2       131072
#define rxErrSync             262144
#define rxErrSync2            524288
// rxErrModeledFss2* are no longer set (ss=2 with f() solves, #1602); kept so
// the bit numbering is unchanged
#define rxErrModeledFss2      1048576
#define rxErrModeledFss2n2    2097152
#define rxErrModeledFss2n3    4194304
#define rxErrRate02           8388608
#define rxErrIndLinConverge   16777216
#define rxErrIndLinCode       33554432
#define rxErrIndLinExcept     67108864
// a driver's own solver failure (an exception, or a step it could not take),
// set only when no more specific reason is
#define rxErrSolverFail       134217728
#define rxSolverFail(ind) do { if ((ind)->err == 0) (ind)->err = rxErrSolverFail; } while (0)
#define rxErrVvNotPairs       268435456
// (2^29 is the last free bit of err)
// the reason is in ind->errExt (a second word of reasons, rxExtErr*): set
// both with rxErrSetExt().  A new reason takes an rxExtErr* bit, so the bits
// above keep their values.
#define rxErrExt              1073741824
#define rxErrSetExt(ind, code) do { (ind)->err |= rxErrExt; (ind)->errExt |= (code); } while (0)

// Extended reasons, bits of ind->errExt
// moving mtime() sensitivities (_esMtJump())
#define rxExtErrMtimeSens     1
// a steady-state dose in a forward-sensitivity model reading the dose-time
// sensitivities of a modeled alag() (tad()/tlast() terms, _rxTlS())
#define rxExtErrEsTlSs        2
// two switches at the same moving time that do not move together (_esMtJump())
#define rxExtErrMtimeSame     4
// a record the adjoint method cannot reverse (a compartment-off record, a later phantom record, ...)
#define rxExtErrAdjRecord     8
// retired (no longer set): its bit stays reserved
#define rxExtErrEsSsLagF      16
// retired (no longer set): its bit stays reserved
#define rxExtErrEsRecF        32
// a lagged steady-state dose the one-step adjoint methods do not reverse (some infusions, or a period that does not close)
#define rxExtErrAdjSsLag      64
// second- and third-order sensitivities of a steady-state data-duration infusion whose duration
// equals its interval, run as a constant rate (esSSFullIiForceOn())
#define rxExtErrEsSsFullIi    128
// the event sensitivities of an alag() reading the dose history, for an
// infusion, a steady-state dose or when another dose arrived between the lagged dose's record time
// and its arrival (rxEsLag())
#define rxExtErrEsLagHist     256
// the event sensitivities of a modeled rate()/dur() that changes while the infusion runs, for a
// steady-state dose or a compartment without sensitivity states (_esReread())
#define rxExtErrEsReread      1024
// event sensitivities of a dose that alag() moves with a linearly interpolated covariate that changes (addlKeepsCov)
#define rxExtErrEsLagCov      2048
// too many lagged steady-state doses at once for the dose-time sensitivities
// of a modeled alag() (more than 16 records whose doses are still to arrive, or
// more than 8 compartments dosed by one steady state; _esTlDose)
#define rxExtErrEsTlSsMany    512

#define rxErrNaTimeLag   1
#define rxErrNaTimeRate  2
#define rxErrNaTimeDur   3
// during infusion amt
#define rxErrNaTimeAmtI  4
#define rxErrNaTimeAmt   5

#endif // RXODE2DATAERR_H
