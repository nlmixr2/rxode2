#pragma once
#define STRICT_R_HEADERS
#ifndef __rxode2parse_H__
#define __rxode2parse_H__
#define rxLlikSaveSize 9

#ifndef __RXODE2PTR_H__ // these refer to abi and should not be used.
#endif // __RXODE2PTR_H__


#define isDose(evid) ((evid) == 3 || (evid) >= 100)
// a dose into a compartment: a dose record other than a reset (evid 3)
#define isCmtDose(evid) (isDose(evid) && (evid) != 3)
// evid 8: hidden covariate knot at a lagged dose's data time (#1584)
#define isObs(evid) ((evid) == 0 || (evid) == 2 || ((evid) >= 8 && (evid) <= 99))
#define isHiddenEvid(evid) ((evid) == 8 || (evid) == 9)
// an observation-like record an integrator may step past (a lagged-dose knot
// and an mtime() record are stops: the RHS can switch there)
#define isPassObs(evid) (isObs(evid) && (evid) != 8 && ((evid) < 10 || (evid) > 99))

#ifndef __RXODE2PTR_H__ // these refer to abi and should not be used.
#define getEvid(ind, idx) (idx >= 0 ? ind->evid[idx] : ind->extraDoseEvid[-1-idx])
#define getEvidP1(ind, idx) (idx >= 0 ? ind->evid[idx+1] : ind->extraDoseEvid[-idx])
#define getEvidM1(ind, idx) (idx >= 0 ? ind->evid[idx-1] : ind->extraDoseEvid[-2-idx])

#define getDose(ind, idx) (idx >= 0 ? ind->dose[idx] : ind->extraDoseDose[-1-idx])
#define getDoseP1(ind, idx) (idx >= 0 ? ind->dose[idx+1] : ind->extraDoseDose[-idx])
#define getDoseM1(ind, idx) (idx >= 0 ? ind->dose[idx-1] : ind->extraDoseDose[-2-idx])

#define setDoseP1(ind, idx, val) if (idx >= 0){ind->dose[idx+1] = val;} else {ind->extraDoseDose[-idx] = val;}

#define getIi(ind, idx) (idx >= 0 ? ind->ii[idx] : 0.0)
#define getIiP1(ind, idx) (idx >= 0 ? ind->ii[idx+1] : 0.0)
#define getIiM1(ind, idx) (ind >= 0 ? ind->ii[idx-1] : 0.0)
// ii marks on the stop of a modeled infusion copied into an adjoint tangent state: -1 a net-zero copy (moving window), <= -2 an F-only copy of a
// modeled-rate infusion, -(source compartment + 1) with the source's 1-based number: its input is the bolus f(T) A at the source's stop
#define rxIiNetZero(ii) ((ii) < 0.0 && (ii) > -1.5)
#define rxIiFOnly(ii) ((ii) <= -1.5)

#define getDoseM1(ind, idx) (idx >= 0 ? ind->dose[idx-1] : ind->extraDoseDose[-2-idx])

#define getAllTimes(ind, idx) (idx >= 0 ? ind->all_times[idx] : ind->extraDoseTime[-1-idx])
#define getAllTimesP1(ind, idx) (idx >= 0 ? ind->all_times[idx+1] : ind->extraDoseTime[-idx])
#define getAllTimesM1(ind, idx) (idx >= 0 ? ind->all_times[idx-1] : ind->extraDoseTime[-2-idx])

#define setAllTimesP1(ind, idx, val) if (idx>= 0) {ind->all_times[idx+1] = val;} else {ind->extraDoseTime[-idx] = val;}
#endif // __RXODE2PTR_H__

#include <R.h>
#include <stdbool.h>

#include <float.h>
#include <stdio.h>
#include <stdarg.h>

#include "rxode2_control.h"
#include <stdint.h>    // for uint64_t rather than unsigned long long

#include "rxode2parseStruct.h"
#endif
