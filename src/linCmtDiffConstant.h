#ifndef __LINCMTDIFFCONSTANT_H__
#define __LINCMTDIFFCONSTANT_H__

#define diffKa 1
#define diffP1 2
#define diffV1 4
#define diffP2 8
#define diffP3 16
#define diffP4 32
#define diffP5 64
// Not a parameter: the model reads linCmtB() Hessians (which1 -20/-21)
#define diffHess 128
// Not a parameter: the model has a read that needs the per-origin rows (which1 -3, -9 .. -14)
#define diffOrigin 256

#define linCmtCentral 1
#define linCmtPeripheral1 2
#define linCmtPeripheral2 4
#define linCmtDepot 8
#define linCmtConc 16

#define linCmtNormal 0
#define linCmtSsInf8 1
#define linCmtSsInf 2
#define linCmtSsBolus 3

#endif // __LINCMTDIFFCONSTANT_H__
