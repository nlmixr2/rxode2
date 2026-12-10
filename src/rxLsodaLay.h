#ifndef __RXLSODALAY_H__
#define __RXLSODALAY_H__
/* Forward-sensitivity layout of a model's states for liblsoda's block solve (prja.c):
   n plain states, then nb - 1 blocks of sensitivities; block b is the states
   [off[b], off[b+1]), holding the rows row[] (ascending) of the n original
   states, and pat[b] is the first block with the same rows. */
typedef struct {
	int n, nb;
	const int *off, *row, *pat;
} rxLsodaLay;
#endif
