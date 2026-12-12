#ifndef __RXLSODALAY_H__
#define __RXLSODALAY_H__
/* Forward-sensitivity layout of a model's states for liblsoda's block solve (prja.c):
   n plain states, then nb - 1 blocks of sensitivities; block b is the states
   [off[b], off[b+1]), holding the rows row[] (ascending) of the n original
   states, and pat[b] is the first block with the same rows. */
typedef struct {
	int n, nb;
	const int *off, *row, *pat;
	/* the block lower triangle of the Jacobian (NULL: not known, dense): dep[b * nb + c] = 1 when the rows of
	   block b read the states of block c < b (every block reads block 0; a second-order block reads the two
	   first-order blocks it is named for, a third-order one also its pairs); the block's own diagonal block is
	   f_x, the same in every block */
	const int *dep;
	/* the columns of block c >= 1 that other blocks read: the blocks of one colour never meet in a row, so
	   their columns are perturbed together (col[c] = the colour, -1: none read); ncol colours */
	const int *col;
	int ncol;
} rxLsodaLay;
#endif
