# Task: `revcomp` (CLBG Reverse Complement)

## CLI & Output
- Stdin: FASTA output from `fasta`. No CLI arguments.
- Stdout: For each `>...` FASTA section, echo the header line verbatim, then output the reverse complement of the sequence (uppercase) wrapped at 60 characters per line.

## Complement Table (`strict-algo`)
Case-insensitive input -> uppercase output:
`A->T, B->V, C->G, D->H, G->C, H->D, K->M, M->K, N->N, R->Y, S->S, T->A, U->A, V->B, W->W, Y->R`.
Ignore `\r` and `\n` within sequence lines. Single-threaded, no external libraries.
