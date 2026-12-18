# Parallel LZ77 compression in MPL

An LZ77 compressor written in MaPLe, in a sequential version, an exact parallel version, and a chunked version.
IMPLs one can use - 
- `lz77-seq`
- `lz77-par`
- `lz77-chunk`

There is no bit-level encoder: the compressed size is estimated from the
tokens using Huffman codes (to simulate DEFLATE).

## Build

Needs `mpl`. mpllib is already in `lib/`.

    make

## Tests

    ./test @mpl procs 1 --
    ./test @mpl procs 8 --

The tests only check final output. For every input, `lz77-par` and
`lz77-chunk` (with several chunk sizes) must decompress to exactly the same
bytes as `lz77-seq`, and `lz77-seq` must decompress to the input. Inputs
include edge cases, random strings, and very repetitive strings (aaaa, abab,
Fibonacci).

## Running

    ./main @mpl procs P -- -impl IMPL -input FILE [-chunk BYTES] [-check]
    ./main @mpl procs P -- -impl IMPL -n N [-alphabet A] [-seed S]

This compresses and decompresses once and prints the times, whether the round
trip worked, and the compressed size. `-check` also checks that the decompressed
output matches what `lz77-seq` produces. Example:

    time ./main @mpl procs 24 -- -impl lz77-par -input inputs/english.10MB -check

## Inputs

We used 10 MB and 50 MB prefixes of files from the Pizza&Chili corpus
(https://pizzachili.dcc.uchile.cl/):

    mkdir -p inputs && cd inputs
    curl -fLO https://pizzachili.dcc.uchile.cl/texts/nlang/english.50MB.gz
    curl -fLO https://pizzachili.dcc.uchile.cl/texts/dna/dna.50MB.gz
    curl -fLO https://pizzachili.dcc.uchile.cl/repcorpus/real/einstein.de.txt.gz
    gunzip -c english.50MB.gz    | head -c 10000000 > english.10MB
    gunzip -c dna.50MB.gz        | head -c 10000000 > dna.10MB
    gunzip -c einstein.de.txt.gz | head -c 10000000 > einstein.10MB