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
    gunzip -c english.50MB.gz    | head -c 50000000 > english.50MB
    gunzip -c dna.50MB.gz        | head -c 50000000 > dna.50MB
    gunzip -c einstein.de.txt.gz | head -c 50000000 > einstein.50MB

To run on the full files instead, unpack them without `head`:

    gunzip -c english.50MB.gz    > english.full
    gunzip -c dna.50MB.gz        > dna.full
    gunzip -c einstein.de.txt.gz > einstein.full

and pass them with `-input`, for example `-input inputs/einstein.full`. The
full files are 52.4 MB (english, dna) and 92.8 MB (einstein). `lz77-par` needs
about 185 bytes of memory per input byte (about 9.3 GB for 50 MB, so about
10 GB for english/dna and 17 GB for einstein in full); `lz77-seq` and
`lz77-chunk` need less than half of that.
