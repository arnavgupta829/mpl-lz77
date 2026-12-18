MPL=mpl
MPLFLAGS=-default-type int64 -default-type word64

.PHONY: all clean

all: main test

main: *.sml main.mlb lib
	$(MPL) $(MPLFLAGS) main.mlb

test: *.sml test.mlb lib
	$(MPL) $(MPLFLAGS) test.mlb

lib:
	smlpkg sync

clean:
	rm -f main test
