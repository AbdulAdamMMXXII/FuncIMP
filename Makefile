.PHONY: build test clean run

build:
	cabal build funcimp

test: build
	cabal test funcimp-tests

run:
	cabal run funcimp --

clean:
	cabal clean
	rm -f funcimp
