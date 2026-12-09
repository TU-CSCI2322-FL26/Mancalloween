# Commands:

name := foo

.PHONY: build init test clean doc deploy stage

build: 
	ghc --make -O -o mancala Main.hs

prof:
	ghc --make -prof -o mancala Main.hs

all: build

# Cleaning commands:
clean:
	rm -f mancala
	rm -f *.hi
	rm -f *.o