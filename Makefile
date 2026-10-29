GEN     := src/LuzneC
GHC     := ghc
GHCFLAGS := -isrc -outputdir build

SOURCES := src/Main.hs src/TypeChecker.hs src/Interpreter.hs src/Errors.hs
GENERATED := $(GEN)/Abs.hs $(GEN)/Lex.hs $(GEN)/Par.hs

.PHONY: all test clean

all: interpreter

interpreter: $(SOURCES) $(GENERATED)
	$(GHC) $(GHCFLAGS) --make src/Main.hs -o $@

$(GEN)/Abs.hs $(GEN)/Lex.x $(GEN)/Par.y &: LuzneC.cf
	bnfc --haskell --functor -d -o src $<

$(GEN)/Lex.hs: $(GEN)/Lex.x
	alex --ghc $<

# Build przerywany, jeśli Happy zgłosi jakikolwiek konflikt.
$(GEN)/Par.hs: $(GEN)/Par.y
	happy --ghc --coerce --array --info $< 2> build-happy.log || (cat build-happy.log; exit 1)
	@if grep -qi conflict build-happy.log; then cat build-happy.log; rm -f $@; exit 1; fi
	@rm -f build-happy.log

test: interpreter
	./tests/run.sh

clean:
	rm -rf build interpreter $(GEN) build-happy.log
