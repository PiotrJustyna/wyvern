SHELL := /bin/bash

.PHONY: help build test lint format format-check clean run dogma time dogma-demo repl all

help:
	@echo "Available targets:"
	@echo "  make build          - Build the project"
	@echo "  make test           - Run tests"
	@echo "  make lint           - Run hlint"
	@echo "  make format         - Format code with ormolu"
	@echo "  make format-check   - Check formatting without changes"
	@echo "  make clean          - Clean build artifacts"
	@echo "  make run            - Run the application"
	@echo "  make demo           - Run the application in demo mode"
	@echo "  make dogma          - Run the chain/diagram experiment"
	@echo "  make time           - Run the dogma experiment and report elapsed time"
	@echo "  make dogma-demo     - Render + time general diagrams 1..7 (wyvern-dogma)"
	@echo "  make repl           - Start GHCi REPL"
	@echo "  make all            - Build and test"

build: lint format
	cabal build --enable-executable-stripping --ghc-options="-Wall -Wunused-packages"

test: lint format
	cabal test

lint:
	hlint .

format:
	find . -name '*.hs' ! -name 'Lexer.hs' ! -name 'Parser.hs' -exec ormolu --mode inplace {} +

format-check:
	find . -name '*.hs' ! -name 'Lexer.hs' ! -name 'Parser.hs' -exec ormolu --mode check {} +

clean:
	cabal clean

run: lint format
	cabal run wyvern-diagrams -- \
	    -i "./diagrams/general/simple-diagram-5.txt" \
	    -o "./diagrams/general/simple-diagram-5.svg"

demo: lint format
	cabal run wyvern-diagrams -- \
	    -i "./diagrams/general/simple-diagram-1.txt" \
	    -o "./diagrams/general/simple-diagram-1.svg" && \
	cabal run wyvern-diagrams -- \
	    -i "./diagrams/general/simple-diagram-2.txt" \
	    -o "./diagrams/general/simple-diagram-2.svg" && \
	cabal run wyvern-diagrams -- \
	    -i "./diagrams/general/simple-diagram-3.txt" \
	    -o "./diagrams/general/simple-diagram-3.svg" && \
	cabal run wyvern-diagrams -- \
	    -i "./diagrams/general/simple-diagram-4.txt" \
	    -o "./diagrams/general/simple-diagram-4.svg" && \
	cabal run wyvern-diagrams -- \
	    -i "./diagrams/general/simple-diagram-4a.txt" \
	    -o "./diagrams/general/simple-diagram-4a.svg" && \
	cabal run wyvern-diagrams -- \
	    -i "./diagrams/general/simple-diagram-5.txt" \
	    -o "./diagrams/general/simple-diagram-5.svg"

dogma: lint format
	cabal run wyvern-dogma -- \
	    -i "./diagrams/general/simple-diagram-7.txt"

time: build
	@bin=$$(cabal list-bin wyvern-dogma); \
	TIMEFORMAT='elapsed: %6R s'; \
	time $$bin -i "./diagrams/general/simple-diagram-7.txt"

dogma-demo:
	@mkdir -p ./diagrams/general/dogma; \
	bin=$$(cabal list-bin wyvern-dogma); \
	for n in 1 2 3 4 5 6 7; do \
		echo "== simple-diagram-$$n ==" >&2; \
		TIMEFORMAT='  elapsed: %6R s'; \
		time $$bin -i "./diagrams/general/simple-diagram-$$n.txt" -o "./diagrams/general/dogma/simple-diagram-$$n.svg" >/dev/null; \
	done

repl:
	cabal repl wyvern-diagrams --repl-options="-fbreak-on-error -fbreak-on-exception"

all: build test
