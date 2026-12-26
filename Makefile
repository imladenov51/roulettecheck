RACO ?= raco
RACKET ?= racket
FILE ?= examples/stlc.rkt

.PHONY: build examples install repl clean

build:
	$(RACO) make racket-lang.rkt roulette-lang.rkt \
		racket/lang/reader.rkt roulette/lang/reader.rkt

examples: build
	$(RACO) make $(wildcard examples/*.rkt)

install:
	$(RACO) pkg install --scope user --skip-installed --link --name roulettecheck .

repl: build
	$(RACKET) -i -e '(enter! "$(FILE)")'
