RACO ?= raco
RACKET ?= racket
FILE ?= examples/stlc.rkt

.PHONY: build examples install repl clean

build:
	$(RACO) make main.rkt symbolic.rkt

examples: build
	$(RACO) make $(wildcard examples/*.rkt)

install:
	$(RACO) pkg install --scope user --skip-installed --link --name roulettecheck "$(CURDIR)"

repl: build
	$(RACKET) -i -e '(enter! "$(FILE)")'

clean:
	find . -type d -name compiled -prune -exec rm -r {} +
