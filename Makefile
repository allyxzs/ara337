RACKET ?= racket
RACO ?= raco

test: build
	$(RACKET) tests/test_ara337.rkt

build:
	$(RACO) make src/main.rkt tests/test_ara337.rkt tools/gerar_svg.rkt

demo: build
	./bin/ara337 demo

version: build
	./bin/ara337 --version

assets: build
	$(RACKET) tools/gerar_svg.rkt
	python3 tools/make_gifs.py

clean:
	rm -rf src/compiled src/ara337/compiled tests/compiled tools/compiled

.PHONY: test build demo version assets clean
