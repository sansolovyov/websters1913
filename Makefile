SHELL := /bin/sh
GCIDE_URL := https://ftp.gnu.org/gnu/gcide/gcide-0.54.tar.xz

.PHONY: help download-gcide test test-apple-dict build apple-dict install-apple-dict clean

help:
	@echo "Targets:"
	@echo "  make download-gcide      Download & extract GCIDE 0.54 into data/gcide/"
	@echo "  make test                Run unit test suite"
	@echo "  make test-apple-dict     Run Python .dictionary compiler tests"
	@echo "  make build               Build JSONL, Apple Dictionary XML/CSS, and StarDict"
	@echo "  make apple-dict          Compile out/apple_dict/objects/Webster1913.dictionary (Linux/macOS)"
	@echo "  make install-apple-dict  Compile & install into ~/Library/Dictionaries/ (macOS)"
	@echo "  make clean               Remove generated out/ artifacts"

download-gcide:
	@if [ -f data/gcide/CIDE.A ]; then \
		echo "data/gcide already exists, skipping download."; \
	else \
		mkdir -p data && \
		curl -fL "$(GCIDE_URL)" -o data/gcide-0.54.tar.xz && \
		rm -rf data/gcide-0.54 data/gcide && \
		tar -xJf data/gcide-0.54.tar.xz -C data && \
		mv data/gcide-0.54 data/gcide && \
		rm -f data/gcide-0.54.tar.xz; \
	fi

test:
	clojure -M:test
	python3 -m unittest -v scripts/test_build_apple_dict.py

test-apple-dict:
	python3 -m unittest -v scripts/test_build_apple_dict.py

build:
	clojure -M:build

apple-dict:
	cd out/apple_dict && $(MAKE) all

install-apple-dict:
	cd out/apple_dict && $(MAKE) install

clean:
	rm -rf out/gcide.jsonl out/webster1913.jsonl out/apple_dict out/stardict
