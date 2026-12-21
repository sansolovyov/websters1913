SHELL := /bin/sh
GCIDE_URL    := https://ftp.gnu.org/gnu/gcide/gcide-0.54.tar.xz
DICTGEN_VER  := v0.3.2
DICTGEN_BIN  ?= tools/dictgen
MDICT_CMD    ?= mdict

.PHONY: help download-gcide test test-apple-dict build apple-dict install-apple-dict mdict kobo clean

help:
	@echo "Targets:"
	@echo "  make download-gcide      Download & extract GCIDE 0.54 into data/gcide/"
	@echo "  make test                Run unit test suite (Clojure + Python)"
	@echo "  make test-apple-dict     Run Python .dictionary compiler tests"
	@echo "  make build               Build JSONL + Apple Dict, StarDict, MDict, and Kobo sources"
	@echo "  make apple-dict          Compile out/apple_dict/objects/Webster1913.dictionary (Linux/macOS)"
	@echo "  make install-apple-dict  Compile & install into ~/Library/Dictionaries/ (macOS)"
	@echo "  make mdict               Compile out/mdict/webster1913.{mdx,mdd} (requires mdict-utils)"
	@echo "  make kobo                Compile out/kobo/dicthtml-webster1913.zip (requires dictgen)"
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

mdict:
	$(MDICT_CMD) --title out/mdict/title.html --description out/mdict/description.html -a out/mdict/webster1913.txt out/mdict/webster1913.mdx
	$(MDICT_CMD) -a out/mdict/assets out/mdict/webster1913.mdd

kobo:
	"$(DICTGEN_BIN)" -o out/kobo/dicthtml-webster1913.zip out/kobo/webster1913.df

clean:
	rm -rf out/gcide.jsonl out/webster1913.jsonl out/apple_dict out/stardict out/mdict out/kobo
