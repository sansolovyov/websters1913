SHELL := /bin/zsh
GCIDE_URL := https://ftp.gnu.org/gnu/gcide/gcide-0.54.tar.xz
DDK_REPO  := https://github.com/SebastianSzturo/Dictionary-Development-Kit.git

.PHONY: help download-gcide download-ddk test build apple-dict install-apple-dict clean

help:
	@echo "Targets:"
	@echo "  make download-gcide      Download & extract GCIDE 0.54 into data/gcide/"
	@echo "  make download-ddk        Clone Apple Dictionary Development Kit into tools/"
	@echo "  make test                Run unit test suite"
	@echo "  make build               Build JSONL, Apple Dictionary XML/CSS, and StarDict"
	@echo "  make apple-dict          Compile out/apple_dict/objects/Webster1913.dictionary (macOS)"
	@echo "  make install-apple-dict  Compile & install into ~/Library/Dictionaries/"
	@echo "  make clean               Remove generated out/ artifacts"

download-gcide:
	mkdir -p data
	curl -fL "$(GCIDE_URL)" -o data/gcide-0.54.tar.xz
	tar -xJf data/gcide-0.54.tar.xz -C data
	mv data/gcide-0.54 data/gcide

download-ddk:
	mkdir -p tools
	git clone --depth 1 "$(DDK_REPO)" tools/Dictionary-Development-Kit

test:
	clojure -M:test

build:
	clojure -M:build

apple-dict:
	cd out/apple_dict && $(MAKE) all

install-apple-dict:
	cd out/apple_dict && $(MAKE) install

clean:
	rm -rf out/gcide.jsonl out/webster1913.jsonl out/apple_dict out/stardict
