# Webster's Revised Unabridged Dictionary (1913)

A clean, high-fidelity digital edition of *Webster's Revised Unabridged Dictionary (1913)* built in Clojure, with **Apple Dictionary (`.dictionary`)**, **SLOB (`.slob` for Aard 2 / GoldenDict-ng)**, **MDict (`.mdx`/`.mdd`)**, **StarDict 2.4.2**, **Kobo (`dicthtml-*.zip`)**, and canonical **JSONL** exports.

## Why This Exists

Existing digital editions of the 1913 Webster have well-known gaps:
- Project Gutenberg dumps either strip pronunciations or corrupt diacritics across mixed encodings.
- **GCIDE 0.54** preserves rich semantic markup and explicit `<source>` tags, but leaves ~85% of 1913 pronunciations as `(?)` placeholders and ~12k Greek/etymology words as `<?/`.

This project parses **GCIDE 0.54** cleanly, filters strictly to the **1913 Webster + 1913 Supplement** layer, and recovers the missing pronunciations and Greek/etymology tokens directly from high-resolution scans of the 1913 volume (`webstersinternat00port` on Archive.org, exact 1:1 pagination across pages 1–1681).

### Corpus Stats
- **113,983** authentic 1913 Webster entries (**136,781** indexed headwords & inflections)
- **103,389** entries with authentic 1913 Webster pronunciations (up from 16,953 in raw GCIDE):
  - **74,924** pronunciations recovered from page scans
  - **11,461** inherited across consecutive same-word entries (e.g. *Abaft* prep. → *Abaft* adv.)
- **11,501** missing Greek & etymology `[?]` tokens recovered from page scans
- **0** XML parse errors, **0** unknown entities

The complete scan recovery dataset is committed directly in [`patches/scan_patches.jsonl.gz`](patches/scan_patches.jsonl.gz) (~870 KB), so anyone can rebuild all outputs offline without calling any VLM API or downloading the 3.4 GB scan archive.

## Quick Start

### Prerequisites
- [Clojure CLI](https://clojure.org/guides/install_clojure) + Java 17+
- Optional: `mdict-utils` (`pip install mdict-utils`) for MDict `.mdx`/`.mdd`, and [`dictgen`](https://github.com/pgaskin/dictutil/releases) for Kobo `.zip`

### Build Everything

```sh
# 1. Download GCIDE 0.54 (~16 MB)
make download-gcide

# 2. Run tests
make test

# 3. Parse GCIDE, apply scan patches, compile Apple .dictionary, and export JSONL + StarDict, MDict & Kobo sources
make build
```

### Install & Package Ready-to-Use Dictionaries

```sh
# Install into ~/Library/Dictionaries/Webster1913.dictionary (macOS)
make install-apple-dict

# MDict (.mdx + .mdd with full light/dark CSS for GoldenDict-ng, DictTango, Eudic)
make mdict

# Kobo eReader (dicthtml-webster1913.zip via dictgen)
make kobo
```

Then restart `Dictionary.app` (`Cmd+Q` and reopen) and enable **Webster's 1913 Unabridged** in *Settings*. Both light (warm paper) and dark (warm charcoal) themes are supported natively via `DCSDictionaryUseSystemAppearance`.

## Repository Layout

| Path | Purpose |
|---|---|
| `src/gcide.clj` | GCIDE 0.54 SGML→XML normalizer, 241-entity Unicode mapper, polytonic Greek transliterator, Hiccup IR & JSONL exporter |
| `src/scan_patch.clj` | Archive.org JP2 tile extractor, VLM prompt/response parser, diacritic normalizer, and patch applicator |
| `src/gemini_batch.clj` | Resumable Gemini Batch API client used to run full-volume scan recovery (1,675 pages) |
| `src/abbrevs.clj` | 1913 Webster abbreviation expansion tables (POS, inflections, domains, usage marks, authors) |
| `src/synonyms.clj` | Synonym list, group heading, and discrimination essay structuring in Hiccup |
| `src/render.clj` | Shared semantic Hiccup 2 → XHTML renderer used by all 4 dictionary formats |
| `src/export.clj` | 1913 filter, sibling pronunciation inheritance, Apple Dictionary, SLOB, StarDict 2.4.2, MDict & Kobo exporters |
| `src/apple_dict.clj` | Pure-Clojure cross-platform Apple `.dictionary` compiler (`Body.data`, `KeyText.*`, `EntryID.*`, `Info.plist`) |
| `src/slob.clj` | Pure-Clojure `.slob` (Aard 2 / GoldenDict-ng) binary writer & reader with ICU4J UCA collation and zlib bins |
| `src/build.clj` | CLI entry point for `clojure -M:build` |
| `src/gcide_test.clj` | Unit & round-trip tests covering GCIDE parsing, patches, Hiccup rendering, all 4 formats, and Apple `.dictionary` compilation |
| `resources/` | Standalone stylesheets (`css/apple.css`, `css/mdict.css`, `css/stardict.css`) and `apple/Info.plist` |
| `patches/scan_patches.jsonl.gz` | Pre-recovered 1913 scan patches (all 1,675 pages, gzip-compressed) |

## Re-running Scan Recovery (Optional)

You do **not** need to run this to build the dictionary — `patches/scan_patches.jsonl.gz` already contains all 1,675 pages. If you want to inspect or re-run specific pages against the scans:
1. Download `webstersinternat00port_jp2.zip` from Archive.org into `data/scans/`.
2. Add your Gemini API key to `~/.netrc` under `machine generativelanguage.googleapis.com`.
3. Use `scan-patch/run-pages!` or `gemini-batch/submit-all!` from a Clojure REPL.

## License & Attribution

- **1913 Webster text & scans:** Public Domain (*Webster's Revised Unabridged Dictionary*, C. & G. Merriam Co., 1913).
- **GCIDE 0.54 source data:** GNU General Public License v3 (downloaded separately via `make download-gcide`).
- **Code & patches in this repository:** MIT / Public Domain.
