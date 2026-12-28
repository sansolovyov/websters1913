(ns build
  "End-to-end CLI builder:
   GCIDE 0.54 (`data/gcide`) + scan patches (`patches/scan_patches.jsonl.gz`)
   -> `out/gcide.jsonl`, `out/webster1913.jsonl`, `out/apple_dict/` (+ compiled `.dictionary`),
      `out/stardict/`, `out/mdict/`, `out/kobo/`."
  (:require [apple-dict :as ad]
            [clojure.java.io :as io]
            [export :as ex]
            [gcide :as g]))

(defn -main
  [& args]
  (let [flags       (set args)
        skip-gcide? (and (.exists (io/file "out/gcide.jsonl"))
                         (contains? flags "--reuse-gcide"))]
    (when-not (.exists (io/file "data/gcide/CIDE.A"))
      (binding [*out* *err*]
        (println "Error: data/gcide/CIDE.A not found. Run `make download-gcide` first."))
      (System/exit 1))

    (if skip-gcide?
      (println "Reusing existing out/gcide.jsonl...")
      (do
        (println "1/8 Parsing GCIDE 0.54 -> out/gcide.jsonl ...")
        (println "   " (g/export-jsonl! "data/gcide" "out/gcide.jsonl"))))

    (println "2/8 Filtering 1913 Webster + applying scan patches + inheriting pronunciations...")
    (let [entries (ex/prepare-entries {})]
      (println "   " (ex/write-prepared-jsonl! entries "out/webster1913.jsonl"))

      (println "3/8 Exporting Apple Dictionary source -> out/apple_dict/ ...")
      (println "   " (ex/export-apple-dict! entries "out/apple_dict"))

      (println "4/8 Compiling Apple .dictionary bundle -> out/apple_dict/objects/Webster1913.dictionary ...")
      (println "   " (ad/compile-dictionary! {:dict-name  "Webster1913"
                                              :xml-path   "out/apple_dict/Webster1913.xml"
                                              :css-path   "out/apple_dict/Webster1913.css"
                                              :plist-path "out/apple_dict/Webster1913.plist"
                                              :output-dir "out/apple_dict/objects"}))

      (let [grouped (ex/group-entries-by-primary entries)]
        (println "5/8 Exporting StarDict 2.4.2 -> out/stardict/ ...")
        (println "   " (ex/export-stardict! grouped "out/stardict"))

        (println "6/8 Exporting MDict source -> out/mdict/ ...")
        (println "   " (ex/export-mdict! grouped "out/mdict"))

        (println "7/8 Exporting Kobo dictfile -> out/kobo/ ...")
        (println "   " (ex/export-kobo! grouped "out/kobo"))

        (println "8/8 Exporting SLOB (Aard 2 / GoldenDict-ng) -> out/slob/webster1913.slob ...")
        (println "   " (ex/export-slob! grouped "out/slob"))))

    (println "Done.")
    (shutdown-agents)))
