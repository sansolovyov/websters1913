(ns build
  "End-to-end CLI builder:
   GCIDE 0.54 (`data/gcide`) + scan patches (`patches/scan_patches.jsonl.gz`)
   -> `out/gcide.jsonl`, `out/webster1913.jsonl`, `out/apple_dict/`, `out/stardict/`,
      `out/mdict/`, `out/kobo/`."
  (:require [clojure.java.io :as io]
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
        (println "1/6 Parsing GCIDE 0.54 -> out/gcide.jsonl ...")
        (println "   " (g/export-jsonl! "data/gcide" "out/gcide.jsonl"))))

    (println "2/6 Filtering 1913 Webster + applying scan patches + inheriting pronunciations...")
    (let [entries (ex/prepare-entries {})]
      (println "   " (ex/write-prepared-jsonl! entries "out/webster1913.jsonl"))

      (println "3/6 Exporting Apple Dictionary source -> out/apple_dict/ ...")
      (println "   " (ex/export-apple-dict! entries "out/apple_dict"))

      (println "4/6 Exporting StarDict 2.4.2 -> out/stardict/ ...")
      (println "   " (ex/export-stardict! entries "out/stardict"))

      (println "5/6 Exporting MDict source -> out/mdict/ ...")
      (println "   " (ex/export-mdict! entries "out/mdict"))

      (println "6/6 Exporting Kobo dictfile -> out/kobo/ ...")
      (println "   " (ex/export-kobo! entries "out/kobo")))

    (println "Done.")))
