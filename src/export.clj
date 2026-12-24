(ns export
  "Loading, 1913 Webster filtering, scan-patch merging, sibling pronunciation
   inheritance, and multi-format dictionary exporters (Apple Dictionary, StarDict,
   MDict, Kobo). HTML rendering lives in `render` (Hiccup) and static assets live
   in `resources/`."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [gcide :as g]
            [render :as r]
            [scan-patch :as sp])
  (:import [java.io BufferedOutputStream DataOutputStream FileInputStream FileOutputStream]
           [java.nio.charset StandardCharsets]
           [java.text Normalizer Normalizer$Form]
           [java.util.zip GZIPInputStream]))

;;; ============================================================================
;;; 1. Loading, Filtering (1913 Webster), Patching, and Sibling Inheritance
;;; ============================================================================

(def ^:private webster-1913-sources
  #{"1913 Webster" "Webster 1913 Suppl."})

(defn webster-1913-sources?
  "True if `sources` is empty (the ~797 untagged 1913 entries) or contains a 1913 Webster source."
  [sources]
  (or (empty? sources)
      (boolean (some webster-1913-sources sources))))

(defn- open-text-reader
  "Open a UTF-8 reader for a plain text or `.gz` file."
  [f]
  (let [file (io/file f)]
    (if (str/ends-with? (.getName file) ".gz")
      (io/reader (GZIPInputStream. (FileInputStream. file)) :encoding "UTF-8")
      (io/reader file :encoding "UTF-8"))))

(defn load-patches-map
  "Load all entry patches from `patches-jsonl` (plain `.jsonl` or `.jsonl.gz`) into
   `{entry-id {:pr ... :unknowns [...]}}`. Returns empty map if file does not exist."
  [patches-jsonl]
  (let [f (io/file patches-jsonl)]
    (if-not (.exists f)
      {}
      (with-open [r (open-text-reader f)]
        (reduce
          (fn [acc line]
            (if (str/blank? line)
              acc
              (let [row (json/read-str line :key-fn keyword)]
                (reduce (fn [m p] (assoc m (:id p) p))
                        acc
                        (:patches row)))))
          {}
          (line-seq r))))))

(defn filter-entry-1913
  "Keep only 1913 Webster (+ 1913 Supplement + untagged 1913) paragraphs of an entry.
   Returns nil if no paragraphs remain."
  [entry]
  (when (webster-1913-sources? (:sources entry))
    (let [ps (vec (filter #(webster-1913-sources? (:sources %)) (:paragraphs entry)))]
      (when (seq ps)
        (assoc entry :paragraphs ps)))))

(defn inherit-sibling-pronunciations
  "When consecutive entries share the same primary spelling (case-insensitive, e.g.
   `Abaft` prep. followed by `Abaft` adv.) and the later entry has no pronunciation,
   inherit `:pronunciations` from the earlier entry and mark `:pr_inherited true`."
  [entries]
  (let [out (transient [])]
    (loop [xs       (seq entries)
           prev-key nil
           prev-prs nil]
      (if-not xs
        (persistent! out)
        (let [e        (first xs)
              k        (some-> (first (:entries e)) str/lower-case str/trim)
              prs      (:pronunciations e)
              e'       (if (and (empty? prs) (= k prev-key) (seq prev-prs))
                         (assoc e :pronunciations prev-prs :pr_inherited true)
                         e)
              next-prs (if (seq (:pronunciations e'))
                         (:pronunciations e')
                         (when (= k prev-key) prev-prs))]
          (conj! out e')
          (recur (next xs) k next-prs))))))

(defn- default-patches-path []
  (if (.exists (io/file "patches/scan_patches.jsonl.gz"))
    "patches/scan_patches.jsonl.gz"
    "out/scan_patches.jsonl"))

(defn prepare-entries
  "Load entries from `gcide-jsonl`, optionally filter to 1913 Webster, apply
   scan patches from `patches-jsonl` (if present), and inherit sibling pronunciations."
  [{:keys [gcide-jsonl patches-jsonl only-1913? inherit-pr? limit]
    :or   {gcide-jsonl   "out/gcide.jsonl"
           patches-jsonl (default-patches-path)
           only-1913?    true
           inherit-pr?   true}}]
  (let [patches (if patches-jsonl (load-patches-map patches-jsonl) {})
        raw     (with-open [r (io/reader gcide-jsonl :encoding "UTF-8")]
                  (->> (line-seq r)
                       (map #(json/read-str % :key-fn keyword))
                       (keep #(if only-1913? (filter-entry-1913 %) %))
                       (map (fn [e]
                              (if-let [p (get patches (:id e))]
                                (sp/apply-patch-to-entry e p)
                                e)))
                       (#(if limit (take limit %) %))
                       vec))]
    (if inherit-pr?
      (inherit-sibling-pronunciations raw)
      raw)))

(defn write-prepared-jsonl!
  "Write prepared (1913-filtered, scan-patched, pr-inherited) entries to `out-path`."
  [entries out-path]
  (io/make-parents (io/file out-path))
  (with-open [w (io/writer out-path :encoding "UTF-8")]
    (doseq [e entries]
      (.write w (json/write-str e))
      (.write w "\n")))
  {:entries      (count entries)
   :with-pr      (count (filter #(seq (:pronunciations %)) entries))
   :inherited-pr (count (filter :pr_inherited entries))
   :out-path     out-path})

;;; ============================================================================
;;; 2. Shared Helpers & Renderer Facade
;;; ============================================================================

(defn escape-xml
  [^String s]
  (-> s
      (str/replace #"[\u0000-\u0008\u000B\u000C\u000E-\u001F]" "")
      (str/replace "&" "&amp;")
      (str/replace "<" "&lt;")
      (str/replace ">" "&gt;")
      (str/replace "\"" "&quot;")))

(def render-node r/render-node)
(def render-entry-html r/render-entry-html)

(defn- slurp-resource
  [path]
  (if-let [res (io/resource path)]
    (slurp res :encoding "UTF-8")
    (throw (ex-info (str "Missing classpath resource: " path) {:path path}))))

(defn entry-inflections
  "Extract plural (<plw>) and verb conjugation (<conjf>) index terms from the entry's head paragraph."
  [entry]
  (let [p0        (first (:paragraphs entry))
        body-node (into ["p"] (:body p0))
        forms     (->> (g/find-tags body-node #{"plw" "conjf"})
                       (map g/node->text)
                       (map #(-> % (str/replace #"[·′″‖\"*`]" "") str/trim))
                       (remove #(or (str/blank? %) (< (count %) 2) (> (count %) 50))))
        entry-set (set (map str/lower-case (:entries entry)))]
    (vec (distinct (remove #(contains? entry-set (str/lower-case %)) forms)))))

(defn- strip-diacritics-ascii
  "Strip combining diacritics and expand Latin ligatures for supplementary index aliases
   (e.g. `Aërobic` -> `Aerobic`, `Naïve` -> `Naive`)."
  [^String s]
  (-> (Normalizer/normalize s Normalizer$Form/NFD)
      (.replaceAll "\\p{InCombiningDiacriticalMarks}+" "")
      (.replace "æ" "ae") (.replace "Æ" "Ae")
      (.replace "œ" "oe") (.replace "Œ" "Oe")
      (.replace "ß" "ss")
      (.replace "ø" "o")  (.replace "Ø" "O")))

(defn- group-entries-by-primary
  "Merge homographs sharing the exact same primary headword (preserving entry order)
   and collect deduplicated synonyms (variant headwords, inflections, and ASCII-folded
   aliases for diacritic headwords)."
  [entries]
  (let [by-key (java.util.LinkedHashMap.)]
    (doseq [e entries]
      (let [primary (or (first (:entries e)) (:id e))
            ^java.util.ArrayList bucket (or (.get by-key primary)
                                            (let [b (java.util.ArrayList.)]
                                              (.put by-key primary b)
                                              b))]
        (.add bucket e)))
    (vec
      (for [^java.util.Map$Entry kv (.entrySet by-key)]
        (let [primary    (.getKey kv)
              homographs (vec (.getValue kv))
              prim-lc    (str/lower-case primary)
              raw-syns   (concat
                           (mapcat #(rest (:entries %)) homographs)
                           (mapcat entry-inflections homographs)
                           (let [folded (strip-diacritics-ascii primary)]
                             (when-not (= (str/lower-case folded) prim-lc)
                               [folded])))
              syns       (loop [xs (seq raw-syns) seen #{prim-lc} acc []]
                           (if-not xs
                             acc
                             (let [s  (str/trim (str (first xs)))
                                   lc (str/lower-case s)]
                               (if (or (str/blank? s) (contains? seen lc))
                                 (recur (next xs) seen acc)
                                 (recur (next xs) (conj seen lc) (conj acc s))))))]
          {:primary    primary
           :homographs homographs
           :syns       syns})))))

;;; ============================================================================
;;; 3. Apple Dictionary Exporter (XML + CSS + Info.plist + Makefile)
;;; ============================================================================

(defn export-apple-dict!
  "Export `entries` to an Apple Dictionary source bundle in `out-dir`:
   Webster1913.xml, Webster1913.css, Webster1913.plist, Makefile."
  [entries out-dir]
  (let [dir         (io/file out-dir)
        xml-file    (io/file dir "Webster1913.xml")
        t0          (System/nanoTime)
        index-count (atom 0)
        link-fn     (fn [word] (str "x-dictionary:d:" word))]
    (.mkdirs dir)
    (spit (io/file dir "Webster1913.css") (slurp-resource "css/apple.css"))
    (spit (io/file dir "Webster1913.plist") (slurp-resource "apple/Info.plist"))
    (spit (io/file dir "Makefile") (slurp-resource "apple/Makefile"))
    (with-open [w (io/writer xml-file :encoding "UTF-8")]
      (.write w "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n")
      (.write w "<d:dictionary xmlns=\"http://www.w3.org/1999/xhtml\" xmlns:d=\"http://www.apple.com/DTDs/DictionaryService-1.0.rng\">\n")
      (.write w "<d:entry id=\"front_back_matter\" d:title=\"About Webster's 1913 Unabridged\">\n")
      (.write w "  <h1>Webster's Revised Unabridged Dictionary (1913)</h1>\n")
      (.write w "  <p>Built from GCIDE 0.54 (1913 Webster + Supplement layer) enhanced with high-resolution scan recovery.</p>\n")
      (.write w "</d:entry>\n")
      (doseq [e entries]
        (let [eid   (:id e)
              title (or (first (:entries e)) eid)
              infls (entry-inflections e)]
          (.write w "<d:entry id=\"")
          (.write w (escape-xml eid))
          (.write w "\" d:title=\"")
          (.write w (escape-xml title))
          (.write w "\">\n")
          (doseq [term (distinct (:entries e))]
            (swap! index-count inc)
            (.write w "  <d:index d:value=\"")
            (.write w (escape-xml term))
            (.write w "\"/>\n"))
          (doseq [inf infls]
            (swap! index-count inc)
            (.write w "  <d:index d:value=\"")
            (.write w (escape-xml inf))
            (.write w "\" d:title=\"")
            (.write w (escape-xml title))
            (.write w "\"/>\n"))
          (.write w "  ")
          (.write w (r/render-entry-html e link-fn {:target :apple}))
          (.write w "\n</d:entry>\n")))
      (.write w "</d:dictionary>\n"))
    {:out-dir     out-dir
     :entries     (count entries)
     :index-terms @index-count
     :xml-mb      (/ (Math/round (/ (.length xml-file) 10485.76)) 100.0)
     :elapsed-sec (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0)}))

;;; ============================================================================
;;; 4. StarDict Exporter (.ifo, .idx, .syn, .dict — StarDict 2.4.2 spec)
;;; ============================================================================

(defn- ascii-lower-byte ^long [^long b]
  (if (and (>= b 65) (<= b 90)) (+ b 32) b))

(defn stardict-compare-bytes
  "Exact StarDict `stardict_strcmp` ordering on UTF-8 byte arrays:
   1. Compare ASCII-lowercased unsigned bytes (`g_ascii_strcasecmp`).
   2. Tie-break with exact unsigned byte comparison (`strcmp`)."
  [^bytes a ^bytes b]
  (let [na (alength a)
        nb (alength b)
        n  (min na nb)
        ci (loop [i 0]
             (if (= i n)
               (Long/compare na nb)
               (let [ca (ascii-lower-byte (bit-and 0xff (aget a i)))
                     cb (ascii-lower-byte (bit-and 0xff (aget b i)))]
                 (if (= ca cb)
                   (recur (inc i))
                   (Long/compare ca cb)))))]
    (if-not (zero? ci)
      ci
      (loop [i 0]
        (if (= i n)
          (Long/compare na nb)
          (let [ca (bit-and 0xff (aget a i))
                cb (bit-and 0xff (aget b i))]
            (if (= ca cb)
              (recur (inc i))
              (Long/compare ca cb))))))))

(defn export-stardict!
  "Export `entries` to StarDict 2.4.2 format in `out-dir`:
   webster1913.ifo, webster1913.idx, webster1913.syn, webster1913.dict (HTML),
   and webster1913.css (CSS 2.1 companion stylesheet)."
  [entries out-dir & {:keys [base-name bookname]
                      :or   {base-name "webster1913"
                             bookname  "Webster's 1913 Unabridged Dictionary"}}]
  (let [dir       (io/file out-dir)
        dict-file (io/file dir (str base-name ".dict"))
        idx-file  (io/file dir (str base-name ".idx"))
        syn-file  (io/file dir (str base-name ".syn"))
        ifo-file  (io/file dir (str base-name ".ifo"))
        css-file  (io/file dir (str base-name ".css"))
        t0        (System/nanoTime)
        link-fn   (fn [word] (str "bword://" word))
        grouped   (group-entries-by-primary entries)
        records   (transient [])]
    (.mkdirs dir)
    (spit css-file (slurp-resource "css/stardict.css"))
    (with-open [dict-out (BufferedOutputStream. (FileOutputStream. dict-file))]
      (let [offset (atom 0)]
        (doseq [{:keys [primary homographs syns]} grouped]
          (let [html   (str/join "<hr class=\"homograph-sep\"/>"
                                 (map #(r/render-entry-html % link-fn {:target :stardict}) homographs))
                hbytes (.getBytes ^String html StandardCharsets/UTF_8)
                off    @offset
                len    (alength hbytes)]
            (.write dict-out hbytes)
            (swap! offset + len)
            (conj! records {:word   primary
                            :wbytes (.getBytes ^String primary StandardCharsets/UTF_8)
                            :offset off
                            :length len
                            :syns   syns})))))
    (let [sorted-recs (vec (sort (fn [a b] (stardict-compare-bytes (:wbytes a) (:wbytes b)))
                                 (persistent! records)))
          syn-entries (transient [])]
      (with-open [idx-out (DataOutputStream. (BufferedOutputStream. (FileOutputStream. idx-file)))]
        (doseq [[orig-idx {:keys [wbytes offset length syns]}] (map-indexed vector sorted-recs)]
          (.write idx-out ^bytes wbytes)
          (.writeByte idx-out 0)
          (.writeInt idx-out (int offset))
          (.writeInt idx-out (int length))
          (doseq [s syns]
            (conj! syn-entries {:sbytes   (.getBytes ^String s StandardCharsets/UTF_8)
                                :orig-idx orig-idx}))))
      (let [sorted-syns (vec (sort (fn [a b]
                                     (let [c (stardict-compare-bytes (:sbytes a) (:sbytes b))]
                                       (if (zero? c)
                                         (Integer/compare (:orig-idx a) (:orig-idx b))
                                         c)))
                                   (persistent! syn-entries)))]
        (with-open [syn-out (DataOutputStream. (BufferedOutputStream. (FileOutputStream. syn-file)))]
          (doseq [{:keys [sbytes orig-idx]} sorted-syns]
            (.write syn-out ^bytes sbytes)
            (.writeByte syn-out 0)
            (.writeInt syn-out (int orig-idx))))
        (spit ifo-file
              (str/join
                "\n"
                ["StarDict's dict ifo file"
                 "version=2.4.2"
                 (str "wordcount=" (count sorted-recs))
                 (str "synwordcount=" (count sorted-syns))
                 (str "idxfilesize=" (.length idx-file))
                 (str "bookname=" bookname)
                 "author=C. & G. Merriam Co."
                 "date=1913"
                 "sametypesequence=h"
                 "description=Webster's Revised Unabridged Dictionary (1913), built from GCIDE 0.54 + high-resolution scan recovery."
                 ""]))
        {:out-dir      out-dir
         :wordcount    (count sorted-recs)
         :synwordcount (count sorted-syns)
         :idx-mb       (/ (Math/round (/ (.length idx-file) 10485.76)) 100.0)
         :dict-mb      (/ (Math/round (/ (.length dict-file) 10485.76)) 100.0)
         :elapsed-sec  (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0)}))))

;;; ============================================================================
;;; 5. MDict Exporter (.txt + .css + title/description -> mdict-utils .mdx/.mdd)
;;; ============================================================================

(defn export-mdict!
  "Export `entries` to MDict source format in `out-dir`:
   webster1913.txt (MDX `</>` source), webster1913.css, assets/webster1913.css (for .mdd),
   title.html, description.html. Compile with `mdict-utils` (`mdict -a`)."
  [entries out-dir & {:keys [base-name bookname]
                      :or   {base-name "webster1913"
                             bookname  "Webster's 1913 Unabridged Dictionary"}}]
  (let [dir         (io/file out-dir)
        assets-dir  (io/file dir "assets")
        txt-file    (io/file dir (str base-name ".txt"))
        css-name    (str base-name ".css")
        css-text    (slurp-resource "css/mdict.css")
        t0          (System/nanoTime)
        link-fn     (fn [word] (str "entry://" word))
        grouped     (group-entries-by-primary entries)
        prim-lc-set (set (map #(str/lower-case (:primary %)) grouped))
        seen-redirs (java.util.HashSet.)
        redir-count (atom 0)]
    (.mkdirs assets-dir)
    (spit (io/file dir css-name) css-text)
    (spit (io/file assets-dir css-name) css-text)
    (spit (io/file dir "title.html") bookname)
    (spit (io/file dir "description.html")
          "<p><b>Webster's Revised Unabridged Dictionary (1913)</b> — built from GCIDE 0.54 (1913 Webster + Supplement layer) enhanced with high-resolution Archive.org scan recovery.</p>")
    (with-open [w (io/writer txt-file :encoding "UTF-8")]
      (doseq [{:keys [primary homographs syns]} grouped]
        (let [body (str/join "<hr class=\"homograph-sep\"/>"
                             (map #(r/render-entry-html % link-fn {:target :mdict}) homographs))
              body (str/replace body #"[\r\n]+" " ")]
          (.write w primary)
          (.write w "\n")
          (.write w "<link rel=\"stylesheet\" type=\"text/css\" href=\"")
          (.write w css-name)
          (.write w "\"/><div class=\"w1913\">")
          (.write w body)
          (.write w "</div>\n</>\n")
          (doseq [s syns]
            (let [lc (str/lower-case s)]
              (when (and (not (contains? prim-lc-set lc))
                         (.add seen-redirs lc))
                (swap! redir-count inc)
                (.write w s)
                (.write w "\n@@@LINK=")
                (.write w primary)
                (.write w "\n</>\n")))))))
    {:out-dir     out-dir
     :wordcount   (count grouped)
     :redirects   @redir-count
     :txt-mb      (/ (Math/round (/ (.length txt-file) 10485.76)) 100.0)
     :elapsed-sec (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0)}))

;;; ============================================================================
;;; 6. Kobo Exporter (`dictgen` `.df` dictfile -> dicthtml-webster1913.zip)
;;; ============================================================================

(defn- sanitize-df-line
  "Clean a headword/variant line for `pgaskin/dictutil` `dictgen` `.df` format
   (no newlines, quotes, angle brackets, or leading control sigils)."
  [^String s]
  (-> (or s "")
      (str/replace #"[\r\n]+" " ")
      (str/replace #"[\"`<>]" "")
      str/trim))

(defn export-kobo!
  "Export `entries` to `pgaskin/dictutil` `dictgen` `.df` format in `out-dir`:
   webster1913.df. Compile to `dicthtml-webster1913.zip` via `dictgen`."
  [entries out-dir & {:keys [base-name]
                      :or   {base-name "webster1913"}}]
  (let [dir     (io/file out-dir)
        df-file (io/file dir (str base-name ".df"))
        t0      (System/nanoTime)
        grouped (group-entries-by-primary entries)
        var-cnt (atom 0)]
    (.mkdirs dir)
    (with-open [w (io/writer df-file :encoding "UTF-8")]
      (doseq [{:keys [primary homographs syns]} grouped]
        (let [hw   (sanitize-df-line primary)
              body (str/join "<hr/>"
                             (map #(r/render-entry-html % nil {:target :kobo}) homographs))
              body (str/replace body #"[\r\n]+" " ")]
          (when-not (str/blank? hw)
            (.write w "@ ")
            (.write w hw)
            (.write w "\n")
            (doseq [s syns]
              (let [v (sanitize-df-line s)]
                (when-not (str/blank? v)
                  (swap! var-cnt inc)
                  (.write w "& ")
                  (.write w v)
                  (.write w "\n"))))
            (.write w "<html>\n")
            (.write w body)
            (.write w "\n\n")))))
    {:out-dir     out-dir
     :wordcount   (count grouped)
     :variants    @var-cnt
     :df-mb       (/ (Math/round (/ (.length df-file) 10485.76)) 100.0)
     :elapsed-sec (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0)}))
