(ns export
  "Loading, 1913 Webster filtering, scan-patch merging, sibling pronunciation
   inheritance, and multi-format dictionary exporters (Apple Dictionary, StarDict,
   MDict, Kobo, SLOB). HTML rendering lives in `render` (Hiccup) and static assets
   live in `resources/`."
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [gcide :as g]
            [render :as r]
            [scan-patch :as sp]
            [slob :as slob])
  (:import [java.io BufferedOutputStream DataOutputStream File FileInputStream FileOutputStream Writer]
           [java.nio.charset StandardCharsets]
           [java.text Normalizer Normalizer$Form]
           [java.util Arrays]
           [java.util.zip GZIPInputStream]))

(set! *warn-on-reflection* true)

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
  ^java.io.BufferedReader [f]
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
        (reduce (fn [acc line]
                  (if (str/blank? line)
                    acc
                    (reduce (fn [m p] (assoc m (:id p) p))
                            acc
                            (:patches (json/read-str line :key-fn keyword)))))
                {}
                (line-seq r))))))

(defn filter-entry-1913
  "Keep only 1913 Webster (+ 1913 Supplement + untagged 1913) paragraphs of an entry.
   Returns nil if no paragraphs remain."
  [entry]
  (when (webster-1913-sources? (:sources entry))
    (when-let [ps (not-empty (filterv #(webster-1913-sources? (:sources %)) (:paragraphs entry)))]
      (assoc entry :paragraphs ps))))

(defn inherit-sibling-pronunciations
  "When consecutive entries share the same primary spelling (case-insensitive, e.g.
   `Abaft` prep. followed by `Abaft` adv.) and the later entry has no pronunciation,
   inherit `:pronunciations` from the earlier entry and mark `:pr_inherited true`."
  [entries]
  (:out
    (reduce (fn [{:keys [out prev-key prev-prs]} e]
              (let [k   (some-> (first (:entries e)) str/lower-case str/trim)
                    prs (:pronunciations e)
                    e'  (if (and (empty? prs) (= k prev-key) (seq prev-prs))
                          (assoc e :pronunciations prev-prs :pr_inherited true)
                          e)]
                {:out      (conj out e')
                 :prev-key k
                 :prev-prs (or (not-empty (:pronunciations e'))
                               (when (= k prev-key) prev-prs))}))
            {:out [] :prev-key nil :prev-prs nil}
            entries)))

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
                  (into []
                        (cond-> (comp (map #(json/read-str % :key-fn keyword))
                                      (keep #(if only-1913? (filter-entry-1913 %) %))
                                      (map (fn [e]
                                             (if-let [p (get patches (:id e))]
                                               (sp/apply-patch-to-entry e p)
                                               e))))
                          limit (comp (take limit)))
                        (line-seq r)))]
    (if inherit-pr?
      (inherit-sibling-pronunciations raw)
      raw)))

(defn write-prepared-jsonl!
  "Write prepared (1913-filtered, scan-patched, pr-inherited) entries to `out-path`."
  [entries out-path]
  (io/make-parents (io/file out-path))
  (with-open [w (io/writer out-path :encoding "UTF-8")]
    (doseq [e entries]
      (.write w ^String (json/write-str e))
      (.write w "\n")))
  {:entries      (count entries)
   :with-pr      (count (filter #(seq (:pronunciations %)) entries))
   :inherited-pr (count (filter :pr_inherited entries))
   :out-path     out-path})

;;; ============================================================================
;;; 2. Shared Helpers & Renderer Facade
;;; ============================================================================

(defn- utf8 ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_8))

(defn- round-mb ^double [^File f]
  (/ (Math/round (/ (.length f) 10485.76)) 100.0))

(defn- elapsed-sec ^double [^long t0]
  (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0))

(defn- distinct-by
  "Return elements of `coll` with unique `(f item)` values, preserving first-seen order."
  [f coll]
  (first
    (reduce (fn [[acc seen] x]
              (let [k (f x)]
                (if (contains? seen k)
                  [acc seen]
                  [(conj acc x) (conj seen k)])))
            [[] #{}]
            coll)))

(defn escape-xml
  ^String [^String s]
  (-> s
      (str/replace #"[\u0000-\u0008\u000B\u000C\u000E-\u001F]" "")
      (str/replace "&" "&amp;")
      (str/replace "<" "&lt;")
      (str/replace ">" "&gt;")
      (str/replace "\"" "&quot;")))

(def render-node r/render-node)
(def render-entry-html r/render-entry-html)

(defn- slurp-resource ^String [path]
  (if-let [res (io/resource path)]
    (slurp res :encoding "UTF-8")
    (throw (ex-info (str "Missing classpath resource: " path) {:path path}))))

(defn entry-inflections
  "Extract plural (<plw>) and verb conjugation (<conjf>) index terms from the entry's head paragraph."
  [entry]
  (let [p0        (first (:paragraphs entry))
        body-node (into ["p"] (:body p0))
        entry-set (set (map str/lower-case (:entries entry)))]
    (->> (g/find-tags body-node #{"plw" "conjf"})
         (map g/node->text)
         (map #(-> % (str/replace #"[·′″‖\"*`]" "") str/trim))
         (remove #(or (str/blank? %) (< (count %) 2) (> (count %) 50)
                      (contains? entry-set (str/lower-case %))))
         distinct
         vec)))

(def ^:private ascii-ligature-map
  {\u00e6 "ae" \u00c6 "Ae"
   \u0153 "oe" \u0152 "Oe"
   \u00df "ss"
   \u00f8 "o"  \u00d8 "O"})

(defn- strip-diacritics-ascii
  "Strip combining diacritics and expand Latin ligatures for supplementary index aliases
   (e.g. `Aërobic` -> `Aerobic`, `Naïve` -> `Naive`)."
  ^String [^String s]
  (-> (Normalizer/normalize s Normalizer$Form/NFD)
      (str/replace #"\p{Mn}+" "")
      (str/escape ascii-ligature-map)))

(defn group-entries-by-primary
  "Merge homographs sharing the exact same primary headword (preserving entry order)
   and collect deduplicated synonyms (variant headwords, inflections, and ASCII-folded
   aliases for diacritic headwords)."
  [entries]
  (let [primary-of #(or (first (:entries %)) (:id %))
        by-primary (group-by primary-of entries)
        order      (distinct (map primary-of entries))]
    (mapv (fn [primary]
            (let [homographs (get by-primary primary)
                  prim-lc    (str/lower-case primary)
                  syns       (->> (concat (mapcat #(rest (:entries %)) homographs)
                                          (mapcat entry-inflections homographs)
                                          [(strip-diacritics-ascii primary)])
                                  (map #(str/trim (str %)))
                                  (remove #(or (str/blank? %) (= (str/lower-case %) prim-lc)))
                                  (distinct-by str/lower-case)
                                  vec)]
              {:primary    primary
               :homographs homographs
               :syns       syns}))
          order)))

(defn- ensure-grouped
  "Accept either raw `entries` or precomputed `(group-entries-by-primary entries)`."
  [entries-or-grouped]
  (if (and (seq entries-or-grouped) (contains? (first entries-or-grouped) :homographs))
    entries-or-grouped
    (group-entries-by-primary entries-or-grouped)))

;;; ============================================================================
;;; 3. Apple Dictionary Exporter (XML + CSS + Info.plist)
;;; ============================================================================

(defn export-apple-dict!
  "Export `entries` to an Apple Dictionary source bundle in `out-dir`:
   Webster1913.xml, Webster1913.css, Webster1913.plist."
  [entries out-dir]
  (let [dir      (io/file out-dir)
        xml-file (io/file dir "Webster1913.xml")
        t0       (System/nanoTime)
        link-fn  (fn [word] (str "x-dictionary:d:" word))]
    (.mkdirs dir)
    (spit (io/file dir "Webster1913.css") (slurp-resource "css/apple.css"))
    (spit (io/file dir "Webster1913.plist") (slurp-resource "apple/Info.plist"))
    (let [index-terms
          (with-open [^Writer w (io/writer xml-file :encoding "UTF-8")]
            (.write w "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n")
            (.write w "<d:dictionary xmlns=\"http://www.w3.org/1999/xhtml\" xmlns:d=\"http://www.apple.com/DTDs/DictionaryService-1.0.rng\">\n")
            (.write w "<d:entry id=\"front_back_matter\" d:title=\"About Webster's 1913 Unabridged\">\n")
            (.write w "  <h1>Webster's Revised Unabridged Dictionary (1913)</h1>\n")
            (.write w "  <p>Built from GCIDE 0.54 (1913 Webster + Supplement layer) enhanced with high-resolution scan recovery.</p>\n")
            (.write w "</d:entry>\n")
            (let [cnt (reduce
                        (fn [^long n e]
                          (let [eid   (:id e)
                                title (or (first (:entries e)) eid)
                                terms (distinct (:entries e))
                                infls (entry-inflections e)]
                            (.write w (str "<d:entry id=\"" (escape-xml eid) "\" d:title=\"" (escape-xml title) "\">\n"))
                            (doseq [term terms]
                              (.write w (str "  <d:index d:value=\"" (escape-xml term) "\"/>\n")))
                            (doseq [inf infls]
                              (.write w (str "  <d:index d:value=\"" (escape-xml inf) "\" d:title=\"" (escape-xml title) "\"/>\n")))
                            (.write w "  ")
                            (.write w ^String (r/render-entry-html e link-fn {:target :apple}))
                            (.write w "\n</d:entry>\n")
                            (+ n (count terms) (count infls))))
                        0
                        entries)]
              (.write w "</d:dictionary>\n")
              cnt))]
      {:out-dir     out-dir
       :entries     (count entries)
       :index-terms index-terms
       :xml-mb      (round-mb xml-file)
       :elapsed-sec (elapsed-sec t0)})))

;;; ============================================================================
;;; 4. StarDict Exporter (.ifo, .idx, .syn, .dict — StarDict 2.4.2 spec)
;;; ============================================================================

(defn- ascii-lower-byte ^long [^long b]
  (if (<= 65 b 90) (+ b 32) b))

(defn stardict-compare-bytes
  "Exact StarDict `stardict_strcmp` ordering on UTF-8 byte arrays:
   1. Compare ASCII-lowercased unsigned bytes (`g_ascii_strcasecmp`).
   2. Tie-break with exact unsigned byte comparison (`strcmp`)."
  ^long [^bytes a ^bytes b]
  (let [na (alength a)
        nb (alength b)
        n  (min na nb)
        ci (loop [i 0]
             (if (== i n)
               (Long/compare na nb)
               (let [ca (ascii-lower-byte (bit-and 0xff (aget a i)))
                     cb (ascii-lower-byte (bit-and 0xff (aget b i)))]
                 (if (== ca cb)
                   (recur (inc i))
                   (Long/compare ca cb)))))]
    (if (zero? ci)
      (Arrays/compareUnsigned a b)
      ci)))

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
        grouped   (ensure-grouped entries)]
    (.mkdirs dir)
    (spit css-file (slurp-resource "css/stardict.css"))
    (let [records
          (with-open [dict-out (BufferedOutputStream. (FileOutputStream. dict-file))]
            (second
              (reduce (fn [[^long off acc] {:keys [primary homographs syns]}]
                        (let [html   (str/join "<hr class=\"homograph-sep\"/>"
                                               (map #(r/render-entry-html % link-fn {:target :stardict}) homographs))
                              hbytes (utf8 html)
                              len    (alength hbytes)]
                          (.write dict-out hbytes)
                          [(+ off len)
                           (conj acc {:wbytes (utf8 primary)
                                      :offset off
                                      :length len
                                      :syns   syns})]))
                      [0 []]
                      grouped)))
          sorted-recs (vec (sort (fn [a b] (stardict-compare-bytes (:wbytes a) (:wbytes b))) records))
          syn-entries (with-open [idx-out (DataOutputStream. (BufferedOutputStream. (FileOutputStream. idx-file)))]
                        (vec
                          (mapcat (fn [orig-idx {:keys [^bytes wbytes offset length syns]}]
                                    (.write idx-out wbytes)
                                    (.writeByte idx-out 0)
                                    (.writeInt idx-out (int offset))
                                    (.writeInt idx-out (int length))
                                    (map (fn [s] {:sbytes (utf8 s) :orig-idx orig-idx}) syns))
                                  (range)
                                  sorted-recs)))
          sorted-syns (vec (sort (fn [a b]
                                   (let [c (stardict-compare-bytes (:sbytes a) (:sbytes b))]
                                     (if (zero? c)
                                       (Integer/compare (:orig-idx a) (:orig-idx b))
                                       c)))
                                 syn-entries))]
      (with-open [syn-out (DataOutputStream. (BufferedOutputStream. (FileOutputStream. syn-file)))]
        (doseq [{:keys [^bytes sbytes orig-idx]} sorted-syns]
          (.write syn-out sbytes)
          (.writeByte syn-out 0)
          (.writeInt syn-out (int orig-idx))))
      (spit ifo-file
            (str/join "\n"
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
       :idx-mb       (round-mb idx-file)
       :dict-mb      (round-mb dict-file)
       :elapsed-sec  (elapsed-sec t0)})))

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
        grouped     (ensure-grouped entries)
        prim-lc-set (into #{} (map #(str/lower-case (:primary %))) grouped)]
    (.mkdirs assets-dir)
    (spit (io/file dir css-name) css-text)
    (spit (io/file assets-dir css-name) css-text)
    (spit (io/file dir "title.html") bookname)
    (spit (io/file dir "description.html")
          "<p><b>Webster's Revised Unabridged Dictionary (1913)</b> — built from GCIDE 0.54 (1913 Webster + Supplement layer) enhanced with high-resolution Archive.org scan recovery.</p>")
    (let [final-seen
          (with-open [^Writer w (io/writer txt-file :encoding "UTF-8")]
            (reduce (fn [seen {:keys [primary homographs syns]}]
                      (let [body (-> (str/join "<hr class=\"homograph-sep\"/>"
                                               (map #(r/render-entry-html % link-fn {:target :mdict}) homographs))
                                     (str/replace #"[\r\n]+" " "))]
                        (.write w (str primary "\n<link rel=\"stylesheet\" type=\"text/css\" href=\""
                                       css-name "\"/><div class=\"w1913\">" body "</div>\n</>\n"))
                        (reduce (fn [s-set syn]
                                  (let [lc (str/lower-case syn)]
                                    (if (contains? s-set lc)
                                      s-set
                                      (do
                                        (.write w (str syn "\n@@@LINK=" primary "\n</>\n"))
                                        (conj s-set lc)))))
                                seen
                                syns)))
                    prim-lc-set
                    grouped))]
      {:out-dir     out-dir
       :wordcount   (count grouped)
       :redirects   (- (count final-seen) (count prim-lc-set))
       :txt-mb      (round-mb txt-file)
       :elapsed-sec (elapsed-sec t0)})))

;;; ============================================================================
;;; 6. Kobo Exporter (`dictgen` `.df` dictfile -> dicthtml-webster1913.zip)
;;; ============================================================================

(defn- sanitize-df-line
  "Clean a headword/variant line for `pgaskin/dictutil` `dictgen` `.df` format
   (no newlines, quotes, angle brackets, or leading control sigils)."
  ^String [^String s]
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
        grouped (ensure-grouped entries)]
    (.mkdirs dir)
    (let [variants
          (with-open [^Writer w (io/writer df-file :encoding "UTF-8")]
            (reduce (fn [^long n {:keys [primary homographs syns]}]
                      (let [hw (sanitize-df-line primary)]
                        (if (str/blank? hw)
                          n
                          (let [body  (-> (str/join "<hr/>"
                                                    (map #(r/render-entry-html % nil {:target :kobo}) homographs))
                                          (str/replace #"[\r\n]+" " "))
                                vsyns (->> syns (map sanitize-df-line) (remove str/blank?))]
                            (.write w (str "@ " hw "\n"))
                            (doseq [v vsyns]
                              (.write w (str "& " v "\n")))
                            (.write w (str "<html>\n" body "\n\n"))
                            (+ n (count vsyns))))))
                    0
                    grouped))]
      {:out-dir     out-dir
       :wordcount   (count grouped)
       :variants    variants
       :df-mb       (round-mb df-file)
       :elapsed-sec (elapsed-sec t0)})))

;;; ============================================================================
;;; 7. SLOB Exporter (Aard 2 / GoldenDict-ng `.slob` single-file binary)
;;; ============================================================================

(defn export-slob!
  "Export `entries` directly to a ready-to-use `.slob` dictionary file in `out-dir`
   (`webster1913.slob`), with embedded `~/css/webster1913.css`, ICU UCA collation,
   zlib-compressed 256 KB bins, and zero-duplication multi-key aliases."
  [entries out-dir & {:keys [base-name label]
                      :or   {base-name "webster1913"
                             label     "Webster's 1913 Unabridged"}}]
  (let [slob-file (io/file out-dir (str base-name ".slob"))
        css-key   (str "~/css/" base-name ".css")
        link-fn   #(str/replace % " " "%20")
        css-item  {:keys         [css-key]
                   :content-type "text/css;charset=utf-8"
                   :content      (slurp-resource "css/mdict.css")}
        art-items (map (fn [{:keys [primary homographs syns]}]
                         (let [body (str/join "<hr class=\"homograph-sep\"/>"
                                              (map #(r/render-entry-html % link-fn {:target :slob}) homographs))]
                           {:keys         (into [primary] syns)
                            :content-type "text/html;charset=utf-8"
                            :content      (str "<link rel=\"stylesheet\" type=\"text/css\" href=\"" css-key "\"/>"
                                               "<div class=\"w1913\">" body "</div>")}))
                       (ensure-grouped entries))]
    (slob/write-slob! slob-file
                      (cons css-item art-items)
                      :tags {"label"        label
                             "copyright"    "Public Domain (C. & G. Merriam Co., 1913)"
                             "license.name" "Public Domain"
                             "source"       "Webster's Revised Unabridged Dictionary (1913); GCIDE 0.54 + scan recovery"})))
