(ns apple-dict
  "Cross-platform Apple Dictionary (.dictionary) compiler in pure Clojure/JVM.

   Generates IDXDictionaryVersion 1 (macOS 10.5+ through macOS 15 Sequoia):
     - Contents/Info.plist       (XML 1.0 plist with IDXDictionaryIndexes schema)
     - Contents/DefaultStyle.css
     - Contents/Body.data        (HeapAccessMethod, zlib-compressed XML entries)
     - Contents/KeyText.data     (HeapAccessMethod, uncompressed UTF-16LE key records)
     - Contents/KeyText.index    (TrieAccessMethod 'eirt' double-array trie)
     - Contents/EntryID.data     (HeapAccessMethod, uncompressed reference records)
     - Contents/EntryID.index    (TrieAccessMethod 'eirt' double-array trie)"
  (:require [clojure.data.xml :as xml]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io BufferedOutputStream ByteArrayOutputStream File FileOutputStream OutputStream RandomAccessFile Reader]
           [java.nio ByteBuffer ByteOrder]
           [java.nio.charset StandardCharsets]
           [java.text Normalizer Normalizer$Form]
           [java.util ArrayList Arrays Locale]
           [java.util.regex Pattern]
           [java.util.zip Deflater]))

(set! *warn-on-reflection* true)

;;; ============================================================================
;;; 1. Key Normalization (matches DCSNormalizeSearchString & add_supplementary_key)
;;; ============================================================================

(def ^:private norm-char-map
  {\u00ad ""      \-     " "     \u2010 " "     \u2013 " "     \u2014 " "
   \u2015 " "     \u2212 " "     \uff0d " "     \u00a0 " "     \u3000 " "
   \u2000 "\u2002" \u2001 "\u2003"
   \u2018 "'"     \u2019 "'"     \uff07 "'"
   \u201c "\""    \u201d "\""    \uff02 "\""
   \ufb00 "ff"    \ufb01 "fi"    \ufb02 "fl"    \ufb03 "ffi"   \ufb04 "ffl"
   \u00bd "1/2"   \u00bc "1/4"   \u00be "3/4"})

(def ^:private supp-char-map
  {\u00e6 "ae"  \u0153 "oe"  \u00df "ss"  \u00f8 "o"})

(defn normalize-key-text
  "Normalize a dictionary search key the same way as DCSNormalizeSearchString."
  ^String [^String text]
  (-> (Normalizer/normalize text Normalizer$Form/NFC)
      (str/escape norm-char-map)
      (.toLowerCase Locale/ROOT)
      (str/replace #"^ +| +$" "")))

(defn supplementary-key-text
  "Strip combining diacritics and expand Latin ligatures (matches add_supplementary_key)."
  ^String [^String normalized]
  (-> (Normalizer/normalize normalized Normalizer$Form/NFD)
      (str/replace #"\p{Mn}+" "")
      (Normalizer/normalize Normalizer$Form/NFC)
      (str/escape supp-char-map)))

;;; ============================================================================
;;; 2. Little-Endian Binary Helpers & HeapAccessMethod Writer
;;; ============================================================================

(def ^:private ^:const header-prefix-size 0x40)
(def ^:private ^:const heap-header-size 0x20)
(def ^:private ^:const heap-first-record-offset 0x20)

(defn- write-u32-le! [^OutputStream out ^long v]
  (.write out (int (bit-and v 0xff)))
  (.write out (int (bit-and (unsigned-bit-shift-right v 8) 0xff)))
  (.write out (int (bit-and (unsigned-bit-shift-right v 16) 0xff)))
  (.write out (int (bit-and (unsigned-bit-shift-right v 24) 0xff))))

(defn- write-u16-le! [^OutputStream out ^long v]
  (.write out (int (bit-and v 0xff)))
  (.write out (int (bit-and (unsigned-bit-shift-right v 8) 0xff))))

(defn- le-ints ^bytes [vals]
  (let [bb (doto (ByteBuffer/allocate (* 4 (count vals)))
             (.order ByteOrder/LITTLE_ENDIAN))]
    (doseq [v vals]
      (.putInt bb (unchecked-int (long v))))
    (.array bb)))

(defn- compress-body-record ^bytes [^Deflater deflater ^bytes scratch ^bytes xml-bytes]
  (.reset deflater)
  (.setInput deflater xml-bytes)
  (.finish deflater)
  (let [out (ByteArrayOutputStream. (max 64 (alength xml-bytes)))]
    (write-u32-le! out (alength xml-bytes))
    (while (not (.finished deflater))
      (let [cnt (.deflate deflater scratch)]
        (when (pos? cnt)
          (.write out scratch 0 cnt))))
    (.toByteArray out)))

(defn- write-heap-stream!
  "Stream records into a HeapAccessMethod file. Calls `(f add-record!)` where
   `(add-record! ^bytes payload)` appends a record and returns its `^long` data-id.
   Pads to a 4096-byte page boundary after 0x40, patches the 0x40 header, and returns
   `[file-size result-of-f]`."
  [^File file f]
  (let [rel-off (volatile! heap-first-record-offset)
        rec-cnt (volatile! 0)
        result  (with-open [out (BufferedOutputStream. (FileOutputStream. file) 65536)]
                  (.write out (byte-array (+ header-prefix-size heap-header-size)))
                  (let [res (f (fn ^long [^bytes payload]
                                 (let [id  ^long @rel-off
                                       len (alength payload)
                                       tot (+ len 4)]
                                   (write-u32-le! out tot)
                                   (write-u32-le! out len)
                                   (.write out payload 0 len)
                                   (vreset! rel-off (+ id 4 tot))
                                   (vswap! rec-cnt inc)
                                   id)))
                        rem (mod ^long @rel-off 4096)]
                    (when (pos? rem)
                      (.write out (byte-array (- 4096 rem))))
                    res))]
    (with-open [raf (RandomAccessFile. file "rw")]
      (.seek raf header-prefix-size)
      (.write raf (le-ints [@rel-off 0 0xFFFFFFFF heap-first-record-offset
                            0 @rec-cnt 0xFFFFFFFF 0xFFFFFFFF])))
    [(.length file) result]))

(defn- write-heap-records!
  "Write a sequence of `^bytes` payloads into a HeapAccessMethod file.
   Returns `[file-size [data-id ...]]`."
  [^File file payloads]
  (write-heap-stream! file #(mapv % payloads)))

(defn- pack-heap-items ^bytes [items]
  (let [baos (ByteArrayOutputStream. (* (count items) 32))]
    (write-u32-le! baos (count items))
    (doseq [^bytes item items]
      (write-u16-le! baos (alength item))
      (.write baos item 0 (alength item)))
    (.toByteArray baos)))

;;; ============================================================================
;;; 3. DARTS-Style Double-Array Trie ('eirt': KeyText.index, EntryID.index)
;;; ============================================================================

(def ^:private ^:const trie-header-size 16)
(def ^:private ^:const trie-flags 0x00010101)

(defn- collect-trie-children!
  "Partition `keys-arr[lo..hi)` by byte at `depth` into scratch arrays `c-codes`,
   `c-lo`, `c-hi`, `c-leaf`. Returns the child count."
  [^objects keys-arr ^longs vals-arr depth lo hi
   ^ints c-codes ^ints c-lo ^ints c-hi ^longs c-leaf]
  (let [depth     (int depth)
        lo        (int lo)
        hi        (int hi)
        has-term? (== (alength ^bytes (aget keys-arr lo)) depth)]
    (when has-term?
      (aset-int c-codes 0 0)
      (aset-int c-lo 0 lo)
      (aset-int c-hi 0 (inc lo))
      (aset-long c-leaf 0 (aget vals-arr lo)))
    (loop [i  (if has-term? (inc lo) lo)
           nc (if has-term? 1 0)]
      (if (< i hi)
        (let [b (bit-and 0xff (int (aget ^bytes (aget keys-arr i) depth)))
              j (loop [jj (inc i)]
                  (if (and (< jj hi)
                           (== (bit-and 0xff (int (aget ^bytes (aget keys-arr jj) depth))) b))
                    (recur (inc jj))
                    jj))]
          (aset-int c-codes nc (inc b))
          (aset-int c-lo nc i)
          (aset-int c-hi nc j)
          (aset-long c-leaf nc -1)
          (recur j (inc nc)))
        nc))))

(definterface ^:private ITrieOps
  (ensureCapacity [^long minIndex])
  (^long findBase [^ints childCodes ^long nChildren])
  (build [sortedItems])
  (write [^java.io.File file]))

(deftype ^:private DoubleArrayTrie [^:unsynchronized-mutable ^ints nodes
                                    ^:unsynchronized-mutable ^bytes used
                                    ^:unsynchronized-mutable ^long cap
                                    ^:unsynchronized-mutable ^long max-state
                                    ^:unsynchronized-mutable ^long max-base
                                    ^:unsynchronized-mutable ^long next-check-pos]
  ITrieOps
  (ensureCapacity [_ min-index]
    (when (>= min-index cap)
      (let [new-cap (long (loop [c (long cap)]
                            (if (<= c min-index) (recur (* 2 c)) c)))]
        (set! nodes (Arrays/copyOf nodes (int (* 2 new-cap))))
        (set! used  (Arrays/copyOf used (int new-cap)))
        (set! cap   new-cap))))

  (findBase [this child-codes n-children]
    (let [first-c (long (aget child-codes 0))
          span-c  (- (long (aget child-codes (dec n-children))) first-c)
          ncp     next-check-pos
          start   (max ncp (if (>= first-c 1) (inc first-c) 2))]
      (loop [pos         (long start)
             nonzero-num (long 0)]
        (.ensureCapacity this (+ pos span-c 1))
        (let [pos2 (long (loop [p pos]
                           (if (or (>= p cap) (zero? (aget used (int p))))
                             p
                             (recur (inc p)))))
              nz2  (long (+ nonzero-num (- pos2 pos)))]
          (.ensureCapacity this (+ pos2 span-c 1))
          (let [base (- pos2 first-c)
                ok?  (or (== n-children 1)
                         (loop [i 1]
                           (cond
                             (>= i n-children) true
                             (not (zero? (aget used (int (+ base (aget child-codes i)))))) false
                             :else (recur (inc i)))))]
            (if ok?
              (let [span (inc (- pos2 ncp))]
                (when (and (pos? span) (>= (* nz2 100) (* 95 span)))
                  (set! next-check-pos pos2))
                base)
              (recur (inc pos2) (inc nz2))))))))

  (build [this sorted-items]
    (let [n (count sorted-items)]
      (when (pos? n)
        (let [keys-arr (object-array n)
              vals-arr (long-array n)
              c-codes  (int-array 257)
              c-lo     (int-array 257)
              c-hi     (int-array 257)
              c-leaf   (long-array 257)
              stack    (doto (ArrayList.) (.add (long-array [1 0 0 n])))]
          (loop [i 0 xs (seq sorted-items)]
            (when xs
              (let [[k v] (first xs)]
                (aset keys-arr i k)
                (aset-long vals-arr i (long v)))
              (recur (inc i) (next xs))))
          (while (not (.isEmpty stack))
            (let [^longs frame (.remove stack (dec (.size stack)))
                  parent       (aget frame 0)
                  depth        (aget frame 1)
                  n-ch         (collect-trie-children! keys-arr vals-arr depth
                                                       (aget frame 2) (aget frame 3)
                                                       c-codes c-lo c-hi c-leaf)
                  base         (long (if (and (== parent 1) (not (zero? (aget c-codes 0))))
                                       (do
                                         (.ensureCapacity this (+ 2 (aget c-codes (dec n-ch))))
                                         1)
                                       (.findBase this c-codes n-ch)))]
              (aset-int nodes (int (* 2 parent)) (int base))
              (when (> base max-base) (set! max-base base))
              ;; Reserve all sibling slots first so descendants cannot collide
              (dotimes [k n-ch]
                (let [slot     (long (+ base (aget c-codes k)))
                      leaf-val (aget c-leaf k)]
                  (aset-byte used (int slot) (byte 1))
                  (aset-int nodes (int (inc (* 2 slot))) (int parent))
                  (when (> slot max-state) (set! max-state slot))
                  (when (>= leaf-val 0)
                    (aset-int nodes (int (* 2 slot)) (int (- leaf-val))))))
              ;; Push non-leaf children in reverse so DFS visits in ascending byte order
              (loop [k (dec n-ch)]
                (when (>= k 0)
                  (when (neg? (aget c-leaf k))
                    (.add stack (long-array [(+ base (aget c-codes k))
                                             (inc depth) (aget c-lo k) (aget c-hi k)])))
                  (recur (dec k))))))))))

  (write [this file]
    (let [min-slots   (max (inc max-state) (+ max-base 257))
          raw-body    (+ trie-header-size (* min-slots 8))
          padded-body (* (quot (+ raw-body 4095) 4096) 4096)
          total-slots (quot (- padded-body trie-header-size) 8)
          hdr         (doto (ByteBuffer/allocate (+ header-prefix-size trie-header-size))
                        (.order ByteOrder/LITTLE_ENDIAN)
                        (.position header-prefix-size)
                        (.put (.getBytes "eirt" StandardCharsets/US_ASCII))
                        (.putInt (int trie-header-size))
                        (.putInt (int trie-flags))
                        (.putInt (int max-state)))]
      (.ensureCapacity this total-slots)
      (with-open [out (BufferedOutputStream. (FileOutputStream. file) 65536)]
        (.write out (.array hdr))
        (let [total-ints (* 2 total-slots)
              chunk-ints 16384
              bb         (doto (ByteBuffer/allocate (* 4 chunk-ints))
                           (.order ByteOrder/LITTLE_ENDIAN))
              ib         (.asIntBuffer bb)]
          (loop [idx 0]
            (when (< idx total-ints)
              (let [cnt (min chunk-ints (- total-ints idx))]
                (.clear ib)
                (.put ib nodes idx cnt)
                (.write out (.array bb) 0 (* 4 cnt))
                (recur (+ idx cnt)))))))
      {:size      (+ header-prefix-size padded-body)
       :max-state max-state})))

(defn write-trie!
  "Build and write an 'eirt' double-array trie to `file` from strictly sorted
   `[[key-utf16le-bytes data-id] ...]` pairs. Returns `{:size ... :max-state ...}`."
  [file sorted-items]
  (let [init-cap 1024
        nodes    (int-array (* 2 init-cap))
        used     (byte-array init-cap)
        _        (do (aset-byte used 0 (byte 1))
                     (aset-byte used 1 (byte 1))
                     (aset-int nodes 2 1)
                     (aset-int nodes 3 0))
        ^ITrieOps tr (->DoubleArrayTrie nodes used init-cap 1 1 2)]
    (.build tr sorted-items)
    (.write tr (io/file file))))

;;; ============================================================================
;;; 4. Streaming XML Entry Reader & Index Record Encoding
;;; ============================================================================

(def ^:private localized-index-re
  #"<d:index>[ \t\n]*<d:index_value>([^<]*)</d:index_value>[ \t\n]*<d:index_title>([^<]*)</d:index_title>[ \t\n]*</d:index>")

(def ^:private open-tag-re            #"^<d:entry\b(?:[^>\"']|\"[^\"]*\"|'[^']*')*>")
(def ^:private ^Pattern index-tag-pat (Pattern/compile "<d:index\\s+[^<]+/>|<d:index\\s+[^<]+>[ \\t\\n]*</d:index>"))
(def ^:private ^Pattern a-tag-pat     (Pattern/compile "<a\\s+([^>]+)>" Pattern/DOTALL))
(def ^:private attr-re                #"(?:^|\s)([\w:-]+)\s*=\s*(?:\"([^\"]*)\"|'([^']*)')")
(def ^:private blank-line-re          #"\n[ \t]*\n")
(def ^:private xdict-ref-re           #"^\s*x-dictionary:r:(.+?)\s*$")
(def ^:private d-ns-decl              " xmlns:d=\"http://www.apple.com/DTDs/DictionaryService-1.0.rng\"")

(def ^:private ^:const priority-max 9)
(def ^:private ^:const priority-shift 1)

(defn- find-entry-start
  "Find next `<d:entry` tag boundary in `sb` at or after `from`.
   Returns index >= 0, -1 if not found, or -2 if `<d:entry` sits right at buffer end."
  ^long [^StringBuilder sb ^long from]
  (loop [idx (long (.indexOf sb "<d:entry" (int from)))]
    (if (neg? idx)
      -1
      (let [after (+ idx 8)]
        (if (>= after (.length sb))
          -2
          (let [ch (.charAt sb (int after))]
            (if (or (= ch \>) (Character/isWhitespace ch))
              idx
              (recur (long (.indexOf sb "<d:entry" (int after)))))))))))

(defn- xml-entry-seq
  "Lazily stream `<d:entry ...>...</d:entry>` XML snippets from `rdr` in 64 KB chunks,
   keeping memory usage O(single entry) instead of loading the whole XML file."
  [^Reader rdr]
  (let [cbuf  (char-array 65536)
        sb    (StringBuilder. 131072)
        eof?  (volatile! false)
        fill! (fn []
                (when-not @eof?
                  (let [n (.read rdr cbuf 0 (alength cbuf))]
                    (if (neg? n)
                      (do (vreset! eof? true) false)
                      (do (when (pos? n) (.append sb cbuf 0 n)) true)))))
        step  (fn step [^long pos]
                (lazy-seq
                  (let [start (find-entry-start sb pos)]
                    (if (>= start 0)
                      (let [end (.indexOf sb "</d:entry>" (int (+ start 8)))]
                        (if (>= end 0)
                          (let [next-pos (+ end 10)]
                            (cons (.substring sb (int start) (int next-pos))
                                  (step next-pos)))
                          (do
                            (when (pos? start) (.delete sb 0 (int start)))
                            (when (fill!) (step 0)))))
                      (let [keep-tail (if (== start -2) 8 7)
                            drop-to   (max (int pos) (- (.length sb) keep-tail))]
                        (when (pos? drop-to) (.delete sb 0 (int drop-to)))
                        (when (fill!) (step 0)))))))]
    (step 0)))

(defn- parse-attrs [tag]
  (into {}
        (map (fn [[_ k dq sq]] [k (or dq sq)]))
        (re-seq attr-re tag)))

(defn- decode-xml-entities ^String [^String s]
  (if (or (nil? s) (neg? (.indexOf s (int \&))))
    s
    (str/replace s
                 #"&(?:#x([0-9A-Fa-f]+)|#([0-9]+)|([A-Za-z]+));"
                 (fn [[full hex dec named]]
                   (cond
                     hex   (String. (Character/toChars (Integer/parseInt hex 16)))
                     dec   (String. (Character/toChars (Integer/parseInt dec 10)))
                     named ({"amp" "&" "lt" "<" "gt" ">" "quot" "\"" "apos" "'" "nbsp" "\u00a0"} named full)
                     :else full)))))

(defn- utf16le ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_16LE))

(defn encode-key-record
  "Encode one DCSKeywordIndex record item matching Info.plist schema."
  ^bytes [body-id flags ^String keyword ^String headword ^String entry-title ^String anchor ^String yomi]
  (let [baos (ByteArrayOutputStream. 96)]
    (write-u32-le! baos (long body-id))
    (write-u16-le! baos (long flags))
    (doseq [^String s [keyword headword entry-title anchor yomi]]
      (let [bs (utf16le s)]
        (write-u16-le! baos (alength bs))
        (.write baos bs 0 (alength bs))))
    (.toByteArray baos)))

(defn- extract-refs [^String inner]
  (when (str/includes? inner "x-dictionary:r:")
    (for [[_ attrs-str] (re-seq a-tag-pat inner)
          :let [href   (get (parse-attrs attrs-str) "href")
                [_ r0] (when href (re-find xdict-ref-re href))
                ref-id (when r0 (first (str/split r0 #":" 2)))]
          :when (not (str/blank? ref-id))]
      (decode-xml-entities ref-id))))

(defn- parse-flags [entry-parental idx-attrs]
  (let [idx-parental (or (some-> (idx-attrs "d:parental-control") parse-long) 0)
        base-flags   (if (pos? idx-parental) idx-parental entry-parental)]
    (if-let [p (some-> (idx-attrs "d:priority") parse-long)]
      (if (<= 1 p priority-max)
        (bit-or base-flags (bit-shift-left p priority-shift))
        base-flags)
      base-flags)))

(defn- index-tag->rows [entry-parental entry-title entry-yomi add-supplementary-keys? idx-tag]
  (let [attrs   (parse-attrs idx-tag)
        raw-val (not-empty (attrs "d:value"))
        norm    (some-> raw-val decode-xml-entities normalize-key-text)]
    (when-not (str/blank? norm)
      (let [title-s (decode-xml-entities (or (attrs "d:title") raw-val))
            flags   (parse-flags entry-parental attrs)
            anchor  (or (attrs "d:anchor") "")
            yomi    (decode-xml-entities (or (not-empty (attrs "d:yomi")) entry-yomi ""))
            et      (if (= entry-title title-s) "" entry-title)
            supp    (when add-supplementary-keys? (supplementary-key-text norm))
            cands   (cond-> [norm]
                      (and (not (str/blank? supp)) (not= supp norm)) (conj supp))]
        (map (fn [kw] [kw flags title-s et anchor yomi]) cands)))))

(defn- extract-index-rows [open-attrs ^String inner add-supplementary-keys?]
  (let [entry-parental (or (some-> (open-attrs "d:parental-control") parse-long) 0)
        entry-title    (if-let [t (open-attrs "d:title")] (decode-xml-entities t) "")
        entry-yomi     (not-empty (open-attrs "d:yomi"))]
    (->> (re-seq index-tag-pat inner)
         (mapcat #(index-tag->rows entry-parental entry-title entry-yomi add-supplementary-keys? %))
         distinct)))

(defn- parse-entry [^String raw-entry add-supplementary-keys?]
  (let [s          (cond-> raw-entry
                     (>= (.indexOf raw-entry (int \r)) 0)        (str/replace "\r" "\n")
                     (str/includes? raw-entry "<d:index_value>") (str/replace localized-index-re
                                                                              "<d:index d:value=\"$1\" d:title=\"$2\"/>"))
        open-tag   (or (re-find open-tag-re s)
                       (throw (ex-info "Malformed <d:entry> opening tag"
                                       {:preview (subs s 0 (min 120 (count s)))})))
        inner      (subs s (count open-tag) (- (count s) 10))
        open-attrs (parse-attrs open-tag)
        entry-id   (or (not-empty (open-attrs "id"))
                       (throw (ex-info (str "Entry missing id attribute: "
                                            (subs open-tag 0 (min 120 (count open-tag))))
                                       {:open-tag open-tag})))
        body-open  (if (str/includes? open-tag "xmlns:d=")
                     open-tag
                     (str "<d:entry" d-ns-decl (subs open-tag (count "<d:entry"))))
        body-inner (str/replace inner index-tag-pat "")
        body-xml   (str/replace (str body-open body-inner "</d:entry>\n") blank-line-re "\n")]
    {:entry-id   entry-id
     :body-xml   body-xml
     :refs       (extract-refs inner)
     :index-rows (extract-index-rows open-attrs inner add-supplementary-keys?)}))

;;; ============================================================================
;;; 5. XML Plist Reader & Writer (IDXDictionaryVersion = 1)
;;; ============================================================================

(def ^:private plist-doctype
  "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">")

(defn- parse-plist-node [node]
  (let [tag  (keyword (name (:tag node)))
        elems (filter map? (:content node))
        text  #(str/join (:content %))]
    (case tag
      :dict    (apply array-map (mapcat (fn [[k v]] [(text k) (parse-plist-node v)])
                                        (partition 2 elems)))
      :array   (mapv parse-plist-node elems)
      :integer (parse-long (str/trim (text node)))
      :true    true
      :false   false
      (text node))))

(defn read-xml-plist
  "Parse a standard Apple XML 1.0 `.plist` file into Clojure maps/vectors/primitives."
  [plist-file]
  (with-open [r (io/reader (io/file plist-file) :encoding "UTF-8")]
    (parse-plist-node (first (filter map? (:content (xml/parse r)))))))

(defn- plist->sexp [v]
  (cond
    (map? v)        (into [:dict] (mapcat (fn [[k val]] [[:key (str k)] (plist->sexp val)]) v))
    (sequential? v) (into [:array] (map plist->sexp v))
    (true? v)       [:true]
    (false? v)      [:false]
    (integer? v)    [:integer (str v)]
    :else           [:string (str v)]))

(defn write-xml-plist!
  "Write a Clojure map as a standard Apple XML 1.0 `.plist` file."
  [plist-map ^File out-file]
  (let [xml-str (-> (xml/sexp-as-element [:plist {:version "1.0"} (plist->sexp plist-map)])
                    xml/indent-str
                    (str/replace-first "?>" (str "?>\n" plist-doctype)))]
    (spit out-file xml-str :encoding "UTF-8")))

(def ^:private idx-indexes-schema
  [{"IDXIndexAccessMethod" "com.apple.TrieAccessMethod"
    "IDXIndexBigEndian"    false
    "IDXIndexDataFields"
    {"IDXExternalDataFields" [{"IDXDataFieldName" "DCSExternalBodyID" "IDXDataSize" 4 "IDXIndexName" "DCSBodyDataIndex"}]
     "IDXFixedDataFields"    [{"IDXDataFieldName" "DCSPrivateFlag" "IDXDataSize" 2}]
     "IDXVariableDataFields" (mapv (fn [n] {"IDXDataFieldName" n "IDXDataSizeLength" 2})
                                   ["DCSKeyword" "DCSHeadword" "DCSEntryTitle" "DCSAnchor" "DCSYomiWord"])}
    "IDXIndexDataSizeLength"     2
    "IDXIndexKeyMatchingMethods" ["IDXExactMatch" "IDXPrefixMatch" "IDXCommonPrefixMatch" "IDXWildcardMatch" "IDXAllMatch"]
    "IDXIndexName"               "DCSKeywordIndex"
    "IDXIndexPath"               "KeyText.index"
    "IDXIndexSupportDataID"      false
    "IDXIndexWritable"           false
    "TrieAuxiliaryDataOptions"   {"IDXIndexPath" "KeyText.data"}}
   {"IDXIndexAccessMethod" "com.apple.TrieAccessMethod"
    "IDXIndexBigEndian"    false
    "IDXIndexDataFields"
    {"IDXExternalDataFields" [{"IDXDataFieldName" "DCSExternalBodyID" "IDXDataSize" 4 "IDXIndexName" "DCSBodyDataIndex"}]}
    "IDXIndexDataSizeLength"     2
    "IDXIndexKeyMatchingMethods" ["IDXExactMatch"]
    "IDXIndexName"               "DCSReferenceIndex"
    "IDXIndexPath"               "EntryID.index"
    "IDXIndexSupportDataID"      false
    "IDXIndexWritable"           false
    "TrieAuxiliaryDataOptions"   {"IDXIndexPath" "EntryID.data"}}
   {"HeapDataCompressionType" 1
    "IDXIndexAccessMethod"    "com.apple.HeapAccessMethod"
    "IDXIndexBigEndian"       false
    "IDXIndexDataFields"      {"IDXVariableDataFields" [{"IDXDataFieldName" "DCSBodyData" "IDXDataSizeLength" 4}]}
    "IDXIndexName"            "DCSBodyDataIndex"
    "IDXIndexPath"            "Body.data"
    "IDXIndexSupportDataID"   true
    "IDXIndexWritable"        false}])

(defn build-info-plist
  "Merge user plist properties with Apple's IDXDictionaryIndexes schema (IDXDictionaryVersion = 1)."
  [source-plist]
  (merge {"CFBundleInfoDictionaryVersion" "6.0"}
         source-plist
         {"DCSBuildToolVersion"  3
          "DCSDictionaryCSS"     "DefaultStyle.css"
          "IDXDictionaryVersion" 1
          "IDXDictionaryIndexes" idx-indexes-schema}))

;;; ============================================================================
;;; 6. End-to-End Dictionary Compiler
;;; ============================================================================

(defn- delete-recursive! [^File f]
  (when (.exists f)
    (doseq [^File x (reverse (file-seq f))]
      (.delete x))))

(defn- fmt-us ^String [^String s & args]
  (String/format Locale/US s (to-array args)))

(defn- write-index-pair!
  "Write `<name>.data` (Heap) and `<name>.index` (Double-Array Trie) from `{key-str -> [byte[] ...]}`."
  [^File contents-dir ^String base-name records-by-key]
  (let [sorted-entries  (->> records-by-key
                             (map (fn [[k recs]] [(utf16le k) recs]))
                             (sort (fn [[^bytes a _] [^bytes b _]]
                                     (Arrays/compareUnsigned a b))))
        [data-size ids] (write-heap-records!
                          (io/file contents-dir (str base-name ".data"))
                          (map (fn [[_ recs]] (pack-heap-items recs)) sorted-entries))
        trie-items      (mapv (fn [[^bytes kb _] id] [kb id]) sorted-entries ids)
        {:keys [size max-state]} (write-trie! (io/file contents-dir (str base-name ".index")) trie-items)]
    {:data-size data-size
     :idx-size  size
     :max-state max-state
     :keys      (count trie-items)}))

(defn- compile-body!
  "Stream entries from `xml-path` into `body-file` (`Body.data`) while collecting
   keyword index records, entry->body-id pairs, and cross-reference target IDs."
  [xml-path ^File body-file {:keys [front-id add-supplementary-keys? compress-level]}]
  (let [deflater (Deflater. (int compress-level))
        zscratch (byte-array 16384)]
    (try
      (with-open [rdr (io/reader (io/file xml-path) :encoding "UTF-8")]
        (let [[body-size acc]
              (write-heap-stream!
                body-file
                (fn [add-body!]
                  (reduce
                    (fn [{:keys [key-recs entry-map ref-ids total-idx]} raw-entry]
                      (let [{:keys [entry-id body-xml refs index-rows]}
                            (parse-entry raw-entry add-supplementary-keys?)
                            body-id   (add-body! (compress-body-record
                                                   deflater zscratch
                                                   (.getBytes ^String body-xml StandardCharsets/UTF_8)))
                            key-recs' (reduce (fn [m [kw flags title et anchor yomi]]
                                                (update m kw (fnil conj [])
                                                        (encode-key-record body-id flags kw title et anchor yomi)))
                                              key-recs
                                              index-rows)]
                        {:key-recs  key-recs'
                         :entry-map (conj entry-map [entry-id body-id])
                         :ref-ids   (into ref-ids refs)
                         :total-idx (+ total-idx (count index-rows))}))
                    {:key-recs  {}
                     :entry-map []
                     :ref-ids   (cond-> #{} front-id (conj front-id))
                     :total-idx 0}
                    (xml-entry-seq rdr))))]
          (assoc acc :body-size body-size)))
      (finally (.end deflater)))))

(defn- build-ref-records [entry-map ref-ids preserve-unused-ref-ids?]
  (reduce (fn [m [eid bid]]
            (if (or preserve-unused-ref-ids? (contains? ref-ids eid))
              (update m eid (fnil conj []) (le-ints [bid]))
              m))
          {}
          entry-map))

(defn compile-dictionary!
  "Compile an Apple Dictionary XML + CSS + Info.plist into `<output-dir>/<dict-name>.dictionary`.
   Returns a summary map including `:bundle-path`, `:entries`, `:unique-keys`, `:elapsed-sec`."
  [{:keys [dict-name xml-path css-path plist-path output-dir
           add-supplementary-keys? preserve-unused-ref-ids? compress-level quiet?]
    :or   {dict-name                "Webster1913"
           output-dir               "out/apple_dict/objects"
           add-supplementary-keys?  true
           preserve-unused-ref-ids? false
           compress-level           9
           quiet?                   false}}]
  (let [t0         (System/nanoTime)
        user-plist (read-xml-plist plist-path)
        front-id   (get user-plist "DCSDictionaryFrontMatterReferenceID")
        bundle-dir (io/file output-dir (str dict-name ".dictionary"))
        contents   (io/file bundle-dir "Contents")
        log!       (fn [s & args] (when-not quiet? (println (apply fmt-us s args))))]
    (delete-recursive! bundle-dir)
    (.mkdirs contents)
    (log! "- Streaming %s -> Body.data & indexes" xml-path)

    (let [{:keys [body-size key-recs entry-map ref-ids total-idx]}
          (compile-body! xml-path (io/file contents "Body.data")
                         {:front-id                front-id
                          :add-supplementary-keys? add-supplementary-keys?
                          :compress-level          compress-level})
          t1 (System/nanoTime)]
      (log! "  Body.data: %,d entries, %,d bytes (%.2fs)"
            (count entry-map) body-size (/ (- t1 t0) 1e9))

      (let [kt      (write-index-pair! contents "KeyText" key-recs)
            t2      (System/nanoTime)
            eid-res (write-index-pair! contents "EntryID"
                                       (build-ref-records entry-map ref-ids preserve-unused-ref-ids?))]
        (log! "  KeyText: %,d keys, %,d records | data: %,d bytes | index: %,d bytes (max_state=%,d) (%.2fs)"
              (:keys kt) total-idx (:data-size kt) (:idx-size kt) (:max-state kt) (/ (- t2 t1) 1e9))
        (log! "  EntryID: %,d refs | data: %,d bytes | index: %,d bytes (max_state=%,d)"
              (:keys eid-res) (:data-size eid-res) (:idx-size eid-res) (:max-state eid-res))

        (write-xml-plist! (build-info-plist user-plist) (io/file contents "Info.plist"))
        (io/copy (io/file css-path) (io/file contents "DefaultStyle.css"))

        (let [elapsed (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0)]
          (log! "- Finished building %s in %.2fs" (.getPath bundle-dir) elapsed)
          {:bundle-path (.getPath bundle-dir)
           :entries     (count entry-map)
           :body-bytes  body-size
           :unique-keys (:keys kt)
           :key-records total-idx
           :ref-ids     (:keys eid-res)
           :elapsed-sec elapsed})))))

(defn -main
  "CLI entry point:
   clojure -M -m apple-dict <dict-name> <xml-path> <css-path> <plist-path> [output-dir]"
  [& args]
  (let [[dict-name xml-path css-path plist-path output-dir] args]
    (when (< (count args) 4)
      (binding [*out* *err*]
        (println "Usage: clojure -M -m apple-dict <dict-name> <xml-path> <css-path> <plist-path> [output-dir]"))
      (System/exit 1))
    (compile-dictionary! {:dict-name  dict-name
                          :xml-path   xml-path
                          :css-path   css-path
                          :plist-path plist-path
                          :output-dir (or output-dir "out/apple_dict/objects")})))
