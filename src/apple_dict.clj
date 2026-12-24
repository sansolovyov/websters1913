(ns apple-dict
  "Cross-platform Apple Dictionary (.dictionary) compiler in pure Clojure/JVM.

   Replaces Apple's Dictionary Development Kit (and scripts/build_apple_dict.py)
   so .dictionary bundles can be built on Linux or macOS directly inside the same
   JVM process as `build`, with zero Python or external dependencies.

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
  (:import [java.io BufferedOutputStream ByteArrayOutputStream File FileOutputStream]
           [java.nio ByteBuffer ByteOrder]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files Path StandardCopyOption]
           [java.text Normalizer Normalizer$Form]
           [java.util ArrayList Arrays HashMap HashSet Locale]
           [java.util.regex Matcher Pattern]
           [java.util.zip Deflater]))

(set! *warn-on-reflection* true)

;;; ============================================================================
;;; 1. Key Normalization (matches DCSNormalizeSearchString & add_supplementary_key)
;;; ============================================================================

(def ^:private norm-char-map
  {\u00ad ""
   \-     " "
   \u2010 " "
   \u2013 " "
   \u2014 " "
   \u2015 " "
   \u2212 " "
   \uff0d " "
   \u00a0 " "
   \u3000 " "
   \u2000 "\u2002"
   \u2001 "\u2003"
   \u2018 "'"
   \u2019 "'"
   \uff07 "'"
   \u201c "\""
   \u201d "\""
   \uff02 "\""
   \ufb00 "ff"
   \ufb01 "fi"
   \ufb02 "fl"
   \ufb03 "ffi"
   \ufb04 "ffl"
   \u00bd "1/2"
   \u00bc "1/4"
   \u00be "3/4"})

(def ^:private supp-char-map
  {\u00e6 "ae"
   \u0153 "oe"
   \u00df "ss"
   \u00f8 "o"})

(defn- translate-chars ^String [^String s char-map]
  (let [n (.length s)
        sb (StringBuilder. n)]
    (loop [i 0]
      (if (< i n)
        (let [ch (.charAt s i)]
          (if-let [rep (get char-map ch)]
            (.append sb ^String rep)
            (.append sb ch))
          (recur (inc i)))
        (.toString sb)))))

(defn- strip-ascii-spaces ^String [^String s]
  (let [n (.length s)]
    (loop [lo 0]
      (if (and (< lo n) (= (.charAt s lo) \space))
        (recur (inc lo))
        (loop [hi n]
          (if (and (> hi lo) (= (.charAt s (dec hi)) \space))
            (recur (dec hi))
            (.substring s lo hi)))))))

(defn normalize-key-text
  "Normalize a dictionary search key the same way as DCSNormalizeSearchString."
  ^String [^String text]
  (-> (Normalizer/normalize text Normalizer$Form/NFC)
      (translate-chars norm-char-map)
      (.toLowerCase Locale/ROOT)
      strip-ascii-spaces))

(defn supplementary-key-text
  "Strip combining diacritics and expand Latin ligatures (matches add_supplementary_key)."
  ^String [^String normalized]
  (let [nfd (Normalizer/normalize normalized Normalizer$Form/NFD)
        n   (.length nfd)
        sb  (StringBuilder. n)]
    (loop [i 0]
      (when (< i n)
        (let [ch (.charAt nfd i)]
          (when (not= (Character/getType ch) Character/NON_SPACING_MARK)
            (.append sb ch)))
        (recur (inc i))))
    (-> (Normalizer/normalize (.toString sb) Normalizer$Form/NFC)
        (translate-chars supp-char-map))))

;;; ============================================================================
;;; 2. Little-Endian Binary Helpers & HeapAccessMethod Writer
;;; ============================================================================

(def ^:private ^:const header-prefix-size 0x40)
(def ^:private ^:const heap-header-size 0x20)
(def ^:private ^:const heap-first-record-offset 0x20)

(defn- write-u32-le! [^ByteArrayOutputStream baos ^long v]
  (.write baos (int (bit-and v 0xff)))
  (.write baos (int (bit-and (unsigned-bit-shift-right v 8) 0xff)))
  (.write baos (int (bit-and (unsigned-bit-shift-right v 16) 0xff)))
  (.write baos (int (bit-and (unsigned-bit-shift-right v 24) 0xff))))

(defn- write-u16-le! [^ByteArrayOutputStream baos ^long v]
  (.write baos (int (bit-and v 0xff)))
  (.write baos (int (bit-and (unsigned-bit-shift-right v 8) 0xff))))

(defn- put-u32-le! [^bytes buf ^long off ^long v]
  (aset-byte buf (int off) (unchecked-byte (bit-and v 0xff)))
  (aset-byte buf (int (+ off 1)) (unchecked-byte (bit-and (unsigned-bit-shift-right v 8) 0xff)))
  (aset-byte buf (int (+ off 2)) (unchecked-byte (bit-and (unsigned-bit-shift-right v 16) 0xff)))
  (aset-byte buf (int (+ off 3)) (unchecked-byte (bit-and (unsigned-bit-shift-right v 24) 0xff))))

(defn- zlib-compress ^bytes [^Deflater deflater ^bytes scratch ^bytes input]
  (.reset deflater)
  (.setInput deflater input)
  (.finish deflater)
  (let [out (ByteArrayOutputStream. (max 64 (alength input)))]
    (while (not (.finished deflater))
      (let [cnt (.deflate deflater scratch)]
        (when (pos? cnt)
          (.write out scratch 0 cnt))))
    (.toByteArray out)))

(definterface IHeapWriter
  (^long addRecord [^bytes payload])
  (^long addCompressedBody [^bytes xmlBytes])
  (^long finish []))

(deftype HeapWriter [^File file
                     ^ByteArrayOutputStream buf
                     ^:unsynchronized-mutable ^long rel-offset
                     ^:unsynchronized-mutable ^long record-count
                     ^Deflater deflater
                     ^bytes zscratch]
  IHeapWriter
  (addRecord [_ payload]
    (let [data-id     rel-offset
          payload-len (alength payload)
          rec-total   (+ payload-len 4)]
      (write-u32-le! buf rec-total)
      (write-u32-le! buf payload-len)
      (.write buf payload 0 payload-len)
      (set! rel-offset (+ data-id 4 rec-total))
      (set! record-count (inc record-count))
      data-id))
  (addCompressedBody [this xml-bytes]
    (let [compressed (zlib-compress deflater zscratch xml-bytes)
          payload    (byte-array (+ 4 (alength compressed)))]
      (put-u32-le! payload 0 (alength xml-bytes))
      (System/arraycopy compressed 0 payload 4 (alength compressed))
      (.addRecord this payload)))
  (finish [_]
    (.end deflater)
    (let [body-len (- (.size buf) header-prefix-size)
          rem-len  (mod body-len 4096)]
      (when (pos? rem-len)
        (.write buf (byte-array (- 4096 rem-len))))
      (let [arr (.toByteArray buf)]
        (put-u32-le! arr (+ header-prefix-size 0)  rel-offset)
        (put-u32-le! arr (+ header-prefix-size 4)  0)
        (put-u32-le! arr (+ header-prefix-size 8)  0xFFFFFFFF)
        (put-u32-le! arr (+ header-prefix-size 12) heap-first-record-offset)
        (put-u32-le! arr (+ header-prefix-size 16) 0)
        (put-u32-le! arr (+ header-prefix-size 20) record-count)
        (put-u32-le! arr (+ header-prefix-size 24) 0xFFFFFFFF)
        (put-u32-le! arr (+ header-prefix-size 28) 0xFFFFFFFF)
        (with-open [fos (FileOutputStream. file)]
          (.write fos arr))
        (long (alength arr))))))

(defn- make-heap-writer ^IHeapWriter [^File file ^long compress-level]
  (let [baos (ByteArrayOutputStream. 65536)]
    (.write baos (byte-array (+ header-prefix-size heap-header-size)))
    (->HeapWriter file baos heap-first-record-offset 0
                  (Deflater. (int compress-level))
                  (byte-array 16384))))

(defn- heap-add-record! ^long [^IHeapWriter hw ^bytes payload]
  (.addRecord hw payload))

(defn- heap-add-compressed-body! ^long [^IHeapWriter hw ^bytes xml-bytes]
  (.addCompressedBody hw xml-bytes))

(defn- heap-finish! ^long [^IHeapWriter hw]
  (.finish hw))

(defn- pack-heap-items ^bytes [^ArrayList items]
  (let [n    (.size items)
        baos (ByteArrayOutputStream. (* n 32))]
    (write-u32-le! baos n)
    (loop [i 0]
      (when (< i n)
        (let [^bytes item (.get items i)]
          (write-u16-le! baos (alength item))
          (.write baos item 0 (alength item)))
        (recur (inc i))))
    (.toByteArray baos)))

;;; ============================================================================
;;; 3. DARTS-Style Double-Array Trie ('eirt': KeyText.index, EntryID.index)
;;; ============================================================================

(def ^:private ^:const trie-header-size 16)
(def ^:private ^:const trie-flags 0x00010101)

(definterface ITrieBuilder
  (ensureCapacity [^long minIndex])
  (^long findBase [^ints childCodes ^long nChildren])
  (build [sortedItems])
  (write [^java.io.File file]))

(deftype DoubleArrayTrie [^:unsynchronized-mutable ^ints nodes
                          ^:unsynchronized-mutable ^bytes used
                          ^:unsynchronized-mutable ^long cap
                          ^:unsynchronized-mutable ^long max-state
                          ^:unsynchronized-mutable ^long max-base
                          ^:unsynchronized-mutable ^long next-check-pos]
  ITrieBuilder
  (ensureCapacity [_ min-index]
    (when (>= min-index cap)
      (let [new-cap (long (loop [c (long cap)]
                            (if (<= c min-index) (recur (* 2 c)) c)))]
        (set! nodes (Arrays/copyOf nodes (int (* 2 new-cap))))
        (set! used  (Arrays/copyOf used (int new-cap)))
        (set! cap   new-cap))))

  (findBase [this child-codes n-children]
    (let [first-c (long (aget child-codes 0))
          last-c  (long (aget child-codes (dec n-children)))
          span-c  (- last-c first-c)
          min-pos (if (>= first-c 1) (inc first-c) 2)
          ncp     next-check-pos
          start   (if (> ncp min-pos) ncp min-pos)]
      (loop [pos         (long start)
             nonzero-num (long 0)]
        (.ensureCapacity this (+ pos span-c 1))
        (let [pos2 (long (if (zero? (aget used (int pos)))
                           pos
                           (loop [p (long (inc pos))]
                             (if (or (>= p cap) (zero? (aget used (int p))))
                               p
                               (recur (inc p))))))
              nz2  (long (+ nonzero-num (- pos2 pos)))]
          (.ensureCapacity this (+ pos2 span-c 1))
          (let [base (- pos2 first-c)
                ok?  (if (== n-children 1)
                       true
                       (loop [i 1]
                         (cond
                           (>= i n-children) true
                           (not (zero? (aget used (int (+ base (aget child-codes i)))))) false
                           :else (recur (inc i)))))]
            (if ok?
              (do
                (let [span (inc (- pos2 ncp))]
                  (when (and (pos? span) (>= (* nz2 100) (* 95 span)))
                    (set! next-check-pos pos2)))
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
              c-leaf   (long-array 257)]
          (loop [i 0 xs (seq sorted-items)]
            (when xs
              (let [[k v] (first xs)]
                (aset keys-arr i k)
                (aset-long vals-arr i (long v)))
              (recur (inc i) (next xs))))
          (let [stack (ArrayList.)]
            (.add stack (long-array [1 0 0 n 1]))
            (while (not (.isEmpty stack))
              (let [^longs frame (.remove stack (dec (.size stack)))
                    parent    (aget frame 0)
                    depth     (int (aget frame 1))
                    lo        (int (aget frame 2))
                    hi        (int (aget frame 3))
                    is-root   (== 1 (aget frame 4))
                    ^bytes first-k (aget keys-arr lo)
                    has-term? (== (alength first-k) depth)
                    n-ch
                    (loop [i  (if has-term? (inc lo) lo)
                           nc (if has-term?
                                (do
                                  (aset-int c-codes 0 0)
                                  (aset-int c-lo 0 lo)
                                  (aset-int c-hi 0 (inc lo))
                                  (aset-long c-leaf 0 (aget vals-arr lo))
                                  1)
                                0)]
                      (if (< i hi)
                        (let [^bytes ki (aget keys-arr i)
                              b         (bit-and 0xff (int (aget ki depth)))
                              j         (loop [jj (inc i)]
                                          (if (and (< jj hi)
                                                   (== (bit-and 0xff (int (aget ^bytes (aget keys-arr jj) depth))) b))
                                            (recur (inc jj))
                                            jj))]
                          (aset-int c-codes nc (inc b))
                          (aset-int c-lo nc i)
                          (aset-int c-hi nc j)
                          (aset-long c-leaf nc -1)
                          (recur j (inc nc)))
                        nc))
                    base (long (if (and is-root (not (zero? (aget c-codes 0))))
                                 (do
                                   (.ensureCapacity this (+ 1 (aget c-codes (dec n-ch)) 1))
                                   1)
                                 (.findBase this c-codes n-ch)))]
                (aset-int nodes (int (* 2 parent)) (int base))
                (when (> base max-base)
                  (set! max-base base))
                ;; Reserve all sibling slots first so descendants cannot collide
                (loop [k 0]
                  (when (< k n-ch)
                    (let [code     (aget c-codes k)
                          slot     (long (+ base code))
                          leaf-val (aget c-leaf k)]
                      (aset-byte used (int slot) (byte 1))
                      (aset-int nodes (int (inc (* 2 slot))) (int parent))
                      (when (> slot max-state)
                        (set! max-state slot))
                      (when (>= leaf-val 0)
                        (aset-int nodes (int (* 2 slot)) (int (- leaf-val)))))
                    (recur (inc k))))
                ;; Push non-leaf children in reverse so DFS visits in ascending byte order
                (loop [k (dec n-ch)]
                  (when (>= k 0)
                    (when (< (aget c-leaf k) 0)
                      (let [slot (+ base (aget c-codes k))]
                        (.add stack (long-array [slot (inc depth) (aget c-lo k) (aget c-hi k) 0]))))
                    (recur (dec k)))))))))))

  (write [this file]
    (let [max-st      max-state
          max-b       max-base
          min-slots   (max (inc max-st) (+ max-b 257))
          raw-body    (+ trie-header-size (* min-slots 8))
          padded-body (* (quot (+ raw-body 4095) 4096) 4096)
          total-slots (quot (- padded-body trie-header-size) 8)]
      (.ensureCapacity this total-slots)
      (let [hdr (ByteBuffer/allocate (+ header-prefix-size trie-header-size))]
        (.order hdr ByteOrder/LITTLE_ENDIAN)
        (.position hdr header-prefix-size)
        (.put hdr (.getBytes "eirt" StandardCharsets/US_ASCII))
        (.putInt hdr (int trie-header-size))
        (.putInt hdr (int trie-flags))
        (.putInt hdr (int max-st))
        (with-open [out (BufferedOutputStream. (FileOutputStream. file) 65536)]
          (.write out (.array hdr))
          (let [total-ints (* 2 total-slots)
                chunk-ints 16384
                bb         (doto (ByteBuffer/allocate (* 4 chunk-ints))
                             (.order ByteOrder/LITTLE_ENDIAN))]
            (loop [idx 0]
              (when (< idx total-ints)
                (let [cnt (min chunk-ints (- total-ints idx))]
                  (.clear bb)
                  (loop [i 0]
                    (when (< i cnt)
                      (.putInt bb (aget nodes (int (+ idx i))))
                      (recur (inc i))))
                  (.write out (.array bb) 0 (* 4 cnt))
                  (recur (+ idx cnt)))))))
        {:size      (+ header-prefix-size padded-body)
         :max-state max-st}))))

(defn make-trie-builder ^ITrieBuilder []
  (let [init-cap 1024
        nodes    (int-array (* 2 init-cap))
        used     (byte-array init-cap)]
    (aset-byte used 0 (byte 1))
    (aset-byte used 1 (byte 1))
    (aset-int nodes 2 1) ; base[1] = 1
    (aset-int nodes 3 0) ; check[1] = 0
    (->DoubleArrayTrie nodes used init-cap 1 1 2)))

(defn trie-build!
  "Build the double-array trie from strictly sorted `[[key-utf16le-bytes data-id] ...]` pairs."
  [^ITrieBuilder tr sorted-items]
  (.build tr sorted-items))

(defn trie-write!
  "Write the 'eirt' double-array trie to `file`. Returns `{:size ... :max-state ...}`."
  [^ITrieBuilder tr ^File file]
  (.write tr file))

;;; ============================================================================
;;; 4. XML Parsing & Index Record Encoding
;;; ============================================================================

(def ^:private localized-index-re
  #"<d:index>[ \t\n]*<d:index_value>([^<]*)</d:index_value>[ \t\n]*<d:index_title>([^<]*)</d:index_title>[ \t\n]*</d:index>")

(def ^:private ^Pattern entry-pat
  (Pattern/compile "(<d:entry\\b[^>]*>)(.*?)(</d:entry>)" Pattern/DOTALL))

(def ^:private ^Pattern index-tag-pat
  (Pattern/compile "<d:index\\s+[^<]+/>|<d:index\\s+[^<]+>[ \\t\\n]*</d:index>"))

(def ^:private blank-line-re #"\n[ \t]*\n")

(def ^:private ^Pattern a-tag-pat
  (Pattern/compile "<a\\s+([^>]+)>" Pattern/DOTALL))

(def ^:private ^Pattern attr-id-pat         (Pattern/compile "(?:^|\\s)id\\s*=\\s*(\"([^\"]+)\"|'([^']+)')"))
(def ^:private ^Pattern attr-href-pat       (Pattern/compile "(?:^|\\s)href\\s*=\\s*(\"([^\"]+)\"|'([^']+)')"))
(def ^:private ^Pattern attr-d-title-pat    (Pattern/compile "(?:^|\\s)d:title\\s*=\\s*(\"([^\"]*)\"|'([^']*)')"))
(def ^:private ^Pattern attr-d-value-pat    (Pattern/compile "(?:^|\\s)d:value\\s*=\\s*(\"([^\"]+)\"|'([^']+)')"))
(def ^:private ^Pattern attr-d-parental-pat (Pattern/compile "(?:^|\\s)d:parental-control\\s*=\\s*(\"([^\"]+)\"|'([^']+)')"))
(def ^:private ^Pattern attr-d-priority-pat (Pattern/compile "(?:^|\\s)d:priority\\s*=\\s*(\"([^\"]+)\"|'([^']+)')"))
(def ^:private ^Pattern attr-d-anchor-pat   (Pattern/compile "(?:^|\\s)d:anchor\\s*=\\s*(\"([^\"]+)\"|'([^']+)')"))
(def ^:private ^Pattern attr-d-yomi-pat     (Pattern/compile "(?:^|\\s)d:yomi\\s*=\\s*(\"([^\"]+)\"|'([^']+)')"))
(def ^:private xdict-ref-re #"^\s*x-dictionary:r:(.+?)\s*$")
(def ^:private d-ns-decl " xmlns:d=\"http://www.apple.com/DTDs/DictionaryService-1.0.rng\"")

(def ^:private ^:const priority-max 9)
(def ^:private ^:const priority-shift 1)

(defn- xml-attr ^String [^Pattern pat ^String tag]
  (let [m (.matcher pat tag)]
    (when (.find m)
      (or (.group m 2) (.group m 3)))))

(defn- decode-xml-entities ^String [^String s]
  (if (or (nil? s) (neg? (.indexOf s (int \&))))
    s
    (str/replace s
                 #"&(?:#x([0-9A-Fa-f]+)|#([0-9]+)|([A-Za-z]+));"
                 (fn [[full hex dec named]]
                   (cond
                     hex   (String. (Character/toChars (Integer/parseInt hex 16)))
                     dec   (String. (Character/toChars (Integer/parseInt dec 10)))
                     named (case named
                             "amp"  "&"
                             "lt"   "<"
                             "gt"   ">"
                             "quot" "\""
                             "apos" "'"
                             "nbsp" "\u00a0"
                             full)
                     :else full)))))

(defn- utf16le ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_16LE))

(defn encode-key-record
  "Encode one DCSKeywordIndex record item matching Info.plist schema."
  ^bytes [body-id flags ^String keyword ^String headword ^String entry-title ^String anchor ^String yomi]
  (let [kw-b (utf16le keyword)
        hw-b (utf16le headword)
        et-b (utf16le entry-title)
        an-b (utf16le anchor)
        yo-b (utf16le yomi)
        baos (ByteArrayOutputStream. (+ 16 (alength kw-b) (alength hw-b) (alength et-b) (alength an-b) (alength yo-b)))]
    (write-u32-le! baos (long body-id))
    (write-u16-le! baos (long flags))
    (write-u16-le! baos (alength kw-b)) (.write baos kw-b)
    (write-u16-le! baos (alength hw-b)) (.write baos hw-b)
    (write-u16-le! baos (alength et-b)) (.write baos et-b)
    (write-u16-le! baos (alength an-b)) (.write baos an-b)
    (write-u16-le! baos (alength yo-b)) (.write baos yo-b)
    (.toByteArray baos)))

;;; ============================================================================
;;; 5. XML Plist Reader & Writer (IDXDictionaryVersion = 1)
;;; ============================================================================

(defn- parse-plist-node [node]
  (let [tag (keyword (name (:tag node)))
        chs (remove #(and (string? %) (str/blank? %)) (:content node))]
    (case tag
      :dict    (apply array-map
                      (mapcat (fn [[k v]]
                                [(apply str (:content k)) (parse-plist-node v)])
                              (partition 2 chs)))
      :array   (mapv parse-plist-node chs)
      :string  (apply str (:content node))
      :integer (Long/parseLong (str/trim (apply str (:content node))))
      :true    true
      :false   false
      (apply str (:content node)))))

(defn read-xml-plist
  "Parse a standard Apple XML 1.0 `.plist` file into Clojure maps/vectors/primitives."
  [plist-file]
  (with-open [r (io/reader (io/file plist-file) :encoding "UTF-8")]
    (let [doc   (xml/parse r)
          root  (first (remove #(and (string? %) (str/blank? %)) (:content doc)))]
      (parse-plist-node root))))

(defn- escape-plist-xml ^String [^String s]
  (-> s
      (str/replace "&" "&amp;")
      (str/replace "<" "&lt;")
      (str/replace ">" "&gt;")))

(defn- emit-plist-val [^StringBuilder sb indent v]
  (cond
    (map? v)
    (do
      (.append sb indent) (.append sb "<dict>\n")
      (doseq [[k val] v]
        (.append sb indent) (.append sb "\t<key>") (.append sb (escape-plist-xml (str k))) (.append sb "</key>\n")
        (emit-plist-val sb (str indent "\t") val))
      (.append sb indent) (.append sb "</dict>\n"))

    (sequential? v)
    (do
      (.append sb indent) (.append sb "<array>\n")
      (doseq [item v]
        (emit-plist-val sb (str indent "\t") item))
      (.append sb indent) (.append sb "</array>\n"))

    (true? v)    (doto sb (.append indent) (.append "<true/>\n"))
    (false? v)   (doto sb (.append indent) (.append "<false/>\n"))
    (integer? v) (doto sb (.append indent) (.append "<integer>") (.append (str v)) (.append "</integer>\n"))
    :else        (doto sb (.append indent) (.append "<string>") (.append (escape-plist-xml (str v))) (.append "</string>\n"))))

(defn write-xml-plist!
  "Write a Clojure map as a standard Apple XML 1.0 `.plist` file."
  [plist-map ^File out-file]
  (let [sb (StringBuilder. 4096)]
    (.append sb "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n")
    (.append sb "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n")
    (.append sb "<plist version=\"1.0\">\n")
    (emit-plist-val sb "" plist-map)
    (.append sb "</plist>\n")
    (spit out-file (.toString sb) :encoding "UTF-8")))

(defn build-info-plist
  "Merge user plist properties with Apple's IDXDictionaryIndexes schema (IDXDictionaryVersion = 1)."
  [source-plist]
  (merge
    {"CFBundleInfoDictionaryVersion" "6.0"}
    source-plist
    {"DCSBuildToolVersion"  3
     "DCSDictionaryCSS"     "DefaultStyle.css"
     "IDXDictionaryVersion" 1
     "IDXDictionaryIndexes"
     [{"IDXIndexAccessMethod" "com.apple.TrieAccessMethod"
       "IDXIndexBigEndian"    false
       "IDXIndexDataFields"
       {"IDXExternalDataFields"
        [{"IDXDataFieldName" "DCSExternalBodyID"
          "IDXDataSize"      4
          "IDXIndexName"     "DCSBodyDataIndex"}]
        "IDXFixedDataFields"
        [{"IDXDataFieldName" "DCSPrivateFlag"
          "IDXDataSize"      2}]
        "IDXVariableDataFields"
        [{"IDXDataFieldName" "DCSKeyword"    "IDXDataSizeLength" 2}
         {"IDXDataFieldName" "DCSHeadword"   "IDXDataSizeLength" 2}
         {"IDXDataFieldName" "DCSEntryTitle" "IDXDataSizeLength" 2}
         {"IDXDataFieldName" "DCSAnchor"     "IDXDataSizeLength" 2}
         {"IDXDataFieldName" "DCSYomiWord"   "IDXDataSizeLength" 2}]}
       "IDXIndexDataSizeLength" 2
       "IDXIndexKeyMatchingMethods"
       ["IDXExactMatch"
        "IDXPrefixMatch"
        "IDXCommonPrefixMatch"
        "IDXWildcardMatch"
        "IDXAllMatch"]
       "IDXIndexName"          "DCSKeywordIndex"
       "IDXIndexPath"          "KeyText.index"
       "IDXIndexSupportDataID" false
       "IDXIndexWritable"      false
       "TrieAuxiliaryDataOptions" {"IDXIndexPath" "KeyText.data"}}
      {"IDXIndexAccessMethod" "com.apple.TrieAccessMethod"
       "IDXIndexBigEndian"    false
       "IDXIndexDataFields"
       {"IDXExternalDataFields"
        [{"IDXDataFieldName" "DCSExternalBodyID"
          "IDXDataSize"      4
          "IDXIndexName"     "DCSBodyDataIndex"}]}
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
       "IDXIndexDataFields"
       {"IDXVariableDataFields"
        [{"IDXDataFieldName" "DCSBodyData" "IDXDataSizeLength" 4}]}
       "IDXIndexName"          "DCSBodyDataIndex"
       "IDXIndexPath"          "Body.data"
       "IDXIndexSupportDataID" true
       "IDXIndexWritable"      false}]}))

;;; ============================================================================
;;; 6. End-to-End Dictionary Compiler
;;; ============================================================================

(defn- delete-recursive! [^File f]
  (when (.exists f)
    (when (.isDirectory f)
      (doseq [^File c (.listFiles f)]
        (delete-recursive! c)))
    (.delete f)))

(defn- map-append! [^HashMap m k v]
  (let [^ArrayList lst (or (.get m k)
                           (let [a (ArrayList.)]
                             (.put m k a)
                             a))]
    (.add lst v)))

(defn- write-index-pair!
  "Write `<name>.data` (Heap) and `<name>.index` (Double-Array Trie) from `{ByteBuffer -> ArrayList<byte[]>}`."
  [^File contents-dir ^String base-name ^HashMap records-map]
  (let [raw-keys (object-array (.size records-map))]
    (loop [i 0 it (.iterator (.keySet records-map))]
      (when (.hasNext it)
        (let [^ByteBuffer bb (.next it)]
          (aset raw-keys i (.array bb)))
        (recur (inc i) it)))
    (Arrays/sort raw-keys (reify java.util.Comparator
                            (compare [_ a b]
                              (Arrays/compareUnsigned ^bytes a ^bytes b))))
    (let [hw         (make-heap-writer (io/file contents-dir (str base-name ".data")) 0)
          trie-items (ArrayList. (alength raw-keys))]
      (loop [i 0]
        (when (< i (alength raw-keys))
          (let [^bytes kb (aget raw-keys i)
                ^ArrayList recs (.get records-map (ByteBuffer/wrap kb))
                payload   (pack-heap-items recs)
                data-id   (heap-add-record! hw payload)]
            (.add trie-items [kb data-id]))
          (recur (inc i))))
      (let [data-size (heap-finish! hw)
            tr        (make-trie-builder)]
        (trie-build! tr trie-items)
        (let [{:keys [size max-state]} (trie-write! tr (io/file contents-dir (str base-name ".index")))]
          {:data-size data-size
           :idx-size  size
           :max-state max-state
           :keys      (alength raw-keys)})))))

(defn compile-dictionary!
  "Compile an Apple Dictionary XML + CSS + Info.plist into `<output-dir>/<dict-name>.dictionary`.
   Returns a summary map including `:bundle-path`, `:entries`, `:unique-keys`, `:elapsed-sec`."
  [{:keys [dict-name xml-path css-path plist-path output-dir
           add-supplementary-keys? preserve-unused-ref-ids? compress-level quiet?]
    :or   {dict-name               "Webster1913"
           output-dir              "out/apple_dict/objects"
           add-supplementary-keys? true
           preserve-unused-ref-ids? false
           compress-level          9
           quiet?                  false}}]
  (let [t0          (System/nanoTime)
        user-plist  (read-xml-plist plist-path)
        front-id    (get user-plist "DCSDictionaryFrontMatterReferenceID")
        bundle-dir  (io/file output-dir (str dict-name ".dictionary"))
        contents    (io/file bundle-dir "Contents")]
    (delete-recursive! bundle-dir)
    (.mkdirs contents)

    (when-not quiet? (println (str "- Reading " xml-path)))
    (let [raw0     (-> (slurp (io/file xml-path) :encoding "UTF-8")
                       (str/replace "\r" "\n"))
          raw-xml  (if (str/includes? raw0 "<d:index_value>")
                     (str/replace raw0 localized-index-re "<d:index d:value=\"$1\" d:title=\"$2\"/>")
                     raw0)
          body-hw  (make-heap-writer (io/file contents "Body.data") compress-level)
          key-recs (HashMap. 131072)
          entry-map (ArrayList. 131072)
          ref-ids  (HashSet.)
          total-idx (volatile! 0)]
      (when front-id (.add ref-ids front-id))
      (when-not quiet? (println "- Building Body.data and extracting indexes"))

      (let [^Matcher em (.matcher entry-pat raw-xml)]
        (while (.find em)
          (let [open-tag  (.group em 1)
                inner     (.group em 2)
                close-tag (.group em 3)
                entry-id  (xml-attr attr-id-pat open-tag)]
            (when-not entry-id
              (throw (ex-info (str "Entry missing id attribute: "
                                   (subs open-tag 0 (min 120 (count open-tag))))
                              {:open-tag open-tag})))
            (let [body-open  (if (str/includes? open-tag "xmlns:d=")
                               open-tag
                               (str "<d:entry" d-ns-decl (subs open-tag (count "<d:entry"))))
                  body-inner (.replaceAll (.matcher index-tag-pat inner) "")
                  body-xml   (str/replace (str body-open body-inner close-tag "\n") blank-line-re "\n")
                  body-id    (heap-add-compressed-body! body-hw (.getBytes body-xml StandardCharsets/UTF_8))]
              (.add entry-map [entry-id body-id])

              ;; Extract x-dictionary:r: references
              (when (str/includes? inner "x-dictionary:r:")
                (let [^Matcher am (.matcher a-tag-pat inner)]
                  (while (.find am)
                    (when-let [href (xml-attr attr-href-pat (.group am 1))]
                      (when-let [rm (re-find xdict-ref-re href)]
                        (let [r0     (nth rm 1)
                              colon  (.indexOf ^String r0 (int \:))
                              ref-id (if (neg? colon) r0 (subs r0 0 colon))]
                          (when-not (str/blank? ref-id)
                            (.add ref-ids (decode-xml-entities ref-id)))))))))

              ;; Extract <d:index> records
              (let [entry-parental (Long/parseLong (or (xml-attr attr-d-parental-pat open-tag) "0"))
                    raw-etitle     (xml-attr attr-d-title-pat open-tag)
                    entry-title    (if raw-etitle (decode-xml-entities raw-etitle) "")
                    entry-yomi     (xml-attr attr-d-yomi-pat open-tag)
                    seen-in-entry  (HashSet.)
                    ^Matcher im    (.matcher index-tag-pat inner)]
                (while (.find im)
                  (let [idx-tag (.group im 0)]
                    (when-let [raw-val (xml-attr attr-d-value-pat idx-tag)]
                      (let [raw-title    (or (xml-attr attr-d-title-pat idx-tag) raw-val)
                            val-s        (decode-xml-entities raw-val)
                            title-s      (decode-xml-entities raw-title)
                            idx-parental (Long/parseLong (or (xml-attr attr-d-parental-pat idx-tag) "0"))
                            flags0       (if (pos? idx-parental) idx-parental entry-parental)
                            flags        (if-let [pstr (xml-attr attr-d-priority-pat idx-tag)]
                                           (let [p (Long/parseLong pstr)]
                                             (if (and (pos? p) (<= p priority-max))
                                               (bit-or flags0 (bit-shift-left p priority-shift))
                                               flags0))
                                           flags0)
                            anchor       (or (xml-attr attr-d-anchor-pat idx-tag) "")
                            yomi-raw     (or (xml-attr attr-d-yomi-pat idx-tag) entry-yomi "")
                            yomi         (decode-xml-entities yomi-raw)
                            et           (if (= entry-title title-s) "" entry-title)
                            norm         (normalize-key-text val-s)]
                        (when-not (str/blank? norm)
                          (let [supp (when add-supplementary-keys? (supplementary-key-text norm))
                                cands (if (and supp (not (str/blank? supp)) (not= supp norm))
                                        [norm supp]
                                        [norm])]
                            (doseq [kw cands]
                              (let [dedup [kw flags title-s anchor yomi et]]
                                (when (.add seen-in-entry dedup)
                                  (let [rec-bytes (encode-key-record body-id flags kw title-s et anchor yomi)
                                        kw-key    (ByteBuffer/wrap (utf16le kw))]
                                    (map-append! key-recs kw-key rec-bytes)
                                    (vswap! total-idx inc))))))))))))))))

      (let [body-size (heap-finish! body-hw)
            t1        (System/nanoTime)]
        (when-not quiet?
          (println (String/format Locale/US "  Body.data: %,d entries, %,d bytes (%.2fs)"
                                  (object-array [(.size entry-map) body-size (/ (- t1 t0) 1e9)]))))

        ;; KeyText.data + KeyText.index
        (let [kt (write-index-pair! contents "KeyText" key-recs)
              t2 (System/nanoTime)]
          (when-not quiet?
            (println (String/format Locale/US "  KeyText: %,d keys, %,d records | data: %,d bytes | index: %,d bytes (max_state=%,d) (%.2fs)"
                                    (object-array [(:keys kt) @total-idx (:data-size kt) (:idx-size kt) (:max-state kt)
                                                   (/ (- t2 t1) 1e9)]))))

          ;; EntryID.data + EntryID.index
          (let [ref-recs (HashMap.)]
            (loop [i 0]
              (when (< i (.size entry-map))
                (let [[eid bid] (.get entry-map i)]
                  (when (or preserve-unused-ref-ids? (.contains ref-ids eid))
                    (let [b4 (byte-array 4)]
                      (put-u32-le! b4 0 (long bid))
                      (map-append! ref-recs (ByteBuffer/wrap (utf16le eid)) b4))))
                (recur (inc i))))
            (let [eid-res (write-index-pair! contents "EntryID" ref-recs)]
              (when-not quiet?
                (println (String/format Locale/US "  EntryID: %,d refs | data: %,d bytes | index: %,d bytes (max_state=%,d)"
                                        (object-array [(:keys eid-res) (:data-size eid-res) (:idx-size eid-res) (:max-state eid-res)]))))

              ;; Write Info.plist & copy DefaultStyle.css
              (write-xml-plist! (build-info-plist user-plist) (io/file contents "Info.plist"))
              (Files/copy ^Path (.toPath (io/file css-path))
                          ^Path (.toPath (io/file contents "DefaultStyle.css"))
                          ^"[Ljava.nio.file.CopyOption;" (into-array java.nio.file.CopyOption
                                                                     [StandardCopyOption/REPLACE_EXISTING]))
              (let [elapsed (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0)]
                (when-not quiet?
                  (println (String/format Locale/US "- Finished building %s in %.2fs"
                                          (object-array [(.getPath bundle-dir) elapsed]))))
                {:bundle-path  (.getPath bundle-dir)
                 :entries      (.size entry-map)
                 :body-bytes   body-size
                 :unique-keys  (:keys kt)
                 :key-records  @total-idx
                 :ref-ids      (:keys eid-res)
                 :elapsed-sec  elapsed}))))))))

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
