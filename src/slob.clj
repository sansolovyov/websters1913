(ns slob
  "Pure-Clojure writer and reader for the `.slob` (Sorted List Of Blobs)
   dictionary format used by Aard 2 and GoldenDict-ng.

   Implements the `!-1SLOB\\x1F` binary specification with:
   - ICU UCA collation sorting (`ULocale.ROOT`, `Collator.IDENTICAL`,
     `ALTERNATE_HANDLING = SHIFTED`) via ICU4J
   - Zlib-compressed 256 KB storage bins (parallelized across CPU cores)
   - Zero-duplication multi-key references (variants/inflections share one blob)
   - Embedded CSS assets (e.g. `~/css/webster1913.css`) compatible with both
     Aard 2 and GoldenDict-ng."
  (:require [clojure.java.io :as io])
  (:import [com.ibm.icu.text CollationKey Collator RuleBasedCollator]
           [com.ibm.icu.util ULocale VersionInfo]
           [java.io BufferedOutputStream ByteArrayOutputStream DataOutputStream FileOutputStream RandomAccessFile]
           [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]
           [java.time Instant]
           [java.util Arrays UUID]
           [java.util.zip Deflater Inflater]))

(set! *warn-on-reflection* true)

(def ^:private ^"[B" magic-bytes
  (byte-array (map unchecked-byte [0x21 0x2D 0x31 0x53 0x4C 0x4F 0x42 0x1F]))) ; "!-1SLOB\x1F"

(def ^:private ^:const max-tiny-text-len 255)
(def ^:private ^:const max-text-len 65535)
(def ^:private ^:const max-bin-items 65535)

(defn make-collator
  "Create the exact ICU collator required by the SLOB specification:
   root locale, `IDENTICAL` strength (or custom strength for lookup),
   `ALTERNATE_HANDLING = SHIFTED`."
  (^RuleBasedCollator [] (make-collator Collator/IDENTICAL))
  (^RuleBasedCollator [^long strength]
   (doto ^RuleBasedCollator (Collator/getInstance ULocale/ROOT)
     (.setStrength (int strength))
     (.setAlternateHandlingShifted true))))

(defn- utf8 ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_8))

(defn- u32 ^long [^long v]
  (bit-and 0xffffffff v))

;;; ============================================================================
;;; Binary Primitives & Zlib Helpers
;;; ============================================================================

(defn- write-tiny-text!
  "Write a 1-byte length-prefixed UTF-8 string. When `editable?` is true, pad to
   255 bytes with NULs (matching `slob.py` tag values)."
  [^DataOutputStream out ^String s editable?]
  (let [bs  (utf8 s)
        len (min max-tiny-text-len (alength bs))]
    (.writeByte out (if editable? max-tiny-text-len len))
    (.write out bs 0 len)
    (when (and editable? (< len max-tiny-text-len))
      (.write out (byte-array (- max-tiny-text-len len))))))

(defn- write-text!
  "Write a 2-byte big-endian length-prefixed UTF-8 string."
  [^DataOutputStream out ^String s]
  (let [bs  (utf8 s)
        len (alength bs)]
    (when (> len max-text-len)
      (throw (ex-info "SLOB text exceeds 65535 UTF-8 bytes" {:len len :preview (subs s 0 80)})))
    (.writeShort out len)
    (.write out bs 0 len)))

(defn- zlib-compress ^bytes [^bytes input ^long level]
  (let [deflater (Deflater. (int level))
        scratch  (byte-array 16384)
        out      (ByteArrayOutputStream. (max 256 (quot (alength input) 4)))]
    (try
      (.setInput deflater input)
      (.finish deflater)
      (while (not (.finished deflater))
        (let [cnt (.deflate deflater scratch)]
          (when (pos? cnt)
            (.write out scratch 0 cnt))))
      (.toByteArray out)
      (finally (.end deflater)))))

(defn- zlib-decompress ^bytes [^bytes compressed]
  (let [inflater (Inflater.)
        scratch  (byte-array 16384)
        out      (ByteArrayOutputStream. (* 4 (alength compressed)))]
    (try
      (.setInput inflater compressed)
      (while (not (.finished inflater))
        (let [cnt (.inflate inflater scratch)]
          (when (pos? cnt)
            (.write out scratch 0 cnt))))
      (.toByteArray out)
      (finally (.end inflater)))))

;;; ============================================================================
;;; Pure-Clojure SLOB Writer
;;; ============================================================================

(defn- build-bin-payload
  "Pack `[[ct-id blob-bytes] ...]` into `{:ct-ids byte[] :uncompressed byte[]}`."
  [bin-items]
  (let [ct-ids (byte-array (map (comp unchecked-byte first) bin-items))
        baos   (ByteArrayOutputStream. (* (count bin-items) 512))
        dos    (DataOutputStream. baos)]
    ;; Item offset directory (n * uint32 BE)
    (reduce (fn [^long off [_ ^bytes blob]]
              (.writeInt dos (int off))
              (+ off 4 (alength blob)))
            0
            bin-items)
    ;; Item payloads (uint32 BE len + blob bytes)
    (doseq [[_ ^bytes blob] bin-items]
      (.writeInt dos (alength blob))
      (.write dos blob 0 (alength blob)))
    (.flush dos)
    {:ct-ids       ct-ids
     :uncompressed (.toByteArray baos)}))

(defn- pack-items-into-bins
  "Group `items` into uncompressed bins while collecting `[key bin-idx item-idx frag]`
   references and ordered unique content types."
  [items ^long min-bin-size]
  (let [{:keys [cts bins cur-bin refs blob-cnt]}
        (reduce
          (fn [{:keys [cts ct->id bins cur-bin ^long cur-bytes refs ^long blob-cnt] :as st}
               {:keys [keys content-type content]}]
            (if-not (seq keys)
              st
              (let [^bytes blob (if (bytes? content) content (utf8 (str content)))
                    ct          (or content-type "text/html;charset=utf-8")
                    ct-id       (or (get ct->id ct)
                                    (let [id (count cts)]
                                      (when (> id 255)
                                        (throw (ex-info "Too many SLOB content types (>255)" {:ct ct})))
                                      id))
                    cts'        (if (contains? ct->id ct) cts (conj cts ct))
                    ct->id'     (if (contains? ct->id ct) ct->id (assoc ct->id ct ct-id))
                    bin-idx     (count bins)
                    item-idx    (count cur-bin)
                    cur-bin'    (conj cur-bin [ct-id blob])
                    cur-bytes'  (+ cur-bytes 4 (alength blob))
                    refs'       (reduce (fn [rs k]
                                          (let [[kstr frag] (if (vector? k) k [k ""])]
                                            (if (and kstr (<= (alength (utf8 kstr)) max-text-len))
                                              (conj rs [kstr bin-idx item-idx (or frag "")])
                                              rs)))
                                        refs
                                        keys)
                    flush?      (or (> cur-bytes' min-bin-size)
                                    (>= (count cur-bin') max-bin-items))]
                {:cts       cts'
                 :ct->id    ct->id'
                 :bins      (if flush? (conj bins (build-bin-payload cur-bin')) bins)
                 :cur-bin   (if flush? [] cur-bin')
                 :cur-bytes (if flush? 0 cur-bytes')
                 :refs      refs'
                 :blob-cnt  (inc blob-cnt)})))
          {:cts [] :ct->id {} :bins [] :cur-bin [] :cur-bytes 0 :refs [] :blob-cnt 0}
          items)]
    {:content-types cts
     :bins          (cond-> bins (seq cur-bin) (conj (build-bin-payload cur-bin)))
     :refs          refs
     :blob-count    blob-cnt}))

(defn- sort-refs
  "Sort `[key bin-idx item-idx frag]` references per SLOB specification:
   ICU root sortkey (IDENTICAL, SHIFTED), tie-broken by `[bin-idx item-idx frag]`."
  [refs]
  (let [^RuleBasedCollator collator (make-collator Collator/IDENTICAL)]
    (->> refs
         (mapv (fn [[^String k bidx iidx frag]]
                 [[(.getCollationKey collator k) bidx iidx frag] k]))
         (sort-by first)
         (mapv (fn [[[_ bidx iidx frag] k]] [k bidx iidx frag])))))

(defn- serialize-refs [sorted-refs]
  (let [baos    (ByteArrayOutputStream. (* (count sorted-refs) 24))
        dos     (DataOutputStream. baos)
        offsets (mapv (fn [[^String k bidx iidx ^String frag]]
                        (let [pos (long (.size baos))]
                          (write-text! dos k)
                          (.writeInt dos (int bidx))
                          (.writeShort dos (int iidx))
                          (write-tiny-text! dos frag false)
                          pos))
                      sorted-refs)]
    (.flush dos)
    {:offsets offsets
     :data    (.toByteArray baos)}))

(defn- compute-store-layout [compressed-bins]
  (reduce (fn [[positions ^long off] {:keys [^bytes ct-ids ^bytes compressed]}]
            [(conj positions off)
             (+ off 4 (alength ct-ids) 4 (alength compressed))])
          [[] 0]
          compressed-bins))

(defn- serialize-header-prefix ^bytes [tags content-types ^long blob-count]
  (let [all-tags (merge {"created.at"  (.toString (Instant/now))
                         "version.icu" (str VersionInfo/ICU_VERSION)}
                        tags)
        baos     (ByteArrayOutputStream. 4096)
        dos      (DataOutputStream. baos)
        uuid     (UUID/randomUUID)]
    (.write dos magic-bytes)
    (.writeLong dos (.getMostSignificantBits uuid))
    (.writeLong dos (.getLeastSignificantBits uuid))
    (write-tiny-text! dos "utf-8" false)
    (write-tiny-text! dos "zlib" false)
    (.writeByte dos (count all-tags))
    (doseq [[k v] all-tags]
      (write-tiny-text! dos (str k) false)
      (write-tiny-text! dos (str v) true))
    (.writeByte dos (count content-types))
    (doseq [^String ct content-types]
      (write-text! dos ct))
    (.writeInt dos (int blob-count))
    (.flush dos)
    (.toByteArray baos)))

(defn write-slob!
  "Write a complete `.slob` file to `out-path`.

   `items` is a seq of `{:keys [\"Headword\" \"Alias\" ...] :content-type \"text/html;charset=utf-8\" :content bytes-or-str}`.
   Multiple `:keys` on one item all reference the exact same stored blob with zero duplication.
   Each key may be a string or `[key fragment]`.

   Options:
   - `:tags`           map of string -> string metadata tags
   - `:min-bin-size`   uncompressed bin flush threshold in bytes (default 262144 = 256 KB)
   - `:compress-level` zlib compression level 1..9 (default 9)"
  [out-path items & {:keys [tags min-bin-size compress-level]
                     :or   {tags           {}
                            min-bin-size   (* 256 1024)
                            compress-level 9}}]
  (let [t0        (System/nanoTime)
        out-file  (io/file out-path)
        _         (io/make-parents out-file)
        {:keys [content-types bins refs blob-count]}
        (pack-items-into-bins items min-bin-size)
        comp-bins (vec (pmap (fn [{:keys [ct-ids uncompressed]}]
                               {:ct-ids     ct-ids
                                :compressed (zlib-compress uncompressed compress-level)})
                             bins))
        {ref-offsets :offsets ^bytes refs-data :data}
        (serialize-refs (sort-refs refs))
        [store-positions ^long store-data-len]
        (compute-store-layout comp-bins)
        ^bytes hdr-prefix (serialize-header-prefix tags content-types blob-count)
        ref-count         (count ref-offsets)
        bin-count         (count comp-bins)
        refs-section-len  (+ 4 (* 8 ref-count) (alength refs-data))
        store-offset      (+ (alength hdr-prefix) 16 refs-section-len)
        store-section-len (+ 4 (* 8 bin-count) store-data-len)
        file-size         (+ store-offset store-section-len)]
    (with-open [out (DataOutputStream. (BufferedOutputStream. (FileOutputStream. out-file) 65536))]
      (.write out hdr-prefix)
      (.writeLong out store-offset)
      (.writeLong out file-size)
      ;; Refs section
      (.writeInt out ref-count)
      (doseq [^long pos ref-offsets] (.writeLong out pos))
      (.write out refs-data)
      ;; Store section
      (.writeInt out bin-count)
      (doseq [^long pos store-positions] (.writeLong out pos))
      (doseq [{:keys [^bytes ct-ids ^bytes compressed]} comp-bins]
        (.writeInt out (alength ct-ids))
        (.write out ct-ids)
        (.writeInt out (alength compressed))
        (.write out compressed)))
    {:out-path    (.getPath out-file)
     :blobs       blob-count
     :refs        ref-count
     :bins        bin-count
     :slob-mb     (/ (Math/round (/ (.length out-file) 10485.76)) 100.0)
     :elapsed-sec (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0)}))

;;; ============================================================================
;;; Pure-Clojure SLOB Reader (for verification & round-trip tests)
;;; ============================================================================

(defn- read-tiny-text ^String [^RandomAccessFile raf]
  (let [len (.readUnsignedByte raf)
        buf (byte-array len)]
    (.readFully raf buf)
    (let [actual-len (if (== len max-tiny-text-len)
                       (or (first (keep-indexed (fn [i b] (when (zero? b) i)) buf)) len)
                       len)]
      (String. buf 0 (int actual-len) StandardCharsets/UTF_8))))

(defn- read-text ^String [^RandomAccessFile raf]
  (let [buf (byte-array (.readUnsignedShort raf))]
    (.readFully raf buf)
    (String. buf StandardCharsets/UTF_8)))

(defn- read-ref-at [^RandomAccessFile raf ^long refs-data-off ^longs ref-pos ^long i]
  (.seek raf (+ refs-data-off (aget ref-pos i)))
  {:key        (read-text raf)
   :bin-index  (u32 (.readInt raf))
   :item-index (.readUnsignedShort raf)
   :fragment   (read-tiny-text raf)})

(defn- read-blob-at
  [^RandomAccessFile raf store-data-off ^longs bin-pos content-types compression bidx iidx]
  (let [bidx (long bidx)
        iidx (long iidx)]
    (.seek raf (+ (long store-data-off) (aget bin-pos bidx)))
    (let [n-items    (u32 (.readInt raf))
          ct-ids     (byte-array n-items)
          _          (.readFully raf ct-ids)
          cbuf       (byte-array (u32 (.readInt raf)))
          _          (.readFully raf cbuf)
          ^bytes raw (case compression
                       "zlib" (zlib-decompress cbuf)
                       ""     cbuf
                       (throw (ex-info "Unsupported compression in reader" {:compression compression})))
          bb         (ByteBuffer/wrap raw) ; big-endian by default
          item-off   (+ (* 4 n-items) (u32 (.getInt bb (int (* 4 iidx)))))
          blob-len   (u32 (.getInt bb (int item-off)))]
      {:content-type (nth content-types (bit-and 0xff (int (aget ct-ids iidx))))
       :content      (Arrays/copyOfRange raw (int (+ item-off 4)) (int (+ item-off 4 blob-len)))})))

(defn read-slob
  "Read and validate a `.slob` file, returning header metadata and a lookup helper
   `(:lookup result)` that performs ICU binary search (exact/tertiary/primary) and
   returns decompressed `{:key :fragment :content-type :content}` matches."
  [path]
  (let [f (io/file path)]
    (with-open [raf (RandomAccessFile. f "r")]
      (let [magic (byte-array 8)]
        (.readFully raf magic)
        (when-not (Arrays/equals magic magic-bytes)
          (throw (ex-info "Invalid SLOB magic" {:path path})))
        (let [uuid          (str (UUID. (.readLong raf) (.readLong raf)))
              encoding      (read-tiny-text raf)
              compression   (read-tiny-text raf)
              tag-cnt       (.readUnsignedByte raf)
              tags          (into {} (repeatedly tag-cnt #(vector (read-tiny-text raf) (read-tiny-text raf))))
              ct-cnt        (.readUnsignedByte raf)
              content-types (vec (repeatedly ct-cnt #(read-text raf)))
              blob-count    (u32 (.readInt raf))
              store-offset  (.readLong raf)
              file-size     (.readLong raf)
              refs-offset   (.getFilePointer raf)
              actual-size   (.length f)]
          (when (not= file-size actual-size)
            (throw (ex-info "SLOB file size mismatch" {:expected file-size :actual actual-size})))
          (let [ref-cnt        (int (u32 (.readInt raf)))
                ref-pos        (long-array ref-cnt)
                _              (dotimes [i ref-cnt] (aset-long ref-pos i (.readLong raf)))
                refs-data-off  (.getFilePointer raf)
                first-key      (when (pos? ref-cnt) (:key (read-ref-at raf refs-data-off ref-pos 0)))
                last-key       (when (pos? ref-cnt) (:key (read-ref-at raf refs-data-off ref-pos (dec ref-cnt))))
                _              (.seek raf store-offset)
                bin-cnt        (int (u32 (.readInt raf)))
                bin-pos        (long-array bin-cnt)
                _              (dotimes [i bin-cnt] (aset-long bin-pos i (.readLong raf)))
                store-data-off (.getFilePointer raf)
                lookup         (fn lookup
                                 ([query] (lookup query Collator/TERTIARY))
                                 ([^String query strength]
                                  (let [^RuleBasedCollator col (make-collator strength)
                                        ^CollationKey qsk (.getCollationKey col query)]
                                    (with-open [r2 (RandomAccessFile. f "r")]
                                      (let [lo (loop [l 0 h ref-cnt]
                                                 (if (< l h)
                                                   (let [m (unsigned-bit-shift-right (+ l h) 1)
                                                         ^String k (:key (read-ref-at r2 refs-data-off ref-pos m))]
                                                     (if (neg? (.compareTo (.getCollationKey col k) qsk))
                                                       (recur (inc m) h)
                                                       (recur l m)))
                                                   l))]
                                        (loop [i lo acc []]
                                          (if (< i ref-cnt)
                                            (let [{:keys [^String key bin-index item-index] :as ref}
                                                  (read-ref-at r2 refs-data-off ref-pos i)]
                                              (if (zero? (.compareTo (.getCollationKey col key) qsk))
                                                (recur (inc i)
                                                       (conj acc (merge ref (read-blob-at r2 store-data-off bin-pos
                                                                                          content-types compression
                                                                                          bin-index item-index))))
                                                acc))
                                            acc)))))))]
            {:uuid          uuid
             :encoding      encoding
             :compression   compression
             :tags          tags
             :content-types content-types
             :blob-count    blob-count
             :ref-count     ref-cnt
             :bin-count     bin-cnt
             :store-offset  store-offset
             :refs-offset   refs-offset
             :file-size     file-size
             :first-key     first-key
             :last-key      last-key
             :lookup        lookup}))))))
