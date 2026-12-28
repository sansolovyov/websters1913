(ns gcide-test
  (:require [apple-dict :as ad]
            [clojure.data.json :as json]
            [clojure.data.xml :as xml]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [export :as ex]
            [gcide :as g]
            [scan-patch :as sp]
            [slob :as slob])
  (:import [com.ibm.icu.text Collator]
           [java.io ByteArrayOutputStream]
           [java.nio ByteBuffer ByteOrder]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.util.zip Inflater]))

(deftest greek-transliteration-test
  (testing "webfont.txt official examples"
    (is (= "ἀρχαΐζειν" (g/grk->unicode "'archai:`zein")))
    (is (= "ζῷον" (g/grk->unicode "zw^,on")))
    (is (= "οἶνος" (g/grk->unicode "o'i^nos")))
    (is (= "ὑδράργυρος" (g/grk->unicode "\"ydra`rgyros"))))
  (testing "final sigma, digraphs, and accents"
    (is (= "δέρειν" (g/grk->unicode "de`rein")))
    (is (= "ψυχή" (g/grk->unicode "psychh`")))
    (is (= "ἄνθρωπος" (g/grk->unicode "'a`nqrwpos")))
    (is (= "λόγος, λόγοι" (g/grk->unicode "lo`gos, lo`goi")))))

(deftest entity-resolution-test
  (is (= "ā" (g/resolve-entity "amac")))
  (is (= "ă" (g/resolve-entity "acr")))
  (is (= "ȧ" (g/resolve-entity "adot")))
  (is (= "o\u035eo" (g/resolve-entity "oomac")))
  (is (= "o\u035do" (g/resolve-entity "oocr")))
  (is (= "ṳ" (g/resolve-entity "udd")))
  (is (= "<it>a</it>" (g/resolve-entity "ait")))
  (is (= "<it>or</it>" (g/resolve-entity "or")))
  (is (= "<unknown/>" (g/resolve-entity "?")))
  (is (= "½" (g/resolve-entity "frac12")))
  (is (= "1\u2044100" (g/resolve-entity "frac1x100")))
  (is (= "925\u20441000" (g/resolve-entity "frac925x1000")))
  (is (= "3\u20442" (g/resolve-entity "frac32")))
  (is (nil? (g/resolve-entity "definitely-not-an-entity"))))

(deftest stress-formatting-test
  (is (= "Ab′bey" (g/format-stress "Ab\"bey")))
  (is (= "Ab″an·na′tion" (g/format-stress "Ab`an*na\"tion")))
  (is (= "ȧ·băs′ĭ·nāt" (g/format-stress "ȧ*băs\"ĭ*nāt"))))

(deftest sample-entries-test
  (if-not (.exists (io/file "data/gcide/CIDE.A"))
    (println "  [skip] sample-entries-test: data/gcide/CIDE.A not downloaded")
    (let [unknown (atom {})
          entries (g/parse-file-entries (io/file "data/gcide/CIDE.A") unknown)
          by-ent  (group-by :entries entries)]
      (is (empty? @unknown) "No unknown entities in CIDE.A")
      (testing "Abacinate has clean typography, pronunciation, and no leading <ent> in body"
        (let [e (first (get by-ent ["Abacinate"]))
              p0 (first (:paragraphs e))]
          (is (some? e))
          (is (re-matches #"A-\d{6}" (:id e)))
          (is (= ["A·bac′i·nate"] (:headwords e)))
          (is (= ["ȧ·băs′ĭ·nāt"] (:pronunciations e)))
          (is (= ["v. t."] (:pos e)))
          (is (= ["1913 Webster"] (:sources e)))
          (is (= ["hw" "A·bac′i·nate"] (first (:body p0))))
          (is (not (contains? p0 :definitions)) "No redundant duplicated fields on paragraph")))
      (testing "Abbey groups multi-paragraph definitions, notes, and synonyms"
        (let [e (first (get by-ent ["Abbey"]))]
          (is (some? e))
          (is (= ["Ab′bey"] (:headwords e)))
          (is (= ["ăb′by\u0306"] (:pronunciations e)))
          (is (>= (count (:paragraphs e)) 5))
          (is (some #(= "synonym" (:kind %)) (:paragraphs e)))
          (is (some #(= "note" (:kind %)) (:paragraphs e)))
          (is (some #(= "Abbot" %) (:crossrefs e)))
          (is (some #(= "Cloister" %) (:crossrefs e)))
          (let [decoded (json/read-str (json/write-str e) :key-fn keyword)]
            (is (= (:entries e) (:entries decoded)))
            (is (= (:pronunciations e) (:pronunciations decoded))))))
      (testing "Abyss drops placeholder pronunciation (<?/) from top-level and renders cleanly"
        (let [e (first (get by-ent ["Abyss"]))
              p0 (first (:paragraphs e))]
          (is (nil? (:pronunciations e)))
          (is (str/starts-with? (:text p0) "A·byss′, n."))
          (is (str/includes? (:text p0) "Gr. ? bottomless"))
          (is (some #(and (vector? %) (= "pr" (first %)) (:missing (second %))) (:body p0)))))
      (testing "8vo does not absorb the 'A.' letter section header"
        (let [e (first (get by-ent ["8vo"]))]
          (is (= 1 (count (:paragraphs e))))))
      (testing "Em-dashes are normalized in prose"
        (let [e (first (get by-ent ["Abbey"]))
              syn-p (first (filter #(= "synonym" (:kind %)) (:paragraphs e)))]
          (is (str/includes? (:text syn-p) "Syn. —"))))
      (testing "Multi-headword entry Aaronic/Aaronical"
        (let [e (first (get by-ent ["Aaronical" "Aaronic"]))]
          (is (= ["Aa·ron′ic" "Aa·ron′ic·al"] (:headwords e)))
          (is (= 2 (count (:pronunciations e)))))))))

(deftest scan-patch-helpers-test
  (testing "normalize-pr-str cleans Cyrillic lookalikes and inner hyphens"
    (is (= "ȧ·kăd′ē·my\u0306" (sp/normalize-pr-str "ȧ-kăd′ē-mў")))
    (is (= "-tẽr" (sp/normalize-pr-str "-tẽr")))
    (is (= "ȧ·bĭs′" (sp/normalize-pr-str "(ȧ-bĭs′)")))
    (is (= "-jĕk′tūr; 135" (sp/normalize-pr-str "-jĕk′t&#x016B;r; 135")))
    (is (= "-man" (sp/normalize-pr-str "-m<i>a</i>n")))
    (is (nil? (sp/normalize-pr-str nil))))
  (testing "apply-patch-to-entry fills missing pr and [unknown] slots in order"
    (let [entry {:id "A-000649"
                 :entries ["Abyss"]
                 :headwords ["A·byss′"]
                 :paragraphs [{:kind "head"
                               :body [["hw" "A·byss′"] " " ["pr" {:missing true} "(" ["unknown"] ")"]
                                      ", " ["pos" "n."] " "
                                      ["ety" "[Gr. " ["unknown"] " bottomless; " ["grk" "ἀ"] " priv. + " ["unknown"] " depth.]"]]}]}
          patched (sp/apply-patch-to-entry entry {:pr "ȧ·bĭs′" :unknowns ["ἄβυσσος" "βυσσός"]})]
      (is (= ["ȧ·bĭs′"] (:pronunciations patched)))
      (is (= "A·byss′ (ȧ·bĭs′), n. [Gr. ἄβυσσος bottomless; ἀ priv. + βυσσός depth.]"
             (get-in patched [:paragraphs 0 :text]))))))

(deftest export-pipeline-test
  (testing "sibling pronunciation inheritance copies pr to consecutive same-word entries"
    (let [in [{:id "A-1" :entries ["Abaft"] :pronunciations ["ȧ·bȧft′"] :paragraphs []}
              {:id "A-2" :entries ["Abaft"] :paragraphs []}
              {:id "A-3" :entries ["Abandon"] :paragraphs []}]
          out (ex/inherit-sibling-pronunciations in)]
      (is (= ["ȧ·bȧft′"] (:pronunciations (nth out 1))))
      (is (true? (:pr_inherited (nth out 1))))
      (is (nil? (:pronunciations (nth out 2))))))

  (testing "Apple Dictionary XML and StarDict binary export (self-contained with homographs & diacritics)"
    (let [entries   [{:id "C-1"
                      :entries ["Conquer"]
                      :pronunciations ["kŏṉ′kẽr"]
                      :paragraphs [{:kind "head"
                                    :body [["hw" "Con′quer"] " " ["pr" "(kŏṉ′kẽr)"] ", " ["pos" "v. t."] " "
                                           ["vmorph" "[" ["pos" "imp. & p. p."] " " ["conjf" "Conquered"] "; "
                                            ["pos" "p. pr. & vb. n."] " " ["conjf" "Conquering"] ".]"] " "
                                           ["sn" "1."] " " ["def" "To gain by force."]]}
                                   {:kind "quote"
                                    :body [["q" "If we be " ["qex" "conquer'd"] "."] " " ["rj" ["qau" "Shak."]]]}]}
                     {:id "C-2"
                      :entries ["Conquer"]
                      :pronunciations ["kŏṉ′kẽr"]
                      :paragraphs [{:kind "head"
                                    :body [["hw" "Con′quer"] ", " ["pos" "v. i."] " "
                                           ["def" "To prevail."]]}]}
                     {:id "A-1"
                      :entries ["Aërobic"]
                      :pronunciations ["ā′ẽr·ō′bĭk"]
                      :paragraphs [{:kind "head"
                                    :body [["hw" "A″ër·o′bic"] " " ["pr" "(ā′ẽr·ō′bĭk)"] ", " ["pos" "a."] " "
                                           ["fld" "(Biol.)"] " " ["def" "Living in air."]]}]}]
          tmp-root  (.toFile (java.nio.file.Files/createTempDirectory "webster-export-test" (make-array java.nio.file.attribute.FileAttribute 0)))
          tmp-apple (io/file tmp-root "apple_dict")
          tmp-sd    (io/file tmp-root "stardict")
          ares      (ex/export-apple-dict! entries (.getAbsolutePath tmp-apple))
          sres      (ex/export-stardict! entries (.getAbsolutePath tmp-sd))]
      (is (= 3 (:entries ares)))
      (is (>= (:index-terms ares) 5))
      ;; Verify Apple Dictionary XML is 100% well-formed XML
      (with-open [r (io/reader (io/file tmp-apple "Webster1913.xml") :encoding "UTF-8")]
        (let [doc (xml/parse r)]
          (is (= :dictionary (keyword (name (:tag doc)))))))
      ;; Verify StarDict merges Conquer homographs (3 entries -> 2 unique headwords)
      (is (= 2 (:wordcount sres)))
      ;; Synonyms include Conquered, Conquering, and ASCII-folded Aerobic
      (is (= 3 (:synwordcount sres)))
      (is (.exists (io/file tmp-sd "webster1913.ifo")))
      (is (.exists (io/file tmp-sd "webster1913.idx")))
      (is (.exists (io/file tmp-sd "webster1913.syn")))
      (is (.exists (io/file tmp-sd "webster1913.dict")))
      (is (.exists (io/file tmp-sd "webster1913.css")))
      ;; Read entries from .idx and slice .dict to verify binary framing & clean StarDict HTML
      (with-open [din (java.io.DataInputStream. (io/input-stream (io/file tmp-sd "webster1913.idx")))]
        (let [read-entry (fn []
                           (let [baos (java.io.ByteArrayOutputStream.)]
                             (loop []
                               (let [b (.readByte din)]
                                 (when-not (zero? b)
                                   (.write baos b)
                                   (recur))))
                             (let [word (String. (.toByteArray baos) "UTF-8")
                                   off  (.readInt din)
                                   len  (.readInt din)
                                   raf  (java.io.RandomAccessFile. (io/file tmp-sd "webster1913.dict") "r")
                                   buf  (byte-array len)]
                               (try
                                 (.seek raf off)
                                 (.readFully raf buf)
                                 [word (String. buf "UTF-8")]
                                 (finally (.close raf))))))
              [w1 h1] (read-entry)
              [w2 h2] (read-entry)]
          (is (= "Aërobic" w1))
          (is (= "Conquer" w2))
          (is (str/starts-with? h1 "<div class=\"entry\">"))
          (is (not (str/includes? h1 "<h1 class=\"title\">")))
          (is (str/includes? h1 "<h2 class=\"hw-line\">"))
          (is (str/includes? h1 "<small class=\"fld\"><span class=\"paren\">(</span><i>Biology</i><span class=\"paren\">)</span></small>"))
          ;; Conquer merges both homographs with <hr class="homograph-sep"/> and uses semantic <ol>/<li>/<blockquote>
          (is (str/includes? h2 "<hr class=\"homograph-sep\"/>"))
          (is (str/includes? h2 "<ol class=\"senses-list\"><li class=\"sense numbered\" data-sn=\"1\" value=\"1\">"))
          (is (str/includes? h2 "<blockquote class=\"quotes\"><p class=\"quote-row\">"))
          (is (not (str/includes? h2 "<h1 class=\"title\">")))
          (is (str/includes? h2 "<b class=\"conjf\">Conquered</b>"))
          (is (str/includes? h2 "—&#160;Shakespeare"))))
      (testing "MDict and Kobo exporters produce valid sources with redirects/variants"
        (let [tmp-mdict (io/file tmp-root "mdict")
              tmp-kobo  (io/file tmp-root "kobo")
              mres      (ex/export-mdict! entries (.getAbsolutePath tmp-mdict))
              kres      (ex/export-kobo! entries (.getAbsolutePath tmp-kobo))
              mtxt      (slurp (io/file tmp-mdict "webster1913.txt"))
              kdf       (slurp (io/file tmp-kobo "webster1913.df"))]
          (is (= 2 (:wordcount mres)))
          (is (= 3 (:redirects mres)))
          (is (.exists (io/file tmp-mdict "webster1913.css")))
          (is (.exists (io/file tmp-mdict "assets/webster1913.css")))
          (is (str/includes? mtxt "@@@LINK=Conquer"))
          (is (str/includes? mtxt "@@@LINK=Aërobic"))
          (is (str/includes? mtxt "class=\"w1913\""))
          (is (= 2 (:wordcount kres)))
          (is (= 3 (:variants kres)))
          (is (str/includes? kdf "@ Conquer\n& Conquered\n& Conquering\n<html>\n"))
          (is (str/includes? kdf "@ Aërobic\n& Aerobic\n<html>\n"))))
      (testing "SLOB exporter produces valid binary with ICU lookup, aliases, and embedded CSS"
        (let [tmp-slob (io/file tmp-root "slob")
              res      (ex/export-slob! entries (.getAbsolutePath tmp-slob))
              reader   (slob/read-slob (:out-path res))
              lookup   (:lookup reader)]
          (is (= 3 (:blob-count reader))) ; CSS + Conquer + Aërobic
          (is (= 6 (:ref-count reader)))  ; CSS + Conquer + Conquered + Conquering + Aërobic + Aerobic
          (is (= "zlib" (:compression reader)))
          (is (= "Webster's 1913 Unabridged" (get-in reader [:tags "label"])))
          (let [css-hits (lookup "~/css/webster1913.css")
                conq     (lookup "Conquer")
                conqed   (lookup "Conquered")
                aero     (lookup "aerobic" Collator/PRIMARY)]
            (is (= 1 (count css-hits)))
            (is (= "text/css;charset=utf-8" (:content-type (first css-hits))))
            (is (= 1 (count conq)))
            (is (= 1 (count conqed)))
            ;; Conquer and Conquered share the exact same underlying bin/item blob
            (is (= [(:bin-index (first conq)) (:item-index (first conq))]
                   [(:bin-index (first conqed)) (:item-index (first conqed))]))
            (let [html (String. ^bytes (:content (first conq)) StandardCharsets/UTF_8)]
              (is (str/includes? html "href=\"~/css/webster1913.css\""))
              (is (str/includes? html "<ol class=\"senses-list\">"))
              (is (str/includes? html "<hr class=\"homograph-sep\"/>")))
            ;; Primary-strength ICU lookup finds both Aerobic and Aërobic
            (is (>= (count aero) 1)))))))

  (testing "Synonym essays split semicolon-delimited definitions (Attack) and edge-case headings"
    (let [entries [{:id "A-1"
                    :entries ["Attack"]
                    :paragraphs [{:kind "head" :body [["hw" "At·tack′"] ", " ["pos" "v. t."] " " ["def" "To assail."]]}
                                 {:kind "synonym"
                                  :body [["syn" ["b" "Syn."] " — To " ["er" "Attack"] ", " ["er" "Assail"] ", " ["er" "Assault"] ", " ["er" "Invade"] "."]
                                         " "
                                         ["usage" " These words all denote a violent onset; " ["xex" "attack"] " being generic. To "
                                          ["xex" "attack"] " is to commence; to " ["xex" "assail"] " is to strike suddenly; to "
                                          ["xex" "assault"] " is to leap upon; to " ["xex" "invade"] " is to enter by force. Thus, men "
                                          ["xex" "attack"] " and " ["xex" "assail"] " in different ways."]]}]}
                   {:id "C-1"
                    :entries ["Courage"]
                    :paragraphs [{:kind "head" :body [["hw" "Cour′age"] ", " ["pos" "n."] " " ["def" "Bravery."]]}
                                 {:kind "synonym"
                                  :body [["syn" ["b" "Syn."] " — Heroism; bravery."]
                                         " "
                                         ["usage" " See " ["er" "Heroism"] ". — " ["er" "Courage"] ", " ["er" "Bravery"] ". "
                                          ["xex" "Courage"] " meets danger. " ["xex" "Bravery"] " is daring."]]}]}
                   {:id "I-1"
                    :entries ["Innuendo"]
                    :paragraphs [{:kind "head" :body [["hw" "In″nu·en′do"] ", " ["pos" "n."] " " ["def" "Hint."]]}
                                 {:kind "synonym"
                                  :body [["syn" ["b" "Syn."] " — Hint; allusion; — " ["er" "Innuendo"] ", " ["er" "Insinuation"] "."]
                                         " "
                                         ["usage" " An " ["xex" "innuendo"] " is oblique. An " ["xex" "insinuation"] " winds in."]]}]}
                   {:id "D-1"
                    :entries ["Addict"]
                    :paragraphs [{:kind "head" :body [["hw" "Ad·dict′"] ", " ["pos" "v. t."] " " ["def" "To devote."]]}
                                 {:kind "synonym"
                                  :body [["syn" ["b" "Syn."] " — " ["er" "Addict"] ", " ["er" "Consecrate"] ", " ["er" "Dedicate"] ". "
                                          ["xex" "Consecrate"] " and " ["xex" "dedicate"] " express devotion; as, "
                                          ["xex" "consecrated"] " to the church; " ["xex" "dedicated"] " to God."]]}]}]
          tmp-root (.toFile (java.nio.file.Files/createTempDirectory "webster-syn-test" (make-array java.nio.file.attribute.FileAttribute 0)))
          _        (ex/export-apple-dict! entries (.getAbsolutePath tmp-root))
          xml-str  (slurp (io/file tmp-root "Webster1913.xml"))]
      ;; Attack splits into 6 paragraphs: intro + 4 lead words + closing "Thus, ..."
      (is (str/includes? xml-str "<p class=\"syn-para\">To <b class=\"syn-lead\"><i>attack</i></b> is to commence;</p>"))
      (is (str/includes? xml-str "<p class=\"syn-para\">to <b class=\"syn-lead\"><i>assail</i></b> is to strike suddenly;</p>"))
      (is (str/includes? xml-str "<p class=\"syn-para\">to <b class=\"syn-lead\"><i>assault</i></b> is to leap upon;</p>"))
      (is (str/includes? xml-str "<p class=\"syn-para\">to <b class=\"syn-lead\"><i>invade</i></b> is to enter by force.</p>"))
      (is (str/includes? xml-str "<p class=\"syn-para\">Thus, men <i class=\"ex\">attack</i> and <i class=\"ex\">assail</i> in different ways.</p>"))
      ;; Courage extracts leading `See Heroism.` and splits heading + paragraphs
      (is (str/includes? xml-str "<p class=\"syn-see\">See <a class=\"er\" href=\"x-dictionary:d:Heroism\">Heroism</a>.</p>"))
      (is (str/includes? xml-str "<h4 class=\"syn-group\"><span class=\"syn-self\">Courage</span>, <a class=\"syn-link\" href=\"x-dictionary:d:bravery\">bravery</a></h4>"))
      ;; Innuendo splits trailing ` — Innuendo, Insinuation.` into group heading
      (is (str/includes? xml-str "<h4 class=\"syn-group\"><span class=\"syn-self\">Innuendo</span>, <a class=\"syn-link\" href=\"x-dictionary:d:insinuation\">insinuation</a></h4>"))
      ;; Addict does NOT split `; dedicated to God.` inside `; as, ...`
      (is (not (str/includes? xml-str "<b class=\"syn-lead\"><i>dedicated</i></b>"))))))

;;; ============================================================================
;;; Apple Dictionary (.dictionary) Compiler Tests (ported from test_build_apple_dict.py)
;;; ============================================================================

(defn- read-u32-le ^long [^bytes buf ^long off]
  (let [bb (doto (ByteBuffer/wrap buf (int off) 4) (.order ByteOrder/LITTLE_ENDIAN))]
    (bit-and 0xffffffff (long (.getInt bb)))))

(defn- read-i32-le ^long [^bytes buf ^long off]
  (let [bb (doto (ByteBuffer/wrap buf (int off) 4) (.order ByteOrder/LITTLE_ENDIAN))]
    (long (.getInt bb))))

(defn- read-u16-le ^long [^bytes buf ^long off]
  (let [bb (doto (ByteBuffer/wrap buf (int off) 2) (.order ByteOrder/LITTLE_ENDIAN))]
    (bit-and 0xffff (long (.getShort bb)))))

(defn- zlib-decompress ^bytes [^bytes compressed ^long off ^long len]
  (let [inf (Inflater.)
        out (ByteArrayOutputStream.)
        buf (byte-array 4096)]
    (try
      (.setInput inf compressed (int off) (int len))
      (while (not (.finished inf))
        (let [cnt (.inflate inf buf)]
          (when (pos? cnt) (.write out buf 0 cnt))))
      (.toByteArray out)
      (finally (.end inf)))))

(defn- decode-body-at
  "Decompress a single `Body.data` record at relative offset `bid`."
  [^bytes body ^long bid]
  (let [pos       (+ 0x40 bid)
        rec-total (read-u32-le body pos)
        plen      (read-u32-le body (+ pos 4))
        ulen      (read-u32-le body (+ pos 8))
        dec-bytes (zlib-decompress body (+ pos 12) (- plen 4))]
    (assert (= rec-total (+ plen 4)))
    (assert (= (alength dec-bytes) ulen))
    (String. dec-bytes StandardCharsets/UTF_8)))

(defn- decode-key-item
  "Decode one variable-field `KeyText.data` record item `[body-xml flags [kw hw et anchor yomi]]`."
  [^bytes body ^bytes dat ^long ist ^long ilen]
  (let [bid       (read-u32-le dat ist)
        flags     (read-u16-le dat (+ ist 4))
        [end flds] (reduce (fn [[^long q acc] _]
                             (let [flen (read-u16-le dat q)
                                   sval (String. dat (int (+ q 2)) (int flen) StandardCharsets/UTF_16LE)]
                               [(+ q 2 flen) (conj acc sval)]))
                           [(+ ist 6) []]
                           (range 5))]
    (assert (= (- end ist) ilen))
    [(decode-body-at body bid) flags flds]))

(defn- decode-heap-items
  "Decode all items of a `KeyText.data` or `EntryID.data` heap record at `rel-off`."
  [^bytes body ^bytes dat ^long rel-off ref?]
  (let [pos   (+ 0x40 rel-off)
        rtot  (read-u32-le dat pos)
        plen  (read-u32-le dat (+ pos 4))
        pbase (+ pos 8)
        nrec  (read-u32-le dat pbase)]
    (assert (= rtot (+ plen 4)))
    (loop [r 0 p (+ pbase 4) acc []]
      (if (= r nrec)
        (do (assert (= (- p pbase) plen)) acc)
        (let [ilen (read-u16-le dat p)
              ist  (+ p 2)
              item (if ref?
                     (decode-body-at body (read-u32-le dat ist))
                     (decode-key-item body dat ist ilen))]
          (recur (inc r) (+ ist ilen) (conj acc item)))))))

(defn- walk-eirt-trie
  "Traverse an `'eirt'` double-array trie file and decode every leaf record from `dat`."
  [^bytes body ^bytes idx ^bytes dat ref?]
  (let [magic    (String. idx 0x40 4 StandardCharsets/US_ASCII)
        hsz      (read-u32-le idx 0x44)
        flags    (read-u32-le idx 0x48)
        max-st   (read-u32-le idx 0x4C)
        arr-off  (+ 0x40 hsz)
        base-at  #(read-i32-le idx (+ arr-off (* % 8)))
        check-at #(read-i32-le idx (+ arr-off (* % 8) 4))]
    (assert (and (= magic "eirt") (= hsz 16) (= flags 0x00010101)))
    (loop [stack [[1 []]] out {}]
      (if (empty? stack)
        out
        (let [[s path] (peek stack)
              stack'   (pop stack)
              b        (base-at s)]
          (if (<= b 0)
            (recur stack' out)
            (let [out'   (if (and (<= b max-st) (= (check-at b) s))
                           (let [leaf-b (base-at b)
                                 kbytes (byte-array (map unchecked-byte path))
                                 kstr   (String. kbytes StandardCharsets/UTF_16LE)]
                             (assert (neg? leaf-b))
                             (assoc out kstr (decode-heap-items body dat (- leaf-b) ref?)))
                           out)
                  next-s (reduce (fn [st byte-val]
                                   (let [t (+ b byte-val 1)]
                                     (if (and (<= t max-st) (= (check-at t) s))
                                       (conj st [t (conj path byte-val)])
                                       st)))
                                 stack'
                                 (range 256))]
              (recur next-s out'))))))))

(defn- decode-apple-bundle
  "Pure-Clojure decoder for an IDXDictionaryVersion 1 `.dictionary` bundle."
  [bundle-dir]
  (let [contents   (io/file bundle-dir "Contents")
        read-bytes #(Files/readAllBytes (.toPath (io/file contents %)))
        body       (read-bytes "Body.data")]
    {:plist (ad/read-xml-plist (io/file contents "Info.plist"))
     :css   (slurp (io/file contents "DefaultStyle.css") :encoding "UTF-8")
     :keys  (walk-eirt-trie body (read-bytes "KeyText.index") (read-bytes "KeyText.data") false)
     :refs  (walk-eirt-trie body (read-bytes "EntryID.index") (read-bytes "EntryID.data") true)}))

(deftest apple-dict-compiler-test
  (testing "key normalization and supplementary diacritic/ligature expansion"
    (is (= "aard wolf" (ad/normalize-key-text "Aard-wolf")))
    (is (= "aaron's rod" (ad/normalize-key-text "Aaron\u2019s rod")))
    (is (= "abc" (ad/normalize-key-text "-abc-")))
    (is (= "a  b" (ad/normalize-key-text "a--b")))
    (is (= "a b" (ad/normalize-key-text "  A\u00a0B  ")))
    (is (= "file" (ad/normalize-key-text "\ufb01le")))
    (is (= "cafe" (ad/supplementary-key-text "caf\u00e9")))
    (is (= "aesop" (ad/supplementary-key-text "\u00e6sop")))
    (is (= "oedipus" (ad/supplementary-key-text "\u0153dipus")))
    (is (= "strasse" (ad/supplementary-key-text "stra\u00dfe")))
    (is (= "o" (ad/supplementary-key-text "\u00f8"))))

  (testing "empty double-array trie produces valid 64+4096 byte 'eirt' file"
    (let [tmp (.toFile (Files/createTempDirectory "apple-trie-test" (make-array java.nio.file.attribute.FileAttribute 0)))
          f   (io/file tmp "empty.index")
          {:keys [size max-state]} (ad/write-trie! f [])]
      (is (= (+ 64 4096) size))
      (is (= 1 max-state))))

  (testing "synthetic .dictionary bundle round-trip (keys, refs, priority, yomi, anchor, diacritics, CR/same-line streaming, plist)"
    (let [tmp        (.toFile (Files/createTempDirectory "apple-dict-rt" (make-array java.nio.file.attribute.FileAttribute 0)))
          xml-file   (io/file tmp "test.xml")
          css-file   (io/file tmp "test.css")
          plist-file (io/file tmp "test.plist")
          out-dir    (io/file tmp "out")]
      (spit xml-file
            (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\r"
                 "<d:dictionary xmlns=\"http://www.w3.org/1999/xhtml\" xmlns:d=\"http://www.apple.com/DTDs/DictionaryService-1.0.rng\">\r"
                 "<d:entry id=\"front_matter\" d:title=\"Front Matter\"><h1>Test Dict</h1></d:entry>"
                 "<d:entry id=\"e1\" d:title=\"Caf\u00e9\" d:parental-control=\"1\" d:yomi=\"\u304b\u3075\u3047\">\r"
                 "  <d:index d:value=\"Caf\u00e9\" d:priority=\"2\"/>\r"
                 "  <d:index d:value=\"co-operate\" d:title=\"Co-operate\" d:anchor=\"sec1\"/>\r"
                 "  <d:index><d:index_value>\u00c6sop</d:index_value><d:index_title>\u00c6sop</d:index_title></d:index>\r"
                 "  <p>See <a href=\"x-dictionary:r:e2\">second</a> and <a href=\"x-dictionary:r:e3:com.example.test\">third</a>.</p>\r"
                 "</d:entry>"
                 "<d:entry id=\"e2\" d:title=\"Second\"><d:index d:value=\"second\"/><d:index d:value=\"second\"/><p>Body 2</p></d:entry>"
                 "<d:entry id=\"e3\" d:title=\"Third\">\n"
                 "  <d:index d:value=\"Stra\u00dfe\"/>\n"
                 "  <p>Body 3</p>\n"
                 "</d:entry>\n"
                 "</d:dictionary>\n"))
      (spit css-file "body { color: black; }\n")
      (spit plist-file
            (str "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
                 "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">\n"
                 "<plist version=\"1.0\">\n"
                 "<dict>\n"
                 "  <key>CFBundleDevelopmentRegion</key><string>English</string>\n"
                 "  <key>CFBundleIdentifier</key><string>com.example.test</string>\n"
                 "  <key>CFBundleName</key><string>TestDict</string>\n"
                 "  <key>CFBundleShortVersionString</key><string>1.0</string>\n"
                 "  <key>DCSDictionaryFrontMatterReferenceID</key><string>front_matter</string>\n"
                 "</dict>\n"
                 "</plist>\n"))
      (let [res     (ad/compile-dictionary! {:dict-name  "TestDict"
                                             :xml-path   xml-file
                                             :css-path   css-file
                                             :plist-path plist-file
                                             :output-dir out-dir
                                             :quiet?     true})
            decoded (decode-apple-bundle (:bundle-path res))]
        (is (= 1 (get-in decoded [:plist "IDXDictionaryVersion"])))
        (is (= "com.example.test" (get-in decoded [:plist "CFBundleIdentifier"])))
        (is (= "body { color: black; }\n" (:css decoded)))
        (is (= ["aesop" "cafe" "caf\u00e9" "co operate" "second" "strasse" "stra\u00dfe" "\u00e6sop"]
               (vec (sort (keys (:keys decoded))))))
        (is (= ["e2" "e3" "front_matter"]
               (vec (sort (keys (:refs decoded))))))
        ;; priority (2 << 1 = 4) | parental-control (1) = 5 on Café
        (let [[body-e1 flags-cafe flds-cafe] (first (get-in decoded [:keys "caf\u00e9"]))]
          (is (= 5 flags-cafe))
          (is (= ["caf\u00e9" "Caf\u00e9" "" "" "\u304b\u3075\u3047"] flds-cafe))
          (is (not (str/includes? body-e1 "<d:index")))
          (is (str/includes? body-e1 "xmlns:d=\"http://www.apple.com/DTDs/DictionaryService-1.0.rng\"")))
        ;; anchor & entry_title when index title differs from entry title
        (let [[_ flags-coop flds-coop] (first (get-in decoded [:keys "co operate"]))]
          (is (= 1 flags-coop))
          (is (= ["co operate" "Co-operate" "Caf\u00e9" "sec1" "\u304b\u3075\u3047"] flds-coop)))
        ;; deduplication & reference bodies
        (is (= 1 (count (get-in decoded [:keys "second"]))))
        (is (str/includes? (first (get-in decoded [:refs "e2"])) "Body 2"))
        (is (str/includes? (first (get-in decoded [:refs "e3"])) "Body 3"))
        (is (str/includes? (first (get-in decoded [:refs "front_matter"])) "Test Dict"))))))
