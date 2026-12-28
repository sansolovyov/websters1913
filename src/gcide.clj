(ns gcide
  (:require [clojure.data.json :as json]
            [clojure.data.xml :as xml]
            [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File Writer]
           [java.text Normalizer Normalizer$Form]))

(set! *warn-on-reflection* true)

;;; ============================================================================
;;; 1. Entities & Character Escapes (from data/gcide/webfont.txt + pronunc.txt)
;;; ============================================================================

(def ^:private xml-entities
  "Entities that expand to XML tags rather than plain characters."
  {"br"       "<br/>"
   "colbreak" "<colbreak/>"
   "colret"   "<br/>"
   "ait"      "<it>a</it>"
   "ai"       "<it>a</it>" ; single typo for <ait/ in CIDE
   "eit"      "<it>e</it>"
   "iit"      "<it>i</it>"
   "oit"      "<it>o</it>"
   "uit"      "<it>u</it>"
   "and"      "<it>and</it>"
   "or"       "<it>or</it>"
   "?"        "<unknown/>"
   "lt"       "&lt;"
   "gt"       "&gt;"})

(def ^:private char-entities
  "Mapping of GCIDE <name/ entities to Unicode strings."
  {;; Accented Latin vowels & diacritics
   "aacute" "á"  "Aacute" "Á"
   "agrave" "à"  "Agrave" "À"
   "acir"   "â"  "Acir"   "Â"
   "aum"    "ä"  "Aum"    "Ä"
   "aring"  "å"  "Aring"  "Å"
   "atil"   "ã"  "Atil"   "Ã"
   "amac"   "ā"  "Amac"   "Ā"
   "acr"    "ă"  "Acr"    "Ă"
   "adot"   "ȧ"  "dot"    "ȧ" ; <dot/ is a single typo for <adot/
   "add"    "a\u0324"         ; a with double dot below (all, water)
   "asl"    "a\u0304\u030d"   ; a semilong (unstressed long a)
   "ae"     "æ"  "AE"     "Æ"
   "aemac"  "ǣ"

   "eacute" "é"  "Eacute" "É"
   "egrave" "è"  "Egrave" "È"
   "ecir"   "ê"  "Ecir"   "Ê"
   "eum"    "ë"  "Eum"    "Ë"
   "emac"   "ē"  "Emac"   "Ē"
   "ecr"    "ĕ"  "Ecr"    "Ĕ"
   "etil"   "ẽ"  "esl"    "e\u0304\u030d"

   "iacute" "í"  "Iacute" "Í"
   "igrave" "ì"  "Igrave" "Ì"
   "icir"   "î"  "Icir"   "Î"
   "ium"    "ï"  "Ium"    "Ï"
   "imac"   "ī"  "Imac"   "Ī"
   "icr"    "ĭ"  "Icr"    "Ĭ"
   "isl"    "i\u0304\u030d"

   "oacute" "ó"  "Oacute" "Ó"
   "ograve" "ò"  "Ograve" "Ò"
   "ocir"   "ô"  "Ocir"   "Ô"
   "oum"    "ö"  "Oum"    "Ö"
   "omac"   "ō"  "Omac"   "Ō"
   "ocr"    "ŏ"  "Ocr"    "Ŏ"
   "ocar"   "ǒ"
   "osl"    "o\u0304\u030d"
   "oe"     "œ"  "OE"     "Œ"
   "oemac"  "ōē"
   "oomac"  "o\u035eo"        ; double-o with macron across both (food)
   "oocr"   "o\u035do"        ; double-o with breve across both (foot)

   "uacute" "ú"  "Uacute" "Ú"
   "ugrave" "ù"  "Ugrave" "Ù"
   "ucir"   "û"  "Ucir"   "Û"
   "uum"    "ü"  "Uum"    "Ü"
   "umac"   "ū"  "Umac"   "Ū"
   "ucr"    "ŭ"  "Ucr"    "Ŭ"
   "uring"  "ů"
   "usdot"  "ụ"
   "udd"    "ṳ"               ; u with double dot below (rude, abstruse)
   "usl"    "u\u0304\u030d"

   "yum"    "ÿ"
   "ymac"   "ȳ"
   "ycr"    "y\u0306"

   ;; Consonants & Old English / Sanskrit / Arabic / Slavic diacritics
   "cced"   "ç"  "Cced"   "Ç"
   "cacute" "ć"  "ccar"   "č"  "csdot" "c\u0323"
   "dsdot"  "ḍ"
   "edh"    "ð"  "EDH"    "Ð"
   "hsdot"  "ḥ"
   "lsdot"  "ḷ"
   "mdot"   "ṁ"  "msdot"  "ṃ"
   "ntil"   "ñ"  "Ntil"   "Ñ"
   "ncir"   "n\u0302"
   "ndot"   "ṅ"  "nsdot"  "ṇ"  "nsm" "ṉ"
   "rsdot"  "ṛ"
   "th"     "t\u0361h"        ; voiced th ligature (mother)
   "thorn"  "þ"  "THORN"  "Þ"
   "tsdot"  "ṭ"
   "yogh"   "ȝ"
   "zdot"   "ż"  "zsdot"  "ẓ"
   "schwa"  "ə"

   ;; Ligatures
   "filig"  "ﬁ"  "fllig" "ﬂ"  "ffllig" "ﬄ"

   ;; Greek letters
   "alpha"   "α"  "ALPHA"   "Α"
   "beta"    "β"  "BETA"    "Β"
   "gamma"   "γ"  "GAMMA"   "Γ"
   "delta"   "δ"  "DELTA"   "Δ"
   "epsilon" "ε"  "EPSILON" "Ε"
   "zeta"    "ζ"  "ZETA"    "Ζ"
   "eta"     "η"  "ETA"     "Η"
   "theta"   "θ"  "THETA"   "Θ"
   "iota"    "ι"  "IOTA"    "Ι"
   "kappa"   "κ"  "KAPPA"   "Κ"
   "lambda"  "λ"  "LAMBDA"  "Λ"
   "mu"      "μ"  "MU"      "Μ"
   "nu"      "ν"  "NU"      "Ν"
   "xi"      "ξ"  "XI"      "Ξ"
   "omicron" "ο"  "OMICRON" "Ο"
   "pi"      "π"  "PI"      "Π"
   "rho"     "ρ"  "RHO"     "Ρ"
   "sigma"   "σ"  "SIGMA"   "Σ"  "sigmat" "ς"
   "tau"     "τ"  "TAU"     "Τ"
   "upsilon" "υ"  "UPSILON" "Υ"
   "phi"     "φ"  "PHI"     "Φ"
   "chi"     "χ"  "CHI"     "Χ"
   "psi"     "ψ"  "PSI"     "Ψ"
   "omega"   "ω"  "OMEGA"   "Ω"
   "digamma" "ϝ"

   ;; Punctuation, typography, accents
   "ldquo"    "“"  "rdquo"  "”"
   "lsquo"    "‘"  "rsquo"  "’"
   "mdash"    "—"
   "nbsp"     "\u00a0"
   "hand"     "☞"
   "sect"     "§"
   "para"     "¶"
   "dagger"   "†"  "dag"    "†"
   "Dagger"   "‡"  "ddag"   "‡"
   "asterism" "⁂"
   "8star"    "✴"
   "iques"    "¿"
   "prime"    "′"  "min"    "′"
   "bprime"   "″"  "sec"    "″"  "Prime" "″"
   "cre"      "˘"  "breve"  "˘"
   "umlaut"   "¨"
   "asper"    "῾"
   "dele"     "₰"
   "Crev"     "Ↄ"
   "bar"      "│"
   "lbrace2"  "{"  "rbrace2" "}"

   ;; Math, science, music, astrology
   "pound"         "£"
   "deg"           "°"
   "middot"        "•"
   "times"         "×"
   "divide"        "÷"
   "root"          "√"
   "cuberoot"      "∛"
   "integral2l"    "∫"
   "nabla"         "∇"
   "rarr"          "→"
   "2dot"          "2\u0307"
   "3dot"          "3\u0307"
   "ounceap"       "℥"
   "sharp"         "♯"
   "flat"          "♭"
   "natural"       "♮"
   "segno"         "𝄋"
   "pause"         "𝄐"
   "upslur"        "⏜"
   "downslur"      "⏝"
   "astascending"  "☊"
   "astdescending" "☋"
   "Aries"         "♈"
   "Taurus"        "♉"
   "Gemini"        "♊"
   "Cancer"        "♋"
   "Leo"           "♌"
   "Virgo"         "♍"
   "Libra"         "♎"
   "Scorpio"       "♏"
   "Sagittarius"   "♐"
   "Capricorn"     "♑"
   "Aquarius"      "♒"
   "Pisces"        "♓"
   "Sun"           "☉"
   "Mercury"       "☿"
   "Venus"         "♀"
   "Male"          "♂"
   "Mars"          "♂"
   "Jupiter"       "♃"
   "Saturn"        "♄"

   ;; Common vulgar fractions
   "frac12" "½"  "frac13" "⅓"  "frac23" "⅔"
   "frac14" "¼"  "frac34" "¾"
   "frac15" "⅕"  "frac25" "⅖"  "frac35" "⅗"  "frac45" "⅘"
   "frac16" "⅙"  "frac56" "⅚"
   "frac17" "⅐"
   "frac18" "⅛"  "frac38" "⅜"  "frac58" "⅝"  "frac78" "⅞"
   "frac19" "⅑"})

(def ^:private hex-escapes
  "RTF-style \\'xx escapes documented in webfont.txt."
  {"d8" "‖" ; foreign word double vertical bar
   "94" "ö"
   "fa" "·"
   "b6" "″"
   "b7" "′"
   "bd" "“"
   "b8" "”"
   "bf" "‘"
   "d0" "—"
   "f7" "≈"})

(defn resolve-entity
  "Resolve a GCIDE <name/ entity into either an XML fragment or Unicode string.
   Returns nil if unknown."
  [ename]
  (or (get xml-entities ename)
      (get char-entities ename)
      (when-let [[_ num den] (re-matches #"frac(\d+)x(\d+)" ename)]
        (str num "\u2044" den))
      (when-let [[_ num den] (re-matches #"frac(\d)(\d)" ename)]
        (str num "\u2044" den))))

;;; ============================================================================
;;; 2. Greek Polytonic Transliteration (<grk>...</grk>, per webfont.txt)
;;; ============================================================================

(def ^:private grk-lower
  {\a \α, \b \β, \g \γ, \d \δ, \e \ε, \z \ζ, \h \η, \q \θ,
   \i \ι, \k \κ, \l \λ, \m \μ, \n \ν, \x \ξ, \o \ο, \p \π,
   \r \ρ, \s \σ, \t \τ, \y \υ, \u \υ, \f \φ, \w \ω})

(def ^:private grk-upper
  {\A \Α, \B \Β, \G \Γ, \D \Δ, \E \Ε, \Z \Ζ, \H \Η, \Q \Θ,
   \I \Ι, \K \Κ, \L \Λ, \M \Μ, \N \Ν, \X \Ξ, \O \Ο, \P \Π,
   \R \Ρ, \S \Σ, \T \Τ, \Y \Υ, \U \Υ, \F \Φ, \W \Ω})

(def ^:private grk-iota-vowels
  "Only Greek long vowels α, η, ω (and uppercase) can take iota subscript."
  #{\α \η \ω \Α \Η \Ω})

(defn grk->unicode
  "Convert GCIDE <grk> Roman transliteration to NFC polytonic Greek Unicode."
  [^String s]
  (let [n (count s)
        sb (StringBuilder.)]
    (loop [i 0
           pending-breathing nil
           last-base nil]
      (if (>= i n)
        (let [raw (.toString sb)
              with-final-sigma (str/replace raw #"σ(?=$|[^\p{IsGreek}\p{Mn}])" "ς")]
          (Normalizer/normalize with-final-sigma Normalizer$Form/NFC))
        (let [c (.charAt s i)
              c2 (when (< (inc i) n) (.charAt s (inc i)))]
          (cond
            (= c \') (recur (inc i) \u0313 last-base)
            (= c \") (recur (inc i) \u0314 last-base)

            (and (= c \c) (= c2 \h))
            (do (.append sb \χ) (recur (+ i 2) nil \χ))

            (and (= c \C) (or (= c2 \h) (= c2 \H)))
            (do (.append sb \Χ) (recur (+ i 2) nil \Χ))

            (and (= c \p) (= c2 \s))
            (do (.append sb \ψ) (recur (+ i 2) nil \ψ))

            (and (= c \P) (or (= c2 \s) (= c2 \S)))
            (do (.append sb \Ψ) (recur (+ i 2) nil \Ψ))

            (= c \:) (do (.append sb \u0308) (recur (inc i) nil last-base))
            (= c \`) (do (.append sb \u0301) (recur (inc i) nil last-base))
            (= c \~) (do (.append sb \u0300) (recur (inc i) nil last-base))
            (= c \^) (do (.append sb \u0342) (recur (inc i) nil last-base))
            (= c \,)
            (do (if (contains? grk-iota-vowels last-base)
                  (.append sb \u0345)
                  (.append sb \,))
                (recur (inc i) nil nil))

            (contains? grk-lower c)
            (let [g (get grk-lower c)]
              (.append sb g)
              (when pending-breathing (.append sb ^Character pending-breathing))
              (recur (inc i) nil g))

            (contains? grk-upper c)
            (let [g (get grk-upper c)]
              (.append sb g)
              (when pending-breathing (.append sb ^Character pending-breathing))
              (recur (inc i) nil g))

            :else
            (do (when pending-breathing
                  (.append sb (if (= pending-breathing \u0313) \' \")))
                (.append sb c)
                (recur (inc i) nil nil))))))))

;;; ============================================================================
;;; 3. SGML -> Well-Formed XML Normalizer
;;; ============================================================================

(def ^:private known-corpus-fixes
  "Minimal, documented fixes for the ~10 genuine markup typos in GCIDE 0.54."
  [;; CIDE.C: extra '>' in <eit/>nt
   ["<eit/>nt" "<eit/nt"]
   ;; CIDE.G: stray /ex> with no opening tag
   ["full-length/ex>." "full-length."]
   ;; CIDE.L: typo Syn>- instead of Syn. --
   ["<syn>Syn>- " "<syn>Syn. -- "]
   ;; CIDE.P: stray closing comment delimiter
   ["</cs> --><br/" "</cs><br/"]
   ;; CIDE.T: reversed angle bracket in entity t>ae/ra
   ["<ets>t>ae/ra</ets>" "<ets>t<ae/ra</ets>"]
   ;; CIDE.U: stray '>' before Unimpressible
   ["See >Unimpressible." "See Unimpressible."]
   ;; CIDE.S (Stooge, WordNet 3.0): <p><q>...</q></p> nested inside <def>
   ["<def>Act as the stooge; <p><q>\"His\nrole was to stooge for the popular comedian.\"</q></p></def>"
    "<def>Act as the stooge; <q>\"His\nrole was to stooge for the popular comedian.\"</q></def>"]
   ["<def>Act as a stooge, in a compliant or subordinate manner; <p><q>\"He\nstooged for the flamboyant Senator.\"</q></p></def>"
    "<def>Act as a stooge, in a compliant or subordinate manner; <q>\"He\nstooged for the flamboyant Senator.\"</q></def>"]
   ;; CIDE.V (Vantage): <cs> spans across two <p> blocks
   ["<rj><au>Bacon.</au></rj><br/\n[<source>1913 Webster</source>]</p>\n\n<p><q>It is these things"
    "<rj><au>Bacon.</au></rj></cs><br/\n[<source>1913 Webster</source>]</p>\n\n<p><cs><q>It is these things"]
   ;; CIDE.V (Vegetable kingdom): <cs> spans across two <p> blocks
   ["arrangements of the principal subdivisions.</cd><br/\n[<source>1913 Webster</source>]</p>"
    "arrangements of the principal subdivisions.</cd></cs><br/\n[<source>1913 Webster</source>]</p>"]
   ["fungi parasitic on included algae.} </cs>"
    "fungi parasitic on included algae.}"]
   ;; CIDE.V (Vegetable kingdom): <note> spans across two <p> blocks
   ["stoneworts are altogether\nuncertain.<br/\n[<source>1913 Webster</source>]</p>\n\n<p> For definitions, see these names in the Vocabulary.</note>"
    "stoneworts are altogether\nuncertain.</note><br/\n[<source>1913 Webster</source>]</p>\n\n<p><note>For definitions, see these names in the Vocabulary.</note>"]])

(defn apply-known-fixes [s]
  (reduce (fn [acc [from to]] (str/replace acc from to)) s known-corpus-fixes))

(defn normalize-to-xml
  "Convert a raw GCIDE file string (decoded as ISO-8859-1) into well-formed XML
   wrapped in <cide>...</cide>. Optionally tracks unknown entities in `unknown-atom`."
  ([raw] (normalize-to-xml raw nil))
  ([raw unknown-atom]
   (let [s (-> raw
               (str/replace "\r\n" "\n")
               apply-known-fixes
               ;; Convert page marker comments <-- p. 123 ... --> into <page n="123"/>
               (str/replace #"<--\s*p\.\s*(\d+)[^-]*-->" "<page n=\"$1\"/>")
               ;; Strip standard XML comments and GCIDE <-- ... --> comments
               (str/replace #"(?s)<!--.*?-->" "")
               (str/replace #"(?s)<--.*?-->" "")
               ;; Escape raw & first (before resolving entities that may emit &lt;/&gt;)
               (str/replace #"&" "&amp;")
               ;; Escape chemical/math arrows like (1->4) and -->
               (str/replace #"-->" "--&gt;")
               (str/replace #"->" "-&gt;")
               ;; Resolve RTF hex escapes \'xx
               (str/replace #"\\'([0-9a-fA-F]{2})"
                            (fn [[orig hex]]
                              (get hex-escapes (str/lower-case hex) orig)))
               ;; Resolve all GCIDE <entity/ forms
               (str/replace #"<([a-zA-Z0-9_?.-]+)/"
                            (fn [[orig ename]]
                              (if-let [v (resolve-entity ename)]
                                v
                                (do
                                  (when unknown-atom
                                    (swap! unknown-atom update ename (fnil inc 0)))
                                  orig)))))]
     (str "<cide>\n" s "\n</cide>"))))

;;; ============================================================================
;;; 4. Typography Normalization & Clean Hiccup IR
;;; ============================================================================

(defn- normalize-ws [^String s]
  (str/replace s #"\s+" " "))

(defn format-stress
  "Convert GCIDE's ASCII syllabification/stress marks in <hw>/<pr>/<wf> to Unicode:
   * -> · (syllable dot), \" -> ′ (primary stress), ` -> ″ (secondary stress)."
  [^String s]
  (-> s
      (str/replace "*" "·")
      (str/replace "\"" "′")
      (str/replace "`" "″")))

(defn- normalize-prose-text [^String s]
  (-> (normalize-ws s)
      ;; Convert ASCII double-hyphen '--' (when not part of '---' or '-->') to em-dash '—'
      (str/replace #"(?<![-])--(?![->])" "—")))

(defn- element? [x]
  (instance? clojure.data.xml.node.Element x))

(defn node-tag
  "Return the string tag name of a Hiccup AST vector node, or nil."
  [n]
  (when (vector? n) (first n)))

(defn node-attrs
  "Return the optional attribute map of a Hiccup AST vector node, or nil."
  [n]
  (when (and (vector? n) (map? (second n))) (second n)))

(defn node-children
  "Return the child sequence of a Hiccup AST vector node."
  [n]
  (if (map? (second n)) (nnext n) (rest n)))

(defn non-blank-hiccup?
  "True if a Hiccup tree contains at least one non-blank string or element."
  [x]
  (cond
    (nil? x)        false
    (string? x)     (not (str/blank? x))
    (sequential? x) (boolean (some non-blank-hiccup? x))
    :else           true))

(defn update-edge-strings
  "Apply `left-fn` to the first element (if a string) and `right-fn` to the last element
   (if a string) of `nodes`. When `drop-empty?` is true, drop edge strings that become empty."
  ([nodes left-fn right-fn]
   (update-edge-strings nodes left-fn right-fn false))
  ([nodes left-fn right-fn drop-empty?]
   (let [v (vec nodes)
         v (if (and left-fn (seq v) (string? (first v)))
             (let [s (left-fn (first v))]
               (if (and drop-empty? (empty? s)) (subvec v 1) (assoc v 0 s)))
             v)
         v (if (and right-fn (seq v) (string? (peek v)))
             (let [s (right-fn (peek v))]
               (if (and drop-empty? (empty? s)) (pop v) (assoc v (dec (count v)) s)))
             v)]
     v)))

(defn trim-edge-strings
  "Trim leading whitespace on the first string node and trailing whitespace on the last."
  [nodes]
  (update-edge-strings nodes str/triml str/trimr true))

(defn- merge-adjacent-strings
  "Merge consecutive strings and collapse consecutive [\"unknown\"] placeholders into one."
  [nodes]
  (reduce (fn [acc n]
            (cond
              (nil? n) acc
              (= n "") acc
              (and (string? n) (string? (peek acc)))
              (assoc acc (dec (count acc)) (str (peek acc) n))
              (and (= n ["unknown"]) (= (peek acc) ["unknown"]))
              acc
              :else (conj acc n)))
          []
          nodes))

(defn node->text
  "Flatten a Hiccup node (string or vector) into clean plain text.
   Skips placeholder pronunciations ([\"pr\" {:missing true} ...]) and <page> markers."
  [node]
  (let [sb (StringBuilder.)]
    (letfn [(walk [x]
              (cond
                (string? x) (.append sb x)
                (vector? x)
                (let [[tag & more] x
                      attrs (when (map? (first more)) (first more))
                      children (if attrs (rest more) more)]
                  (cond
                    (= tag "page") nil
                    (and (= tag "pr") (:missing attrs)) nil
                    (= tag "br") (.append sb "\n")
                    (= tag "unknown") (.append sb "?")
                    :else (doseq [ch children] (walk ch))))))]
      (walk node))
    (-> (.toString sb)
        (str/replace #"[ \t]+\n" "\n")
        (str/replace #"\n[ \t]+" "\n")
        (str/replace #" {2,}" " ")
        (str/replace #" ([,;:.])" "$1")
        str/trim)))

(defn placeholder-pr?
  "True when a <pr> node contains no actual phonetic letters — only placeholders like
   (?), (<?/), (?; 277), (? or ?)."
  [pr-node]
  (let [txt (node->text pr-node)
        stripped (-> txt
                     (str/replace #"\bor\b" "")
                     (str/replace #"[\(\)\[\]\?;,\d\s·′″-]" ""))]
    (empty? stripped)))

(defn xml->node
  "Convert a clojure.data.xml Element or String into compact JSON-friendly Hiccup:
   - Converts <grk> text to polytonic Greek Unicode.
   - Formats syllable/stress marks inside <hw>, <pr>, <wf>.
   - Converts ASCII '--' to em-dash '—' in prose.
   - Tags placeholder <pr> nodes with {:missing true}."
  ([node] (xml->node node nil))
  ([node ctx]
   (cond
     (string? node)
     (case ctx
       :grk    (grk->unicode (normalize-ws node))
       :stress (format-stress (normalize-ws node))
       (normalize-prose-text node))

     (element? node)
     (let [tag (name (:tag node))
           attrs (:attrs node)
           child-ctx (cond
                       (= tag "grk") :grk
                       (#{"hw" "pr" "wf"} tag) :stress
                       :else ctx)
           children (->> (:content node)
                         (map #(xml->node % child-ctx))
                         merge-adjacent-strings)
           node-vec (cond
                      (and (empty? attrs) (empty? children)) [tag]
                      (empty? attrs)                         (into [tag] children)
                      :else                                  (into [tag attrs] children))]
       (if (and (= tag "pr") (placeholder-pr? node-vec))
         (if (map? (second node-vec))
           (assoc-in node-vec [1 :missing] true)
           (into ["pr" {:missing true}] (subvec node-vec 1)))
         node-vec))

     :else nil)))

(defn find-tags
  "Find all descendant Hiccup nodes whose tag is in `tag-set` (pre-order, does not recurse into matches)."
  [node tag-set]
  (cond
    (not (vector? node)) []
    (contains? tag-set (first node)) [node]
    :else
    (let [[_ & more] node
          children (if (map? (first more)) (rest more) more)]
      (into [] (mapcat #(find-tags % tag-set)) children))))

(defn find-header-tags
  "Find header-level tags (direct children of <p> or inside <mhw>), skipping
   sub-sections like <plu>, <vmorph>, <ety>, <def>, <note>, <q>, <cs>, <syn>."
  [p-node tag-set]
  (letfn [(walk [node]
            (cond
              (not (vector? node)) []
              (contains? tag-set (first node)) [node]
              (contains? #{"p" "mhw"} (first node))
              (let [[_ & more] node
                    children (if (map? (first more)) (rest more) more)]
                (into [] (mapcat walk) children))
              :else []))]
    (walk p-node)))

(defn- strip-outer-parens [^String s]
  (if (and (str/starts-with? s "(") (str/ends-with? s ")"))
    (subs s 1 (dec (count s)))
    s))

(defn- clean-body
  "Clean a paragraph's Hiccup children for presentation/export:
   - Strip leading <ent>...</ent> + <br/> + whitespace header boilerplate.
   - Strip trailing '[<source>...</source>]' boilerplate.
   - Strip internal <page> markers (already extracted into :page).
   - Trim leading/trailing whitespace and collapse redundant spaces after <br/>."
  [children]
  (let [;; Remove <page> nodes anywhere in direct children
        no-page (remove #(and (vector? %) (= "page" (first %))) children)
        ;; Drop leading <ent>, <br>, and whitespace
        drop-head (fn [xs]
                    (loop [xs (seq xs)]
                      (let [h (first xs)]
                        (cond
                          (nil? h) []
                          (and (string? h) (str/blank? h)) (recur (next xs))
                          (and (vector? h) (#{"ent" "br"} (first h))) (recur (next xs))
                          :else (vec xs)))))
        ;; Drop trailing whitespace, "]", ["source" ...], "[", ["br"]
        drop-tail (fn [v]
                    (loop [v v]
                      (let [last-el (peek v)]
                        (cond
                          (empty? v) v
                          (and (string? last-el) (re-matches #"[\s\[\]]*" last-el))
                          (recur (pop v))
                          (and (vector? last-el) (#{"source" "br"} (first last-el)))
                          (recur (pop v))
                          :else v))))
        v (-> (drop-head no-page)
              drop-tail)
        ;; Trim trailing " [" on last string if source bracket was attached
        v (if (and (seq v) (string? (peek v)))
            (let [s (str/replace (peek v) #"\s*\[\s*$" "")]
              (if (str/blank? s) (pop v) (assoc v (dec (count v)) (str/trimr s))))
            v)
        ;; Trim leading spaces on first string
        v (if (and (seq v) (string? (first v)))
            (let [s (str/triml (first v))]
              (if (empty? s) (subvec v 1) (assoc v 0 s)))
            v)
        ;; Clean leading space immediately after ["br"]
        v (reduce (fn [acc x]
                    (if (and (string? x) (= ["br"] (peek acc)))
                      (let [s (str/triml x)]
                        (if (empty? s) acc (conj acc s)))
                      (conj acc x)))
                  []
                  v)]
    (merge-adjacent-strings v)))

(defn- letter-header-paragraph?
  "True for standalone letter section dividers like <p><centered><point26>A.</point26></centered></p>."
  [p-node]
  (and (seq (find-tags p-node #{"centered"}))
       (boolean (re-matches #"[A-Z]\." (node->text p-node)))))

(defn- parse-paragraph
  "Extract clean metadata and non-redundant Hiccup body from a <p> node."
  [p-node current-page]
  (let [children (subvec p-node 1)
        ents     (mapv node->text (find-header-tags p-node #{"ent"}))
        hws      (mapv node->text (find-header-tags p-node #{"hw"}))
        prs      (->> (find-header-tags p-node #{"pr"})
                      (remove #(get-in % [1 :missing]))
                      (mapv (comp strip-outer-parens node->text)))
        pos      (mapv node->text (find-header-tags p-node #{"pos"}))
        sources  (mapv (comp #(str/replace % #"\s+" " ") node->text)
                       (find-tags p-node #{"source"}))
        sn       (some-> (first (find-tags p-node #{"sn"})) node->text)
        flds     (mapv node->text (find-tags p-node #{"fld"}))
        marks    (mapv node->text (find-tags p-node #{"mark"}))
        ers      (vec (distinct (map node->text (find-tags p-node #{"er"}))))
        body     (clean-body children)
        text     (node->text (into ["p"] body))
        kind     (cond
                   (or (seq ents) (seq hws))           "head"
                   (seq (find-tags p-node #{"def"}))   "sense"
                   (seq (find-tags p-node #{"syn"}))   "synonym"
                   (seq (find-tags p-node #{"cs"}))    "collocation"
                   (seq (find-tags p-node #{"wf"}))    "wordform"
                   (seq (find-tags p-node #{"note"}))  "note"
                   (seq (find-tags p-node #{"q"}))     "quote"
                   :else                               "other")]
    {;; Entry-level header info (lifted out by parse-file-entries, not duplicated in paragraph)
     :_entries        ents
     :_headwords      hws
     :_pronunciations prs
     :_pos            pos
     :_crossrefs      ers
     ;; Clean paragraph record stored in JSONL
     :paragraph
     (cond-> {:kind    kind
              :sources sources
              :body    body
              :text    text}
       current-page (assoc :page current-page)
       sn           (assoc :sense_num sn)
       (seq flds)   (assoc :domains flds)
       (seq marks)  (assoc :marks marks))}))

;;; ============================================================================
;;; 5. Entry Grouping & Full Corpus Export to JSONL
;;; ============================================================================

(defn- flush-entry
  [{:keys [seq-num entries current] :as st} letter]
  (if-let [{:keys [entry crossrefs]} current]
    (if (some #(seq (:body %)) (:paragraphs entry))
      (let [n           (inc (long seq-num))
            all-sources (->> (:paragraphs entry) (mapcat :sources) distinct vec)
            all-ers     (vec (distinct crossrefs))
            final-entry (cond-> (assoc entry
                                       :id (format "%s-%06d" letter n)
                                       :sources all-sources)
                          (seq all-ers) (assoc :crossrefs all-ers))]
        (assoc st :seq-num n :entries (conj entries final-entry) :current nil))
      (assoc st :current nil))
    st))

(defn parse-file-entries
  "Parse a single GCIDE letter file (e.g. data/gcide/CIDE.A) into a vector of
   clean entry maps ready for JSONL serialization."
  ([file] (parse-file-entries file nil))
  ([file unknown-atom]
   (let [letter (str/replace (.getName (io/file file)) #"^CIDE\." "")
         root   (-> (slurp file :encoding "ISO-8859-1")
                    (normalize-to-xml unknown-atom)
                    xml/parse-str)
         final  (reduce
                  (fn [st el]
                    (case (name (:tag el))
                      "page"
                      (assoc st :page (parse-long (get-in el [:attrs :n])))

                      "p"
                      (let [p-hiccup (xml->node el)
                            page'    (if-let [last-pg (last (find-tags p-hiccup #{"page"}))]
                                       (parse-long (get-in last-pg [1 :n]))
                                       (:page st))
                            st'      (assoc st :page page')]
                        (if (letter-header-paragraph? p-hiccup)
                          st'
                          (let [{:keys [_entries _headwords _pronunciations _pos _crossrefs paragraph]}
                                (parse-paragraph p-hiccup page')]
                            (cond
                              ;; Pure page-marker / empty paragraph with no entry header
                              (and (empty? _entries) (empty? _headwords) (empty? (:body paragraph)))
                              st'

                              ;; New entry starts whenever <ent> or <hw> is present
                              (or (seq _entries) (seq _headwords))
                              (let [ents (if (seq _entries)
                                           _entries
                                           (mapv #(-> % (str/replace #"[·′″‖]" "") str/trim)
                                                 _headwords))]
                                (-> (flush-entry st' letter)
                                    (assoc :current
                                           {:entry     (cond-> {:letter     letter
                                                                :entries    ents
                                                                :headwords  _headwords
                                                                :paragraphs [paragraph]}
                                                         (:page paragraph)     (assoc :page (:page paragraph))
                                                         (seq _pronunciations) (assoc :pronunciations _pronunciations)
                                                         (seq _pos)            (assoc :pos _pos))
                                            :crossrefs _crossrefs})))

                              ;; Continuation paragraph belonging to current entry
                              (:current st')
                              (-> st'
                                  (update-in [:current :entry :paragraphs] conj paragraph)
                                  (update-in [:current :crossrefs] into _crossrefs))

                              ;; Front-matter before first entry (e.g. Locke epigraph) -> skip
                              :else st'))))

                      st))
                  {:page nil :seq-num 0 :entries [] :current nil}
                  (filter element? (:content root)))]
     (:entries (flush-entry final letter)))))

(defn cide-files
  ([] (cide-files "data/gcide"))
  ([dir]
   (->> (file-seq (io/file dir))
        (filter #(re-matches #"CIDE\.[A-Z]" (.getName ^File %)))
        (sort-by #(.getName ^File %))
        vec)))

(defn export-jsonl!
  "Parse all 26 GCIDE files and write one JSON object per entry to `out-path`.
   Returns summary stats."
  ([out-path] (export-jsonl! "data/gcide" out-path))
  ([gcide-dir out-path]
   (let [t0           (System/nanoTime)
         unknown-ents (atom {})
         files        (cide-files gcide-dir)]
     (io/make-parents (io/file out-path))
     (let [{:keys [entries paragraphs sources-freq]}
           (with-open [^Writer w (io/writer out-path :encoding "UTF-8")]
             (reduce
               (fn [acc f]
                 (reduce
                   (fn [{:keys [^long entries ^long paragraphs sources-freq]} e]
                     (.write w ^String (json/write-str e))
                     (.write w "\n")
                     {:entries      (inc entries)
                      :paragraphs   (+ paragraphs (count (:paragraphs e)))
                      :sources-freq (reduce (fn [m s] (update m s (fnil inc 0)))
                                            sources-freq
                                            (:sources e))})
                   acc
                   (parse-file-entries f unknown-ents)))
               {:entries 0 :paragraphs 0 :sources-freq {}}
               files))]
       {:files        (count files)
        :entries      entries
        :paragraphs   paragraphs
        :unknown-ents @unknown-ents
        :top-sources  (vec (take 10 (sort-by (comp - val) sources-freq)))
        :out-path     out-path
        :elapsed-sec  (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0)}))))
