(ns export
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [gcide :as g]
            [scan-patch :as sp])
  (:import [java.io BufferedOutputStream DataOutputStream FileInputStream FileOutputStream InputStreamReader]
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
    (loop [xs (seq entries)
           prev-key nil
           prev-prs nil]
      (if-not xs
        (persistent! out)
        (let [e    (first xs)
              k    (some-> (first (:entries e)) str/lower-case str/trim)
              prs  (:pronunciations e)
              e'   (if (and (empty? prs) (= k prev-key) (seq prev-prs))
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
    :or   {gcide-jsonl "out/gcide.jsonl"
           patches-jsonl (default-patches-path)
           only-1913? true
           inherit-pr? true}}]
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
  {:entries (count entries)
   :with-pr (count (filter #(seq (:pronunciations %)) entries))
   :inherited-pr (count (filter :pr_inherited entries))
   :out-path out-path})

;;; ============================================================================
;;; 2. Clean Semantic XHTML / HTML Renderer (shared by Apple Dict & StarDict)
;;; ============================================================================

(defn escape-xml
  [^String s]
  (-> s
      ;; Strip XML 1.0 illegal control characters (0x00-0x08, 0x0B, 0x0C, 0x0E-0x1F)
      (str/replace #"[\u0000-\u0008\u000B\u000C\u000E-\u001F]" "")
      (str/replace "&" "&amp;")
      (str/replace "<" "&lt;")
      (str/replace ">" "&gt;")
      (str/replace "\"" "&quot;")))

(defn- clean-rendered-html
  "Remove ugly spaces before punctuation left behind when missing <pr> nodes are skipped,
   and protect whitespace-only text nodes between adjacent inline tags from Apple Dictionary's
   libxml2 XML_PARSE_NOBLANKS stripping."
  [^String s]
  (-> s
      (str/replace #" +([,;:.])" "$1")
      (str/replace #" {2,}" " ")
      str/trim
      ;; Preserve single space between adjacent inline closing & opening tags so
      ;; DictionaryServices (libxml2 XML_PARSE_NOBLANKS) never drops it.
      (str/replace #"(</(?:span|i|b|a|cite|sup|sub)>) (<(?:span|i|b|a|cite|sup|sub)\b)" "$1&#160;$2")))

(def ^:private pos-expansions
  {"n."              "noun"
   "a."              "adjective"
   "v. t."           "verb · transitive"
   "v. i."           "verb · intransitive"
   "v. t. & i."      "verb · transitive & intransitive"
   "v. i. & t."      "verb · intransitive & transitive"
   "adv."            "adverb"
   "n. pl."          "noun · plural"
   "prop. n."        "proper noun"
   "prop. n. pl."    "proper noun · plural"
   "prop. a."        "proper adjective"
   "a. & n."         "adjective & noun"
   "n. & a."         "noun & adjective"
   "n. & v."         "noun & verb"
   "v. & n."         "verb & noun"
   "interj."         "interjection"
   "prep."           "preposition"
   "conj."           "conjunction"
   "pron."           "pronoun"
   "p. p."           "past participle"
   "p. a."           "participial adjective"
   "p. p. & a."      "past participle & adjective"
   "p. pr."          "present participle"
   "p. pr. & vb. n." "present participle & verbal noun"
   "imp."            "past"
   "imp. & p. p."    "past & past participle"
   "a. & adv."       "adjective & adverb"
   "adv. & a."       "adverb & adjective"
   "n. sing. & pl."  "noun · singular & plural"
   "pref."           "prefix"
   "suf."            "suffix"})

(def ^:private infl-pos-expansions
  {"imp. & p. p."           "past, past participle"
   "imp. p. p."             "past, past participle"
   "p. pr. & vb. n."        "present participle, verbal noun"
   "p. pr & vb. n."         "present participle, verbal noun"
   "p pr. & vb. n."         "present participle, verbal noun"
   "p. pr. & vb. n"         "present participle, verbal noun"
   "p. pr. vb. n."          "present participle, verbal noun"
   "p. pr. & vvb. n."       "present participle, verbal noun"
   "p. pr. & vb n."         "present participle, verbal noun"
   "p, pr. & vb. n."        "present participle, verbal noun"
   "imp."                   "past"
   "p. p."                  "past participle"
   "p. pr."                 "present participle"
   "vb. n."                 "verbal noun"
   "p. p. & vb. n."         "past participle, verbal noun"
   "p. p. & p. a."          "past participle, participial adjective"
   "imp. & p. pr."          "past, present participle"
   "obs. p. p."             "obsolete past participle"
   "imp. & obs. p. p."      "past, obsolete past participle"
   "Obs. imp."              "obsolete past"
   "Archaic imp."           "archaic past"
   "Archaic imp. & p. p."   "archaic past, past participle"
   "pres. sing."            "present singular"
   "3d pers. sing. pres."   "3rd person singular present"
   "pl."                    "plural"
   "E. pl."                 "English plural"
   "L. pl."                 "Latin plural"
   "F. pl."                 "French plural"
   "Gr. pl."                "Greek plural"
   "It. pl."                "Italian plural"
   "G. pl."                 "German plural"
   "Heb. pl."               "Hebrew plural"
   "Sp. pl."                "Spanish plural"
   "Ar. pl."                "Arabic plural"
   "NL. pl."                "New Latin plural"})

(def ^:private author-expansions
  {"Shak."       "Shakespeare"
   "Beau. & Fl." "Beaumont & Fletcher"
   "B. Jonson."  "Ben Jonson"
   "Sir W. Scott." "Sir Walter Scott"
   "Sir T. Browne." "Sir Thomas Browne"
   "Jer. Taylor." "Jeremy Taylor"
   "Bp. Hall."   "Bishop Hall"})

(defn- format-pos
  [s]
  (let [t (str/trim (or s ""))]
    (get pos-expansions t t)))

(defn- format-infl-pos
  [s]
  (let [t (str/trim (or s ""))]
    (get infl-pos-expansions t t)))

(def ^:private fld-phrase-expansions
  "Multi-word phrase expansions applied inside `<fld>` before single-token expansion."
  [["Physiol. Chem." "Physiological Chemistry"]
   ["R. C. Ch."      "Roman Catholic Church"]
   ["R.C.Ch."        "Roman Catholic Church"]
   ["Ch. of Eng."    "Church of England"]
   ["Angl. Ch."      "Anglican Church"]
   ["O. Eng. Law"    "Old English Law"]
   ["O.Eng.Law"      "Old English Law"]
   ["O.Eng. Law"     "Old English Law"]
   ["Old Eng. Law"   "Old English Law"]
   ["Prot. Epis. Ch." "Protestant Episcopal Church"]
   ["Greek Ch."      "Greek Church"]
   ["Eng. Univ."     "English Universities"]
   ["Eng. Eccl. Law" "English Ecclesiastical Law"]
   ["Eng. Law"       "English Law"]
   ["Eccl. Law"      "Ecclesiastical Law"]
   ["Eccl. Hist."    "Ecclesiastical History"]
   ["Ch. Hist."      "Church History"]
   ["Rom. Antiq."    "Roman Antiquities"]
   ["Gr. Antiq."     "Greek Antiquities"]
   ["Mil. Antiq."    "Military Antiquities"]
   ["Jewish Antiq."  "Jewish Antiquities"]
   ["Class. Myth."   "Classical Mythology"]
   ["Gr. Myth."      "Greek Mythology"]
   ["Rom. Myth."     "Roman Mythology"]
   ["Scand. Myth."   "Scandinavian Mythology"]
   ["Hind. Myth."    "Hindu Mythology"]
   ["Nat. Hist."     "Natural History"]
   ["Phys. Geog."    "Physical Geography"]
   ["Polit. Econ."   "Political Economy"]
   ["Pol. Econ."     "Political Economy"]
   ["Dom. Econ."     "Domestic Economy"]
   ["Anal. Geom."    "Analytical Geometry"]
   ["Con. Sect."     "Conic Sections"]
   ["Mar. Law"       "Maritime Law"]
   ["Feud. Law"      "Feudal Law"]
   ["Rom. Law"       "Roman Law"]
   ["Internat. Law"  "International Law"]
   ["Crim. Law"      "Criminal Law"]
   ["Org. Chem."     "Organic Chemistry"]
   ["Old Chem."      "Old Chemistry"]
   ["Eng. Hist."     "English History"]
   ["Amer. Hist."    "American History"]
   ["Jewish Hist."   "Jewish History"]
   ["Anc. Arch."     "Ancient Architecture"]
   ["Anc. Armor"     "Ancient Armor"]
   ["Anc. Mus."      "Ancient Music"]
   ["Gr. Gram."      "Greek Grammar"]
   ["Hydraul. Engin." "Hydraulic Engineering"]
   ["Iron Manuf."    "Iron Manufacturing"]
   ["Plant Physiol." "Plant Physiology"]
   ["Eng. Universities" "English Universities"]
   ["Phys. Sci."     "Physical Science"]
   ["Etch. & Eng."   "Etching & Engraving"]
   ["U. S."          "United States"]
   ["U.S."           "United States"]])

(def ^:private fld-token-expansions
  "Single-token abbreviation expansions inside `<fld>` (from 1913 Webster's `abbrevn.lst`)."
  {"Zool."       "Zoology"
   "Zoöl."       "Zoology"
   "Zool"        "Zoology"
   "Bot."        "Botany"
   "bot."        "Botany"
   "Chem."       "Chemistry"
   "Med."        "Medicine"
   "Anat."       "Anatomy"
   "Naut."       "Nautical"
   "Min."        "Mineralogy"
   "Biol."       "Biology"
   "Mus."        "Music"
   "Arch."       "Architecture"
   "Physiol."    "Physiology"
   "Mil."        "Military"
   "Her."        "Heraldry"
   "Geol."       "Geology"
   "Astron."     "Astronomy"
   "Math."       "Mathematics"
   "Geom."       "Geometry"
   "Mach."       "Machinery"
   "Paleon."     "Paleontology"
   "Eccl."       "Ecclesiastical"
   "Gram."       "Grammar"
   "Elec."       "Electricity"
   "Elect."      "Electricity"
   "Surg."       "Surgery"
   "Mech."       "Mechanics"
   "Print."      "Printing"
   "Ethnol."     "Ethnology"
   "Rhet."       "Rhetoric"
   "Fort."       "Fortification"
   "Com."        "Commerce"
   "Far."        "Farriery"
   "Crystallog." "Crystallography"
   "Theol."      "Theology"
   "Metal."      "Metallurgy"
   "Metaph."     "Metaphysics"
   "Photog."     "Photography"
   "Photom."     "Photometry"
   "Opt."        "Optics"
   "Carp."       "Carpentry"
   "Pros."       "Prosody"
   "Paint."      "Painting"
   "Phon."       "Phonetics"
   "Gun."        "Gunnery"
   "Agric."      "Agriculture"
   "Astrol."     "Astrology"
   "Engin."      "Engineering"
   "Meteor."     "Meteorology"
   "Meteorol."   "Meteorology"
   "Philos."     "Philosophy"
   "Script."     "Scripture"
   "Man."        "Manège"
   "Alg."        "Algebra"
   "Myth."       "Mythology"
   "Antiq."      "Antiquities"
   "Pharm."      "Pharmacy"
   "Hort."       "Horticulture"
   "Geog."       "Geography"
   "Arith."      "Arithmetic"
   "Philol."     "Philology"
   "Surv."       "Surveying"
   "Phren."      "Phrenology"
   "Anthropol."  "Anthropology"
   "Nav."        "Naval"
   "Navig."      "Navigation"
   "Teleg."      "Telegraphy"
   "Numis."      "Numismatics"
   "Chron."      "Chronology"
   "Manuf."      "Manufacturing"
   "Acous."      "Acoustics"
   "Bank."       "Banking"
   "Bib."        "Biblical"
   "Bibliog."    "Bibliography"
   "Dyn."        "Dynamics"
   "Galv."       "Galvanism"
   "Geneal."     "Genealogy"
   "Hist."       "History"
   "Horol."      "Horology"
   "Hydraul."    "Hydraulics"
   "Hydros."     "Hydrostatics"
   "Join."       "Joinery"
   "Lit."        "Literature"
   "Micros."     "Microscopy"
   "Ornith."     "Ornithology"
   "Pathol."     "Pathology"
   "Persp."      "Perspective"
   "Phys."       "Physics"
   "Poet."       "Poetry"
   "Sculp."      "Sculpture"
   "Stat."       "Statuary"
   "Trig."       "Trigonometry"
   "Typog."      "Typography"
   "Veter."      "Veterinary"
   "Anc."        "Ancient"
   "Eng."        "English"
   "Rom."        "Roman"
   "Gr."         "Greek"
   "Fr."         "French"
   "Ger."        "German"
   "Amer."       "American"
   "Am."         "American"
   "Scot."       "Scottish"
   "Scand."      "Scandinavian"
   "Hind."       "Hindu"
   "Moham."      "Mohammedan"
   "Civ."        "Civil"
   "Feud."       "Feudal"
   "Mar."        "Maritime"
   "Org."        "Organic"
   "Inorg."      "Inorganic"
   "Class."      "Classical"
   "Archæol."    "Archaeology"
   "Archaeol."   "Archaeology"
   "Alchem."     "Alchemy"
   "Psychol."    "Psychology"
   "Theat."      "Theater"
   "Bacteriol."  "Bacteriology"
   "Crystalloq." "Crystallography"
   "Eccles."     "Ecclesiastical"
   "Lat."        "Latin"
   "L."          "Latin"
   "Ch."         "Church"
   "Univ."       "University"
   "Pron."       "Pronunciation"
   "Logic."      "Logic"
   "Law."        "Law"
   "Mining."     "Mining"
   "Physics."    "Physics"})

(def ^:private mark-phrase-expansions
  [["Prov. Eng."  "Provincial English"]
   ["prov. Eng."  "Provincial English"]
   ["Prev. Eng."  "Provincial English"]
   ["O. Eng."     "Old English"]
   ["N. of Eng."  "North of England"]
   ["N. Eng."     "New England"]
   ["Sp. Amer."   "Spanish American"]
   ["S. Africa"   "South Africa"]
   ["U. S."       "United States"]
   ["U.S."        "United States"]])

(def ^:private mark-token-expansions
  {"Obs."     "Obsolete"
   "obs."     "Obsolete"
   "Obsoles." "Obsolescent"
   "obsoles." "Obsolescent"
   "R."       "Rare"
   "Colloq."  "Colloquial"
   "colloq."  "Colloquial"
   "Collog."  "Colloquial"
   "Coll."    "Colloquial"
   "coll."    "Colloquial"
   "Scot."    "Scottish"
   "Eng."     "English"
   "Brit."    "British"
   "Prov."    "Provincial"
   "prov."    "Provincial"
   "Dial."    "Dialectal"
   "dial."    "Dialectal"
   "Poet."    "Poetic"
   "poet."    "Poetic"
   "Poetic."  "Poetic"
   "Slang."   "Slang"
   "Low."     "Low"
   "Arch."    "Archaic"
   "Abbrev."  "Abbreviated"
   "Fig."     "Figurative"
   "fig."     "Figurative"
   "Archaic." "Archaic"
   "archaic"  "Archaic"
   "obsolescent" "Obsolescent"
   "Disus."   "Disused"
   "Burl."    "Burlesque"
   "Amer."    "American"
   "Am."      "American"
   "Ir."      "Irish"
   "Sp."      "Spanish"})

(defn- expand-abbrevs
  [^String s phrases token-map]
  (let [s1 (reduce (fn [acc [k v]]
                     (str/replace acc
                                  (re-pattern (str "(?<![A-Za-z])" (java.util.regex.Pattern/quote k) "(?![A-Za-z])"))
                                  v))
                   s
                   phrases)
        s2 (str/replace s1
                        #"[A-Za-zÖöëïüäæÆ]+\.?"
                        (fn [tok]
                          (or (get token-map tok)
                              (get token-map (str/capitalize tok))
                              tok)))]
    (-> s2
        (str/replace #"\s{2,}" " ")
        str/trim)))

(defn- strip-outer-parens
  [^String s]
  (let [t (str/trim (or s ""))]
    (if (and (str/starts-with? t "(") (str/ends-with? t ")"))
      (subs t 1 (dec (count t)))
      t)))

(defn- format-fld
  "Strip outer `(...)` from `<fld>` and expand 1913 Webster domain abbreviations
   (e.g. `(Arch.)` -> `Architecture`, `(Bot. & Zool.)` -> `Botany & Zoology`)."
  [s]
  (let [inner (-> (or s "")
                  str/trim
                  strip-outer-parens
                  str/trim)]
    (expand-abbrevs inner fld-phrase-expansions fld-token-expansions)))

(defn- format-mark
  "Strip outer `[...]` from `<mark>` and expand 1913 Webster usage labels
   (e.g. `[Obs.]` -> `Obsolete`, `[Obs. or R.]` -> `Obsolete or Rare`)."
  [s]
  (let [inner (-> (or s "")
                  str/trim
                  (str/replace #"^\[\s*" "")
                  (str/replace #"\s*\]$" "")
                  str/trim)]
    (expand-abbrevs inner mark-phrase-expansions mark-token-expansions)))

(defn- format-author
  [s]
  (let [t (str/trim (or s ""))]
    (or (get author-expansions t)
        ;; Strip trailing period on clean single-word surnames like "Milton.", "Pope.", "Chaucer."
        (if (re-matches #"[A-Z][a-z']+\." t)
          (subs t 0 (dec (count t)))
          t))))

(defn- strip-outer-brackets-nodes
  "Strip leading '[' from first string and trailing ']' (or '.]') from last string of Hiccup nodes."
  [nodes]
  (let [v (vec nodes)
        v (if (and (seq v) (string? (first v)))
            (assoc v 0 (str/replace (first v) #"^\s*\[\s*" ""))
            v)
        v (if (and (seq v) (string? (peek v)))
            (assoc v (dec (count v)) (str/replace (peek v) #"\s*\]\s*$" ""))
            v)]
    v))

(defn render-node
  "Render a Hiccup node into valid XHTML (for Apple Dictionary or StarDict).
   `link-fn` maps cross-reference target text to an href string."
  [node link-fn]
  (cond
    (nil? node) ""
    (string? node) (escape-xml node)
    (vector? node)
    (let [[tag & more] node
          attrs (when (map? (first more)) (first more))
          chs   (if attrs (rest more) more)
          inner (fn [] (apply str (map #(render-node % link-fn) chs)))]
      (case tag
        ("page" "source" "ent") ""
        "br"       "<br/>"
        "colbreak" " "
        "unknown"  "<span class=\"unk\">?</span>"
        "pr"       (if (:missing attrs)
                     ""
                     (str "<span class=\"pr\">" (inner) "</span>"))
        "hw"       (str "<span class=\"hw\">" (inner) "</span>")
        "mhw"      (str "<span class=\"mhw\">" (inner) "</span>")
        "pos"      (str "<em class=\"pos\">" (escape-xml (format-pos (g/node->text node))) "</em>")
        "plu"      (str "<span class=\"plu\">" (inner) "</span>")
        "plw"      (str "<b class=\"plw\">" (inner) "</b>")
        "vmorph"   (let [clean-chs (strip-outer-brackets-nodes chs)
                         rendered  (apply str
                                          (map (fn [c]
                                                 (if (and (vector? c) (= "pos" (first c)))
                                                   (str "<small class=\"infl-pos\">"
                                                        (escape-xml (format-infl-pos (g/node->text c)))
                                                        "</small>")
                                                   (render-node c link-fn)))
                                               clean-chs))
                         rendered  (str/replace rendered #"\.\s*$" "")]
                     (str "<span class=\"vmorph\">" rendered "</span>"))
        "conjf"    (str "<b class=\"conjf\">" (inner) "</b>")
        "ety"      (str "<span class=\"ety\">" (inner) "</span>")
        "ets"      (str "<i class=\"ets\">" (inner) "</i>")
        "grk"      (str "<span class=\"grk\">" (inner) "</span>")
        "patched"  (str "<span class=\"patched\">" (inner) "</span>")
        "fld"      (str "<small class=\"fld\"><span class=\"paren\">(</span><i>"
                        (escape-xml (format-fld (g/node->text node)))
                        "</i><span class=\"paren\">)</span></small>")
        "mark"     (str "<small class=\"mark\"><span class=\"paren\">[</span><i>"
                        (escape-xml (format-mark (g/node->text node)))
                        "</i><span class=\"paren\">]</span></small>")
        "sn"       (str "<b class=\"sn\">" (inner) "</b>")
        "sd"       (str "<b class=\"sd\">" (inner) "</b>")
        "def"      (str "<span class=\"def\">" (inner) "</span>")
        "as"       (str "<span class=\"as\">" (inner) "</span>")
        ("ex" "xex" "uex") (str "<i class=\"ex\">" (inner) "</i>")
        "qex"      (str "<i class=\"qex\">" (inner) "</i>")
        "q"        (str "<span class=\"q\">" (inner) "</span>")
        "qau"      (str "<cite class=\"au\">—&#160;" (escape-xml (format-author (g/node->text node))) "</cite>")
        "au"       (str "<cite class=\"au\">—&#160;" (escape-xml (format-author (g/node->text node))) "</cite>")
        "rj"       (str "<span class=\"rj\">" (inner) "</span>")
        "syn"      (str "<span class=\"syn\">" (inner) "</span>")
        "note"     (str "<span class=\"note\">" (inner) "</span>")
        "cs"       (str "<span class=\"cs\">" (inner) "</span>")
        "col"      (let [chs' (if (and (= 1 (count chs))
                                       (vector? (first chs))
                                       (#{"b" "bold"} (first (first chs))))
                                (let [c0 (first chs)]
                                  (if (map? (second c0)) (nnext c0) (rest c0)))
                                chs)]
                     (str "<b class=\"col\">" (apply str (map #(render-node % link-fn) chs')) "</b>"))
        "cd"       (str "<span class=\"cd\">" (inner) "</span>")
        "spn"      (str "<i class=\"spn\">" (inner) "</i>")
        "wf"       (str "<b class=\"wf\">" (inner) "</b>")
        "er"       (let [txt (g/node->text node)
                         href (when (and link-fn (not (str/blank? txt))) (link-fn txt))]
                     (if href
                       (str "<a class=\"er\" href=\"" (escape-xml href) "\">" (inner) "</a>")
                       (str "<span class=\"er\">" (inner) "</span>")))
        ("it" "i") (str "<i>" (inner) "</i>")
        ("b" "bold") (str "<b>" (inner) "</b>")
        "sc"       (str "<span class=\"sc\">" (inner) "</span>")
        ("sups" "supr" "exp") (str "<sup>" (inner) "</sup>")
        ("subs" "sub")        (str "<sub>" (inner) "</sub>")
        ;; Default passthrough for rare semantic/typographic tags
        (inner)))
    :else ""))

(def ^:private sense-start-tags
  #{"sn" "fld" "mark" "sd" "def" "as" "q" "rj" "cs" "syn" "note" "wf"})

(defn- node-tag [n]
  (when (vector? n) (first n)))

(defn- split-head-body
  "Split a `head` paragraph's `:body` into `{:header [...] :ety [...] :sense [...]}`."
  [body]
  (loop [xs    (seq body)
         stage :header
         hdr   []
         etys  []
         sense []]
    (if-not xs
      {:header hdr :ety etys :sense sense}
      (let [n (first xs)
            t (node-tag n)]
        (case stage
          :header
          (cond
            (= t "ety")
            (recur (next xs) :ety hdr (conj etys n) sense)

            (contains? sense-start-tags t)
            (recur (next xs) :sense hdr etys (conj sense n))

            :else
            (recur (next xs) :header (conj hdr n) etys sense))

          :ety
          (cond
            (= t "ety")
            (recur (next xs) :ety hdr (conj etys n) sense)

            (and (string? n) (str/blank? n))
            (recur (next xs) :ety hdr etys sense)

            :else
            (recur (next xs) :sense hdr etys (conj sense n)))

          :sense
          (recur (next xs) :sense hdr etys (conj sense n)))))))

(defn- render-mhw-clean
  "Render an `<mhw>` node cleanly without GCIDE's `{ ... , }` braces."
  [mhw-node link-fn]
  (let [chs (rest mhw-node)
        ;; Strip leading '{' and trailing ', }' from string children
        chs (let [v (vec chs)
                  v (if (and (seq v) (string? (first v)))
                      (assoc v 0 (str/replace (first v) #"^\s*\{\s*" ""))
                      v)
                  v (if (and (seq v) (string? (peek v)))
                      (assoc v (dec (count v)) (str/replace (peek v) #"[,;\s]*\}\s*$" ""))
                      v)]
              v)]
    (clean-rendered-html
      (apply str
             (map (fn [c]
                    (cond
                      (and (vector? c) (= "hw" (first c)))
                      (str "<span class=\"hw\">" (escape-xml (g/node->text c)) "</span>")
                      (and (vector? c) (= "pr" (first c)))
                      (if (:missing (when (map? (second c)) (second c)))
                        ""
                        (str "<span class=\"mhw-pr\">" (render-node c link-fn) "</span>"))
                      (and (string? c) (str/includes? c "‖"))
                      (escape-xml (str/replace c "‖" ""))
                      :else (render-node c link-fn)))
                  chs)))))

(defn- trim-infl-forms-nodes
  "Trim trailing separators (`,`, `;`, `.`, `&`, whitespace) from the last string node
   and leading separators from the first string node BEFORE XML escaping."
  [nodes]
  (let [v (vec nodes)
        v (if (and (seq v) (string? (first v)))
            (assoc v 0 (str/replace (first v) #"^[,;.\s&]+" ""))
            v)
        v (if (and (seq v) (string? (peek v)))
            (assoc v (dec (count v)) (str/replace (peek v) #"[,;.\s&]+$" ""))
            v)]
    v))

(defn- trim-infl-forms-html
  "Clean whitespace in a rendered inflection forms chunk without ever touching XML entities."
  [^String s]
  (-> s
      clean-rendered-html
      (str/replace #"^(?:[,;.\s]|&amp;|&#160;)+" "")
      (str/replace #"(?:[,\.\s]|&amp;|&#160;|(?<!&[A-Za-z0-9#]{1,10});)+$" "")
      str/trim))

(defn- render-vmorph-structured
  "Render a `<vmorph>` node as semantic `<span class=\"infl-item\">` pairs with
   bold form FIRST and `<small>` grammatical label SECOND. Readable with zero CSS
   (`Conquered (past, past participle) · Conquering (present participle, verbal noun)`)
   and styled cleanly when CSS is loaded."
  [vmorph-node link-fn]
  (let [chs (strip-outer-brackets-nodes
              (if (map? (second vmorph-node)) (nnext vmorph-node) (rest vmorph-node)))
        has-conjf? (some #(= "conjf" (node-tag %)) chs)]
    (if-not has-conjf?
      ;; Rare fallback if a vmorph has no <conjf>
      (let [s (trim-infl-forms-html (render-node vmorph-node link-fn))]
        (when-not (str/blank? s)
          (str "<span class=\"infl-note\">" s "</span>")))
      (let [{:keys [groups curr note]}
            (loop [xs    (seq chs)
                   groups []
                   curr   nil
                   note   []
                   in-note? false]
              (if-not xs
                {:groups (cond-> groups curr (conj curr))
                 :note   note}
                (let [n  (first xs)
                      t  (node-tag n)
                      nx (second xs)
                      nt (node-tag nx)]
                  (cond
                    in-note?
                    (recur (next xs) groups curr (conj note n) true)

                    ;; Start of a trailing explanatory sentence (e.g. Go: ". Went comes from...")
                    (and (string? n)
                         (re-find #"\.\s*$" n)
                         nx
                         (not (#{"pos" "conjf" "pr" "patched" "mark"} nt))
                         (not (and (string? nx) (re-matches #"\s*" nx))))
                    (let [before-dot (str/replace n #"\.\s*$" "")
                          curr' (when curr
                                  (if (str/blank? before-dot)
                                    curr
                                    (update curr :forms conj before-dot)))]
                      (recur (next xs)
                             (cond-> groups curr' (conj curr'))
                             nil
                             note
                             true))

                    ;; New <pos> starts a new inflection item
                    (= t "pos")
                    (recur (next xs)
                           (cond-> groups curr (conj curr))
                           {:label (format-infl-pos (g/node->text n))
                            :forms []}
                           note
                           false)

                    ;; Content belonging to current inflection item
                    curr
                    (recur (next xs) groups (update curr :forms conj n) note false)

                    ;; Anything before the first <pos>
                    :else
                    (recur (next xs) groups curr (conj note n) false)))))
            items (keep (fn [{:keys [label forms]}]
                          (let [fhtml (trim-infl-forms-html
                                        (apply str (map #(render-node % link-fn)
                                                        (trim-infl-forms-nodes forms))))]
                            (when-not (str/blank? fhtml)
                              (str "<span class=\"infl-item\">"
                                   "<span class=\"infl-forms\">" fhtml "</span>"
                                   (when-not (str/blank? label)
                                     (str "&#160;<small class=\"infl-pos\">"
                                          "<span class=\"paren\">(</span>"
                                          (escape-xml label)
                                          "<span class=\"paren\">)</span></small>"))
                                   "</span>"))))
                        groups)
            note-html (when (seq note)
                        (let [s (clean-rendered-html (apply str (map #(render-node % link-fn) note)))]
                          (when-not (str/blank? s)
                            (str "<br class=\"infl-br\"/><span class=\"infl-note\">" s "</span>"))))]
        (str (str/join "<span class=\"infl-sep\"> · </span>" items)
             (or note-html ""))))))

(defn- render-plu-structured
  "Render a `<plu>` node (with optional preceding language prefix like \"E.\")
   as semantic `<span class=\"infl-item\">` pairs with bold plural form FIRST and
   `<small>` expanded label SECOND."
  [plu-node prefix link-fn]
  (let [chs (if (map? (second plu-node)) (nnext plu-node) (rest plu-node))
        has-plw? (some #(= "plw" (node-tag %)) chs)]
    (if-not has-plw?
      (let [s (trim-infl-forms-html
                (str (when-not (str/blank? prefix) (str (escape-xml prefix) " "))
                     (render-node plu-node link-fn)))]
        (when-not (str/blank? s)
          (str "<span class=\"infl-note\">" s "</span>")))
      (let [pl-label-re #"^(.*?)(?:\s*[;,]\s*)?((?:(?:E|L|F|Gr|It|G|Heb|Sp|Ar|NL)\.\s*)?pl\.)\s*(.*)$"
            {:keys [groups]}
            (loop [xs     (seq chs)
                   groups []
                   curr   nil
                   pfx    (when-not (str/blank? prefix) (str/trim prefix))]
              (if-not xs
                {:groups (cond-> groups curr (conj curr))}
                (let [n (first xs)
                      t (node-tag n)]
                  (cond
                    ;; `["it" "pl."]` or `["i" "pl."]`
                    (and (#{"it" "i"} t)
                         (re-matches #"(?i)pl\.?" (str/trim (g/node->text n))))
                    (let [raw-lbl (if pfx (str pfx " pl.") "pl.")]
                      (recur (next xs)
                             (cond-> groups curr (conj curr))
                             {:label (format-infl-pos raw-lbl) :forms []}
                             nil))

                    ;; String containing "E. pl." / "; L. pl." / ", L. pl." / "pl."
                    (and (string? n) (re-find pl-label-re n))
                    (let [[_ before lbl after] (re-find pl-label-re n)
                          curr' (when curr
                                  (if (str/blank? before)
                                    curr
                                    (update curr :forms conj before)))
                          raw-lbl (if (and pfx (= (str/trim lbl) "pl."))
                                    (str pfx " pl.")
                                    (str/trim lbl))
                          new-curr {:label (format-infl-pos raw-lbl)
                                    :forms (if (str/blank? after) [] [after])}]
                      (recur (next xs)
                             (cond-> groups curr' (conj curr'))
                             new-curr
                             nil))

                    curr
                    (recur (next xs) groups (update curr :forms conj n) pfx)

                    :else
                    (recur (next xs) groups
                           {:label (format-infl-pos (if pfx (str pfx " pl.") "pl."))
                            :forms [n]}
                           nil)))))
            items (keep (fn [{:keys [label forms]}]
                          (let [fhtml (trim-infl-forms-html
                                        (apply str (map #(render-node % link-fn)
                                                        (trim-infl-forms-nodes forms))))]
                            (when-not (str/blank? fhtml)
                              (str "<span class=\"infl-item\">"
                                   "<span class=\"infl-forms\">" fhtml "</span>"
                                   (when-not (str/blank? label)
                                     (str "&#160;<small class=\"infl-pos\">"
                                          "<span class=\"paren\">(</span>"
                                          (escape-xml label)
                                          "<span class=\"paren\">)</span></small>"))
                                   "</span>"))))
                        groups)]
        (str/join "<span class=\"infl-sep\"> · </span>" items)))))

(defn- render-header-block
  "Render the entry header semantically (`<h2>` headword, `<p>` pronunciation + `<em>` POS, `<p>` inflections)."
  [hdr-nodes inh-pr link-fn]
  (let [;; Partition header nodes into headwords, pronunciations, POS, inflections, and extra text
        foreign? (some #(and (string? %) (str/includes? % "‖")) hdr-nodes)
        mhw-node (first (filter #(= "mhw" (node-tag %)) hdr-nodes))
        hws      (filter #(= "hw" (node-tag %)) hdr-nodes)
        prs      (filter #(and (= "pr" (node-tag %))
                               (not (:missing (when (map? (second %)) (second %)))))
                         hdr-nodes)
        poss     (filter #(= "pos" (node-tag %)) hdr-nodes)
        ;; Inflection entries: `[{:kind "vmorph" :node ...}]` or `[{:kind "plu" :node ... :prefix ...}]`
        infls    (loop [xs (seq hdr-nodes) acc [] prev-str nil]
                   (if-not xs
                     acc
                     (let [n (first xs)
                           t (node-tag n)]
                       (cond
                         (= t "vmorph")
                         (recur (next xs) (conj acc {:kind "vmorph" :node n}) nil)

                         (= t "plu")
                         (let [prefix (when (and prev-str (re-find #"[A-Za-z]" prev-str))
                                        (-> prev-str
                                            (str/replace #"^[,;.\s]+" "")
                                            str/trim))]
                           (recur (next xs)
                                  (conj acc {:kind "plu" :node n :prefix prefix})
                                  nil))

                         (string? n)
                         (recur (next xs) acc n)

                         :else
                         (recur (next xs) acc nil)))))
        hw-html  (cond
                   mhw-node
                   (str (when foreign? "<span class=\"foreign\" title=\"Foreign word\">‖</span>")
                        (render-mhw-clean mhw-node link-fn))
                   (seq hws)
                   (str (when foreign? "<span class=\"foreign\" title=\"Foreign word\">‖</span>")
                        (str/join "<span class=\"hw-sep\">, </span>"
                                  (map #(str "<span class=\"hw\">"
                                             (apply str (map (fn [c] (render-node c link-fn))
                                                             (if (map? (second %)) (nnext %) (rest %))))
                                             "</span>")
                                       hws)))
                   :else "")
        pr-texts (keep (fn [p]
                         (let [chs (if (map? (second p)) (nnext p) (rest p))
                               raw (clean-rendered-html (apply str (map #(render-node % link-fn) chs)))
                               s   (strip-outer-parens raw)]
                           (when-not (str/blank? s) s)))
                       prs)
        pr-html  (cond
                   (seq pr-texts)
                   (str "<span class=\"pr\">" (str/join " · " pr-texts) "</span>")
                   (and inh-pr (not (str/blank? inh-pr)) (not mhw-node))
                   (str "<span class=\"pr inherited\">" (escape-xml inh-pr) "</span>")
                   :else "")
        pos-html (when (seq poss)
                   (str "<em class=\"pos\">"
                        (str/join " · " (map #(escape-xml (format-pos (g/node->text %))) poss))
                        "</em>"))
        meta-sep (when (and (not (str/blank? pr-html)) (not (str/blank? pos-html)))
                   "<span class=\"meta-sep\"> · </span>")
        infl-html (when (seq infls)
                    (let [parts (keep (fn [{:keys [kind node prefix]}]
                                        (case kind
                                          "vmorph" (render-vmorph-structured node link-fn)
                                          "plu"    (render-plu-structured node prefix link-fn)
                                          nil))
                                      infls)
                          s     (str/join "<span class=\"infl-sep\"> · </span>" parts)]
                      (when-not (str/blank? s)
                        (str "<p class=\"infl-line\">" s "</p>"))))]
    (str "<div class=\"entry-head\">"
         (when-not (str/blank? hw-html)
           (str "<h2 class=\"hw-line\">" hw-html "</h2>"))
         (when (or (not (str/blank? pr-html)) (not (str/blank? pos-html)))
           (str "<p class=\"meta-line\">" pr-html (or meta-sep "") (or pos-html "") "</p>"))
         (or infl-html "")
         "</div>")))

(defn- render-origin-block
  [ety-nodes link-fn]
  (when (seq ety-nodes)
    (let [parts (keep (fn [e]
                        (let [chs (strip-outer-brackets-nodes
                                    (if (map? (second e)) (nnext e) (rest e)))
                              s   (clean-rendered-html (apply str (map #(render-node % link-fn) chs)))]
                          (when-not (str/blank? s) s)))
                      ety-nodes)]
      (when (seq parts)
        (str "<div class=\"sec sec-origin\">"
             "<h3 class=\"sec-label\">Origin</h3>"
             "<p class=\"ety-body\">" (str/join " " parts) "</p>"
             "</div>")))))

(defn- render-quote-row
  "Render a single `quote` paragraph as a `<p>` inside `<blockquote>` with inline `— Author`."
  [q-body link-fn]
  (let [rj-nodes (filter #(= "rj" (node-tag %)) q-body)
        q-nodes  (remove #(= "rj" (node-tag %)) q-body)
        q-html   (clean-rendered-html (apply str (map #(render-node % link-fn) q-nodes)))
        au-html  (when (seq rj-nodes)
                   (clean-rendered-html
                     (apply str (map (fn [rj]
                                       (let [chs (if (map? (second rj)) (nnext rj) (rest rj))]
                                         (apply str (map #(render-node % link-fn) chs))))
                                     rj-nodes))))]
    (when-not (str/blank? q-html)
      (str "<p class=\"quote-row\">"
           "<span class=\"quote-text\">" q-html "</span>"
           (when-not (str/blank? au-html)
             (str "&#160;<span class=\"quote-au\">" au-html "</span>"))
           "</p>"))))

(defn- render-sense-nodes
  "Render the body nodes of a sense (putting a clean line break before secondary `<sd>` subsenses like `(b)`)."
  [nodes link-fn]
  (let [seen-def? (atom false)
        rendered  (apply str
                         (map (fn [n]
                                (let [t (node-tag n)]
                                  (when (= t "def") (reset! seen-def? true))
                                  (if (and (= t "sd") @seen-def?)
                                    (str "<br class=\"sd-br\"/><b class=\"sd\">"
                                         (escape-xml (g/node->text n))
                                         "</b>")
                                    (render-node n link-fn))))
                              nodes))]
    (clean-rendered-html rendered)))

(defn- extract-leading-sn
  "If `nodes` starts with an `<sn>` (after optional blank strings), return `[sn-str rest-nodes]`."
  [nodes]
  (let [trimmed (drop-while #(and (string? %) (str/blank? %)) nodes)]
    (if (= "sn" (node-tag (first trimmed)))
      (let [sn-txt (-> (g/node->text (first trimmed))
                       str/trim
                       (str/replace #"\.$" ""))]
        [sn-txt (rest trimmed)])
      [nil nodes])))

(defn- render-sense-inner
  "Render the `<p class=\"sense-text\">` and optional `<blockquote class=\"quotes\">` of a sense."
  [{:keys [nodes quotes]} link-fn]
  (let [text-html (render-sense-nodes nodes link-fn)
        q-htmls   (keep #(render-quote-row % link-fn) quotes)
        quotes-el (when (seq q-htmls)
                    (str "<blockquote class=\"quotes\">" (apply str q-htmls) "</blockquote>"))]
    (when (or (not (str/blank? text-html)) quotes-el)
      (str (when-not (str/blank? text-html)
             (str "<p class=\"sense-text\">" text-html "</p>"))
           (or quotes-el "")))))

(defn- render-senses-block
  "Render all senses semantically: consecutive numbered senses become a native `<ol class=\"senses-list\">`
   with `<li class=\"sense numbered\" value=\"N\" data-sn=\"N\">`; unnumbered senses become
   `<div class=\"sense single\">`. Works identically with zero CSS or full CSS."
  [senses link-fn]
  (let [groups (partition-by #(boolean (:sn %)) senses)
        blocks (keep (fn [grp]
                       (if (:sn (first grp))
                         (let [lis (keep (fn [{:keys [sn] :as s}]
                                           (when-let [inner (render-sense-inner s link-fn)]
                                             (let [esc-sn (escape-xml sn)
                                                   val-attr (when (re-matches #"\d+" sn)
                                                              (str " value=\"" esc-sn "\""))]
                                               (str "<li class=\"sense numbered\"" val-attr " data-sn=\"" esc-sn "\">"
                                                    inner "</li>"))))
                                         grp)]
                           (when (seq lis)
                             (str "<ol class=\"senses-list\">" (apply str lis) "</ol>")))
                         (let [divs (keep (fn [s]
                                            (when-let [inner (render-sense-inner s link-fn)]
                                              (str "<div class=\"sense single\">" inner "</div>")))
                                          grp)]
                           (when (seq divs) (apply str divs)))))
                     groups)]
    (when (seq blocks)
      (str "<div class=\"senses\">" (apply str blocks) "</div>"))))

(defn- lowercase-first-word
  "Lowercase the first character of `s` unless the first word is an acronym/proper abbr (e.g. `U.S.`)."
  [^String s]
  (let [t (str/trim (or s ""))]
    (if (and (>= (count t) 2)
             (Character/isUpperCase (.charAt t 0))
             (Character/isLowerCase (.charAt t 1)))
      (str (Character/toLowerCase (.charAt t 0)) (subs t 1))
      t)))

(defn- render-syn-list-html
  "Render a semicolon-separated synonym list (e.g. `To subdue; vanquish; overcome.`)
   as quiet underlined links separated by muted middle dots ` · `, matching Main.dc.html."
  [syn-nodes link-fn]
  (let [;; Strip leading `<b>Syn.</b> — ` from the first nodes
        nodes (let [v (vec syn-nodes)
                    v (if (and (seq v) (vector? (first v)) (= "b" (first (first v)))
                               (re-matches #"(?i)syn\.?" (str/trim (g/node->text (first v)))))
                        (subvec v 1)
                        v)
                    v (if (and (seq v) (string? (first v)))
                        (assoc v 0 (str/replace (first v) #"^\s*[—–-]+\s*" ""))
                        v)]
                v)
        ;; Check if there is a trailing `See <er>...</er>.` tail
        ;; Split nodes into list-nodes and optional see-nodes
        [list-nodes see-nodes]
        (loop [xs (seq nodes) acc []]
          (if-not xs
            [acc nil]
            (let [n (first xs)]
              (if (and (string? n) (re-find #"(?i)(?:^|\.\s+)See\s*$" n))
                (let [m (re-find #"^(.*?)(?:\.\s*|\s+)(See\s*)$" n)]
                  (if m
                    [(conj acc (nth m 1)) (cons (nth m 2) (rest xs))]
                    [acc xs]))
                (recur (next xs) (conj acc n))))))
        ;; Only convert to dot-separated links if `list-nodes` is pure text (no complex inner markup)
        pure-text? (every? string? list-nodes)
        list-text  (when pure-text? (str/trim (apply str list-nodes)))
        items      (when (and pure-text? (not (str/blank? list-text)))
                     (->> (str/split list-text #";")
                          (map #(-> % str/trim (str/replace #"\.$" "") str/trim))
                          (remove str/blank?)
                          vec))
        list-html  (if (and (seq items) (every? #(<= (count %) 55) items))
                     (let [;; Strip leading "To " from the first verb item so list reads "subdue · vanquish · ..."
                           first-it (first items)
                           items'   (if (re-find #"^To [a-z]" first-it)
                                      (assoc items 0 (subs first-it 3))
                                      (assoc items 0 (lowercase-first-word first-it)))
                           rendered (map (fn [it]
                                           (let [target (-> it
                                                            (str/replace #"^to " "")
                                                            str/trim)
                                                 href   (when (and link-fn (not (str/blank? target)))
                                                          (link-fn target))]
                                             (if (and href (not (re-find #"[().,:]" it)))
                                               (str "<a class=\"syn-link\" href=\"" (escape-xml href) "\">"
                                                    (escape-xml it) "</a>")
                                               (escape-xml it))))
                                         items')]
                       (str "<p class=\"syn-list\">"
                            (str/join "<span class=\"syn-sep\"> · </span>" rendered)
                            "</p>"))
                     ;; Fallback: render non-plain list nodes cleanly
                     (let [raw (clean-rendered-html (apply str (map #(render-node % link-fn) list-nodes)))]
                       (when-not (str/blank? raw)
                         (str "<p class=\"syn-list\">" raw "</p>"))))
        see-html   (when (seq see-nodes)
                     (let [raw (clean-rendered-html (apply str (map #(render-node % link-fn) see-nodes)))]
                       (when-not (str/blank? raw)
                         (str "<p class=\"syn-see\">" raw "</p>"))))]
    (str (or list-html "") (or see-html ""))))

(defn- split-leading-see
  "If `nodes` starts with `See <er>...</er>. — ` (e.g. `Courage`, `Obtain`, `Literature`),
   return `[see-nodes rest-nodes]`; otherwise `[nil nodes]`."
  [nodes]
  (let [v (vec (drop-while #(and (string? %) (str/blank? %)) nodes))]
    (if (and (>= (count v) 3)
             (string? (first v))
             (re-matches #"(?i)\s*See\s*" (first v))
             (= "er" (node-tag (second v)))
             (string? (nth v 2))
             (re-find #"^\s*\.\s*[—–-]+\s*" (nth v 2)))
      (let [after (str/replace (nth v 2) #"^\s*\.\s*[—–-]+\s*" "")
            see   [(str/triml (first v)) (second v) "."]
            rest' (cond-> (subvec v 3)
                    (not (str/blank? after)) (as-> r (into [after] r)))]
        [see rest'])
      [nil v])))

(defn- split-essay-heading
  "Split an essay's node sequence into `[heading-nodes body-nodes]` if it starts with a
   short word-group heading ending in `. ` or `: ` (e.g. `To Conquer, Vanquish, Subdue. These words...`,
   or when the trailing period is inside the last `<er>` node like `[\"er\" \"Refute.\"]`)."
  [essay-nodes]
  (let [nodes (let [v (vec essay-nodes)
                    v (if (and (seq v) (string? (first v)))
                        (assoc v 0 (str/replace (first v) #"^\s*[—–-]+\s*" ""))
                        v)]
                (vec (drop-while #(and (string? %) (str/blank? %)) v)))
        valid-hdr? (fn [hdr']
                     (let [hdr-txt (str/trim (g/node->text (into ["p"] hdr')))]
                       (and (<= (count hdr-txt) 140)
                            (str/includes? hdr-txt ",")
                            (not (str/includes? hdr-txt ";")))))]
    (loop [xs (seq nodes) hdr [] len 0]
      (if-not xs
        [nil nodes]
        (let [n (first xs)]
          (cond
            (> len 140) [nil nodes]

            (string? n)
            (if-let [m (re-find #"^([^.:]*)[.:]\s+(.*)$" n)]
              (let [before (nth m 1)
                    after  (nth m 2)
                    hdr'   (cond-> hdr (not (str/blank? before)) (conj before))
                    body'  (cond-> (vec (rest xs))
                             (not (str/blank? after)) (as-> v (into [after] v)))]
                (if (valid-hdr? hdr')
                  [hdr' body']
                  [nil nodes]))
              (recur (next xs) (conj hdr n) (+ len (count n))))

            ;; Handle period or colon tucked inside the final `<er>` tag (e.g. `["er" "Refute."]`)
            (and (= "er" (node-tag n))
                 (re-find #"[.:]\s*$" (g/node->text n)))
            (let [cleaned (str/replace (g/node->text n) #"[.:]\s*$" "")
                  hdr'    (conj hdr ["er" cleaned])
                  body'   (vec (rest xs))]
              (if (valid-hdr? hdr')
                [hdr' body']
                [nil nodes]))

            :else
            (recur (next xs) (conj hdr n) (+ len (count (g/node->text n))))))))))

(defn- render-essay-heading
  "Render the synonym discrimination group heading as a quiet semibold line:
   `To conquer, vanquish, subdue, subjugate, overcome` — current entry is plain text,
   other words are subtle links. Returns `{:html ... :words #{...}}`."
  [hdr-nodes self-set link-fn]
  (let [raw-txt (str/trim (g/node->text (into ["p"] hdr-nodes)))
        has-to? (boolean (re-find #"(?i)^To\s+" raw-txt))
        stripped (if has-to? (str/replace raw-txt #"(?i)^To\s+" "") raw-txt)
        sep-re   (if (str/includes? stripped ",") #"," #";")
        parts    (->> (str/split stripped sep-re)
                      (map #(-> % str/trim (str/replace #"[.:]$" "") str/trim))
                      (remove str/blank?)
                      vec)
        words    (set (map #(-> % str/lower-case (str/replace #"^to\s+" "") str/trim) parts))
        rendered (map-indexed
                   (fn [idx term]
                     (let [clean-term (str/replace term #"(?i)^to\s+" "")
                           disp       (if (and (zero? idx) (not has-to?))
                                        clean-term
                                        (lowercase-first-word clean-term))
                           k          (str/lower-case clean-term)
                           self?      (contains? self-set k)
                           href       (when (and (not self?) link-fn (not (str/blank? clean-term)))
                                        (link-fn (str/lower-case clean-term)))]
                       (if href
                         (str "<a class=\"syn-link\" href=\"" (escape-xml href) "\">"
                              (escape-xml disp) "</a>")
                         (str "<span class=\"syn-self\">" (escape-xml disp) "</span>"))))
                   parts)]
    {:words words
     :html  (str "<h4 class=\"syn-group\">"
                 (when has-to? "To ")
                 (str/join ", " rendered)
                 "</h4>")}))

(defn- match-group-word
  "If `s` (case-insensitive) matches one of `group-words` (including common English
   plurals/verb inflections like `-s`, `-es`, `-ed`, `-d`, `-ing`, doubled final consonant),
   return the matched canonical group word; otherwise nil."
  [s group-words]
  (let [k (-> (or s "") str/trim str/lower-case (str/replace #"^to\s+" ""))]
    (when-not (str/blank? k)
      (or (get group-words k)
          (some (fn [w]
                  (let [stem-e (when (str/ends-with? w "e") (subs w 0 (dec (count w))))
                        last-c (when (pos? (count w)) (subs w (dec (count w))))]
                    (when (or (= k (str w "s"))
                              (= k (str w "es"))
                              (= k (str w "ed"))
                              (= k (str w "d"))
                              (= k (str w "ing"))
                              (and stem-e (or (= k (str stem-e "ed"))
                                              (= k (str stem-e "ing"))))
                              (and last-c (or (= k (str w last-c "ed"))
                                              (= k (str w last-c "ing")))))
                      w)))
                group-words)))))

(def ^:private lead-opener-re
  "Matches a sentence-opening frame phrase right before a compared group word,
   e.g. `A `, `An `, `The `, `To `, `We `, `We are `, `We speak of a person as `,
   `On the contrary, an `, `By `, etc."
  #"(?i)^(?:(?:On the contrary|On the other hand|In like manner|Again|Also),\s+)?(?:(?:A|An|The|To|By|In|Of|One|We|That|This|It|Things|Men|Persons)\b[^.;:]{0,36}\s+)?$")

(def ^:private semi-opener-re
  "Matches a clause-opening frame phrase right after `; ` before an unseen compared group word,
   e.g. `to `, `a `, `an `, `the `, `that is `, `a man is `, `one may be `, `we speak of him as `.
   Explicitly excludes `as,`, `thus,`, `but `, `and `, `or `."
  #"(?i)^(?:(?:to|a|an|the|by|in|of|one|we|he|she|they|that|this|it|things|men|persons|what)\b[^.;:,]{0,34}\s+)?$")

(defn- split-at-last-sentence-boundary
  "Given a string node `s` immediately preceding a matched group word:
   - If `s` ends right after sentence-ending punctuation (`. `, `.” `, etc.), return `[s \"\"]`.
   - If `s` contains a sentence boundary followed by a short opener phrase matching `lead-opener-re`
     (e.g. `\"... things done. An \"`), return `[\"... things done.\" \"An \"]`.
   - If `s` itself IS a short opener at the very start of the essay (`essay-start?`), return `[\"\" s]`.
   Otherwise return nil."
  [^String s essay-start?]
  (when (string? s)
    (cond
      ;; Ends directly with sentence punctuation + whitespace
      (re-find #"[.!?][”\"’']?\s*$" s)
      [s ""]

      ;; Contains sentence boundary + short opener phrase (e.g. "... done. An ")
      :else
      (if-let [m (re-find #"(?s)^(.*[.!?][”\"’']?)\s+([A-Z][^.;:]{0,44}\s+)$" s)]
        (let [before (nth m 1)
              opener (nth m 2)]
          (when (re-matches lead-opener-re opener)
            [before opener]))
        ;; Very start of essay: e.g. " An " or " To " or " We speak of a man as "
        (when (and essay-start?
                   (let [t (str/triml s)]
                     (and (<= (count t) 45)
                          (re-find #"^[A-Z]" t)
                          (re-matches lead-opener-re t))))
          ["" (str/triml s)])))))

(defn- split-at-last-semicolon-boundary
  "Given a string node `s` immediately preceding an unseen matched group word inside a
   lead-word paragraph:
   - If `s` ends with `; ` (e.g. `\"... downward progress; \"`), return `[\"... downward progress;\" \"\"]`.
   - If `s` contains `; ` followed by a short opener matching `semi-opener-re`
     (e.g. `\" is to commence the onset; to \"`), return `[\" is to commence the onset;\" \"to \"]`.
   Otherwise return nil."
  [^String s]
  (when (string? s)
    (cond
      (re-find #";\s*$" s)
      [(str/trimr s) ""]

      :else
      (when-let [m (re-find #"(?s)^(.*?;)\s+([^.;:,]{1,38}\s+)$" s)]
        (let [before (nth m 1)
              opener (nth m 2)]
          (when (re-matches semi-opener-re opener)
            [before opener]))))))

(defn- find-period-lead-words
  "Pre-scan `body-nodes` to find which `group-words` already open their own period-separated
   sentence, so semicolon splitting never prematurely steals a word that has its own sentence."
  [body-nodes group-words lead-tags]
  (if (empty? group-words)
    #{}
    (loop [xs (seq body-nodes) idx 0 sent-end? true found #{}]
      (if-not xs
        found
        (let [n  (first xs)
              t  (node-tag n)
              nx (second xs)
              nt (node-tag nx)]
          (cond
            (and (string? n)
                 (contains? lead-tags nt)
                 (when-let [w (match-group-word (g/node->text nx) group-words)]
                   (when (split-at-last-sentence-boundary n (zero? idx)) w)))
            (recur (nnext xs) (+ idx 2) false
                   (conj found (match-group-word (g/node->text nx) group-words)))

            (and sent-end?
                 (contains? lead-tags t)
                 (match-group-word (g/node->text n) group-words))
            (recur (next xs) (inc idx) false
                   (conj found (match-group-word (g/node->text n) group-words)))

            (string? n)
            (let [tr (str/trimr n)]
              (recur (next xs) (inc idx)
                     (if (str/blank? tr) sent-end? (boolean (re-find #"[.!?][”\"’']?$" tr)))
                     found))

            :else
            (let [tr (str/trimr (g/node->text n))]
              (recur (next xs) (inc idx)
                     (boolean (re-find #"[.!?][”\"’']?$" tr))
                     found))))))))

(def ^:private semi-sentence-end-re
  "Splits the first sentence-ending period inside a string node when closing a semicolon-split
   definition chain (e.g. `\" is to enter by force. Thus, a person may \"`), avoiding abbreviations."
  #"(?s)^(.*?(?<!\bMr|\bMrs|\bMs|\bDr|\bSt|\bRev|\bProf|\bGen|\bCol|\bCapt|\bHon|\bVol|\bNo|\bFig|\bCh|\bSec|\bp|\bpp)[.!?][”\"’']?)\s+([A-Z“\"].*)$")

(defn- render-essay-body
  "Render a synonym discrimination essay, splitting into clean paragraphs before each sentence
   (or semicolon-separated definition clause, as in `Attack`, `Decline`, `Demolish`, `Contemn`)
   that opens with one of the compared `group-words`, and styling that lead-in word in semibold italic."
  [body-nodes group-words link-fn]
  (let [lead-tags #{"ex" "xex" "uex" "ets" "er" "it" "i"}
        period-leads (find-period-lead-words body-nodes group-words lead-tags)
        paras
        (loop [xs         (seq body-nodes)
               paras      []
               curr       []
               seen       #{}
               sent-end?  true
               has-lead?  false
               semi-para? false
               in-as?     false]
          (if-not xs
            (cond-> paras (seq curr) (conj curr))
            (let [n  (first xs)
                  t  (node-tag n)
                  nx (second xs)
                  nt (node-tag nx)]
              (cond
                ;; Case 1a: String node followed immediately by a matched group word at sentence boundary
                ;; e.g. `"... things done. An "` + `["xex" "instance"]`
                (and (string? n)
                     (contains? lead-tags nt)
                     (seq group-words)
                     (let [matched (match-group-word (g/node->text nx) group-words)]
                       (and matched
                            (let [essay-start? (and (empty? paras) (empty? curr))
                                  sp (split-at-last-sentence-boundary n essay-start?)]
                              (and sp
                                   (let [[_ opener] sp]
                                     ;; Direct sentence start (`opener` blank) always splits;
                                     ;; frame-phrase start (`An `, `We `, etc.) splits on first appearance of that word
                                     (or (str/blank? opener)
                                         (not (contains? seen matched)))))))))
                (let [matched      (match-group-word (g/node->text nx) group-words)
                      essay-start? (and (empty? paras) (empty? curr))
                      [before opener] (split-at-last-sentence-boundary n essay-start?)
                      curr'        (cond-> curr (not (str/blank? before)) (conj (str/trimr before)))
                      lead-node    ["syn-lead" (g/node->text nx)]
                      new-para     (cond-> []
                                     (not (str/blank? opener)) (conj opener)
                                     true (conj lead-node))]
                  (recur (nnext xs)
                         (cond-> paras (seq curr') (conj curr'))
                         new-para
                         (conj seen matched)
                         false
                         true
                         false
                         false))

                ;; Case 1b: Semicolon-separated definition clause for an unseen compared word
                ;; inside a paragraph that already began with a lead word (e.g. `Attack`:
                ;; `To attack is ...; to assail is ...; to assault ...; to invade is ...`).
                ;; Never split inside an `; as, ...` example list (e.g. `Addict`).
                (and has-lead?
                     (not in-as?)
                     (string? n)
                     (contains? lead-tags nt)
                     (seq group-words)
                     (let [matched (match-group-word (g/node->text nx) group-words)]
                       (and matched
                            (not (contains? seen matched))
                            (not (contains? period-leads matched))
                            (when-let [[before _] (split-at-last-semicolon-boundary n)]
                              (not (re-find #"(?i);\s*as," before))))))
                (let [matched         (match-group-word (g/node->text nx) group-words)
                      [before opener] (split-at-last-semicolon-boundary n)
                      curr'           (cond-> curr (not (str/blank? before)) (conj before))
                      lead-node       ["syn-lead" (g/node->text nx)]
                      new-para        (cond-> []
                                        (not (str/blank? opener)) (conj opener)
                                        true (conj lead-node))]
                  (recur (nnext xs)
                         (cond-> paras (seq curr') (conj curr'))
                         new-para
                         (conj seen matched)
                         false
                         true
                         true
                         false))

                ;; Case 2: Matched group word directly at sentence boundary (no intervening string)
                (and sent-end?
                     (contains? lead-tags t)
                     (seq group-words)
                     (match-group-word (g/node->text n) group-words))
                (let [matched   (match-group-word (g/node->text n) group-words)
                      lead-node ["syn-lead" (g/node->text n)]]
                  (if (seq curr)
                    (recur (next xs) (conj paras curr) [lead-node] (conj seen matched) false true false false)
                    (recur (next xs) paras [lead-node] (conj seen matched) false true false false)))

                ;; Case 3a: Closing a semicolon-split paragraph when its sentence ends before more text
                ;; (e.g. `Attack`: `"... belongs to another. Thus, a person may ..."`)
                (and semi-para? (string? n))
                (if-let [m (re-find semi-sentence-end-re n)]
                  (let [before (nth m 1)
                        after  (nth m 2)
                        curr'  (conj curr before)]
                    (recur (cons after (next xs))
                           (conj paras curr')
                           []
                           seen
                           true
                           false
                           false
                           false))
                  (let [trimmed    (str/trimr n)
                        ends-sent? (boolean (re-find #"[.!?][”\"’']?$" trimmed))
                        in-as?'    (cond
                                     ends-sent? false
                                     (re-find #"(?i)[;,]\s*as," n) true
                                     :else in-as?)]
                    (if (and ends-sent? (seq (next xs)))
                      (recur (next xs) (conj paras (conj curr n)) [] seen true false false false)
                      (recur (next xs) paras (conj curr n) seen
                             (if (str/blank? trimmed) sent-end? ends-sent?)
                             has-lead?
                             semi-para?
                             in-as?'))))

                ;; Case 3b: Plain string node
                (string? n)
                (let [trimmed    (str/trimr n)
                      ends-sent? (boolean (re-find #"[.!?][”\"’']?$" trimmed))
                      in-as?'    (cond
                                   ends-sent? false
                                   (re-find #"(?i)[;,]\s*as," n) true
                                   :else in-as?)]
                  (recur (next xs) paras (conj curr n) seen
                         (if (str/blank? trimmed) sent-end? ends-sent?)
                         has-lead?
                         semi-para?
                         in-as?'))

                ;; Case 4: Any other node
                :else
                (let [txt        (str/trimr (g/node->text n))
                      ends-sent? (boolean (re-find #"[.!?][”\"’']?$" txt))
                      in-as?'    (if ends-sent? false in-as?)]
                  (recur (next xs) paras (conj curr n) seen ends-sent? has-lead? semi-para? in-as?'))))))
        render-essay-node
        (fn [n]
          (let [t (node-tag n)]
            (cond
              (= t "syn-lead")
              (str "<b class=\"syn-lead\"><i>" (escape-xml (second n)) "</i></b>")

              ;; Inside a synonym essay, `<er>` on one of the compared words should be calm italic,
              ;; not loud accent small-caps
              (and (= t "er") (seq group-words) (match-group-word (g/node->text n) group-words))
              (str "<i class=\"ex\">" (escape-xml (g/node->text n)) "</i>")

              :else
              (render-node n link-fn))))
        p-htmls (keep (fn [pnodes]
                        (let [s (clean-rendered-html (apply str (map render-essay-node pnodes)))]
                          (when-not (str/blank? s)
                            (str "<p class=\"syn-para\">" s "</p>"))))
                      paras)]
    (when (seq p-htmls)
      (str "<div class=\"syn-essay\">" (apply str p-htmls) "</div>"))))

(defn- strip-syn-prefix
  "Strip leading `<b>Syn.</b> — ` from `<syn>` children."
  [syn-chs]
  (let [v (vec syn-chs)
        v (if (and (seq v) (vector? (first v)) (= "b" (first (first v)))
                   (re-matches #"(?i)syn\.?" (str/trim (g/node->text (first v)))))
            (subvec v 1)
            v)
        v (if (and (seq v) (string? (first v)))
            (assoc v 0 (str/replace (first v) #"^\s*[—–-]+\s*" ""))
            v)]
    v))

(defn- syn-is-group-heading?
  "True when `<syn>` is actually the group heading for a following `<usage>` essay
   (e.g. `Abolish`: `Syn. — To <er>Abolish</er>, <er>Repeal</er>, ...`, or
   `Conviction`: `Syn. — <er>Conviction</er>; <er>persuasion</er>.`) rather than
   a plain semicolon-separated synonym list."
  [syn-chs]
  (let [stripped (strip-syn-prefix syn-chs)
        txt      (str/trim (g/node->text (into ["p"] stripped)))
        er-cnt   (count (filter #(= "er" (node-tag %)) stripped))
        only-er? (and (>= er-cnt 2)
                      (every? (fn [n]
                                (or (= "er" (node-tag n))
                                    (and (string? n)
                                         (re-matches #"(?i)[\s,;.\-—–]*(?:to\s+)?" n))))
                              stripped))]
    (and (<= (count txt) 160)
         (or only-er?
             (and (pos? er-cnt)
                  (str/includes? txt ",")
                  (not (str/includes? txt ";")))))))

(defn- split-syn-trailing-heading
  "When `<syn>` contains BOTH a synonym list AND a trailing ` — <er>A</er>, <er>B</er>.`
   group heading for a following `<usage>` (e.g. `Innuendo`, `obliging`, `Risible`),
   return `[list-nodes hdr-nodes]`; otherwise `[syn-chs nil]`."
  [syn-chs]
  (let [v (vec syn-chs)
        split-idx (first (keep-indexed
                           (fn [i n]
                             (when (and (pos? i)
                                        (string? n)
                                        (re-find #"[;,\s][—–]\s*(?:To\s+)?$" n)
                                        (= "er" (node-tag (get v (inc i)))))
                               i))
                           v))]
    (if split-idx
      (let [s (nth v split-idx)
            m (re-find #"^(.*)[;,]?\s*[—–]\s*((?:To\s+)?)$" s)
            before (nth m 1)
            after  (nth m 2)
            l (conj (subvec v 0 split-idx) (str (str/replace before #"[;,.\s]+$" "") "."))
            h (into (if (str/blank? after) [] [after]) (subvec v (inc split-idx)))]
        (if (syn-is-group-heading? h)
          [l h]
          [v nil]))
      [v nil])))

(defn- split-syn-inline-essay
  "Some `<syn>` nodes contain BOTH a semicolon list AND an inline essay separated by ` — `
   (e.g. `Care`), or ONLY an essay (e.g. `Abase`, `Addict`, `Indecorum`). Split into `[list-nodes essay-nodes]`."
  [syn-chs]
  ;; Look for a string node containing `. — ` or `; ... . — `
  (let [v (vec syn-chs)
        split-idx (first (keep-indexed
                           (fn [i n]
                             (when (and (pos? i) (string? n) (re-find #"\.\s*[—–]\s*" n))
                               i))
                           v))]
    (if split-idx
      (let [s (nth v split-idx)
            [before after] (str/split s #"\.\s*[—–]\s*" 2)
            l (conj (subvec v 0 split-idx) (str before "."))
            e (into (if (str/blank? after) [] [after]) (subvec v (inc split-idx)))]
        [l e])
      (let [stripped (strip-syn-prefix v)
            full-txt (str/trim (g/node->text (into ["p"] stripped)))
            first-dot (.indexOf ^String full-txt ". ")
            before-dot (if (pos? first-dot) (subs full-txt 0 first-dot) full-txt)]
        (cond
          ;; Long `<syn>` starting with a comma-separated `<er>` heading + essay (e.g. `Addict`, `Abase`)
          (and (> (count full-txt) 180)
               (pos? first-dot)
               (<= first-dot 140)
               (not (str/includes? before-dot ";"))
               (some #(= "er" (node-tag %)) (take 6 stripped)))
          [nil stripped]

          ;; Long `<syn>` that is pure essay prose with `<xex>` and no heading (e.g. `Indecorum`)
          (and (> (count full-txt) 180)
               (some #(= "xex" (node-tag %)) stripped)
               (not (some #(= "er" (node-tag %)) (take 4 stripped))))
          [nil stripped]

          :else
          [v nil])))))

(defn- render-synonym-section
  "Render one or more `synonym` paragraphs with:
   1. Dot-separated quiet clickable synonym list,
   2. Calm semibold group heading (`To conquer, vanquish, subdue, ...`),
   3. Paragraph-broken essay with semibold italic lead-in words."
  [paragraphs self-set link-fn]
  (let [blocks
        (keep
          (fn [p]
            (let [body (:body p)
                  syn-node   (first (filter #(= "syn" (node-tag %)) body))
                  usage-node (first (filter #(= "usage" (node-tag %)) body))
                  rj-nodes   (filter #(= "rj" (node-tag %)) body)
                  syn-chs    (when syn-node
                               (if (map? (second syn-node)) (nnext syn-node) (rest syn-node)))
                  usage-chs  (when usage-node
                               (let [u (vec (if (map? (second usage-node)) (nnext usage-node) (rest usage-node)))]
                                 (if (seq rj-nodes)
                                   (into u (interleave (repeat " ") rj-nodes))
                                   u)))
                  ;; Check if `<syn>` itself is the group heading for `<usage>` (e.g. Abolish, Attack, Conviction)
                  syn-as-hdr? (and syn-chs usage-chs (syn-is-group-heading? syn-chs))
                  ;; Check if `<syn>` has a list + trailing ` — <er>, <er>.` heading for `<usage>` (e.g. Innuendo, Risible)
                  [syn-list-part trailing-hdr]
                  (if (and syn-chs usage-chs (not syn-as-hdr?))
                    (split-syn-trailing-heading syn-chs)
                    [syn-chs nil])
                  [list-nodes inline-essay]
                  (when (and syn-list-part (not syn-as-hdr?))
                    (if trailing-hdr
                      [syn-list-part nil]
                      (split-syn-inline-essay syn-list-part)))
                  raw-essay   (or usage-chs inline-essay)
                  [see-nodes essay-nodes] (if raw-essay (split-leading-see raw-essay) [nil nil])
                  list-html   (when (seq list-nodes) (render-syn-list-html list-nodes link-fn))
                  see-html    (when (seq see-nodes)
                                (let [raw (clean-rendered-html (apply str (map #(render-node % link-fn) see-nodes)))]
                                  (when-not (str/blank? raw)
                                    (str "<p class=\"syn-see\">" raw "</p>"))))
                  essay-html  (when (seq essay-nodes)
                                (let [strip-dash (fn [ns]
                                                   (let [v (vec (drop-while #(and (string? %) (str/blank? %)) ns))]
                                                     (if (and (seq v) (string? (first v)))
                                                       (let [s (str/replace (first v) #"^\s*[—–-]+\s*" "")]
                                                         (if (str/blank? s) (subvec v 1) (assoc v 0 s)))
                                                       v)))
                                      [hdr-nodes body-nodes]
                                      (cond
                                        syn-as-hdr?  [(strip-syn-prefix syn-chs) (strip-dash essay-nodes)]
                                        trailing-hdr [trailing-hdr (strip-dash essay-nodes)]
                                        :else        (split-essay-heading essay-nodes))]
                                  (if hdr-nodes
                                    (let [{:keys [html words]} (render-essay-heading hdr-nodes self-set link-fn)
                                          body-html (render-essay-body body-nodes words link-fn)]
                                      (str html (or body-html "")))
                                    (render-essay-body body-nodes #{} link-fn))))
                  combined    (str (or list-html "") (or see-html "") (or essay-html ""))]
              (if-not (str/blank? combined)
                combined
                ;; Fallback for non-standard synonym paragraphs
                (let [raw (clean-rendered-html (apply str (map #(render-node % link-fn) body)))]
                  (when-not (str/blank? raw)
                    (str "<p class=\"sec-item p-synonym\">" raw "</p>"))))))
          paragraphs)]
    (when (seq blocks)
      (str "<div class=\"sec sec-syn\">"
           "<h3 class=\"sec-label\">Synonyms</h3>"
           "<div class=\"sec-body\">" (apply str blocks) "</div>"
           "</div>"))))

(defn- split-cs-phrases
  "Split `<cs>` children into `{:intro [...] :items [[...] ...]}` whenever `—` precedes
   a `<col>` or `<mcol>` node (uncrowding multi-phrase blocks like `Duck`, `Meridian`, `Salmon`)."
  [cs-nodes]
  (let [;; Collect optional leading intro string before the very first <col>/<mcol>
        [intro rest-nodes]
        (loop [xs (seq cs-nodes) acc []]
          (if-not xs
            [nil cs-nodes]
            (let [n (first xs)
                  t (node-tag n)]
              (if (#{"col" "mcol"} t)
                (let [trimmed (remove #(and (string? %) (re-matches #"^[\s—–-]+$" %)) acc)]
                  [(when (seq trimmed) (vec trimmed)) (vec xs)])
                (recur (next xs) (conj acc n))))))
        ;; Split `rest-nodes` into separate phrase items at `—` before `<col>` or `<mcol>`
        items
        (loop [xs   (seq rest-nodes)
               items []
               curr  []]
          (if-not xs
            (cond-> items (seq curr) (conj curr))
            (let [n  (first xs)
                  nx (second xs)
                  nt (node-tag nx)]
              (if (and (string? n)
                       (re-find #"[—–]\s*$" n)
                       (#{"col" "mcol"} nt))
                (let [before (str/replace n #"\s*[—–]\s*$" "")
                      curr'  (cond-> curr (not (str/blank? before)) (conj before))]
                  (recur (next xs)
                         (cond-> items (seq curr') (conj curr'))
                         []))
                (recur (next xs) items (conj curr n))))))]
    {:intro intro :items items}))

(defn- render-phrase-nodes
  "Render one phrase item cleanly (breaking secondary `<sd>` like `(b)` onto a new line)."
  [nodes link-fn]
  (let [;; Strip any leading `— ` or trailing ` —` on edge string nodes
        v (vec nodes)
        v (if (and (seq v) (string? (first v)))
            (assoc v 0 (str/replace (first v) #"^\s*[—–]\s*" ""))
            v)
        v (if (and (seq v) (string? (peek v)))
            (assoc v (dec (count v)) (str/replace (peek v) #"\s*[—–]\s*$" ""))
            v)
        seen-cd? (atom false)
        rendered (apply str
                        (map (fn [n]
                               (let [t (node-tag n)]
                                 (when (= t "cd") (reset! seen-cd? true))
                                 (if (and (= t "sd") @seen-cd?)
                                   (str "<br class=\"sd-br\"/><b class=\"sd\">"
                                        (escape-xml (g/node->text n))
                                        "</b>")
                                   (render-node n link-fn))))
                             v))]
    (clean-rendered-html rendered)))

(defn- render-collocation-section
  "Render `collocation` paragraphs semantically: intro as `<p class=\"phrase-intro\">`,
   phrases as `<ul class=\"phrase-list\"><li class=\"phrase-item\">...</li></ul>`."
  [paragraphs link-fn]
  (let [entries
        (mapcat
          (fn [p]
            (let [body (:body p)]
              (mapcat
                (fn [n]
                  (let [t (node-tag n)]
                    (cond
                      (= t "cs")
                      (let [chs (if (map? (second n)) (nnext n) (rest n))
                            {:keys [intro items]} (split-cs-phrases chs)
                            intro-el (when (seq intro)
                                       (let [s (clean-rendered-html (apply str (map #(render-node % link-fn) intro)))]
                                         (when-not (str/blank? s)
                                           {:kind :intro :html (str "<p class=\"phrase-intro\">" s "</p>")})))
                            item-els (keep (fn [it]
                                             (let [s (render-phrase-nodes it link-fn)]
                                               (when-not (str/blank? s)
                                                 {:kind :item :html (str "<li class=\"phrase-item\">" s "</li>")})))
                                           items)]
                        (cond-> (vec item-els)
                          intro-el (as-> v (into [intro-el] v))))

                      (= t "note")
                      (let [s (clean-rendered-html (render-node n link-fn))
                            s (str/replace s #"^<span class=\"note\">☞\s*" "<span class=\"note\">")]
                        (when-not (str/blank? s)
                          [{:kind :intro :html (str "<p class=\"phrase-intro\">" s "</p>")}]))

                      (and (string? n) (re-matches #"^[\s—–-]+$" n))
                      nil

                      :else
                      (let [s (clean-rendered-html (render-node n link-fn))]
                        (when-not (str/blank? s)
                          [{:kind :item :html (str "<li class=\"phrase-item\">" s "</li>")}])))))
                body)))
          paragraphs)
        blocks
        (map (fn [grp]
               (if (= :item (:kind (first grp)))
                 (str "<ul class=\"phrase-list\">" (apply str (map :html grp)) "</ul>")
                 (apply str (map :html grp))))
             (partition-by :kind entries))]
    (when (seq blocks)
      (str "<div class=\"sec sec-collocation\">"
           "<h3 class=\"sec-label\">Phrases</h3>"
           "<div class=\"sec-body\">" (apply str blocks) "</div>"
           "</div>"))))

(defn- render-wordform-section
  "Render `wordform` paragraphs (`Related Forms`), splitting `—`-separated `<wf>` forms
   into dot-separated semantic `<span class=\"wf-item\">` items."
  [paragraphs link-fn]
  (let [items
        (mapcat
          (fn [p]
            (let [body (:body p)
                  ;; Unwrap `<wordforms>` if present
                  flat (mapcat (fn [n]
                                 (if (= "wordforms" (node-tag n))
                                   (if (map? (second n)) (nnext n) (rest n))
                                   [n]))
                               body)
                  ;; Split on strings containing `—` before a `<wf>`
                  chunks (loop [xs (seq flat) acc [] curr []]
                           (if-not xs
                             (cond-> acc (seq curr) (conj curr))
                             (let [n (first xs)
                                   nx (second xs)]
                               (if (and (string? n)
                                        (re-find #"[—–]\s*$" n)
                                        (= "wf" (node-tag nx)))
                                 (let [before (str/replace n #"\s*[—–]\s*$" "")
                                       curr'  (cond-> curr (not (str/blank? before)) (conj before))]
                                   (recur (next xs) (cond-> acc (seq curr') (conj curr')) []))
                                 (recur (next xs) acc (conj curr n))))))]
              (keep (fn [ch]
                      (let [v (vec ch)
                            v (if (and (seq v) (string? (first v)))
                                (assoc v 0 (str/replace (first v) #"^\s*[—–]\s*" ""))
                                v)
                            s (clean-rendered-html (apply str (map #(render-node % link-fn) v)))
                            s (str/replace s #"\.$" "")]
                        (when-not (str/blank? s)
                          (str "<span class=\"wf-item\">" s "</span>"))))
                    chunks)))
          paragraphs)]
    (when (seq items)
      (str "<div class=\"sec sec-wordform\">"
           "<h3 class=\"sec-label\">Related Forms</h3>"
           "<p class=\"wf-list\">"
           (str/join "<span class=\"wf-sep\"> · </span>" items)
           "</p>"
           "</div>"))))

(defn- render-extra-section
  [kind paragraphs self-set link-fn]
  (case kind
    "synonym"     (render-synonym-section paragraphs self-set link-fn)
    "collocation" (render-collocation-section paragraphs link-fn)
    "wordform"    (render-wordform-section paragraphs link-fn)
    (let [label (case kind
                  "note" "Note"
                  nil)
          items (keep (fn [p]
                        (let [raw (clean-rendered-html (apply str (map #(render-node % link-fn) (:body p))))
                              raw (if (= kind "note")
                                    (str/replace raw #"^<span class=\"note\">☞\s*" "<span class=\"note\">")
                                    raw)]
                          (when-not (str/blank? raw)
                            (str "<p class=\"sec-item p-" (or kind "other") "\">" raw "</p>"))))
                      paragraphs)]
      (when (seq items)
        (str "<div class=\"sec sec-" (or kind "other") "\">"
             (when label (str "<h3 class=\"sec-label\">" label "</h3>"))
             "<div class=\"sec-body\">" (apply str items) "</div>"
             "</div>")))))

(defn render-entry-html
  "Render a full dictionary entry to clean, semantic XHTML that reads naturally even with
   zero CSS (`<h2>`, `<h3>`, `<h4>`, `<p>`, `<ol><li>`, `<ul><li>`, `<blockquote>`, `<b>`, `<i>`,
   `<small>`, `<cite>`), and layers cleanly with Apple/MDict/StarDict stylesheets."
  ([entry link-fn]
   (render-entry-html entry link-fn {:target :apple}))
  ([entry link-fn {:keys [target] :or {target :apple}}]
   (let [title   (first (:entries entry))
         inh-pr  (when (:pr_inherited entry) (first (:pronunciations entry)))
         ps      (:paragraphs entry)
         p0      (first ps)
         rest-ps (rest ps)
         title-el (when (= target :apple)
                    (str "<h1 class=\"title\">" (escape-xml (or title "")) "</h1>"))]
     (if (= "head" (:kind p0))
       (let [{:keys [header ety sense]} (split-head-body (:body p0))
             header-html (render-header-block header inh-pr link-fn)
             origin-html (render-origin-block ety link-fn)
             ;; Build senses list (attaching each `quote` paragraph to the immediately preceding sense)
             ;; and collect trailing extra sections (synonyms, collocations, notes, wordforms)
             [sn0 sense0-nodes] (extract-leading-sn sense)
             init-senses (if (or sn0 (some #(not (and (string? %) (str/blank? %))) sense0-nodes))
                           [{:sn sn0 :nodes sense0-nodes :quotes []}]
                           [])
             {:keys [senses extras]}
             (reduce
               (fn [{:keys [senses extras]} p]
                 (case (:kind p)
                   "sense"
                   (let [[sn sn-nodes] (extract-leading-sn (:body p))]
                     {:senses (conj senses {:sn sn :nodes sn-nodes :quotes []})
                      :extras extras})

                   "quote"
                   (if (seq senses)
                     {:senses (update-in senses [(dec (count senses)) :quotes] conj (:body p))
                      :extras extras}
                     {:senses [{:sn nil :nodes [] :quotes [(:body p)]}]
                      :extras extras})

                   ;; synonym, collocation, note, wordform, other
                   {:senses senses
                    :extras (conj extras p)}))
               {:senses init-senses :extras []}
               rest-ps)
             senses-html (when (seq senses)
                           (render-senses-block senses link-fn))
             ;; Group consecutive extra paragraphs of the same kind under one section header
             self-set     (set (map #(str/lower-case (str/trim %)) (:entries entry)))
             extra-groups (partition-by :kind extras)
             extras-html  (apply str (keep #(render-extra-section (:kind (first %)) % self-set link-fn) extra-groups))]
         (str "<div class=\"entry\">"
              (or title-el "")
              header-html
              (or origin-html "")
              (or senses-html "")
              extras-html
              "</div>"))
       ;; Fallback for rare entries whose first paragraph isn't `head`
       (let [p-htmls (keep (fn [p]
                             (let [clean (clean-rendered-html (apply str (map #(render-node % link-fn) (:body p))))]
                               (when-not (str/blank? clean)
                                 (str "<p class=\"p p-" (or (:kind p) "other") "\">" clean "</p>"))))
                           ps)]
         (str "<div class=\"entry\">"
              (or title-el "")
              (apply str p-htmls)
              "</div>"))))))

(defn entry-inflections
  "Extract plural (<plw>) and verb conjugation (<conjf>) index terms from the entry's head paragraph."
  [entry]
  (let [p0 (first (:paragraphs entry))
        body-node (into ["p"] (:body p0))
        forms (->> (g/find-tags body-node #{"plw" "conjf"})
                   (map g/node->text)
                   (map #(-> % (str/replace #"[·′″‖\"*`]" "") str/trim))
                   (remove #(or (str/blank? %) (< (count %) 2) (> (count %) 50))))
        entry-set (set (map str/lower-case (:entries entry)))]
    (vec (distinct (remove #(contains? entry-set (str/lower-case %)) forms)))))

;;; ============================================================================
;;; 3. Apple Dictionary Exporter (XML + CSS + Info.plist + Makefile)
;;; ============================================================================

(def ^:private apple-css
  (str/join
    "\n"
    ["@charset \"UTF-8\";"
     "@namespace d url(http://www.apple.com/DTDs/DictionaryService-1.0.rng);"
     ""
     ":root {"
     "  color-scheme: light dark;"
     "  --bg: #F6F2E9;"
     "  --fg: #201D18;"
     "  --fg-head: #181510;"
     "  --fg-strong: #201D18;"
     "  --fg-secondary: #4A453C;"
     "  --fg-quote: #3A362F;"
     "  --fg-pos: #5E584D;"
     "  --fg-muted: #6F685C;"
     "  --fg-author: #6F685C;"
     "  --fg-syn: #2F2B24;"
     "  --syn-underline: #CFC6B5;"
     "  --syn-sep: #A29A8B;"
     "  --accent: #8E3A1E;"
     "  --accent-hover: #6E2A12;"
     "  --mark: #8E3A1E;"
     "  --border: #E2DBCC;"
     "  --serif: 'Source Serif 4', 'Iowan Old Style', Charter, Georgia, serif;"
     "  --sans: 'Source Sans 3', -apple-system, BlinkMacSystemFont, 'Helvetica Neue', sans-serif;"
     "}"
     ""
     "@media (prefers-color-scheme: dark) {"
     "  :root {"
     "    --bg: #1A1917;"
     "    --fg: #ECE6DB;"
     "    --fg-head: #F4EFE6;"
     "    --fg-strong: #F2EDE3;"
     "    --fg-secondary: #C3BCAF;"
     "    --fg-quote: #BDB6A9;"
     "    --fg-pos: #B9B2A5;"
     "    --fg-muted: #8F897E;"
     "    --fg-author: #9C968A;"
     "    --fg-syn: #D2CBBF;"
     "    --syn-underline: #4A463F;"
     "    --syn-sep: #5A564E;"
     "    --accent: #E2AC67;"
     "    --accent-hover: #F3C589;"
     "    --mark: #D9826A;"
     "    --border: #2E2C28;"
     "  }"
     "}"
     ""
     "html, body {"
     "  margin: 0;"
     "  padding: 0;"
     "  background-color: var(--bg);"
     "  color: var(--fg);"
     "  font-family: var(--serif);"
     "  font-size: 16px;"
     "  line-height: 1.6;"
     "  -webkit-font-smoothing: antialiased;"
     "}"
     ""
     "body {"
     "  padding: 20px 26px 28px;"
     "}"
     ""
     "html.apple_client-panel,"
     "html.apple_client-panel body {"
     "  background-color: transparent;"
     "  padding: 10px 14px 16px;"
     "  font-size: 14.5px;"
     "}"
     ""
     "d\\:entry {"
     "  display: block;"
     "}"
     ""
     ".entry {"
     "  max-width: 720px;"
     "  margin-bottom: 28px;"
     "}"
     ""
     "h1.title { display: none; }"
     ""
     "/* === Header === */"
     ".entry-head {"
     "  margin-bottom: 4px;"
     "}"
     ""
     "h2.hw-line {"
     "  margin: 0;"
     "  font-weight: 400;"
     "  display: flex;"
     "  flex-wrap: wrap;"
     "  align-items: baseline;"
     "  gap: 0 4px;"
     "  line-height: 1.12;"
     "}"
     ""
     ".hw {"
     "  font-size: 30px;"
     "  font-weight: 600;"
     "  letter-spacing: -0.015em;"
     "  color: var(--fg-head);"
     "}"
     ""
     "html.apple_client-panel .hw {"
     "  font-size: 22px;"
     "}"
     ""
     ".foreign {"
     "  color: var(--fg-muted);"
     "  font-size: 20px;"
     "  margin-right: 4px;"
     "}"
     ""
     ".hw-sep { color: var(--fg-muted); font-size: 22px; }"
     ".mhw-pr { font-size: 16px; color: var(--fg-secondary); margin-left: 6px; font-weight: 400; }"
     ""
     ".meta-sep, .infl-sep, .wf-sep, .infl-br, .paren { display: none; }"
     ""
     "p.meta-line {"
     "  display: flex;"
     "  flex-wrap: wrap;"
     "  align-items: baseline;"
     "  gap: 6px 14px;"
     "  margin: 8px 0 0;"
     "}"
     ""
     ".pr {"
     "  font-size: 16px;"
     "  color: var(--fg-secondary);"
     "  letter-spacing: 0.01em;"
     "}"
     ""
     ".pr.inherited { opacity: 0.82; }"
     ""
     "em.pos {"
     "  font-family: var(--sans);"
     "  font-style: normal;"
     "  font-size: 11.5px;"
     "  font-weight: 600;"
     "  letter-spacing: 0.1em;"
     "  text-transform: uppercase;"
     "  color: var(--fg-pos);"
     "}"
     ""
     "p.infl-line {"
     "  display: flex;"
     "  flex-wrap: wrap;"
     "  column-gap: 24px;"
     "  row-gap: 6px;"
     "  align-items: baseline;"
     "  margin: 9px 0 0;"
     "  line-height: 1.45;"
     "  color: var(--fg-secondary);"
     "}"
     ""
     ".infl-item {"
     "  display: inline;"
     "}"
     ""
     ".infl-forms {"
     "  font-size: 15.5px;"
     "  color: var(--fg-secondary);"
     "}"
     ""
     "small.infl-pos {"
     "  font-family: var(--sans);"
     "  font-size: 12.5px;"
     "  color: var(--fg-muted);"
     "  margin-left: 4px;"
     "}"
     ""
     ".infl-note {"
     "  flex-basis: 100%;"
     "  font-size: 13.5px;"
     "  color: var(--fg-muted);"
     "}"
     ""
     "b.conjf, b.plw {"
     "  font-weight: 600;"
     "  color: var(--fg-strong);"
     "}"
     ""
     "p.infl-line .pr { font-size: 13.5px; color: var(--fg-muted); }"
     ".plu i { font-family: var(--sans); font-style: normal; font-size: 12.5px; color: var(--fg-muted); }"
     ""
     "/* === Sections (Origin, Synonyms, Phrases, Note) === */"
     ".sec {"
     "  margin-top: 20px;"
     "  padding-top: 13px;"
     "  border-top: 1px solid var(--border);"
     "}"
     ""
     ".sec-origin {"
     "  margin-top: 16px;"
     "  padding-top: 12px;"
     "}"
     ""
     "h3.sec-label {"
     "  margin: 0 0 6px;"
     "  font-family: var(--sans);"
     "  font-size: 10.5px;"
     "  font-weight: 600;"
     "  letter-spacing: 0.14em;"
     "  text-transform: uppercase;"
     "  color: var(--fg-muted);"
     "}"
     ""
     "p.ety-body {"
     "  margin: 0;"
     "  font-size: 14px;"
     "  line-height: 1.62;"
     "  color: var(--fg-secondary);"
     "}"
     ""
     ".ets { font-style: italic; }"
     ".grk { font-family: 'New Athena Unicode', 'Gentium Plus', var(--serif); }"
     ""
     "/* === Senses === */"
     ".senses {"
     "  margin: 18px 0 0;"
     "  padding: 14px 0 0;"
     "  border-top: 1px solid var(--border);"
     "}"
     ""
     "ol.senses-list {"
     "  list-style: none;"
     "  margin: 0;"
     "  padding: 0;"
     "}"
     ""
     "ol.senses-list > li.sense.numbered {"
     "  position: relative;"
     "  padding-left: 32px;"
     "  margin: 0 0 20px 0;"
     "}"
     ""
     "ol.senses-list > li.sense.numbered:last-child {"
     "  margin-bottom: 0;"
     "}"
     ""
     "ol.senses-list > li.sense.numbered::before {"
     "  content: attr(data-sn);"
     "  position: absolute;"
     "  left: 0;"
     "  top: 2px;"
     "  width: 28px;"
     "  font-family: var(--sans);"
     "  font-size: 14px;"
     "  font-weight: 700;"
     "  color: var(--accent);"
     "}"
     ""
     ".sense.single {"
     "  margin: 0 0 20px 0;"
     "}"
     ""
     ".sense.single:last-child {"
     "  margin-bottom: 0;"
     "}"
     ""
     "p.sense-text {"
     "  margin: 0;"
     "  font-size: 16.5px;"
     "  line-height: 1.58;"
     "  color: var(--fg);"
     "}"
     ""
     "html.apple_client-panel p.sense-text {"
     "  font-size: 14.5px;"
     "  line-height: 1.52;"
     "}"
     ""
     ".def { color: var(--fg); }"
     ".ex { font-style: italic; color: var(--fg-strong); }"
     ".as { color: var(--fg-secondary); }"
     ".as .ex { color: var(--fg-strong); }"
     ""
     "small.fld {"
     "  font-family: var(--sans);"
     "  font-size: 10.5px;"
     "  font-weight: 600;"
     "  letter-spacing: 0.09em;"
     "  text-transform: uppercase;"
     "  color: var(--fg-muted);"
     "  margin-right: 4px;"
     "}"
     ""
     "small.mark {"
     "  font-family: var(--sans);"
     "  font-size: 10.5px;"
     "  font-weight: 600;"
     "  letter-spacing: 0.09em;"
     "  text-transform: uppercase;"
     "  color: var(--mark);"
     "  margin-left: 4px;"
     "}"
     ""
     "small.fld i, small.mark i { font-style: normal; }"
     ""
     "b.sd {"
     "  font-family: var(--sans);"
     "  font-size: 12.5px;"
     "  font-weight: 700;"
     "  color: var(--accent);"
     "}"
     ""
     "/* === Quotes === */"
     "blockquote.quotes {"
     "  margin: 12px 0 0;"
     "  padding: 0 0 0 20px;"
     "  border: 0;"
     "}"
     ""
     "p.quote-row {"
     "  margin: 0 0 6px 0;"
     "  font-size: 14.5px;"
     "  line-height: 1.55;"
     "  color: var(--fg-quote);"
     "}"
     ""
     "p.quote-row:last-child {"
     "  margin-bottom: 0;"
     "}"
     ""
     ".quote-text {"
     "  color: var(--fg-quote);"
     "}"
     ""
     ".qex { font-style: italic; color: var(--fg-strong); }"
     ""
     ".quote-au {"
     "  margin-left: 0.15em;"
     "}"
     ""
     "cite.au {"
     "  font-family: var(--serif);"
     "  font-style: normal;"
     "  font-weight: 400;"
     "  color: var(--fg-author);"
     "  white-space: nowrap;"
     "}"
     ""
     "p.sense-text .rj {"
     "  margin-left: 0.3em;"
     "}"
     ""
     "/* === Extra sections === */"
     ".sec-body {"
     "  font-size: 14.5px;"
     "  line-height: 1.58;"
     "  color: var(--fg-secondary);"
     "}"
     ""
     "p.sec-item { margin: 0 0 8px 0; }"
     "p.sec-item:last-child { margin-bottom: 0; }"
     ""
     ".sec-syn .sec-body {"
     "  color: var(--fg-syn);"
     "}"
     ""
     "p.syn-list {"
     "  margin: 0;"
     "  font-size: 15.5px;"
     "  line-height: 1.75;"
     "  color: var(--fg-syn);"
     "}"
     ""
     "p.syn-see {"
     "  margin: 6px 0 0;"
     "  font-size: 14px;"
     "  color: var(--fg-muted);"
     "}"
     ""
     ".syn-sep {"
     "  color: var(--syn-sep);"
     "  user-select: none;"
     "}"
     ""
     ".sec-syn a.syn-link {"
     "  color: var(--fg-syn);"
     "  text-decoration: underline;"
     "  text-decoration-color: var(--syn-underline);"
     "  text-underline-offset: 4px;"
     "}"
     ""
     ".sec-syn a.syn-link:hover {"
     "  color: var(--accent);"
     "  text-decoration-color: var(--accent);"
     "}"
     ""
     "h4.syn-group {"
     "  margin: 22px 0 0;"
     "  font-size: 17.5px;"
     "  font-weight: 600;"
     "  line-height: 1.35;"
     "  color: var(--fg-strong);"
     "}"
     ""
     "h4.syn-group a.syn-link {"
     "  color: var(--fg-strong);"
     "}"
     ""
     ".syn-self {"
     "  color: var(--fg-strong);"
     "}"
     ""
     ".syn-essay {"
     "  margin-top: 14px;"
     "  font-size: 15.5px;"
     "  line-height: 1.65;"
     "  color: var(--fg-syn);"
     "}"
     ""
     "p.syn-para {"
     "  margin: 0 0 12px 0;"
     "}"
     ""
     "p.syn-para:last-child {"
     "  margin-bottom: 0;"
     "}"
     ""
     "b.syn-lead, b.syn-lead i {"
     "  font-style: italic;"
     "  font-weight: 600;"
     "  color: var(--fg-strong);"
     "}"
     ""
     "p.phrase-intro {"
     "  margin: 0 0 10px 0;"
     "  font-size: 14.5px;"
     "  line-height: 1.58;"
     "  color: var(--fg-secondary);"
     "}"
     ""
     "ul.phrase-list {"
     "  list-style: none;"
     "  margin: 0;"
     "  padding: 0;"
     "}"
     ""
     "li.phrase-item {"
     "  margin: 0;"
     "  padding: 9px 0;"
     "  border-bottom: 1px solid var(--border);"
     "  font-size: 15px;"
     "  line-height: 1.58;"
     "  color: var(--fg);"
     "}"
     ""
     "li.phrase-item:first-child { padding-top: 2px; }"
     "li.phrase-item:last-child { border-bottom: none; padding-bottom: 0; }"
     ""
     "p.wf-list {"
     "  margin: 0;"
     "  display: flex;"
     "  flex-wrap: wrap;"
     "  column-gap: 24px;"
     "  row-gap: 6px;"
     "  align-items: baseline;"
     "  font-size: 15px;"
     "  line-height: 1.58;"
     "  color: var(--fg-secondary);"
     "}"
     ""
     ".wf-item {"
     "  font-size: 15px;"
     "  color: var(--fg-secondary);"
     "}"
     ""
     "b.col, b.wf { font-weight: 600; color: var(--fg-strong); }"
     ".spn { font-style: italic; }"
     ".sc { font-variant-caps: small-caps; letter-spacing: 0.03em; }"
     ""
     "a.er {"
     "  color: var(--accent);"
     "  text-decoration: none;"
     "  font-variant-caps: small-caps;"
     "  letter-spacing: 0.04em;"
     "}"
     ""
     "a.er:hover {"
     "  color: var(--accent-hover);"
     "  text-decoration: underline;"
     "}"
     ""
     ".unk { color: var(--fg-muted); }"
     ".p { margin: 0 0 8px 0; }"]))

(def ^:private apple-plist
  (str/join
    "\n"
    ["<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
     "<!DOCTYPE plist PUBLIC \"-//Apple//DTD PLIST 1.0//EN\" \"http://www.apple.com/DTDs/PropertyList-1.0.dtd\">"
     "<plist version=\"1.0\">"
     "<dict>"
     "  <key>CFBundleDevelopmentRegion</key>"
     "  <string>English</string>"
     "  <key>CFBundleIdentifier</key>"
     "  <string>com.local.dictionary.Webster1913</string>"
     "  <key>CFBundleName</key>"
     "  <string>Webster's 1913 Unabridged</string>"
     "  <key>CFBundleShortVersionString</key>"
     "  <string>1.0</string>"
     "  <key>DCSDictionaryCopyright</key>"
     "  <string>Public Domain (Webster's Revised Unabridged Dictionary, 1913; GCIDE 0.54 + scan recovery).</string>"
     "  <key>DCSDictionaryManufacturerName</key>"
     "  <string>C. &amp; G. Merriam Co. (1913)</string>"
     "  <key>DCSDictionaryFrontMatterReferenceID</key>"
     "  <string>front_back_matter</string>"
     "  <key>DCSDictionaryUseSystemAppearance</key>"
     "  <true/>"
     "</dict>"
     "</plist>"]))

(def ^:private apple-makefile
  (str/join
    "\n"
    ["DICT_NAME = Webster1913"
     "DICT_SRC_PATH = Webster1913.xml"
     "CSS_PATH = Webster1913.css"
     "PLIST_PATH = Webster1913.plist"
     "PYTHON ?= python3"
     "BUILD_SCRIPT ?= ../../scripts/build_apple_dict.py"
     ""
     "all:"
     "\t$(PYTHON) \"$(BUILD_SCRIPT)\" $(DICT_NAME) $(DICT_SRC_PATH) $(CSS_PATH) $(PLIST_PATH) -o objects"
     ""
     "install: all"
     "\tmkdir -p \"$(HOME)/Library/Dictionaries\""
     "\trm -rf \"$(HOME)/Library/Dictionaries/Webster1913.dictionary\""
     "\tcp -R objects/Webster1913.dictionary \"$(HOME)/Library/Dictionaries/\""
     ""
     "clean:"
     "\trm -rf objects"]))

(defn export-apple-dict!
  "Export `entries` to an Apple Dictionary source bundle in `out-dir`:
   Webster1913.xml, Webster1913.css, Webster1913.plist, Makefile."
  [entries out-dir]
  (let [dir (io/file out-dir)
        xml-file (io/file dir "Webster1913.xml")
        t0 (System/nanoTime)
        index-count (atom 0)
        link-fn (fn [word] (str "x-dictionary:d:" word))]
    (.mkdirs dir)
    (spit (io/file dir "Webster1913.css") apple-css)
    (spit (io/file dir "Webster1913.plist") apple-plist)
    (spit (io/file dir "Makefile") apple-makefile)
    (with-open [w (io/writer xml-file :encoding "UTF-8")]
      (.write w "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n")
      (.write w "<d:dictionary xmlns=\"http://www.w3.org/1999/xhtml\" xmlns:d=\"http://www.apple.com/DTDs/DictionaryService-1.0.rng\">\n")
      ;; Front matter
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
          ;; Primary & variant headword indexes
          (doseq [term (distinct (:entries e))]
            (swap! index-count inc)
            (.write w "  <d:index d:value=\"")
            (.write w (escape-xml term))
            (.write w "\"/>\n"))
          ;; Inflected form indexes (plurals & verb forms -> point to headword title)
          (doseq [inf infls]
            (swap! index-count inc)
            (.write w "  <d:index d:value=\"")
            (.write w (escape-xml inf))
            (.write w "\" d:title=\"")
            (.write w (escape-xml title))
            (.write w "\"/>\n"))
          (.write w "  ")
          (.write w (render-entry-html e link-fn))
          (.write w "\n</d:entry>\n")))
      (.write w "</d:dictionary>\n"))
    {:out-dir out-dir
     :entries (count entries)
     :index-terms @index-count
     :xml-mb (/ (Math/round (/ (.length xml-file) 10485.76)) 100.0)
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
        n  (min na nb)]
    (let [ci (loop [i 0]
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
                (Long/compare ca cb)))))))))

(def ^:private stardict-css
  "CSS 2.1 companion stylesheet for StarDict readers that support `<basename>.css`
   (e.g. KOReader / MuPDF / CREngine, GoldenDict). Layers cleanly onto the semantic HTML
   and intentionally avoids hardcoded light/dark background/foreground colors so e-ink
   night mode & desktop themes work natively."
  (str/join
    "\n"
    ["@charset \"UTF-8\";"
     ""
     ".entry { margin: 0 0 0.9em 0; line-height: 1.5; }"
     "hr.homograph-sep { border: 0; border-top: 1px solid #888; margin: 1em 0; opacity: 0.35; }"
     ""
     ".entry-head { margin-bottom: 0.45em; }"
     "h2.hw-line { margin: 0; font-size: 1.35em; font-weight: bold; line-height: 1.2; }"
     ".foreign { opacity: 0.65; margin-right: 0.2em; font-weight: normal; }"
     ".mhw-pr { font-size: 0.72em; font-weight: normal; margin-left: 0.25em; }"
     ""
     "p.meta-line { margin: 0.25em 0 0; font-size: 0.92em; }"
     ".meta-sep, .infl-sep, .wf-sep { opacity: 0.55; }"
     ".pr { font-style: normal; }"
     ".pr.inherited { opacity: 0.8; }"
     "em.pos { font-style: normal; font-size: 0.84em; font-weight: bold; text-transform: uppercase; letter-spacing: 0.06em; }"
     ""
     "p.infl-line { margin: 0.25em 0 0; font-size: 0.9em; }"
     "b.conjf, b.plw { font-weight: bold; }"
     "small.infl-pos { font-size: 0.9em; opacity: 0.78; }"
     ".infl-note { font-size: 0.88em; opacity: 0.8; }"
     ""
     ".sec { margin-top: 0.8em; padding-top: 0.55em; border-top: 1px solid #888; }"
     ".sec-origin { margin-top: 0.65em; padding-top: 0.45em; }"
     "h3.sec-label { margin: 0 0 0.35em; font-size: 0.75em; font-weight: bold; text-transform: uppercase; letter-spacing: 0.1em; opacity: 0.72; }"
     "p.ety-body { margin: 0; font-size: 0.9em; line-height: 1.5; }"
     ".ets { font-style: italic; }"
     ""
     ".senses { margin-top: 0.7em; padding-top: 0.55em; border-top: 1px solid #888; }"
     "ol.senses-list { margin: 0; padding-left: 1.5em; }"
     "ol.senses-list > li.sense, .sense.single { margin: 0 0 0.65em 0; }"
     "ol.senses-list > li.sense:last-child, .sense.single:last-child { margin-bottom: 0; }"
     "p.sense-text { margin: 0; }"
     "small.fld, small.mark { font-size: 0.8em; font-weight: bold; text-transform: uppercase; letter-spacing: 0.05em; opacity: 0.78; }"
     "small.fld i, small.mark i { font-style: normal; }"
     "small.fld .paren, small.mark .paren { display: none; }"
     "b.sd { font-weight: bold; }"
     ".ex, .qex, .spn { font-style: italic; }"
     ""
     "blockquote.quotes { margin: 0.4em 0 0 0; padding: 0 0 0 1.1em; border: 0; }"
     "p.quote-row { margin: 0 0 0.3em 0; font-size: 0.92em; line-height: 1.45; }"
     "p.quote-row:last-child { margin-bottom: 0; }"
     "cite.au { font-style: normal; opacity: 0.78; }"
     ""
     "p.syn-list { margin: 0; line-height: 1.6; }"
     "p.syn-see { margin: 0.3em 0 0 0; font-size: 0.9em; }"
     ".syn-sep { opacity: 0.55; }"
     "h4.syn-group { margin: 0.85em 0 0.35em 0; font-size: 1.05em; font-weight: bold; }"
     "p.syn-para { margin: 0 0 0.55em 0; }"
     "p.syn-para:last-child { margin-bottom: 0; }"
     "b.syn-lead, b.syn-lead i { font-style: italic; font-weight: bold; }"
     ""
     "p.phrase-intro { margin: 0 0 0.4em 0; font-size: 0.92em; }"
     "ul.phrase-list { list-style: none; margin: 0; padding: 0; }"
     "li.phrase-item { margin: 0 0 0.55em 0; padding: 0 0 0.45em 0; border-bottom: 1px solid #999; }"
     "li.phrase-item:last-child { border-bottom: none; margin-bottom: 0; padding-bottom: 0; }"
     "p.wf-list { margin: 0; }"
     "p.sec-item { margin: 0 0 0.45em 0; }"
     "b.col, b.wf { font-weight: bold; }"
     ".sc { font-variant: small-caps; }"
     "a.er { text-decoration: none; font-variant: small-caps; }"
     "a.syn-link { text-decoration: underline; }"]))

(defn- strip-diacritics-ascii
  "Strip combining diacritics and expand Latin ligatures for supplementary StarDict `.syn` aliases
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
          {:primary primary
           :homographs homographs
           :syns syns})))))

(defn export-stardict!
  "Export `entries` to StarDict 2.4.2 format in `out-dir`:
   webster1913.ifo, webster1913.idx, webster1913.syn, webster1913.dict (HTML),
   and webster1913.css (CSS 2.1 companion stylesheet for KOReader/GoldenDict).
   Homographs sharing the same primary headword are merged cleanly into one article."
  [entries out-dir & {:keys [base-name bookname]
                      :or   {base-name "webster1913"
                             bookname "Webster's 1913 Unabridged Dictionary"}}]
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
    (spit css-file stardict-css)
    ;; Step 1: write .dict sequentially and collect idx + syn metadata
    (with-open [dict-out (BufferedOutputStream. (FileOutputStream. dict-file))]
      (let [offset (atom 0)]
        (doseq [{:keys [primary homographs syns]} grouped]
          (let [html   (str/join "<hr class=\"homograph-sep\"/>"
                                 (map #(render-entry-html % link-fn {:target :stardict}) homographs))
                hbytes (.getBytes ^String html StandardCharsets/UTF_8)
                off    @offset
                len    (alength hbytes)]
            (.write dict-out hbytes)
            (swap! offset + len)
            (conj! records {:word primary
                            :wbytes (.getBytes ^String primary StandardCharsets/UTF_8)
                            :offset off
                            :length len
                            :syns syns})))))
    ;; Step 2: sort records strictly by stardict_strcmp and write .idx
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
            (conj! syn-entries {:sbytes (.getBytes ^String s StandardCharsets/UTF_8)
                                :orig-idx orig-idx}))))
      ;; Step 3: sort synonyms strictly by stardict_strcmp and write .syn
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
        ;; Step 4: write .ifo
        (let [ifo (str/join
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
                     ""])]
          (spit ifo-file ifo))
        {:out-dir out-dir
         :wordcount (count sorted-recs)
         :synwordcount (count sorted-syns)
         :idx-mb (/ (Math/round (/ (.length idx-file) 10485.76)) 100.0)
         :dict-mb (/ (Math/round (/ (.length dict-file) 10485.76)) 100.0)
         :elapsed-sec (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0)}))))

;;; ============================================================================
;;; 5. MDict Exporter (.txt + .css + title/description -> mdict-utils .mdx/.mdd)
;;; ============================================================================

(def ^:private mdict-css
  "Progressive light + dark editorial stylesheet for MDict readers (GoldenDict-ng,
   DictTango, Eudic, MDict, classic GoldenDict/QtWebKit), scoped under `.w1913`.
   Includes explicit hex fallbacks before every `var(--...)` and uses margin-based
   vertical spacing + CSS 2.1 `::before` numbering so older WebViews render cleanly too."
  (str/join
    "\n"
    ["@charset \"UTF-8\";"
     ""
     ".w1913 {"
     "  --bg: #F6F2E9;"
     "  --fg: #201D18;"
     "  --fg-head: #181510;"
     "  --fg-strong: #201D18;"
     "  --fg-secondary: #4A453C;"
     "  --fg-quote: #3A362F;"
     "  --fg-pos: #5E584D;"
     "  --fg-muted: #6F685C;"
     "  --fg-author: #6F685C;"
     "  --fg-syn: #2F2B24;"
     "  --syn-underline: #CFC6B5;"
     "  --syn-sep: #A29A8B;"
     "  --accent: #8E3A1E;"
     "  --accent-hover: #6E2A12;"
     "  --mark: #8E3A1E;"
     "  --border: #E2DBCC;"
     "  --serif: 'Source Serif 4', 'Iowan Old Style', Charter, Georgia, serif;"
     "  --sans: 'Source Sans 3', -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif;"
     "  background-color: #F6F2E9;"
     "  background-color: var(--bg);"
     "  color: #201D18;"
     "  color: var(--fg);"
     "  font-family: 'Source Serif 4', 'Iowan Old Style', Charter, Georgia, serif;"
     "  font-family: var(--serif);"
     "  font-size: 16px;"
     "  line-height: 1.6;"
     "  padding: 18px 22px 24px;"
     "  border-radius: 6px;"
     "}"
     ""
     "@media (prefers-color-scheme: dark) {"
     "  .w1913 {"
     "    --bg: #1A1917;"
     "    --fg: #ECE6DB;"
     "    --fg-head: #F4EFE6;"
     "    --fg-strong: #F2EDE3;"
     "    --fg-secondary: #C3BCAF;"
     "    --fg-quote: #BDB6A9;"
     "    --fg-pos: #B9B2A5;"
     "    --fg-muted: #8F897E;"
     "    --fg-author: #9C968A;"
     "    --fg-syn: #D2CBBF;"
     "    --syn-underline: #4A463F;"
     "    --syn-sep: #5A564E;"
     "    --accent: #E2AC67;"
     "    --accent-hover: #F3C589;"
     "    --mark: #D9826A;"
     "    --border: #2E2C28;"
     "  }"
     "}"
     ""
     "body.night .w1913, .night_mode .w1913, [data-theme=\"dark\"] .w1913 {"
     "  --bg: #1A1917;"
     "  --fg: #ECE6DB;"
     "  --fg-head: #F4EFE6;"
     "  --fg-strong: #F2EDE3;"
     "  --fg-secondary: #C3BCAF;"
     "  --fg-quote: #BDB6A9;"
     "  --fg-pos: #B9B2A5;"
     "  --fg-muted: #8F897E;"
     "  --fg-author: #9C968A;"
     "  --fg-syn: #D2CBBF;"
     "  --syn-underline: #4A463F;"
     "  --syn-sep: #5A564E;"
     "  --accent: #E2AC67;"
     "  --accent-hover: #F3C589;"
     "  --mark: #D9826A;"
     "  --border: #2E2C28;"
     "}"
     ""
     ".w1913 .entry { max-width: 720px; margin-bottom: 18px; }"
     ".w1913 .entry:last-child { margin-bottom: 0; }"
     ".w1913 hr.homograph-sep { border: 0; border-top: 1px solid #E2DBCC; border-top-color: var(--border); margin: 22px 0; }"
     ".w1913 .entry-head { margin-bottom: 4px; }"
     ".w1913 h2.hw-line { margin: 0; font-weight: 400; line-height: 1.15; }"
     ".w1913 .hw { font-size: 30px; font-weight: 600; letter-spacing: -0.015em; color: #181510; color: var(--fg-head); }"
     ".w1913 .foreign { color: #6F685C; color: var(--fg-muted); font-size: 20px; margin-right: 4px; }"
     ".w1913 .hw-sep { color: #6F685C; color: var(--fg-muted); font-size: 22px; }"
     ".w1913 .mhw-pr { font-size: 16px; color: #4A453C; color: var(--fg-secondary); margin-left: 6px; font-weight: 400; }"
     ".w1913 .meta-sep, .w1913 .infl-sep, .w1913 .wf-sep, .w1913 .infl-br, .w1913 .paren { display: none; }"
     ".w1913 p.meta-line { margin: 8px 0 0; line-height: 1.4; }"
     ".w1913 .pr { font-size: 16px; color: #4A453C; color: var(--fg-secondary); letter-spacing: 0.01em; margin-right: 14px; }"
     ".w1913 .pr.inherited { opacity: 0.82; }"
     ".w1913 em.pos { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; font-family: var(--sans); font-style: normal; font-size: 11.5px; font-weight: 600; letter-spacing: 0.1em; text-transform: uppercase; color: #5E584D; color: var(--fg-pos); }"
     ".w1913 p.infl-line { margin: 9px 0 0; line-height: 1.45; color: #4A453C; color: var(--fg-secondary); }"
     ".w1913 .infl-item { display: inline-block; margin-right: 22px; margin-bottom: 2px; }"
     ".w1913 .infl-forms { font-size: 15.5px; color: #4A453C; color: var(--fg-secondary); }"
     ".w1913 small.infl-pos { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; font-family: var(--sans); font-size: 12.5px; color: #6F685C; color: var(--fg-muted); margin-left: 4px; }"
     ".w1913 .infl-note { display: block; margin-top: 4px; font-size: 13.5px; color: #6F685C; color: var(--fg-muted); }"
     ".w1913 b.conjf, .w1913 b.plw { font-weight: 600; color: #201D18; color: var(--fg-strong); }"
     ".w1913 p.infl-line .pr { font-size: 13.5px; color: #6F685C; color: var(--fg-muted); margin-right: 0; }"
     ".w1913 .sec { margin-top: 20px; padding-top: 13px; border-top: 1px solid #E2DBCC; border-top-color: var(--border); }"
     ".w1913 .sec-origin { margin-top: 16px; padding-top: 12px; }"
     ".w1913 h3.sec-label { margin: 0 0 6px; font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; font-family: var(--sans); font-size: 10.5px; font-weight: 600; letter-spacing: 0.14em; text-transform: uppercase; color: #6F685C; color: var(--fg-muted); }"
     ".w1913 p.ety-body { margin: 0; font-size: 14px; line-height: 1.62; color: #4A453C; color: var(--fg-secondary); }"
     ".w1913 .ets { font-style: italic; }"
     ".w1913 .grk { font-family: 'New Athena Unicode', 'Gentium Plus', Georgia, serif; font-family: 'New Athena Unicode', 'Gentium Plus', var(--serif); }"
     ".w1913 .senses { margin: 18px 0 0; padding: 14px 0 0; border-top: 1px solid #E2DBCC; border-top-color: var(--border); }"
     ".w1913 ol.senses-list { list-style: none; margin: 0; padding: 0; }"
     ".w1913 ol.senses-list > li.sense.numbered { position: relative; padding-left: 32px; margin: 0 0 20px 0; }"
     ".w1913 ol.senses-list > li.sense.numbered:last-child { margin-bottom: 0; }"
     ".w1913 ol.senses-list > li.sense.numbered::before { content: attr(data-sn); position: absolute; left: 0; top: 2px; width: 28px; font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; font-family: var(--sans); font-size: 14px; font-weight: 700; color: #8E3A1E; color: var(--accent); }"
     ".w1913 .sense.single { margin: 0 0 20px 0; }"
     ".w1913 .sense.single:last-child { margin-bottom: 0; }"
     ".w1913 p.sense-text { margin: 0; font-size: 16.5px; line-height: 1.58; color: #201D18; color: var(--fg); }"
     ".w1913 .def { color: #201D18; color: var(--fg); }"
     ".w1913 .ex { font-style: italic; color: #201D18; color: var(--fg-strong); }"
     ".w1913 .as { color: #4A453C; color: var(--fg-secondary); }"
     ".w1913 .as .ex { color: #201D18; color: var(--fg-strong); }"
     ".w1913 small.fld { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; font-family: var(--sans); font-size: 10.5px; font-weight: 600; letter-spacing: 0.09em; text-transform: uppercase; color: #6F685C; color: var(--fg-muted); margin-right: 4px; }"
     ".w1913 small.mark { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; font-family: var(--sans); font-size: 10.5px; font-weight: 600; letter-spacing: 0.09em; text-transform: uppercase; color: #8E3A1E; color: var(--mark); margin-left: 4px; }"
     ".w1913 small.fld i, .w1913 small.mark i { font-style: normal; }"
     ".w1913 b.sd { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; font-family: var(--sans); font-size: 12.5px; font-weight: 700; color: #8E3A1E; color: var(--accent); }"
     ".w1913 blockquote.quotes { margin: 12px 0 0; padding: 0 0 0 20px; border: 0; }"
     ".w1913 p.quote-row { margin: 0 0 6px 0; font-size: 14.5px; line-height: 1.55; color: #3A362F; color: var(--fg-quote); }"
     ".w1913 p.quote-row:last-child { margin-bottom: 0; }"
     ".w1913 .quote-text { color: #3A362F; color: var(--fg-quote); }"
     ".w1913 .qex { font-style: italic; color: #201D18; color: var(--fg-strong); }"
     ".w1913 .quote-au { margin-left: 0.15em; }"
     ".w1913 cite.au { font-family: Georgia, serif; font-family: var(--serif); font-style: normal; font-weight: 400; color: #6F685C; color: var(--fg-author); white-space: nowrap; }"
     ".w1913 p.sense-text .rj { margin-left: 0.3em; }"
     ".w1913 .sec-body { font-size: 14.5px; line-height: 1.58; color: #4A453C; color: var(--fg-secondary); }"
     ".w1913 p.sec-item { margin: 0 0 8px 0; }"
     ".w1913 p.sec-item:last-child { margin-bottom: 0; }"
     ".w1913 .sec-syn .sec-body { color: #2F2B24; color: var(--fg-syn); }"
     ".w1913 p.syn-list { margin: 0; font-size: 15.5px; line-height: 1.75; color: #2F2B24; color: var(--fg-syn); }"
     ".w1913 p.syn-see { margin: 6px 0 0; font-size: 14px; color: #6F685C; color: var(--fg-muted); }"
     ".w1913 .syn-sep { color: #A29A8B; color: var(--syn-sep); user-select: none; }"
     ".w1913 .sec-syn a.syn-link { color: #2F2B24; color: var(--fg-syn); text-decoration: underline; text-decoration-color: #CFC6B5; text-decoration-color: var(--syn-underline); text-underline-offset: 4px; }"
     ".w1913 .sec-syn a.syn-link:hover { color: #8E3A1E; color: var(--accent); text-decoration-color: #8E3A1E; text-decoration-color: var(--accent); }"
     ".w1913 h4.syn-group { margin: 22px 0 0; font-size: 17.5px; font-weight: 600; line-height: 1.35; color: #201D18; color: var(--fg-strong); }"
     ".w1913 h4.syn-group a.syn-link { color: #201D18; color: var(--fg-strong); }"
     ".w1913 .syn-self { color: #201D18; color: var(--fg-strong); }"
     ".w1913 .syn-essay { margin-top: 14px; font-size: 15.5px; line-height: 1.65; color: #2F2B24; color: var(--fg-syn); }"
     ".w1913 p.syn-para { margin: 0 0 12px 0; }"
     ".w1913 p.syn-para:last-child { margin-bottom: 0; }"
     ".w1913 b.syn-lead, .w1913 b.syn-lead i { font-style: italic; font-weight: 600; color: #201D18; color: var(--fg-strong); }"
     ".w1913 p.phrase-intro { margin: 0 0 10px 0; font-size: 14.5px; line-height: 1.58; color: #4A453C; color: var(--fg-secondary); }"
     ".w1913 ul.phrase-list { list-style: none; margin: 0; padding: 0; }"
     ".w1913 li.phrase-item { margin: 0; padding: 9px 0; border-bottom: 1px solid #E2DBCC; border-bottom-color: var(--border); font-size: 15px; line-height: 1.58; color: #201D18; color: var(--fg); }"
     ".w1913 li.phrase-item:first-child { padding-top: 2px; }"
     ".w1913 li.phrase-item:last-child { border-bottom: none; padding-bottom: 0; }"
     ".w1913 p.wf-list { margin: 0; font-size: 15px; line-height: 1.58; color: #4A453C; color: var(--fg-secondary); }"
     ".w1913 .wf-item { display: inline-block; margin-right: 22px; margin-bottom: 2px; font-size: 15px; color: #4A453C; color: var(--fg-secondary); }"
     ".w1913 b.col, .w1913 b.wf { font-weight: 600; color: #201D18; color: var(--fg-strong); }"
     ".w1913 .spn { font-style: italic; }"
     ".w1913 .sc { font-variant-caps: small-caps; letter-spacing: 0.03em; }"
     ".w1913 a.er { color: #8E3A1E; color: var(--accent); text-decoration: none; font-variant-caps: small-caps; letter-spacing: 0.04em; }"
     ".w1913 a.er:hover { color: #6E2A12; color: var(--accent-hover); text-decoration: underline; }"
     ".w1913 .unk { color: #6F685C; color: var(--fg-muted); }"
     ".w1913 .p { margin: 0 0 8px 0; }"]))

(defn export-mdict!
  "Export `entries` to MDict source format in `out-dir`:
   webster1913.txt (MDX `</>` source), webster1913.css, assets/webster1913.css (for .mdd),
   title.html, description.html. Compile with `mdict-utils` (`mdict -a`)."
  [entries out-dir & {:keys [base-name bookname]
                      :or   {base-name "webster1913"
                             bookname "Webster's 1913 Unabridged Dictionary"}}]
  (let [dir        (io/file out-dir)
        assets-dir (io/file dir "assets")
        txt-file   (io/file dir (str base-name ".txt"))
        css-name   (str base-name ".css")
        t0         (System/nanoTime)
        link-fn    (fn [word] (str "entry://" word))
        grouped    (group-entries-by-primary entries)
        prim-lc-set (set (map #(str/lower-case (:primary %)) grouped))
        seen-redirs (java.util.HashSet.)
        redir-count (atom 0)]
    (.mkdirs assets-dir)
    (spit (io/file dir css-name) mdict-css)
    (spit (io/file assets-dir css-name) mdict-css)
    (spit (io/file dir "title.html") bookname)
    (spit (io/file dir "description.html")
          "<p><b>Webster's Revised Unabridged Dictionary (1913)</b> — built from GCIDE 0.54 (1913 Webster + Supplement layer) enhanced with high-resolution Archive.org scan recovery.</p>")
    (with-open [w (io/writer txt-file :encoding "UTF-8")]
      (doseq [{:keys [primary homographs syns]} grouped]
        (let [body (str/join "<hr class=\"homograph-sep\"/>"
                             (map #(render-entry-html % link-fn {:target :mdict}) homographs))
              ;; Strip any accidental newlines so MDict record is a crisp single line
              body (str/replace body #"[\r\n]+" " ")]
          (.write w primary)
          (.write w "\n")
          (.write w "<link rel=\"stylesheet\" type=\"text/css\" href=\"")
          (.write w css-name)
          (.write w "\"/><div class=\"w1913\">")
          (.write w body)
          (.write w "</div>\n</>\n")
          ;; Emit @@@LINK redirects for variants, inflections, and diacritic aliases
          ;; that do not collide with an existing primary headword
          (doseq [s syns]
            (let [lc (str/lower-case s)]
              (when (and (not (contains? prim-lc-set lc))
                         (.add seen-redirs lc))
                (swap! redir-count inc)
                (.write w s)
                (.write w "\n@@@LINK=")
                (.write w primary)
                (.write w "\n</>\n")))))))
    {:out-dir out-dir
     :wordcount (count grouped)
     :redirects @redir-count
     :txt-mb (/ (Math/round (/ (.length txt-file) 10485.76)) 100.0)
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
  (let [dir      (io/file out-dir)
        df-file  (io/file dir (str base-name ".df"))
        t0       (System/nanoTime)
        grouped  (group-entries-by-primary entries)
        var-cnt  (atom 0)]
    (.mkdirs dir)
    (with-open [w (io/writer df-file :encoding "UTF-8")]
      (doseq [{:keys [primary homographs syns]} grouped]
        (let [hw   (sanitize-df-line primary)
              body (str/join "<hr/>"
                             (map #(render-entry-html % nil {:target :kobo}) homographs))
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
    {:out-dir out-dir
     :wordcount (count grouped)
     :variants @var-cnt
     :df-mb (/ (Math/round (/ (.length df-file) 10485.76)) 100.0)
     :elapsed-sec (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0)}))
