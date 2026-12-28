(ns abbrevs
  "1913 Webster abbreviation tables and formatters for POS, inflections,
   subject domains (`<fld>`), usage marks (`<mark>`), and quoted authors."
  (:require [clojure.string :as str])
  (:import [java.util.regex Pattern]))

(set! *warn-on-reflection* true)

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
  {"imp. & p. p."         "past, past participle"
   "imp. p. p."           "past, past participle"
   "p. pr. & vb. n."      "present participle, verbal noun"
   "p. pr & vb. n."       "present participle, verbal noun"
   "p pr. & vb. n."       "present participle, verbal noun"
   "p. pr. & vb. n"       "present participle, verbal noun"
   "p. pr. vb. n."        "present participle, verbal noun"
   "p. pr. & vvb. n."     "present participle, verbal noun"
   "p. pr. & vb n."       "present participle, verbal noun"
   "p, pr. & vb. n."      "present participle, verbal noun"
   "imp."                 "past"
   "p. p."                "past participle"
   "p. pr."               "present participle"
   "vb. n."               "verbal noun"
   "p. p. & vb. n."       "past participle, verbal noun"
   "p. p. & p. a."        "past participle, participial adjective"
   "imp. & p. pr."        "past, present participle"
   "obs. p. p."           "obsolete past participle"
   "imp. & obs. p. p."    "past, obsolete past participle"
   "Obs. imp."            "obsolete past"
   "Archaic imp."         "archaic past"
   "Archaic imp. & p. p." "archaic past, past participle"
   "pres. sing."          "present singular"
   "3d pers. sing. pres." "3rd person singular present"
   "pl."                  "plural"
   "E. pl."               "English plural"
   "L. pl."               "Latin plural"
   "F. pl."               "French plural"
   "Gr. pl."              "Greek plural"
   "It. pl."              "Italian plural"
   "G. pl."               "German plural"
   "Heb. pl."             "Hebrew plural"
   "Sp. pl."              "Spanish plural"
   "Ar. pl."              "Arabic plural"
   "NL. pl."              "New Latin plural"})

(def ^:private author-expansions
  {"Shak."          "Shakespeare"
   "Beau. & Fl."    "Beaumont & Fletcher"
   "B. Jonson."     "Ben Jonson"
   "Sir W. Scott."  "Sir Walter Scott"
   "Sir T. Browne." "Sir Thomas Browne"
   "Jer. Taylor."   "Jeremy Taylor"
   "Bp. Hall."      "Bishop Hall"})

(def ^:private fld-phrase-expansions
  "Multi-word phrase expansions applied inside `<fld>` before single-token expansion."
  [["Physiol. Chem."    "Physiological Chemistry"]
   ["R. C. Ch."         "Roman Catholic Church"]
   ["R.C.Ch."           "Roman Catholic Church"]
   ["Ch. of Eng."       "Church of England"]
   ["Angl. Ch."         "Anglican Church"]
   ["O. Eng. Law"       "Old English Law"]
   ["O.Eng.Law"         "Old English Law"]
   ["O.Eng. Law"        "Old English Law"]
   ["Old Eng. Law"      "Old English Law"]
   ["Prot. Epis. Ch."   "Protestant Episcopal Church"]
   ["Greek Ch."         "Greek Church"]
   ["Eng. Univ."        "English Universities"]
   ["Eng. Eccl. Law"    "English Ecclesiastical Law"]
   ["Eng. Law"          "English Law"]
   ["Eccl. Law"         "Ecclesiastical Law"]
   ["Eccl. Hist."       "Ecclesiastical History"]
   ["Ch. Hist."         "Church History"]
   ["Rom. Antiq."       "Roman Antiquities"]
   ["Gr. Antiq."        "Greek Antiquities"]
   ["Mil. Antiq."       "Military Antiquities"]
   ["Jewish Antiq."     "Jewish Antiquities"]
   ["Class. Myth."      "Classical Mythology"]
   ["Gr. Myth."         "Greek Mythology"]
   ["Rom. Myth."        "Roman Mythology"]
   ["Scand. Myth."      "Scandinavian Mythology"]
   ["Hind. Myth."       "Hindu Mythology"]
   ["Nat. Hist."        "Natural History"]
   ["Phys. Geog."       "Physical Geography"]
   ["Polit. Econ."      "Political Economy"]
   ["Pol. Econ."        "Political Economy"]
   ["Dom. Econ."        "Domestic Economy"]
   ["Anal. Geom."       "Analytical Geometry"]
   ["Con. Sect."        "Conic Sections"]
   ["Mar. Law"          "Maritime Law"]
   ["Feud. Law"         "Feudal Law"]
   ["Rom. Law"          "Roman Law"]
   ["Internat. Law"     "International Law"]
   ["Crim. Law"         "Criminal Law"]
   ["Org. Chem."        "Organic Chemistry"]
   ["Old Chem."         "Old Chemistry"]
   ["Eng. Hist."        "English History"]
   ["Amer. Hist."       "American History"]
   ["Jewish Hist."      "Jewish History"]
   ["Anc. Arch."        "Ancient Architecture"]
   ["Anc. Armor"        "Ancient Armor"]
   ["Anc. Mus."         "Ancient Music"]
   ["Gr. Gram."         "Greek Grammar"]
   ["Hydraul. Engin."   "Hydraulic Engineering"]
   ["Iron Manuf."       "Iron Manufacturing"]
   ["Plant Physiol."    "Plant Physiology"]
   ["Eng. Universities" "English Universities"]
   ["Phys. Sci."        "Physical Science"]
   ["Etch. & Eng."      "Etching & Engraving"]
   ["U. S."             "United States"]
   ["U.S."              "United States"]])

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
  {"Obs."        "Obsolete"
   "obs."        "Obsolete"
   "Obsoles."    "Obsolescent"
   "obsoles."    "Obsolescent"
   "R."          "Rare"
   "Colloq."     "Colloquial"
   "colloq."     "Colloquial"
   "Collog."     "Colloquial"
   "Coll."       "Colloquial"
   "coll."       "Colloquial"
   "Scot."       "Scottish"
   "Eng."        "English"
   "Brit."       "British"
   "Prov."       "Provincial"
   "prov."       "Provincial"
   "Dial."       "Dialectal"
   "dial."       "Dialectal"
   "Poet."       "Poetic"
   "poet."       "Poetic"
   "Poetic."     "Poetic"
   "Slang."      "Slang"
   "Low."        "Low"
   "Arch."       "Archaic"
   "Abbrev."     "Abbreviated"
   "Fig."        "Figurative"
   "fig."        "Figurative"
   "Archaic."    "Archaic"
   "archaic"     "Archaic"
   "obsolescent" "Obsolescent"
   "Disus."      "Disused"
   "Burl."       "Burlesque"
   "Amer."       "American"
   "Am."         "American"
   "Ir."         "Irish"
   "Sp."         "Spanish"})

(defn- compile-phrase-replacer
  "Precompile a single longest-match-first alternation regex and lookup map for `phrases`."
  [phrases]
  (let [lookup (into {} phrases)
        pat    (->> phrases
                    (map first)
                    (sort-by (comp - count))
                    (map #(Pattern/quote %))
                    (str/join "|")
                    (#(re-pattern (str "(?<![A-Za-z])(?:" % ")(?![A-Za-z])"))))]
    (fn ^String [^String s]
      (str/replace s pat lookup))))

(def ^:private replace-fld-phrases  (compile-phrase-replacer fld-phrase-expansions))
(def ^:private replace-mark-phrases (compile-phrase-replacer mark-phrase-expansions))

(defn- expand-abbrevs
  ^String [^String s phrase-replacer token-map]
  (-> (phrase-replacer s)
      (str/replace #"[A-Za-zÖöëïüäæÆ]+\.?"
                   (fn [tok]
                     (or (get token-map tok)
                         (get token-map (str/capitalize tok))
                         tok)))
      (str/replace #"\s{2,}" " ")
      str/trim))

(defn strip-outer-parens
  [^String s]
  (let [t (str/trim (or s ""))]
    (if (and (str/starts-with? t "(") (str/ends-with? t ")"))
      (subs t 1 (dec (count t)))
      t)))

(defn lowercase-first-word
  "Lowercase the first character of `s` unless the first word is an acronym/proper abbr (e.g. `U.S.`)."
  [^String s]
  (let [t (str/trim (or s ""))]
    (if (and (>= (count t) 2)
             (Character/isUpperCase (.charAt t 0))
             (Character/isLowerCase (.charAt t 1)))
      (str (Character/toLowerCase (.charAt t 0)) (subs t 1))
      t)))

(defn format-pos
  [s]
  (let [t (str/trim (or s ""))]
    (get pos-expansions t t)))

(defn format-infl-pos
  [s]
  (let [t (str/trim (or s ""))]
    (get infl-pos-expansions t t)))

(defn format-fld
  "Strip outer `(...)` from `<fld>` and expand 1913 Webster domain abbreviations
   (e.g. `(Arch.)` -> `Architecture`, `(Bot. & Zool.)` -> `Botany & Zoology`)."
  [s]
  (let [inner (-> (or s "") str/trim strip-outer-parens str/trim)]
    (expand-abbrevs inner replace-fld-phrases fld-token-expansions)))

(defn format-mark
  "Strip outer `[...]` from `<mark>` and expand 1913 Webster usage labels
   (e.g. `[Obs.]` -> `Obsolete`, `[Obs. or R.]` -> `Obsolete or Rare`)."
  [s]
  (let [inner (-> (or s "")
                  str/trim
                  (str/replace #"^\[\s*" "")
                  (str/replace #"\s*\]$" "")
                  str/trim)]
    (expand-abbrevs inner replace-mark-phrases mark-token-expansions)))

(defn format-author
  [s]
  (let [t (str/trim (or s ""))]
    (or (get author-expansions t)
        ;; Strip trailing period on clean single-word surnames like "Milton.", "Pope.", "Chaucer."
        (if (re-matches #"[A-Z][a-z']+\." t)
          (subs t 0 (dec (count t)))
          t))))
