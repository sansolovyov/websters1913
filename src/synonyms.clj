(ns synonyms
  "Synonym section structuring and Hiccup rendering:
   1. Dot-separated clickable synonym list (`p.syn-list`),
   2. Calm semibold group heading (`h4.syn-group`),
   3. Paragraph-broken discrimination essay with bold-italic lead-in words (`b.syn-lead > i`)."
  (:require [abbrevs :as abbr]
            [clojure.string :as str]
            [gcide :as g]))

(defn- node-tag [n]
  (when (vector? n) (first n)))

(defn- node-children [n]
  (if (map? (second n)) (nnext n) (rest n)))

(defn- non-blank-hiccup? [x]
  (cond
    (nil? x) false
    (string? x) (not (str/blank? x))
    (sequential? x) (boolean (some non-blank-hiccup? x))
    :else true))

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

(defn- strip-leading-dash
  [nodes]
  (let [v (vec (drop-while #(and (string? %) (str/blank? %)) nodes))]
    (if (and (seq v) (string? (first v)))
      (let [s (str/replace (first v) #"^\s*[—–-]+\s*" "")]
        (if (str/blank? s) (subvec v 1) (assoc v 0 s)))
      v)))

(defn- render-syn-list
  "Render a semicolon-separated synonym list (e.g. `To subdue; vanquish; overcome.`)
   as quiet underlined links separated by muted middle dots ` · `, plus optional trailing `See ...`."
  [syn-nodes link-fn node->hiccup]
  (let [nodes (strip-syn-prefix syn-nodes)
        ;; Split into list-nodes and optional trailing `See <er>...</er>.`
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
        pure-text? (every? string? list-nodes)
        list-text  (when pure-text? (str/trim (apply str list-nodes)))
        items      (when (and pure-text? (not (str/blank? list-text)))
                     (->> (str/split list-text #";")
                          (map #(-> % str/trim (str/replace #"\.$" "") str/trim))
                          (remove str/blank?)
                          vec))
        list-el    (if (and (seq items) (every? #(<= (count %) 55) items))
                     (let [first-it (first items)
                           items'   (if (re-find #"^To [a-z]" first-it)
                                      (assoc items 0 (subs first-it 3))
                                      (assoc items 0 (abbr/lowercase-first-word first-it)))
                           rendered (map (fn [it]
                                           (let [target (-> it (str/replace #"^to " "") str/trim)
                                                 href   (when (and link-fn (not (str/blank? target)))
                                                          (link-fn target))]
                                             (if (and href (not (re-find #"[().,:]" it)))
                                               [:a.syn-link {:href href} it]
                                               it)))
                                         items')]
                       (into [:p.syn-list]
                             (interpose [:span.syn-sep " · "] rendered)))
                     (let [rendered (keep #(node->hiccup % link-fn) list-nodes)]
                       (when (non-blank-hiccup? rendered)
                         (into [:p.syn-list] rendered))))
        see-el     (when (seq see-nodes)
                     (let [rendered (keep #(node->hiccup % link-fn) see-nodes)]
                       (when (non-blank-hiccup? rendered)
                         (into [:p.syn-see] rendered))))]
    (cond-> []
      list-el (conj list-el)
      see-el  (conj see-el))))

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
  (let [nodes (strip-leading-dash essay-nodes)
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
  "Render the synonym discrimination group heading as `h4.syn-group`:
   `To conquer, vanquish, subdue, subjugate, overcome` — current entry is plain text,
   other words are subtle links. Returns `{:el [...] :words #{...}}`."
  [hdr-nodes self-set link-fn]
  (let [raw-txt  (str/trim (g/node->text (into ["p"] hdr-nodes)))
        has-to?  (boolean (re-find #"(?i)^To\s+" raw-txt))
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
                                        (abbr/lowercase-first-word clean-term))
                           k          (str/lower-case clean-term)
                           self?      (contains? self-set k)
                           href       (when (and (not self?) link-fn (not (str/blank? clean-term)))
                                        (link-fn (str/lower-case clean-term)))]
                       (if href
                         [:a.syn-link {:href href} disp]
                         [:span.syn-self disp])))
                   parts)]
    {:words words
     :el    (into [:h4.syn-group]
                  (cond-> []
                    has-to? (conj "To ")
                    true    (into (interpose ", " rendered))))}))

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
  [^String s essay-start?]
  (when (string? s)
    (cond
      (re-find #"[.!?][”\"’']?\s*$" s)
      [s ""]

      :else
      (if-let [m (re-find #"(?s)^(.*[.!?][”\"’']?)\s+([A-Z][^.;:]{0,44}\s+)$" s)]
        (let [before (nth m 1)
              opener (nth m 2)]
          (when (re-matches lead-opener-re opener)
            [before opener]))
        (when (and essay-start?
                   (let [t (str/triml s)]
                     (and (<= (count t) 45)
                          (re-find #"^[A-Z]" t)
                          (re-matches lead-opener-re t))))
          ["" (str/triml s)])))))

(defn- split-at-last-semicolon-boundary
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

(defn- trim-edge-strings
  "Trim leading whitespace on first string node and trailing whitespace on last string node."
  [nodes]
  (let [v (vec nodes)
        v (if (and (seq v) (string? (first v)))
            (let [s (str/triml (first v))]
              (if (empty? s) (subvec v 1) (assoc v 0 s)))
            v)
        v (if (and (seq v) (string? (peek v)))
            (let [s (str/trimr (peek v))]
              (if (empty? s) (pop v) (assoc v (dec (count v)) s)))
            v)]
    v))

(defn- render-essay-body
  "Render a synonym discrimination essay as `[:div.syn-essay [:p.syn-para ...] ...]`,
   splitting into clean paragraphs before each sentence (or semicolon-separated definition clause,
   as in `Attack`, `Decline`, `Demolish`, `Contemn`) that opens with one of `group-words`."
  [body-nodes group-words link-fn node->hiccup]
  (let [lead-tags    #{"ex" "xex" "uex" "ets" "er" "it" "i"}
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
                (and (string? n)
                     (contains? lead-tags nt)
                     (seq group-words)
                     (let [matched (match-group-word (g/node->text nx) group-words)]
                       (and matched
                            (let [essay-start? (and (empty? paras) (empty? curr))
                                  sp (split-at-last-sentence-boundary n essay-start?)]
                              (and sp
                                   (let [[_ opener] sp]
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
                         false true false false))

                ;; Case 1b: Semicolon-separated definition clause for an unseen compared word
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
                         false true true false))

                ;; Case 2: Matched group word directly at sentence boundary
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
                (and semi-para? (string? n))
                (if-let [m (re-find semi-sentence-end-re n)]
                  (let [before (nth m 1)
                        after  (nth m 2)
                        curr'  (conj curr before)]
                    (recur (cons after (next xs))
                           (conj paras curr')
                           [] seen true false false false))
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
                             has-lead? semi-para? in-as?'))))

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
                         has-lead? semi-para? in-as?'))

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
              [:b.syn-lead [:i (second n)]]

              ;; Inside a synonym essay, `<er>` on one of the compared words should be calm italic
              (and (= t "er") (seq group-words) (match-group-word (g/node->text n) group-words))
              [:i.ex (g/node->text n)]

              :else
              (node->hiccup n link-fn))))
        p-els (keep (fn [pnodes]
                      (let [chs (keep render-essay-node (trim-edge-strings pnodes))]
                        (when (non-blank-hiccup? chs)
                          (into [:p.syn-para] chs))))
                    paras)]
    (when (seq p-els)
      (into [:div.syn-essay] p-els))))

(defn- syn-is-group-heading?
  "True when `<syn>` is actually the group heading for a following `<usage>` essay
   (e.g. `Abolish`, `Attack`, `Conviction`) rather than a semicolon-separated synonym list."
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
      (let [s      (nth v split-idx)
            m      (re-find #"^(.*)[;,]?\s*[—–]\s*((?:To\s+)?)$" s)
            before (nth m 1)
            after  (nth m 2)
            l      (conj (subvec v 0 split-idx) (str (str/replace before #"[;,.\s]+$" "") "."))
            h      (into (if (str/blank? after) [] [after]) (subvec v (inc split-idx)))]
        (if (syn-is-group-heading? h)
          [l h]
          [v nil]))
      [v nil])))

(defn- split-syn-inline-essay
  "Some `<syn>` nodes contain BOTH a semicolon list AND an inline essay separated by ` — `
   (e.g. `Care`), or ONLY an essay (e.g. `Abase`, `Addict`, `Indecorum`). Split into `[list-nodes essay-nodes]`."
  [syn-chs]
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
      (let [stripped   (strip-syn-prefix v)
            full-txt   (str/trim (g/node->text (into ["p"] stripped)))
            first-dot  (.indexOf ^String full-txt ". ")
            before-dot (if (pos? first-dot) (subs full-txt 0 first-dot) full-txt)]
        (cond
          (and (> (count full-txt) 180)
               (pos? first-dot)
               (<= first-dot 140)
               (not (str/includes? before-dot ";"))
               (some #(= "er" (node-tag %)) (take 6 stripped)))
          [nil stripped]

          (and (> (count full-txt) 180)
               (some #(= "xex" (node-tag %)) stripped)
               (not (some #(= "er" (node-tag %)) (take 4 stripped))))
          [nil stripped]

          :else
          [v nil])))))

(defn render-synonym-section
  "Render one or more `synonym` paragraphs as Hiccup:
   `[:div.sec.sec-syn [:h3.sec-label \"Synonyms\"] [:div.sec-body ...]]`."
  [paragraphs self-set link-fn node->hiccup]
  (let [blocks
        (mapcat
          (fn [p]
            (let [body       (:body p)
                  syn-node   (first (filter #(= "syn" (node-tag %)) body))
                  usage-node (first (filter #(= "usage" (node-tag %)) body))
                  rj-nodes   (filter #(= "rj" (node-tag %)) body)
                  syn-chs    (when syn-node (node-children syn-node))
                  usage-chs  (when usage-node
                               (let [u (vec (node-children usage-node))]
                                 (if (seq rj-nodes)
                                   (into u (interleave (repeat " ") rj-nodes))
                                   u)))
                  syn-as-hdr? (and syn-chs usage-chs (syn-is-group-heading? syn-chs))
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
                  list-els    (when (seq list-nodes) (render-syn-list list-nodes link-fn node->hiccup))
                  see-el      (when (seq see-nodes)
                                (let [chs (keep #(node->hiccup % link-fn) see-nodes)]
                                  (when (non-blank-hiccup? chs)
                                    (into [:p.syn-see] chs))))
                  essay-els   (when (seq essay-nodes)
                                (let [[hdr-nodes body-nodes]
                                      (cond
                                        syn-as-hdr?  [(strip-syn-prefix syn-chs) (strip-leading-dash essay-nodes)]
                                        trailing-hdr [trailing-hdr (strip-leading-dash essay-nodes)]
                                        :else        (split-essay-heading essay-nodes))]
                                  (if hdr-nodes
                                    (let [{:keys [el words]} (render-essay-heading hdr-nodes self-set link-fn)
                                          body-el (render-essay-body body-nodes words link-fn node->hiccup)]
                                      (cond-> [el] body-el (conj body-el)))
                                    (when-let [body-el (render-essay-body body-nodes #{} link-fn node->hiccup)]
                                      [body-el]))))
                  combined    (cond-> []
                                (seq list-els) (into list-els)
                                see-el         (conj see-el)
                                (seq essay-els) (into essay-els))]
              (if (seq combined)
                combined
                (let [chs (keep #(node->hiccup % link-fn) (trim-edge-strings body))]
                  (when (non-blank-hiccup? chs)
                    [(into [:p.sec-item.p-synonym] chs)])))))
          paragraphs)]
    (when (seq blocks)
      [:div.sec.sec-syn
       [:h3.sec-label "Synonyms"]
       (into [:div.sec-body] blocks)])))
