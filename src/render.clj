(ns render
  "Semantic Hiccup / XHTML renderer shared by all dictionary export formats
   (Apple Dictionary, StarDict, MDict, Kobo)."
  (:require [abbrevs :as abbr]
            [clojure.string :as str]
            [gcide :as g]
            [hiccup2.core :as h]
            [synonyms :as syn]))

(def ^:private nbsp (h/raw "&#160;"))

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

(defn- trim-edge-strings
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

(defn- strip-outer-brackets-nodes
  "Strip leading '[' from first string and trailing ']' from last string of AST nodes."
  [nodes]
  (let [v (vec nodes)
        v (if (and (seq v) (string? (first v)))
            (assoc v 0 (str/replace (first v) #"^\s*\[\s*" ""))
            v)
        v (if (and (seq v) (string? (peek v)))
            (assoc v (dec (count v)) (str/replace (peek v) #"\s*\]\s*$" ""))
            v)]
    v))

(defn- strip-outer-parens-nodes
  "Strip leading '(' from first string and trailing ')' from last string of AST nodes."
  [nodes]
  (let [v (vec nodes)
        v (if (and (seq v) (string? (first v)))
            (assoc v 0 (str/replace (first v) #"^\s*\(\s*" ""))
            v)
        v (if (and (seq v) (string? (peek v)))
            (assoc v (dec (count v)) (str/replace (peek v) #"\s*\)\s*$" ""))
            v)]
    (trim-edge-strings v)))

(defn- strip-trailing-dot-nodes
  [nodes]
  (let [v (vec nodes)]
    (if (and (seq v) (string? (peek v)))
      (assoc v (dec (count v)) (str/replace (peek v) #"\.\s*$" ""))
      v)))

(defn- trim-infl-forms-nodes
  "Trim leading/trailing separators (`,`, `;`, `.`, `&`, whitespace) from inflection form nodes."
  [nodes]
  (let [v (vec nodes)
        v (if (and (seq v) (string? (first v)))
            (let [s (str/replace (first v) #"^[,;.\s&]+" "")]
              (if (empty? s) (subvec v 1) (assoc v 0 s)))
            v)
        v (if (and (seq v) (string? (peek v)))
            (let [s (str/replace (peek v) #"[,;.\s&]+$" "")]
              (if (empty? s) (pop v) (assoc v (dec (count v)) s)))
            v)]
    v))

(defn clean-html
  "Normalize whitespace artifacts left when missing `<pr>` nodes are skipped,
   strip illegal XML 1.0 control characters, and protect spaces between adjacent
   inline tags from Apple Dictionary's libxml2 `XML_PARSE_NOBLANKS` stripping."
  [^String s]
  (-> s
      (str/replace #"[\u0000-\u0008\u000B\u000C\u000E-\u001F]" "")
      (str/replace #" +([,;:.])" "$1")
      (str/replace #" {2,}" " ")
      ;; Protect single spaces between adjacent inline tags so DictionaryServices never drops them
      (str/replace #"(</(?:span|i|b|em|small|a|cite|sup|sub)>) (<(?:span|i|b|em|small|a|cite|sup|sub)\b)" "$1&#160;$2")
      ;; Also remove leading/trailing whitespace right inside block elements
      (str/replace #"(<(?:p|li|h[1-4]|div)\b[^>]*>) +" "$1")
      (str/replace #" +(</(?:p|li|h[1-4]|div)>)" "$1")
      str/trim))

(defn hiccup->xhtml
  "Serialize a Hiccup data structure to clean XHTML."
  [form]
  (-> (str (h/html {:mode :xhtml} form))
      clean-html))

;;; ============================================================================
;;; AST -> Hiccup Node Renderer
;;; ============================================================================

(defn node->hiccup
  "Convert a GCIDE AST node into Hiccup. Returns nil for suppressed/empty nodes."
  [node link-fn]
  (cond
    (nil? node) nil
    (string? node) node
    (vector? node)
    (let [[tag & more] node
          attrs (when (map? (first more)) (first more))
          chs   (if attrs (rest more) more)
          kids  (fn [] (keep #(node->hiccup % link-fn) chs))]
      (case tag
        ("page" "source" "ent") nil
        "br"       [:br]
        "colbreak" " "
        "unknown"  [:span.unk "?"]
        "pr"       (when-not (:missing attrs)
                     (into [:span.pr] (kids)))
        "hw"       (into [:span.hw] (kids))
        "mhw"      (into [:span.mhw] (kids))
        "pos"      [:em.pos (abbr/format-pos (g/node->text node))]
        "plu"      (into [:span.plu] (kids))
        "plw"      (into [:b.plw] (kids))
        "vmorph"   (let [clean-chs (strip-trailing-dot-nodes (strip-outer-brackets-nodes chs))]
                     (into [:span.vmorph]
                           (keep (fn [c]
                                   (if (= "pos" (node-tag c))
                                     [:small.infl-pos (abbr/format-infl-pos (g/node->text c))]
                                     (node->hiccup c link-fn)))
                                 clean-chs)))
        "conjf"    (into [:b.conjf] (kids))
        "ety"      (into [:span.ety] (kids))
        "ets"      (into [:i.ets] (kids))
        "grk"      (into [:span.grk] (kids))
        "patched"  (into [:span.patched] (kids))
        "fld"      [:small.fld [:span.paren "("] [:i (abbr/format-fld (g/node->text node))] [:span.paren ")"]]
        "mark"     [:small.mark [:span.paren "["] [:i (abbr/format-mark (g/node->text node))] [:span.paren "]"]]
        "sn"       (into [:b.sn] (kids))
        "sd"       (into [:b.sd] (kids))
        "def"      (into [:span.def] (kids))
        "as"       (into [:span.as] (kids))
        ("ex" "xex" "uex") (into [:i.ex] (kids))
        "qex"      (into [:i.qex] (kids))
        "q"        (into [:span.q] (kids))
        ("qau" "au") [:cite.au "—" nbsp (abbr/format-author (g/node->text node))]
        "rj"       (into [:span.rj] (kids))
        "syn"      (into [:span.syn] (kids))
        "note"     (into [:span.note] (kids))
        "cs"       (into [:span.cs] (kids))
        "col"      (let [chs' (if (and (= 1 (count chs))
                                       (#{"b" "bold"} (node-tag (first chs))))
                                (node-children (first chs))
                                chs)]
                     (into [:b.col] (keep #(node->hiccup % link-fn) chs')))
        "cd"       (into [:span.cd] (kids))
        "spn"      (into [:i.spn] (kids))
        "wf"       (into [:b.wf] (kids))
        "er"       (let [txt  (g/node->text node)
                         href (when (and link-fn (not (str/blank? txt))) (link-fn txt))]
                     (if href
                       (into [:a.er {:href href}] (kids))
                       (into [:span.er] (kids))))
        ("it" "i") (into [:i] (kids))
        ("b" "bold") (into [:b] (kids))
        "sc"       (into [:span.sc] (kids))
        ("sups" "supr" "exp") (into [:sup] (kids))
        ("subs" "sub")        (into [:sub] (kids))
        ;; Default passthrough for rare semantic/typographic tags
        (seq (kids))))
    :else nil))

(defn render-node
  "Render a single GCIDE AST node to an XHTML string."
  [node link-fn]
  (if-let [h (node->hiccup node link-fn)]
    (str (h/html {:mode :xhtml} h))
    ""))

;;; ============================================================================
;;; Entry Header, Origin, Senses, Quotes, Phrases, Related Forms
;;; ============================================================================

(def ^:private sense-start-tags
  #{"sn" "fld" "mark" "sd" "def" "as" "q" "rj" "cs" "syn" "note" "wf"})

(defn- split-head-body
  "Split a `head` paragraph's `:body` into `{:header [...] :ety [...] :sense [...]}`."
  [body]
  (loop [xs (seq body) stage :header hdr [] etys [] sense []]
    (if-not xs
      {:header hdr :ety etys :sense sense}
      (let [n (first xs)
            t (node-tag n)]
        (case stage
          :header
          (cond
            (= t "ety")                   (recur (next xs) :ety hdr (conj etys n) sense)
            (contains? sense-start-tags t) (recur (next xs) :sense hdr etys (conj sense n))
            :else                          (recur (next xs) :header (conj hdr n) etys sense))

          :ety
          (cond
            (= t "ety")                    (recur (next xs) :ety hdr (conj etys n) sense)
            (and (string? n) (str/blank? n)) (recur (next xs) :ety hdr etys sense)
            :else                          (recur (next xs) :sense hdr etys (conj sense n)))

          :sense
          (recur (next xs) :sense hdr etys (conj sense n)))))))

(defn- render-mhw-clean
  "Render an `<mhw>` node cleanly without GCIDE's `{ ... , }` braces."
  [mhw-node link-fn]
  (let [v (vec (rest mhw-node))
        v (if (and (seq v) (string? (first v)))
            (assoc v 0 (str/replace (first v) #"^\s*\{\s*" ""))
            v)
        v (if (and (seq v) (string? (peek v)))
            (assoc v (dec (count v)) (str/replace (peek v) #"[,;\s]*\}\s*$" ""))
            v)]
    (keep (fn [c]
            (cond
              (= "hw" (node-tag c))
              [:span.hw (g/node->text c)]

              (= "pr" (node-tag c))
              (when-not (:missing (when (map? (second c)) (second c)))
                [:span.mhw-pr (node->hiccup c link-fn)])

              (and (string? c) (str/includes? c "‖"))
              (str/replace c "‖" "")

              :else
              (node->hiccup c link-fn)))
          v)))

(defn- infl-item-el
  [label forms link-fn]
  (let [fchs (trim-edge-strings (keep #(node->hiccup % link-fn) (trim-infl-forms-nodes forms)))]
    (when (non-blank-hiccup? fchs)
      (cond-> [:span.infl-item (into [:span.infl-forms] fchs)]
        (not (str/blank? label))
        (conj nbsp [:small.infl-pos [:span.paren "("] label [:span.paren ")"]])))))

(defn- render-vmorph-structured
  [vmorph-node link-fn]
  (let [chs        (strip-outer-brackets-nodes (node-children vmorph-node))
        has-conjf? (some #(= "conjf" (node-tag %)) chs)]
    (if-not has-conjf?
      (let [el (node->hiccup vmorph-node link-fn)]
        (when (non-blank-hiccup? el)
          [[:span.infl-note el]]))
      (let [{:keys [groups note]}
            (loop [xs (seq chs) groups [] curr nil note [] in-note? false]
              (if-not xs
                {:groups (cond-> groups curr (conj curr)) :note note}
                (let [n  (first xs)
                      t  (node-tag n)
                      nx (second xs)
                      nt (node-tag nx)]
                  (cond
                    in-note?
                    (recur (next xs) groups curr (conj note n) true)

                    ;; Trailing explanatory sentence (e.g. Go: ". Went comes from...")
                    (and (string? n)
                         (re-find #"\.\s*$" n)
                         nx
                         (not (#{"pos" "conjf" "pr" "patched" "mark"} nt))
                         (not (and (string? nx) (re-matches #"\s*" nx))))
                    (let [before-dot (str/replace n #"\.\s*$" "")
                          curr'      (when curr
                                       (if (str/blank? before-dot)
                                         curr
                                         (update curr :forms conj before-dot)))]
                      (recur (next xs) (cond-> groups curr' (conj curr')) nil note true))

                    (= t "pos")
                    (recur (next xs)
                           (cond-> groups curr (conj curr))
                           {:label (abbr/format-infl-pos (g/node->text n)) :forms []}
                           note false)

                    curr
                    (recur (next xs) groups (update curr :forms conj n) note false)

                    :else
                    (recur (next xs) groups curr (conj note n) false)))))
            items   (keep (fn [{:keys [label forms]}] (infl-item-el label forms link-fn)) groups)
            note-el (when (seq note)
                      (let [nchs (keep #(node->hiccup % link-fn) (trim-edge-strings note))]
                        (when (non-blank-hiccup? nchs)
                          [[:br.infl-br] (into [:span.infl-note] nchs)])))]
        (cond-> (vec (interpose [:span.infl-sep " · "] items))
          note-el (into note-el))))))

(defn- render-plu-structured
  [plu-node prefix link-fn]
  (let [chs      (node-children plu-node)
        has-plw? (some #(= "plw" (node-tag %)) chs)]
    (if-not has-plw?
      (let [el (node->hiccup plu-node link-fn)]
        (when (non-blank-hiccup? el)
          [(cond-> [:span.infl-note]
             (not (str/blank? prefix)) (conj (str prefix " "))
             true                      (conj el))]))
      (let [pl-label-re #"^(.*?)(?:\s*[;,]\s*)?((?:(?:E|L|F|Gr|It|G|Heb|Sp|Ar|NL)\.\s*)?pl\.)\s*(.*)$"
            {:keys [groups]}
            (loop [xs (seq chs) groups [] curr nil pfx (when-not (str/blank? prefix) (str/trim prefix))]
              (if-not xs
                {:groups (cond-> groups curr (conj curr))}
                (let [n (first xs)
                      t (node-tag n)]
                  (cond
                    (and (#{"it" "i"} t)
                         (re-matches #"(?i)pl\.?" (str/trim (g/node->text n))))
                    (recur (next xs)
                           (cond-> groups curr (conj curr))
                           {:label (abbr/format-infl-pos (if pfx (str pfx " pl.") "pl.")) :forms []}
                           nil)

                    (and (string? n) (re-find pl-label-re n))
                    (let [[_ before lbl after] (re-find pl-label-re n)
                          curr'    (when curr
                                     (if (str/blank? before) curr (update curr :forms conj before)))
                          raw-lbl  (if (and pfx (= (str/trim lbl) "pl."))
                                     (str pfx " pl.")
                                     (str/trim lbl))
                          new-curr {:label (abbr/format-infl-pos raw-lbl)
                                    :forms (if (str/blank? after) [] [after])}]
                      (recur (next xs) (cond-> groups curr' (conj curr')) new-curr nil))

                    curr
                    (recur (next xs) groups (update curr :forms conj n) pfx)

                    :else
                    (recur (next xs) groups
                           {:label (abbr/format-infl-pos (if pfx (str pfx " pl.") "pl.")) :forms [n]}
                           nil)))))
            items (keep (fn [{:keys [label forms]}] (infl-item-el label forms link-fn)) groups)]
        (vec (interpose [:span.infl-sep " · "] items))))))

(defn- render-header-block
  [hdr-nodes inh-pr link-fn]
  (let [foreign? (some #(and (string? %) (str/includes? % "‖")) hdr-nodes)
        mhw-node (first (filter #(= "mhw" (node-tag %)) hdr-nodes))
        hws      (filter #(= "hw" (node-tag %)) hdr-nodes)
        prs      (filter #(and (= "pr" (node-tag %))
                               (not (:missing (when (map? (second %)) (second %)))))
                         hdr-nodes)
        poss     (filter #(= "pos" (node-tag %)) hdr-nodes)
        infls    (loop [xs (seq hdr-nodes) acc [] prev-str nil]
                   (if-not xs
                     acc
                     (let [n (first xs)
                           t (node-tag n)]
                       (cond
                         (= t "vmorph")
                         (recur (next xs) (conj acc {:kind :vmorph :node n}) nil)

                         (= t "plu")
                         (let [prefix (when (and prev-str (re-find #"[A-Za-z]" prev-str))
                                        (-> prev-str (str/replace #"^[,;.\s]+" "") str/trim))]
                           (recur (next xs) (conj acc {:kind :plu :node n :prefix prefix}) nil))

                         (string? n) (recur (next xs) acc n)
                         :else       (recur (next xs) acc nil)))))
        hw-chs   (cond
                   mhw-node
                   (cond-> []
                     foreign? (conj [:span.foreign {:title "Foreign word"} "‖"])
                     true     (into (render-mhw-clean mhw-node link-fn)))

                   (seq hws)
                   (cond-> []
                     foreign? (conj [:span.foreign {:title "Foreign word"} "‖"])
                     true     (into (interpose [:span.hw-sep ", "]
                                               (map #(into [:span.hw] (keep (fn [c] (node->hiccup c link-fn)) (node-children %)))
                                                    hws))))
                   :else nil)
        pr-chs   (keep (fn [p]
                         (let [chs (keep #(node->hiccup % link-fn) (strip-outer-parens-nodes (node-children p)))]
                           (when (non-blank-hiccup? chs) chs)))
                       prs)
        pr-el    (cond
                   (seq pr-chs)
                   (into [:span.pr] (mapcat identity (interpose [" · "] pr-chs)))

                   (and inh-pr (not (str/blank? inh-pr)) (not mhw-node))
                   [:span.pr.inherited inh-pr]

                   :else nil)
        pos-el   (when (seq poss)
                   [:em.pos (str/join " · " (map #(abbr/format-pos (g/node->text %)) poss))])
        infl-el  (when (seq infls)
                   (let [parts (keep (fn [{:keys [kind node prefix]}]
                                       (let [els (case kind
                                                   :vmorph (render-vmorph-structured node link-fn)
                                                   :plu    (render-plu-structured node prefix link-fn)
                                                   nil)]
                                         (when (seq els) els)))
                                     infls)]
                     (when (seq parts)
                       (into [:p.infl-line]
                             (mapcat identity (interpose [[:span.infl-sep " · "]] parts))))))]
    (cond-> [:div.entry-head]
      (seq hw-chs)
      (conj (into [:h2.hw-line] hw-chs))

      (or pr-el pos-el)
      (conj (cond-> [:p.meta-line]
              pr-el                (conj pr-el)
              (and pr-el pos-el)   (conj [:span.meta-sep " · "])
              pos-el               (conj pos-el)))

      infl-el
      (conj infl-el))))

(defn- render-origin-block
  [ety-nodes link-fn]
  (when (seq ety-nodes)
    (let [parts (keep (fn [e]
                        (let [chs (keep #(node->hiccup % link-fn)
                                        (trim-edge-strings (strip-outer-brackets-nodes (node-children e))))]
                          (when (non-blank-hiccup? chs) chs)))
                      ety-nodes)]
      (when (seq parts)
        [:div.sec.sec-origin
         [:h3.sec-label "Origin"]
         (into [:p.ety-body] (mapcat identity (interpose [" "] parts)))]))))

(defn- render-quote-row
  [q-body link-fn]
  (let [rj-nodes (filter #(= "rj" (node-tag %)) q-body)
        q-nodes  (remove #(= "rj" (node-tag %)) q-body)
        q-chs    (keep #(node->hiccup % link-fn) (trim-edge-strings q-nodes))
        au-chs   (when (seq rj-nodes)
                   (keep #(node->hiccup % link-fn)
                         (trim-edge-strings (mapcat node-children rj-nodes))))]
    (when (non-blank-hiccup? q-chs)
      (cond-> [:p.quote-row (into [:span.quote-text] q-chs)]
        (non-blank-hiccup? au-chs)
        (conj nbsp (into [:span.quote-au] au-chs))))))

(defn- render-sense-nodes
  [nodes link-fn]
  (let [seen-def? (atom false)]
    (keep (fn [n]
            (let [t (node-tag n)]
              (when (= t "def") (reset! seen-def? true))
              (if (and (= t "sd") @seen-def?)
                (list [:br.sd-br] [:b.sd (g/node->text n)])
                (node->hiccup n link-fn))))
          (trim-edge-strings nodes))))

(defn- extract-leading-sn
  [nodes]
  (let [trimmed (drop-while #(and (string? %) (str/blank? %)) nodes)]
    (if (= "sn" (node-tag (first trimmed)))
      (let [sn-txt (-> (g/node->text (first trimmed)) str/trim (str/replace #"\.$" ""))]
        [sn-txt (rest trimmed)])
      [nil nodes])))

(defn- render-sense-inner
  [{:keys [nodes quotes]} link-fn]
  (let [text-chs  (render-sense-nodes nodes link-fn)
        has-text? (non-blank-hiccup? text-chs)
        q-els     (keep #(render-quote-row % link-fn) quotes)]
    (when (or has-text? (seq q-els))
      (cond-> []
        has-text?   (conj (into [:p.sense-text] text-chs))
        (seq q-els) (conj (into [:blockquote.quotes] q-els))))))

(defn- render-senses-block
  [senses link-fn]
  (let [blocks
        (keep (fn [grp]
                (if (:sn (first grp))
                  (let [lis (keep (fn [{:keys [sn] :as s}]
                                    (when-let [inner (render-sense-inner s link-fn)]
                                      (let [attrs (cond-> {:data-sn sn}
                                                    (re-matches #"\d+" sn) (assoc :value sn))]
                                        (into [:li.sense.numbered attrs] inner))))
                                  grp)]
                    (when (seq lis)
                      (into [:ol.senses-list] lis)))
                  (let [divs (keep (fn [s]
                                     (when-let [inner (render-sense-inner s link-fn)]
                                       (into [:div.sense.single] inner)))
                                   grp)]
                    (when (seq divs) divs))))
              (partition-by #(boolean (:sn %)) senses))]
    (when (seq blocks)
      (into [:div.senses] blocks))))

(defn- split-cs-phrases
  [cs-nodes]
  (let [[intro rest-nodes]
        (loop [xs (seq cs-nodes) acc []]
          (if-not xs
            [nil cs-nodes]
            (let [n (first xs)
                  t (node-tag n)]
              (if (#{"col" "mcol"} t)
                (let [trimmed (remove #(and (string? %) (re-matches #"^[\s—–-]+$" %)) acc)]
                  [(when (seq trimmed) (vec trimmed)) (vec xs)])
                (recur (next xs) (conj acc n))))))
        items
        (loop [xs (seq rest-nodes) items [] curr []]
          (if-not xs
            (cond-> items (seq curr) (conj curr))
            (let [n  (first xs)
                  nx (second xs)
                  nt (node-tag nx)]
              (if (and (string? n) (re-find #"[—–]\s*$" n) (#{"col" "mcol"} nt))
                (let [before (str/replace n #"\s*[—–]\s*$" "")
                      curr'  (cond-> curr (not (str/blank? before)) (conj before))]
                  (recur (next xs) (cond-> items (seq curr') (conj curr')) []))
                (recur (next xs) items (conj curr n))))))]
    {:intro intro :items items}))

(defn- strip-edge-dashes [nodes]
  (let [v (vec nodes)
        v (if (and (seq v) (string? (first v)))
            (assoc v 0 (str/replace (first v) #"^\s*[—–]\s*" ""))
            v)
        v (if (and (seq v) (string? (peek v)))
            (assoc v (dec (count v)) (str/replace (peek v) #"\s*[—–]\s*$" ""))
            v)]
    (trim-edge-strings v)))

(defn- strip-note-hand
  "Remove leading `☞ ` inside a `[\"note\" ...]` node."
  [note-node]
  (let [attrs (when (map? (second note-node)) (second note-node))
        chs   (vec (node-children note-node))
        chs'  (if (and (seq chs) (string? (first chs)))
                (assoc chs 0 (str/replace (first chs) #"^☞\s*" ""))
                chs)]
    (into (if attrs ["note" attrs] ["note"]) chs')))

(defn- render-phrase-nodes
  [nodes link-fn]
  (let [seen-cd? (atom false)]
    (keep (fn [n]
            (let [t (node-tag n)]
              (when (= t "cd") (reset! seen-cd? true))
              (if (and (= t "sd") @seen-cd?)
                (list [:br.sd-br] [:b.sd (g/node->text n)])
                (node->hiccup n link-fn))))
          (strip-edge-dashes nodes))))

(defn- render-collocation-section
  [paragraphs link-fn]
  (let [entries
        (mapcat
          (fn [p]
            (mapcat
              (fn [n]
                (let [t (node-tag n)]
                  (cond
                    (= t "cs")
                    (let [{:keys [intro items]} (split-cs-phrases (node-children n))
                          intro-el (when (seq intro)
                                     (let [chs (keep #(node->hiccup % link-fn) (trim-edge-strings intro))]
                                       (when (non-blank-hiccup? chs)
                                         {:kind :intro :el (into [:p.phrase-intro] chs)})))
                          item-els (keep (fn [it]
                                           (let [chs (render-phrase-nodes it link-fn)]
                                             (when (non-blank-hiccup? chs)
                                               {:kind :item :el (into [:li.phrase-item] chs)})))
                                         items)]
                      (cond-> (vec item-els)
                        intro-el (as-> v (into [intro-el] v))))

                    (= t "note")
                    (let [el (node->hiccup (strip-note-hand n) link-fn)]
                      (when (non-blank-hiccup? el)
                        [{:kind :intro :el [:p.phrase-intro el]}]))

                    (and (string? n) (re-matches #"^[\s—–-]+$" n))
                    nil

                    :else
                    (let [el (node->hiccup n link-fn)]
                      (when (non-blank-hiccup? el)
                        [{:kind :item :el [:li.phrase-item el]}])))))
              (:body p)))
          paragraphs)
        blocks
        (map (fn [grp]
               (if (= :item (:kind (first grp)))
                 (into [:ul.phrase-list] (map :el grp))
                 (map :el grp)))
             (partition-by :kind entries))]
    (when (seq blocks)
      [:div.sec.sec-collocation
       [:h3.sec-label "Phrases"]
       (into [:div.sec-body] blocks)])))

(defn- render-wordform-section
  [paragraphs link-fn]
  (let [items
        (mapcat
          (fn [p]
            (let [flat   (mapcat (fn [n] (if (= "wordforms" (node-tag n)) (node-children n) [n]))
                                 (:body p))
                  chunks (loop [xs (seq flat) acc [] curr []]
                           (if-not xs
                             (cond-> acc (seq curr) (conj curr))
                             (let [n (first xs) nx (second xs)]
                               (if (and (string? n) (re-find #"[—–]\s*$" n) (= "wf" (node-tag nx)))
                                 (let [before (str/replace n #"\s*[—–]\s*$" "")
                                       curr'  (cond-> curr (not (str/blank? before)) (conj before))]
                                   (recur (next xs) (cond-> acc (seq curr') (conj curr')) []))
                                 (recur (next xs) acc (conj curr n))))))]
              (keep (fn [ch]
                      (let [clean (strip-trailing-dot-nodes (strip-edge-dashes ch))
                            chs   (keep #(node->hiccup % link-fn) clean)]
                        (when (non-blank-hiccup? chs)
                          (into [:span.wf-item] chs))))
                    chunks)))
          paragraphs)]
    (when (seq items)
      [:div.sec.sec-wordform
       [:h3.sec-label "Related Forms"]
       (into [:p.wf-list] (interpose [:span.wf-sep " · "] items))])))

(defn- render-extra-section
  [kind paragraphs self-set link-fn]
  (case kind
    "synonym"     (syn/render-synonym-section paragraphs self-set link-fn node->hiccup)
    "collocation" (render-collocation-section paragraphs link-fn)
    "wordform"    (render-wordform-section paragraphs link-fn)
    (let [label (case kind "note" "Note" nil)
          cls   (keyword (str "p.sec-item.p-" (or kind "other")))
          sec-k (keyword (str "div.sec.sec-" (or kind "other")))
          items (keep (fn [p]
                        (let [body (if (= kind "note")
                                     (map #(if (= "note" (node-tag %)) (strip-note-hand %) %) (:body p))
                                     (:body p))
                              chs  (keep #(node->hiccup % link-fn) (trim-edge-strings body))]
                          (when (non-blank-hiccup? chs)
                            (into [cls] chs))))
                      paragraphs)]
      (when (seq items)
        (cond-> [sec-k]
          label (conj [:h3.sec-label label])
          true  (conj (into [:div.sec-body] items)))))))

(defn entry->hiccup
  "Build the full semantic Hiccup tree for a dictionary entry."
  ([entry link-fn]
   (entry->hiccup entry link-fn {:target :apple}))
  ([entry link-fn {:keys [target] :or {target :apple}}]
   (let [title    (first (:entries entry))
         inh-pr   (when (:pr_inherited entry) (first (:pronunciations entry)))
         ps       (:paragraphs entry)
         p0       (first ps)
         rest-ps  (rest ps)
         title-el (when (= target :apple)
                    [:h1.title (or title "")])]
     (if (= "head" (:kind p0))
       (let [{:keys [header ety sense]} (split-head-body (:body p0))
             header-el (render-header-block header inh-pr link-fn)
             origin-el (render-origin-block ety link-fn)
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

                   {:senses senses
                    :extras (conj extras p)}))
               {:senses init-senses :extras []}
               rest-ps)
             senses-el  (when (seq senses) (render-senses-block senses link-fn))
             self-set   (set (map #(str/lower-case (str/trim %)) (:entries entry)))
             extras-els (keep #(render-extra-section (:kind (first %)) % self-set link-fn)
                              (partition-by :kind extras))]
         (cond-> [:div.entry]
           title-el         (conj title-el)
           true             (conj header-el)
           origin-el        (conj origin-el)
           senses-el        (conj senses-el)
           (seq extras-els) (into extras-els)))
       ;; Fallback for rare entries whose first paragraph isn't `head`
       (let [p-els (keep (fn [p]
                           (let [chs (keep #(node->hiccup % link-fn) (trim-edge-strings (:body p)))
                                 cls (keyword (str "p.p.p-" (or (:kind p) "other")))]
                             (when (non-blank-hiccup? chs)
                               (into [cls] chs))))
                         ps)]
         (cond-> [:div.entry]
           title-el    (conj title-el)
           (seq p-els) (into p-els)))))))

(defn render-entry-html
  "Render a full dictionary entry to clean, semantic XHTML via Hiccup."
  ([entry link-fn]
   (render-entry-html entry link-fn {:target :apple}))
  ([entry link-fn opts]
   (hiccup->xhtml (entry->hiccup entry link-fn opts))))
