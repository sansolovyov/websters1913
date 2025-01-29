(ns scan-patch
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [gcide :as g])
  (:import [java.awt.image BufferedImage]
           [java.io ByteArrayOutputStream]
           [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.time Duration]
           [java.util Base64]
           [javax.imageio ImageIO]))

;;; ============================================================================
;;; 1. Credentials (~/.netrc or GEMINI_API_KEY)
;;; ============================================================================

(defn read-netrc-password
  "Read password for `host` from ~/.netrc."
  [host]
  (let [f (io/file (System/getProperty "user.home") ".netrc")]
    (when (.exists f)
      (let [tokens (->> (str/split (slurp f) #"\s+")
                        (remove str/blank?)
                        vec)]
        (loop [i 0
               in-host? false]
          (when (< i (count tokens))
            (let [tok (nth tokens i)]
              (cond
                (= tok "machine")
                (recur (+ i 2) (= (get tokens (inc i)) host))

                (and in-host? (= tok "password"))
                (get tokens (inc i))

                :else
                (recur (inc i) in-host?)))))))))

(defn read-gemini-key
  "Read Gemini API key from GEMINI_API_KEY env var or ~/.netrc."
  []
  (or (System/getenv "GEMINI_API_KEY")
      (read-netrc-password "generativelanguage.googleapis.com")
      (throw (ex-info "No Gemini API key found in GEMINI_API_KEY or ~/.netrc" {}))))

;;; ============================================================================
;;; 2. Archive.org Page Mapping & Image Slicing
;;; ============================================================================

(def ^:private ia-item "webstersinternat00port")
(def ^:private ia-server "ia600605.us.archive.org")
(def ^:private ia-dir "/6/items/webstersinternat00port")

(defonce ^:private page-map-cache (atom nil))

(defn load-page-map
  "Load printed-page -> leafNum mapping from data/scans/page_numbers.json."
  ([] (load-page-map "data/scans/page_numbers.json"))
  ([path]
   (or @page-map-cache
       (let [d (json/read-str (slurp path) :key-fn keyword)
             m (into {}
                     (for [{:keys [pageNumber leafNum]} (:pages d)
                           :when (and pageNumber (re-matches #"\d+" pageNumber))]
                       [(parse-long pageNumber) leafNum]))]
         (reset! page-map-cache m)))))

(defn page->leaf
  "Map printed Webster page number (1..1681) to Archive.org leaf number."
  [page-num]
  (or (get (load-page-map) page-num)
      (+ page-num 118)))

(defn extract-page-from-zip!
  "If `zip-path` (webstersinternat00port_jp2.zip) exists locally, extract leaf JP2
   and convert to JPEG at `out-file` using macOS `sips`. Returns true if extracted."
  [page-num out-file zip-path]
  (let [zf (io/file zip-path)]
    (when (.exists zf)
      (let [leaf  (page->leaf page-num)
            entry (format "%s_jp2/%s_%04d.jp2" ia-item ia-item leaf)
            tmp   (java.io.File/createTempFile "webster-leaf-" ".jp2")]
        (try
          (with-open [zip (java.util.zip.ZipFile. zf)]
            (when-let [ze (.getEntry zip entry)]
              (with-open [in (.getInputStream zip ze)]
                (io/copy in tmp))
              (let [pb (ProcessBuilder. ["sips" "-s" "format" "jpeg" "-s" "formatOptions" "92"
                                         (.getAbsolutePath tmp) "--out" (.getAbsolutePath (io/file out-file))])
                    proc (.start pb)
                    code (.waitFor proc)]
                (zero? code))))
          (finally
            (.delete tmp)))))))

(defn fetch-page-image!
  "Ensure data/scans/pNNNN.jpg exists locally — first trying local jp2.zip archive,
   then falling back to Archive.org BookReader endpoint. Returns java.io.File."
  ([page-num] (fetch-page-image! page-num "data/scans"))
  ([page-num dir]
   (let [f (io/file dir (format "p%04d.jpg" page-num))
         zip-path (str dir "/" ia-item "_jp2.zip")]
     (when-not (.exists f)
       (io/make-parents f)
       (when-not (try (extract-page-from-zip! page-num f zip-path) (catch Exception _ false))
         (let [leaf (page->leaf page-num)
               url  (format "https://%s/BookReader/BookReaderImages.php?zip=%s/%s_jp2.zip&file=%s_jp2/%s_%04d.jp2&id=%s&scale=1&rotate=0"
                            ia-server ia-dir ia-item ia-item ia-item leaf ia-item)
               client (-> (HttpClient/newBuilder)
                          (.followRedirects java.net.http.HttpClient$Redirect/NORMAL)
                          (.connectTimeout (Duration/ofSeconds 20))
                          (.build))
               req (-> (HttpRequest/newBuilder (URI/create url))
                       (.timeout (Duration/ofSeconds 60))
                       (.GET)
                       (.build))
               resp (.send client req (HttpResponse$BodyHandlers/ofByteArray))]
           (when-not (= 200 (.statusCode resp))
             (throw (ex-info "Failed to fetch page image" {:page page-num :leaf leaf :status (.statusCode resp)})))
           (with-open [out (io/output-stream f)]
             (.write out ^bytes (.body resp))))))
     f)))

(defn- buffered-image->b64-jpeg
  ([^BufferedImage img] (buffered-image->b64-jpeg img 0.85))
  ([^BufferedImage img ^double quality]
   (let [baos   (ByteArrayOutputStream.)
         writer (.next (ImageIO/getImageWritersByFormatName "jpg"))
         param  (doto (.getDefaultWriteParam writer)
                  (.setCompressionMode javax.imageio.ImageWriteParam/MODE_EXPLICIT)
                  (.setCompressionQuality (float quality)))]
     (try
       (with-open [ios (ImageIO/createImageOutputStream baos)]
         (.setOutput writer ios)
         (.write writer nil (javax.imageio.IIOImage. img nil nil) param))
       (finally (.dispose writer)))
     (.encodeToString (Base64/getEncoder) (.toByteArray baos)))))

(defn slice-page-tiles
  "Slice a full-resolution 3-column Webster page image into 6 crisp overlapping tiles
   (3 columns x top/bottom half) as base64 JPEG strings so diacritics stay razor-sharp."
  ([image-file] (slice-page-tiles image-file 0.82))
  ([image-file quality]
   (let [^BufferedImage img (ImageIO/read (io/file image-file))
         w (.getWidth img)
         h (.getHeight img)
         col-specs [[0.00 0.36]
                    [0.32 0.68]
                    [0.64 1.00]]
         row-specs [[0.00 0.53]
                    [0.47 1.00]]]
     (vec
       (for [[ci [x0 x1]] (map-indexed vector col-specs)
             [ri [y0 y1]] (map-indexed vector row-specs)
             :let [px (int (* x0 w))
                   py (int (* y0 h))
                   pw (min (- w px) (int (* (- x1 x0) w)))
                   ph (min (- h py) (int (* (- y1 y0) h)))
                   sub (.getSubimage img px py pw ph)]]
         {:label (format "col%d_%s" (inc ci) (if (zero? ri) "top" "bottom"))
          :w pw :h ph
          :b64 (buffered-image->b64-jpeg sub quality)})))))

;;; ============================================================================
;;; 3. Extract Page Entries Needing Patches from out/gcide.jsonl
;;; ============================================================================

(defn- collapse-unknown-runs
  "Collapse consecutive [\"unknown\"] siblings inside a children vector into a single [\"unknown\"]."
  [nodes]
  (reduce (fn [acc n]
            (if (and (= n ["unknown"]) (= (peek acc) ["unknown"]))
              acc
              (conj acc n)))
          []
          nodes))

(defn- extract-unknown-contexts
  "For an entry, return a vector of short context strings containing '[?]' for every
   contiguous ['unknown'] run (excluding missing <pr> nodes, which are handled by :needs_pr)."
  [entry]
  (let [contexts (transient [])]
    (letfn [(render-with-marker [node]
              (cond
                (string? node) node
                (vector? node)
                (let [[tag & more] node
                      attrs (when (map? (first more)) (first more))
                      chs   (collapse-unknown-runs (if attrs (rest more) more))]
                  (cond
                    (and (= tag "pr") (:missing attrs)) ""
                    (= tag "unknown") "[?]"
                    (= tag "br") " "
                    :else (apply str (map render-with-marker chs))))
                :else ""))]
      (doseq [p (:paragraphs entry)]
        (let [s (-> (apply str (map render-with-marker (collapse-unknown-runs (:body p))))
                    (str/replace #"\s+" " ")
                    str/trim)]
          (when (str/includes? s "[?]")
            (conj! contexts s)))))
    (persistent! contexts)))

(defn- count-unknowns-in-entry
  "Count contiguous non-pr ['unknown'] runs across all paragraphs of an entry."
  [entry]
  (letfn [(cnt [node]
            (cond
              (not (vector? node)) 0
              (and (= "pr" (first node)) (get-in node [1 :missing])) 0
              (= "unknown" (first node)) 1
              :else (let [more (rest node)
                          chs  (collapse-unknown-runs (if (map? (first more)) (rest more) more))]
                      (reduce + 0 (map cnt chs)))))]
    (reduce + 0 (for [p (:paragraphs entry)
                      n (collapse-unknown-runs (:body p))]
                  (cnt n)))))

(defn- has-missing-pr-tag?
  "True if the entry's head paragraph explicitly had a placeholder <pr>(?)</pr> or <pr>(<?/)</pr>."
  [entry]
  (let [p0 (first (:paragraphs entry))]
    (boolean
      (some #(and (vector? %) (= "pr" (first %)) (get-in % [1 :missing]))
            (g/find-header-tags (into ["p"] (:body p0)) #{"pr"})))))

(defn all-page-patch-requests
  "Single-pass read of `jsonl-path`: returns `{page-num [req1 req2 ...]}` for all
   1913 Webster pages that have entries needing pronunciation or [?] patches."
  ([] (all-page-patch-requests "out/gcide.jsonl"))
  ([jsonl-path]
   (with-open [r (io/reader jsonl-path)]
     (reduce
       (fn [acc line]
         (let [e (json/read-str line :key-fn keyword)]
           (if (and (:page e)
                    (or (empty? (:sources e))
                        (some #{"1913 Webster"} (:sources e))))
             (let [needs-pr? (nil? (:pronunciations e))
                   unk-cnt   (count-unknowns-in-entry e)]
               (if (or needs-pr? (pos? unk-cnt))
                 (let [req (cond-> {:id            (:id e)
                                    :headwords     (:headwords e)
                                    :pos           (or (:pos e) [])
                                    :needs_pr      needs-pr?
                                    :had_pr_tag    (has-missing-pr-tag? e)
                                    :unknown_count unk-cnt}
                             (pos? unk-cnt)
                             (assoc :unknown_contexts (extract-unknown-contexts e)))]
                   (update acc (:page e) (fnil conj []) req))
                 acc))
             acc)))
       (sorted-map)
       (line-seq r)))))

(defn page-patch-requests
  "Load all 1913 Webster entries on `page-num` from `jsonl-path` that need either
   a missing pronunciation or missing [?] tokens filled from the page scan."
  ([page-num] (page-patch-requests page-num "out/gcide.jsonl"))
  ([page-num jsonl-path]
   (get (all-page-patch-requests jsonl-path) page-num [])))

;;; ============================================================================
;;; 4. Gemini API Call with Structured JSON Schema
;;; ============================================================================

(def ^:private system-instruction
  (str/join
    "\n"
    ["You are a meticulous lexicographer transcribing missing fields from high-resolution scans of Webster's International / Revised Unabridged Dictionary (1890–1913)."
     "You are given 6 overlapping high-res image tiles covering one full 3-column page (col1_top, col1_bottom, col2_top, col2_bottom, col3_top, col3_bottom) and a JSON list of entries on this page that have missing pronunciations (`needs_pr: true`) or missing `[?]` words (`unknown_count > 0`, typically polytonic Greek, Hebrew, Arabic, or symbols)."
     ""
     "STRICT RULES:"
     "1. Transcribe ONLY what is physically printed on the page scan. NEVER guess or invent a pronunciation."
     "2. If an entry on the printed page has NO pronunciation in parentheses after the headword (common for adverbs/derivatives like `A-bys'mal-ly, adv.` or second parts of speech), return `\"pr\": null`."
     "3. Omit outer parentheses from `pr` (e.g., if the scan prints `(ȧ-bĭs′)`, return `\"ȧ·bĭs′\"`). Preserve abbreviated forms exactly as printed (e.g., `-tal`, `-tẽr`, `-ĭ·ty̆`) and alternatives (`ȧ·bī′` or `x or y`)."
     "4. Use Webster 1913 Unicode notation in `pr`:"
     "   - Syllable separator hyphen/dot: `·` (middle dot), compound hyphen: `-`"
     "   - Primary stress (heavy accent AFTER syllable): `′` (U+2032); Secondary stress (light accent): `″` (U+2033)"
     "   - Vowels:"
     "     * macron (long): ā ē ī ō ū ȳ, double-o macron: o͞o (o + U+035E + o)"
     "     * breve (short): ă ĕ ĭ ŏ ŭ y̆ (y + U+0306), double-o breve: o͝o (o + U+035D + o)"
     "     * dot above: ȧ (a as in ask/sofa)"
     "     * two dots above (diaeresis): ä ö ü"
     "     * dot below: ụ (U+1EE5, single dot below u, as in full/push)"
     "     * two dots below: a̤ (a + U+0324, as in all/water), ṳ (U+1E73, as in rude/abstruse)"
     "     * circumflex: â ê ô û"
     "     * tilde: ẽ (ONLY occurs before r, as in fern/her/-tẽr; NEVER use ỹ — Webster only has y̆ and ȳ)"
     "     * semilong (macron with small vertical bar above, common in unstressed syllables like a-kăd′ē̍-my̆): ā̍ ē̍ ī̍ ō̍ ū̍ (letter + U+0304 + U+030D)"
     "     * obscured italic vowels printed in italics inside parentheses (like `ment` in `ȧ-bŭt′ment`): write plain letters without diacritics (e.g. `ȧ·bŭt′ment`)"
     "   - Special consonants: ṉ (n with bar below = ng), t͡h (voiced th ligature), N (small-cap nasal N)."
     "5. For `unknowns`: return an array of EXACTLY `unknown_count` strings corresponding in left-to-right order to each `[?]` in `unknown_contexts`. For Greek words, transcribe accurate NFC polytonic Greek with breathings and accents (e.g., `ἄβυσσος`, `βυσσός`). If a `[?]` is genuinely illegible on the scan, return `\"?\"`."
     "6. Return an entry in `patches` for EVERY requested `id`."]))

(def ^:private response-schema
  {:type "OBJECT"
   :required ["patches"]
   :properties
   {:patches
    {:type "ARRAY"
     :items {:type "OBJECT"
             :required ["id" "pr" "unknowns"]
             :properties
             {:id       {:type "STRING"}
              :pr       {:type "STRING" :nullable true}
              :unknowns {:type "ARRAY" :items {:type "STRING"}}}}}}})

(def ^:private http-client
  (-> (HttpClient/newBuilder)
      (.connectTimeout (Duration/ofSeconds 30))
      (.build)))

(defn build-gemini-request
  "Build a GenerateContentRequest map for `tiles` + `requests` (used by both live and Batch API)."
  [{:keys [tiles requests temperature thinking-budget]
    :or   {temperature 0.0 thinking-budget 0}}]
  (let [parts   (into (mapv (fn [{:keys [b64]}]
                              {:inlineData {:mimeType "image/jpeg" :data b64}})
                            tiles)
                      [{:text (str "The 6 images above are tiles: "
                                   (str/join ", " (map :label tiles))
                                   ".\n\nFill missing `pr` and `unknowns` for these entries on this page:\n"
                                   (json/write-str requests))}])
        gen-cfg (cond-> {:temperature temperature
                         :maxOutputTokens 16384
                         :responseMimeType "application/json"
                         :responseSchema response-schema}
                  (some? thinking-budget)
                  (assoc :thinkingConfig {:thinkingBudget thinking-budget}))]
    {:systemInstruction {:parts [{:text system-instruction}]}
     :contents [{:role "user" :parts parts}]
     :generationConfig gen-cfg}))

(defn call-gemini-page!
  "Send page tiles + patch requests to Gemini API and return parsed response + usage."
  [{:keys [model tiles requests temperature thinking-budget]
    :or   {model "gemini-3.8-flash" temperature 0.0}}]
  (let [api-key (read-gemini-key)
        url     (format "https://generativelanguage.googleapis.com/v1beta/models/%s:generateContent?key=%s"
                        model api-key)
        payload (build-gemini-request {:tiles tiles
                                       :requests requests
                                       :temperature temperature
                                       :thinking-budget thinking-budget})
        req     (-> (HttpRequest/newBuilder (URI/create url))
                    (.header "Content-Type" "application/json")
                    (.timeout (Duration/ofSeconds 180))
                    (.POST (HttpRequest$BodyPublishers/ofString (json/write-str payload)))
                    (.build))
        t0      (System/nanoTime)
        resp    (.send http-client req (HttpResponse$BodyHandlers/ofString))
        elapsed (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0)
        body    (json/read-str (.body resp) :key-fn keyword)]
    (when-not (= 200 (.statusCode resp))
      (throw (ex-info "Gemini API error" {:status (.statusCode resp) :body body})))
    (let [text (get-in body [:candidates 0 :content :parts 0 :text])
          parsed (json/read-str text :key-fn keyword)]
      {:model       model
       :elapsed-sec elapsed
       :usage       (:usageMetadata body)
       :patches     (:patches parsed)})))

;;; ============================================================================
;;; 5. Validation & High-Level Runner
;;; ============================================================================

(defn decode-html-entities
  "Decode stray numeric HTML entities (e.g. &#x016B; or &#229;) and strip stray <i> tags."
  [^String s]
  (-> s
      (str/replace #"[\u0000-\u0008\u000B\u000C\u000E-\u001F]" "")
      (str/replace #"&#x([0-9a-fA-F]+);"
                   (fn [[_ hex]] (String. (Character/toChars (Integer/parseInt hex 16)))))
      (str/replace #"&#(\d+);"
                   (fn [[_ dec]] (String. (Character/toChars (Integer/parseInt dec 10)))))
      (str/replace #"</?i>" "")))

(defn normalize-pr-str
  "Normalize minor VLM artifacts in a Webster 1913 pronunciation string:
   - Decode stray HTML numeric entities and strip <i> tags
   - Fix Cyrillic lookalikes (e.g. ў -> y̆)
   - Normalize internal syllable hyphens between letters to middle dot '·'
     while preserving leading '-' on abbreviated forms like '-tẽr'."
  [pr-str]
  (when (and pr-str (not (str/blank? pr-str)))
    (-> pr-str
        decode-html-entities
        str/trim
        (str/replace "ў" "y\u0306")
        (str/replace "а" "a")
        (str/replace "е" "e")
        (str/replace "о" "o")
        (str/replace "с" "c")
        (str/replace "р" "p")
        ;; Strip accidental outer parens
        (str/replace #"^\((.*)\)$" "$1")
        ;; Normalize inner syllable hyphen (between two letters/marks) to '·'
        (str/replace #"(?<=[\p{L}\p{Mn}])-(?=[\p{L}])" "·"))))

(defn validate-patches
  "Validate returned patches against the page's request list."
  [requests patches]
  (let [req-by-id   (into {} (map (juxt :id identity) requests))
        patch-by-id (into {} (map (juxt :id identity) patches))
        missing-ids (vec (remove #(contains? patch-by-id %) (keys req-by-id)))
        extra-ids   (vec (remove #(contains? req-by-id %) (keys patch-by-id)))
        unk-mismatch (vec
                       (for [[id req] req-by-id
                             :let [p (get patch-by-id id)]
                             :when (and p (not= (:unknown_count req) (count (:unknowns p))))]
                         {:id id :expected (:unknown_count req) :got (count (:unknowns p))}))]
    {:requested       (count requests)
     :returned        (count patches)
     :missing-ids     missing-ids
     :extra-ids       extra-ids
     :unk-mismatches  unk-mismatch
     :pr-filled       (count (filter :pr patches))
     :unknowns-filled (reduce + 0 (map (comp count :unknowns) patches))
     :ok?             (and (empty? missing-ids) (empty? extra-ids) (empty? unk-mismatch))}))

(def ^:private openai-json-schema
  {:type "object"
   :additionalProperties false
   :required ["patches"]
   :properties
   {:patches
    {:type "array"
     :items {:type "object"
             :additionalProperties false
             :required ["id" "pr" "unknowns"]
             :properties
             {:id       {:type "string"}
              :pr       {:type ["string" "null"]}
              :unknowns {:type "array" :items {:type "string"}}}}}}})

(defn call-openai-compat-page!
  "Call an OpenAI-compatible vision chat-completions endpoint (OpenAI or DeepInfra)."
  [{:keys [endpoint host model tiles requests strict-schema? reasoning-effort temperature detail]
    :or   {strict-schema? true detail "high"}}]
  (let [api-key (or (read-netrc-password host)
                    (throw (ex-info (str "No API key in ~/.netrc for " host) {:host host})))
        user-content
        (into (mapv (fn [{:keys [b64]}]
                      {:type "image_url"
                       :image_url {:url (str "data:image/jpeg;base64," b64)
                                   :detail detail}})
                    tiles)
              [{:type "text"
                :text (str "The 6 images above are tiles: "
                           (str/join ", " (map :label tiles))
                           ".\nReturn ONLY valid JSON of the shape {\"patches\": [{\"id\": \"...\", \"pr\": \"...\" or null, \"unknowns\": [...]}, ...]}.\n\n"
                           "Fill missing `pr` and `unknowns` for these entries on this page:\n"
                           (json/write-str requests))}])
        payload (cond-> {:model model
                         :messages [{:role "system" :content system-instruction}
                                    {:role "user" :content user-content}]
                         :response_format (if strict-schema?
                                            {:type "json_schema"
                                             :json_schema {:name "page_patches"
                                                           :strict true
                                                           :schema openai-json-schema}}
                                            {:type "json_object"})}
                  (some? temperature) (assoc :temperature temperature)
                  (some? reasoning-effort) (assoc :reasoning_effort reasoning-effort))
        req     (-> (HttpRequest/newBuilder (URI/create endpoint))
                    (.header "Content-Type" "application/json")
                    (.header "Authorization" (str "Bearer " api-key))
                    (.timeout (Duration/ofSeconds 240))
                    (.POST (HttpRequest$BodyPublishers/ofString (json/write-str payload)))
                    (.build))
        t0      (System/nanoTime)
        resp    (.send http-client req (HttpResponse$BodyHandlers/ofString))
        elapsed (/ (Math/round (/ (- (System/nanoTime) t0) 1e7)) 100.0)
        body    (json/read-str (.body resp) :key-fn keyword)]
    (when-not (= 200 (.statusCode resp))
      (throw (ex-info "OpenAI-compat API error" {:host host :status (.statusCode resp) :body body})))
    (let [raw-text (get-in body [:choices 0 :message :content])
          cleaned  (-> raw-text
                       str/trim
                       (str/replace #"^```json\s*" "")
                       (str/replace #"^```\s*" "")
                       (str/replace #"\s*```$" ""))
          parsed   (json/read-str cleaned :key-fn keyword)]
      {:model       model
       :host        host
       :elapsed-sec elapsed
       :usage       (:usage body)
       :patches     (:patches parsed)})))

(defn patch-page!
  "End-to-end test for a single page: fetch scan, slice 6 tiles, call provider, validate.
   `:provider` can be :gemini (default), :openai, or :deepinfra."
  ([page-num] (patch-page! page-num {}))
  ([page-num {:keys [provider model jsonl-path thinking-budget reasoning-effort]
              :or   {provider :gemini jsonl-path "out/gcide.jsonl"}}]
   (let [img-file (fetch-page-image! page-num)
         tiles    (slice-page-tiles img-file)
         requests (page-patch-requests page-num jsonl-path)
         res      (case provider
                    :gemini
                    (call-gemini-page! {:model (or model "gemini-3.8-flash")
                                        :tiles tiles
                                        :requests requests
                                        :thinking-budget (if (some? thinking-budget) thinking-budget 0)})
                    :openai
                    (call-openai-compat-page! {:endpoint "https://api.openai.com/v1/chat/completions"
                                               :host "api.openai.com"
                                               :model (or model "gpt-5.4-mini")
                                               :tiles tiles
                                               :requests requests
                                               :strict-schema? true
                                               :reasoning-effort reasoning-effort})
                    :deepinfra
                    (call-openai-compat-page! {:endpoint "https://api.deepinfra.com/v1/openai/chat/completions"
                                               :host "api.deepinfra.com"
                                               :model (or model "Qwen/Qwen3-VL-235B-A22B-Instruct")
                                               :tiles tiles
                                               :requests requests
                                               :strict-schema? false
                                               :temperature 0.0}))
         val-res  (validate-patches requests (:patches res))]
     (assoc res
            :page page-num
            :requests requests
            :validation val-res))))

;;; ============================================================================
;;; 6. Applying Validated Patches to GCIDE Entries
;;; ============================================================================

(defn- replace-unknowns-in-node
  "Replace non-pr [\"unknown\"] runs in left-to-right order using strings from `unk-atom`."
  [node unk-atom]
  (cond
    (not (vector? node)) node
    (and (= "pr" (first node)) (get-in node [1 :missing])) node
    (= "unknown" (first node))
    (if-let [replacement (first @unk-atom)]
      (do (swap! unk-atom rest)
          ["patched" replacement])
      node)
    :else
    (let [[tag & more] node
          attrs (when (map? (first more)) (first more))
          chs   (collapse-unknown-runs (if attrs (rest more) more))
          new-chs (mapv #(replace-unknowns-in-node % unk-atom) chs)]
      (if attrs
        (into [tag attrs] new-chs)
        (into [tag] new-chs)))))

(defn- fill-missing-pr-in-body
  "Replace the first [\"pr\" {:missing true} ...] in `body` with [\"pr\" \"(...)\"].
   If no placeholder pr existed, insert after the first [\"hw\" ...] or [\"mhw\" ...]."
  [body pr-str]
  (let [replaced? (atom false)
        body1 (mapv (fn [node]
                      (if (and (not @replaced?)
                               (vector? node)
                               (= "pr" (first node))
                               (get-in node [1 :missing]))
                        (do (reset! replaced? true)
                            ["pr" (str "(" pr-str ")")])
                        node))
                    body)]
    (if @replaced?
      body1
      (let [inserted? (atom false)]
        (reduce (fn [acc node]
                  (if (and (not @inserted?)
                           (vector? node)
                           (#{"hw" "mhw"} (first node)))
                    (do (reset! inserted? true)
                        (-> acc (conj node) (conj " ") (conj ["pr" (str "(" pr-str ")")])))
                    (conj acc node)))
                []
                body1)))))

(defn apply-patch-to-entry
  "Apply a single `{:id ... :pr ... :unknowns [...]}` patch cleanly onto a GCIDE entry map."
  [entry {:keys [pr unknowns]}]
  (let [clean-pr  (normalize-pr-str pr)
        clean-unk (when (seq unknowns) (mapv decode-html-entities unknowns))
        unk-atom  (atom (seq clean-unk))
        new-paras
        (vec
          (map-indexed
            (fn [idx p]
              (let [b0 (:body p)
                    b1 (if (and (zero? idx) clean-pr)
                         (fill-missing-pr-in-body b0 clean-pr)
                         b0)
                    b2 (if (seq clean-unk)
                         (mapv #(replace-unknowns-in-node % unk-atom)
                               (collapse-unknown-runs b1))
                         b1)]
                (assoc p :body b2 :text (g/node->text (into ["p"] b2)))))
            (:paragraphs entry)))]
    (cond-> (assoc entry :paragraphs new-paras)
      (and clean-pr (nil? (:pronunciations entry)))
      (assoc :pronunciations [clean-pr]))))

;;; ============================================================================
;;; 7. Resumable Multi-Page Runner -> out/scan_patches.jsonl
;;; ============================================================================

(defn load-patched-pages
  "Return the set of page numbers already written to `patches-path`."
  [patches-path]
  (let [f (io/file patches-path)]
    (if-not (.exists f)
      #{}
      (with-open [r (io/reader f)]
        (into #{}
              (keep (fn [line]
                      (when-not (str/blank? line)
                        (:page (json/read-str line :key-fn keyword)))))
              (line-seq r))))))

(defn run-pages!
  "Resumably patch `page-nums` and append one JSONL record per page to `out-path`.
   Skips pages already present in `out-path`. Logs progress and errors without aborting."
  [page-nums {:keys [out-path provider model thinking-budget reasoning-effort concurrency]
              :or   {out-path "out/scan_patches.jsonl"
                     provider :gemini
                     model "gemini-3.8-flash"
                     thinking-budget 0
                     concurrency 4}}]
  (io/make-parents (io/file out-path))
  (let [done-pages (load-patched-pages out-path)
        todo       (vec (remove done-pages page-nums))
        lock       (Object.)
        ok-cnt     (atom 0)
        err-cnt    (atom 0)]
    (println (format "Pages requested: %d | already done: %d | todo: %d"
                     (count page-nums) (- (count page-nums) (count todo)) (count todo)))
    (with-open [w (io/writer out-path :append true :encoding "UTF-8")]
      (let [work (fn [pg]
                   (try
                     (let [res (patch-page! pg {:provider provider
                                                :model model
                                                :thinking-budget thinking-budget
                                                :reasoning-effort reasoning-effort})
                           cleaned-patches (mapv #(update % :pr normalize-pr-str) (:patches res))
                           record {:page pg
                                   :model (:model res)
                                   :elapsed_sec (:elapsed-sec res)
                                   :usage (:usage res)
                                   :validation (:validation res)
                                   :patches cleaned-patches}]
                       (locking lock
                         (.write w (json/write-str record))
                         (.write w "\n")
                         (.flush w)
                         (let [n (swap! ok-cnt inc)]
                           (println (format "[%d/%d] p.%d OK (%.1fs, pr=%d, unk=%d)"
                                            n (count todo) pg (:elapsed-sec res)
                                            (get-in res [:validation :pr-filled])
                                            (get-in res [:validation :unknowns-filled]))))))
                     (catch Exception e
                       (swap! err-cnt inc)
                       (locking lock
                         (println (format "[ERR] p.%d: %s %s" pg (.getMessage e) (or (ex-data e) "")))))))]
        (if (<= concurrency 1)
          (doseq [pg todo] (work pg))
          (let [pool (java.util.concurrent.Executors/newFixedThreadPool concurrency)
                futs (mapv #(.submit pool ^Callable (fn [] (work %))) todo)]
            (try
              (doseq [f futs] (.get f))
              (finally (.shutdown pool)))))))
    {:done @ok-cnt :errors @err-cnt :out-path out-path}))
