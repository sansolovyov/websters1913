(ns gemini-batch
  (:require [clojure.data.json :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [scan-patch :as sp])
  (:import [java.net URI]
           [java.net.http HttpClient HttpRequest HttpRequest$BodyPublishers HttpResponse$BodyHandlers]
           [java.nio.file Path]
           [java.time Duration]
           [java.util.concurrent Executors]))

(def ^:private http-client
  (-> (HttpClient/newBuilder)
      (.connectTimeout (Duration/ofSeconds 30))
      (.build)))

;;; ============================================================================
;;; 1. Build Batch JSONL Chunks (streaming, parallel image slicing)
;;; ============================================================================

(defn write-batch-jsonl!
  "Write a Gemini Batch API JSONL file for `page-nums` using precomputed `reqs-by-page`.
   Each line is `{\"key\": \"page-NNNN\", \"request\": <GenerateContentRequest>}`.
   Uses parallel worker threads to extract/slice JPEG tiles cleanly without blowing RAM or disk."
  [page-nums reqs-by-page out-jsonl {:keys [thinking-budget jpeg-quality workers scan-dir keep-jpg?]
                                      :or   {thinking-budget 0
                                             jpeg-quality 0.80
                                             workers 6
                                             scan-dir "data/scans"
                                             keep-jpg? false}}]
  (io/make-parents (io/file out-jsonl))
  (let [valid-pages (vec (filter #(seq (get reqs-by-page %)) page-nums))
        lock (Object.)
        written (atom 0)
        failed (atom [])]
    (with-open [w (io/writer out-jsonl :encoding "UTF-8")]
      (let [pool (Executors/newFixedThreadPool workers)
            work (fn [pg]
                   (let [cached-f (io/file scan-dir (format "p%04d.jpg" pg))
                         existed? (.exists cached-f)]
                     (try
                       (let [img-file (sp/fetch-page-image! pg scan-dir)
                             tiles    (sp/slice-page-tiles img-file jpeg-quality)
                             reqs     (get reqs-by-page pg)
                             payload  (sp/build-gemini-request {:tiles tiles
                                                                :requests reqs
                                                                :thinking-budget thinking-budget})
                             line     (json/write-str {:key (format "page-%04d" pg)
                                                       :request payload})]
                         (locking lock
                           (.write w line)
                           (.write w "\n")
                           (swap! written inc)))
                       (catch Exception e
                         (locking lock
                           (swap! failed conj {:page pg :error (.getMessage e)})))
                       (finally
                         (when (and (not keep-jpg?) (not existed?) (.exists cached-f))
                           (.delete cached-f))))))
            futs (mapv #(.submit pool ^Callable (fn [] (work %))) valid-pages)]
        (try
          (doseq [f futs] (.get f))
          (finally (.shutdown pool)))))
    {:path out-jsonl
     :pages-requested (count valid-pages)
     :pages-written @written
     :failed @failed
     :size-mb (/ (Math/round (/ (.length (io/file out-jsonl)) 10485.76)) 100.0)}))

;;; ============================================================================
;;; 2. Gemini Files API Resumable Upload
;;; ============================================================================

(defn upload-jsonl-file!
  "Upload a local JSONL file via Gemini Files API resumable upload protocol.
   Streams directly from disk (`BodyPublishers/ofFile`), safe for multi-hundred-MB chunks.
   Returns the uploaded file resource map (including `:name`, e.g. \"files/abc123\")."
  [file-path display-name]
  (let [api-key (sp/read-gemini-key)
        f       (io/file file-path)
        nbytes  (.length f)
        ;; Step 1: initiate resumable upload session
        init-req (-> (HttpRequest/newBuilder
                       (URI/create "https://generativelanguage.googleapis.com/upload/v1beta/files"))
                     (.header "x-goog-api-key" api-key)
                     (.header "X-Goog-Upload-Protocol" "resumable")
                     (.header "X-Goog-Upload-Command" "start")
                     (.header "X-Goog-Upload-Header-Content-Length" (str nbytes))
                     (.header "X-Goog-Upload-Header-Content-Type" "application/jsonl")
                     (.header "Content-Type" "application/json")
                     (.timeout (Duration/ofSeconds 60))
                     (.POST (HttpRequest$BodyPublishers/ofString
                              (json/write-str {:file {:display_name display-name}})))
                     (.build))
        init-resp (.send http-client init-req (HttpResponse$BodyHandlers/ofString))]
    (when-not (= 200 (.statusCode init-resp))
      (throw (ex-info "Files API upload init failed"
                      {:status (.statusCode init-resp) :body (.body init-resp)})))
    (let [upload-url (-> (.headers init-resp)
                         (.firstValue "x-goog-upload-url")
                         (.orElseThrow #(ex-info "Missing x-goog-upload-url header" {})))
          ;; Step 2: stream bytes from file (HttpClient sets Content-Length automatically)
          put-req (-> (HttpRequest/newBuilder (URI/create upload-url))
                      (.header "X-Goog-Upload-Offset" "0")
                      (.header "X-Goog-Upload-Command" "upload, finalize")
                      (.timeout (Duration/ofMinutes 15))
                      (.POST (HttpRequest$BodyPublishers/ofFile (.toPath f)))
                      (.build))
          put-resp (.send http-client put-req (HttpResponse$BodyHandlers/ofString))]
      (when-not (= 200 (.statusCode put-resp))
        (throw (ex-info "Files API upload finalize failed"
                        {:status (.statusCode put-resp) :body (.body put-resp)})))
      (:file (json/read-str (.body put-resp) :key-fn keyword)))))

;;; ============================================================================
;;; 3. Batch Job Creation, Polling, and Result Download
;;; ============================================================================

(defn create-batch-job!
  "Create a Gemini Batch API job referencing an uploaded file resource name."
  [{:keys [model file-name display-name]
    :or   {model "gemini-3.8-flash"}}]
  (let [api-key (sp/read-gemini-key)
        url     (format "https://generativelanguage.googleapis.com/v1beta/models/%s:batchGenerateContent"
                        model)
        payload {:batch {:display_name display-name
                         :input_config {:file_name file-name}}}
        req     (-> (HttpRequest/newBuilder (URI/create url))
                    (.header "x-goog-api-key" api-key)
                    (.header "Content-Type" "application/json")
                    (.timeout (Duration/ofSeconds 60))
                    (.POST (HttpRequest$BodyPublishers/ofString (json/write-str payload)))
                    (.build))
        resp    (.send http-client req (HttpResponse$BodyHandlers/ofString))
        body    (json/read-str (.body resp) :key-fn keyword)]
    (when-not (= 200 (.statusCode resp))
      (throw (ex-info "batchGenerateContent failed"
                      {:status (.statusCode resp) :body body})))
    body))

(defn get-batch-job
  "Fetch current status of a batch job by resource name (e.g. \"batches/xyz\")."
  [batch-name]
  (let [api-key (sp/read-gemini-key)
        url     (format "https://generativelanguage.googleapis.com/v1beta/%s" batch-name)
        req     (-> (HttpRequest/newBuilder (URI/create url))
                    (.header "x-goog-api-key" api-key)
                    (.timeout (Duration/ofSeconds 60))
                    (.GET)
                    (.build))
        resp    (.send http-client req (HttpResponse$BodyHandlers/ofString))
        body    (json/read-str (.body resp) :key-fn keyword)]
    (when-not (= 200 (.statusCode resp))
      (throw (ex-info "get-batch-job failed" {:batch batch-name :status (.statusCode resp) :body body})))
    body))

(defn batch-state
  "Extract normalized state keyword/string and output file name from a batch job response."
  [job]
  (let [state (or (get-in job [:metadata :state])
                  (:state job))
        resp-file (or (get-in job [:response :responsesFile])
                      (get-in job [:response :responses_file])
                      (get-in job [:metadata :output :responsesFile])
                      (get-in job [:dest :fileName])
                      (get-in job [:dest :file_name]))]
    {:name (:name job)
     :done? (boolean (or (:done job)
                         (#{"BATCH_STATE_SUCCEEDED" "BATCH_STATE_FAILED"
                            "BATCH_STATE_CANCELLED" "BATCH_STATE_EXPIRED"
                            "JOB_STATE_SUCCEEDED" "JOB_STATE_FAILED"} state)))
     :succeeded? (boolean (#{"BATCH_STATE_SUCCEEDED" "JOB_STATE_SUCCEEDED"} state))
     :state state
     :responses-file resp-file
     :batch-stats (or (get-in job [:metadata :batchStats])
                      (get-in job [:metadata :batch_stats]))}))

(defn download-responses-file!
  "Download the completed batch output JSONL file to `out-path`."
  [responses-file out-path]
  (let [api-key (sp/read-gemini-key)
        url     (format "https://generativelanguage.googleapis.com/download/v1beta/%s:download?alt=media"
                        responses-file)
        req     (-> (HttpRequest/newBuilder (URI/create url))
                    (.header "x-goog-api-key" api-key)
                    (.timeout (Duration/ofMinutes 10))
                    (.GET)
                    (.build))
        out-f   (io/file out-path)]
    (io/make-parents out-f)
    (let [resp (.send http-client req (HttpResponse$BodyHandlers/ofFile (.toPath out-f)))]
      (when-not (= 200 (.statusCode resp))
        (throw (ex-info "download-responses-file failed"
                        {:file responses-file :status (.statusCode resp)})))
      out-f)))

;;; ============================================================================
;;; 4. Parse & Ingest Batch Output JSONL into out/scan_patches.jsonl
;;; ============================================================================

(defn ingest-batch-response-file!
  "Parse a downloaded Gemini Batch response JSONL file, validate each page against
   `reqs-by-page`, normalize pronunciations, and append new pages to `patches-jsonl`."
  [resp-jsonl-path reqs-by-page patches-jsonl]
  (io/make-parents (io/file patches-jsonl))
  (let [already-done (sp/load-patched-pages patches-jsonl)
        ingested (atom 0)
        skipped  (atom 0)
        errors   (atom [])]
    (with-open [r (io/reader resp-jsonl-path :encoding "UTF-8")
                w (io/writer patches-jsonl :append true :encoding "UTF-8")]
      (doseq [line (line-seq r)
              :when (not (str/blank? line))]
        (try
          (let [row  (json/read-str line :key-fn keyword)
                k    (:key row)
                pg   (parse-long (second (re-matches #"page-(\d+)" (str k))))
                resp (:response row)]
            (cond
              (contains? already-done pg)
              (swap! skipped inc)

              (:error row)
              (swap! errors conj {:page pg :error (:error row)})

              :else
              (let [txt    (get-in resp [:candidates 0 :content :parts 0 :text])
                    parsed (json/read-str txt :key-fn keyword)
                    raw-ps (:patches parsed)
                    clean-ps (mapv #(update % :pr sp/normalize-pr-str) raw-ps)
                    reqs   (get reqs-by-page pg [])
                    val-res (sp/validate-patches reqs clean-ps)
                    record {:page pg
                            :model (or (:modelVersion resp) "gemini-3.8-flash")
                            :usage (:usageMetadata resp)
                            :validation val-res
                            :patches clean-ps}]
                (.write w (json/write-str record))
                (.write w "\n")
                (swap! ingested inc))))
          (catch Exception e
            (swap! errors conj {:error (.getMessage e)
                                :snippet (subs line 0 (min 180 (count line)))})))))
    {:ingested @ingested :skipped @skipped :errors @errors}))

;;; ============================================================================
;;; 5. Orchestrate Multi-Chunk Full-Corpus Submission & Tracking
;;; ============================================================================

(defn save-jobs-manifest! [manifest-path jobs]
  (io/make-parents (io/file manifest-path))
  (spit manifest-path (pr-str jobs)))

(defn load-jobs-manifest [manifest-path]
  (let [f (io/file manifest-path)]
    (if (.exists f)
      (edn/read-string (slurp f))
      [])))

(defn submit-chunked-batches!
  "Partition `page-nums` into chunks of `chunk-size` pages, build each batch JSONL,
   upload via Files API, submit to Gemini Batch API, and persist manifest to `manifest-path`.
   Deletes each temporary upload JSONL after upload to conserve disk space."
  [page-nums {:keys [chunk-size model thinking-budget manifest-path patches-jsonl
                     batch-dir delete-input-after-upload?]
              :or   {chunk-size 200
                     model "gemini-3.8-flash"
                     thinking-budget 0
                     manifest-path "out/batch_jobs.edn"
                     patches-jsonl "out/scan_patches.jsonl"
                     batch-dir "out/batches"
                     delete-input-after-upload? true}}]
  (let [reqs-by-page (sp/all-page-patch-requests)
        done-pages   (sp/load-patched-pages patches-jsonl)
        todo-pages   (vec (filter #(and (seq (get reqs-by-page %))
                                        (not (contains? done-pages %)))
                                  page-nums))
        chunks       (vec (partition-all chunk-size todo-pages))
        existing     (vec (load-jobs-manifest manifest-path))
        existing-labels (set (map :label existing))
        submitted    (atom existing)]
    (println (format "Total todo pages: %d across %d batch chunk(s) (chunk-size=%d)"
                     (count todo-pages) (count chunks) chunk-size))
    (doseq [[idx chunk] (map-indexed vector chunks)]
      (let [p-start (first chunk)
            p-end   (last chunk)
            label   (format "webster1913-p%04d-p%04d" p-start p-end)
            jpath   (format "%s/%s.jsonl" batch-dir label)]
        (if (contains? existing-labels label)
          (println (format "\n[Chunk %d/%d] Skipping %s (already in manifest)" (inc idx) (count chunks) label))
          (do
            (println (format "\n[Chunk %d/%d] Building %s (%d pages)..." (inc idx) (count chunks) label (count chunk)))
            (let [build-res (write-batch-jsonl! chunk reqs-by-page jpath {:thinking-budget thinking-budget})]
              (println (format "  Built %.1f MB (%d pages, %d failed)"
                               (:size-mb build-res) (:pages-written build-res) (count (:failed build-res))))
              (when (pos? (:pages-written build-res))
                (println "  Uploading to Gemini Files API...")
                (let [uf   (upload-jsonl-file! jpath (str label ".jsonl"))
                      _    (println "  Uploaded:" (:name uf))
                      job  (create-batch-job! {:model model
                                               :file-name (:name uf)
                                               :display-name label})
                      info {:label label
                            :batch-name (:name job)
                            :file-name (:name uf)
                            :model model
                            :page-range [p-start p-end]
                            :page-count (:pages-written build-res)
                            :failed-build (:failed build-res)
                            :state (or (get-in job [:metadata :state]) (:state job))
                            :ingested? false}]
                  (println "  Submitted batch:" (:batch-name info) "| state:" (:state info))
                  (swap! submitted conj info)
                  (save-jobs-manifest! manifest-path @submitted)
                  (when delete-input-after-upload?
                    (.delete (io/file jpath))))))))))
    @submitted))

(defn poll-and-ingest-all!
  "Check status of all non-ingested jobs in `manifest-path`; download & ingest any
   that succeeded into `patches-jsonl`. Returns updated manifest summary."
  [{:keys [manifest-path patches-jsonl batch-dir]
    :or   {manifest-path "out/batch_jobs.edn"
           patches-jsonl "out/scan_patches.jsonl"
           batch-dir "out/batches"}}]
  (let [reqs-by-page (sp/all-page-patch-requests)
        jobs (load-jobs-manifest manifest-path)
        updated
        (mapv (fn [j]
                (if (:ingested? j)
                  j
                  (let [raw (get-batch-job (:batch-name j))
                        st  (batch-state raw)]
                    (println (format "  %-26s | %-24s | stats=%s"
                                     (:label j) (:state st) (:batch-stats st)))
                    (if (and (:succeeded? st) (:responses-file st))
                      (let [out-resp (format "%s/%s.responses.jsonl" batch-dir (:label j))
                            _ (download-responses-file! (:responses-file st) out-resp)
                            ing (ingest-batch-response-file! out-resp reqs-by-page patches-jsonl)]
                        (println (format "    -> Ingested %d pages (skipped %d, errors %d)"
                                         (:ingested ing) (:skipped ing) (count (:errors ing))))
                        (assoc j
                               :state (:state st)
                               :responses-file (:responses-file st)
                               :ingested? true
                               :ingest-summary ing))
                      (assoc j :state (:state st) :batch-stats (:batch-stats st))))))
              jobs)]
    (save-jobs-manifest! manifest-path updated)
    updated))
