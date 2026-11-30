#!/usr/bin/env bb

(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.java.shell :refer [sh]]
         '[clojure.string :as str])

(def module-dirs ["engines" "plugins"])
(def work-dir "build-workspace")
(def public-dir "public")

(defn blank-str? [v]
  (or (not (string? v)) (str/blank? v)))

(defn http-url? [s]
  (boolean (and (string? s) (re-find #"^https?://" s))))

(defn clean-rel-path
  "Normalizes a manifest-relative path by stripping query strings and leading ./ or /."
  [raw]
  (-> raw
      (str/replace #"\?.*$" "")
      (str/replace #"^(\./|/)+" "")))

(defn safe-rel-path? [rel]
  (and (not (str/blank? rel))
       (not (str/starts-with? rel "/"))
       (not (some #(= ".." %) (str/split rel #"/")))))

(defn check-asset [out-dir label raw-path {:keys [allow-http? parse-edn?]}]
  (cond
    (blank-str? raw-path)
    [(str label " must be a non-empty string")]

    (and allow-http? (http-url? raw-path))
    []

    :else
    (let [rel (clean-rel-path raw-path)]
      (if-not (safe-rel-path? rel)
        [(str label " has unsafe path: " (pr-str raw-path))]
        (let [f (io/file out-dir rel)]
          (cond
            (not (.exists f))
            [(str label " references missing file: " rel)]

            (not (.isFile f))
            [(str label " is not a regular file: " rel)]

            (zero? (.length f))
            [(str label " is an empty file: " rel)]

            parse-edn?
            (try
              (let [parsed (edn/read-string (slurp f))]
                (if (map? parsed)
                  []
                  [(str label " (" rel ") must parse to an EDN map")]))
              (catch Exception e
                [(str label " (" rel ") is not valid EDN: " (.getMessage e))]))

            :else []))))))

(defn validate-entry-schema [category file]
  (let [rel-path (str category "/" (.getName file))
        slug (str/replace (.getName file) #"\.edn$" "")
        parsed (try
                 {:ok? true :data (edn/read-string (slurp file))}
                 (catch Exception e
                   {:ok? false :error (.getMessage e)}))]
    (if-not (:ok? parsed)
      {:category category
       :slug slug
       :file-path rel-path
       :errors [(str "Invalid EDN: " (:error parsed))]}
      (let [data (:data parsed)
            errors (cond-> []
                     (not (map? data))
                     (conj "Registry entry must be an EDN map")

                     (and (map? data) (contains? data :local-path))
                     (conj ":local-path is not allowed in registry PRs")

                     (and (map? data) (blank-str? (:repository data)))
                     (conj "Missing or blank :repository")

                     (and (map? data)
                          (string? (:repository data))
                          (not (str/starts-with? (:repository data) "https://")))
                     (conj ":repository must use https://")

                     (and (map? data) (blank-str? (:branch data)))
                     (conj "Missing or blank :branch")

                     (and (map? data) (blank-str? (:commit data)))
                     (conj "Missing or blank :commit")

                     (and (map? data)
                          (string? (:commit data))
                          (not (re-matches #"[0-9a-fA-F]{40}" (:commit data))))
                     (conj ":commit must be a full 40-character git SHA")

                     (and (map? data) (blank-str? (:name data)))
                     (conj "Missing or blank :name")

                     (and (map? data) (blank-str? (:author data)))
                     (conj "Missing or blank :author")

                     (and (map? data) (blank-str? (:description data)))
                     (conj "Missing or blank :description"))]
        {:category category
         :slug slug
         :file-path rel-path
         :data (when (map? data) data)
         :errors errors}))))

(defn validate-commit-on-branch [category slug {:keys [branch commit]}]
  (let [repo-dir (io/file work-dir category slug)]
    (if-not (.exists repo-dir)
      [(str "Missing cloned workspace for " category "/" slug " (run scripts/aggregate.clj first)")]
      (let [ref (str "refs/remotes/origin/" branch)
            ref-check (sh "git" "-C" (.getPath repo-dir) "rev-parse" "--verify" ref)]
        (if-not (zero? (:exit ref-check))
          [(str "Declared :branch '" branch "' does not exist in remote repository")]
          (let [anc-check (sh "git" "-C" (.getPath repo-dir)
                              "merge-base" "--is-ancestor" commit ref)]
            (if-not (zero? (:exit anc-check))
              [(str "Commit " (subs commit 0 7) " is not on branch '" branch "'")]
              [])))))))

(defn validate-manifest [category out-dir]
  (let [manifest-file (io/file out-dir "manifest.edn")]
    (if-not (.exists manifest-file)
      {:errors [(str "Missing " (.getPath manifest-file))]}
      (let [parsed (try
                     {:ok? true :manifest (edn/read-string (slurp manifest-file))}
                     (catch Exception e
                       {:ok? false :error (.getMessage e)}))]
        (if-not (:ok? parsed)
          {:errors [(str "Invalid manifest.edn: " (:error parsed))]}
          (let [m (:manifest parsed)]
            (if-not (map? m)
              {:errors ["manifest.edn must parse to an EDN map"]}
              (let [path-str (:path m)
                    path-is-edn? (and (string? path-str)
                                      (str/ends-with? (clean-rel-path path-str) ".edn"))
                    base-errors
                    (cond-> []
                      (not (keyword? (:id m)))
                      (conj "manifest.edn :id must be a keyword")

                      (blank-str? (:name m))
                      (conj "manifest.edn missing or blank :name")

                      (blank-str? (:description m))
                      (conj "manifest.edn missing or blank :description")

                      (blank-str? (:version m))
                      (conj "manifest.edn missing or blank :version")

                      (and (= category "engines") (blank-str? (:config-key m)))
                      (conj "engine manifest.edn missing or blank :config-key")

                      (and (= category "engines") (not (map? (:shadow-module m))))
                      (conj "engine manifest.edn missing :shadow-module map"))
                    path-errors (check-asset out-dir "manifest :path" path-str
                                             {:allow-http? false :parse-edn? path-is-edn?})
                    theme-errors (if (contains? m :theme-url)
                                   (if (nil? (:theme-url m))
                                     []
                                     (check-asset out-dir "manifest :theme-url" (:theme-url m)
                                                  {:allow-http? true :parse-edn? false}))
                                   [])
                    i18n-errors (if (some? (:i18n m))
                                  (check-asset out-dir "manifest :i18n" (:i18n m)
                                               {:allow-http? false :parse-edn? true})
                                  [])
                    ext-errors (if (contains? m :external-scripts)
                                 (let [scripts (:external-scripts m)]
                                   (if-not (sequential? scripts)
                                     ["manifest :external-scripts must be a sequence"]
                                     (vec (mapcat #(check-asset out-dir
                                                                "manifest :external-scripts entry"
                                                                %
                                                                {:allow-http? true
                                                                 :parse-edn? false})
                                                  scripts))))
                                 [])
                    copy-errors (if (contains? m :copy-files)
                                  (let [items (:copy-files m)]
                                    (if-not (sequential? items)
                                      ["manifest :copy-files must be a sequence"]
                                      (vec (mapcat (fn [item]
                                                     (if-not (map? item)
                                                       ["manifest :copy-files entry must be a map"]
                                                       (check-asset out-dir
                                                                    "manifest :copy-files :to"
                                                                    (:to item)
                                                                    {:allow-http? false
                                                                     :parse-edn? false})))
                                                   items))))
                                  [])
                    engine-scripts (let [ec (:engine-config m)]
                                     (keep identity
                                           [(when-let [s (get-in ec [:notifications
                                                                     :notification-script])]
                                              ["engine-config :notification-script" s])
                                            (when-let [s (get-in ec [:calling :driver-script])]
                                              ["engine-config :driver-script" s])
                                            (when-let [s (get-in ec [:calling :encoder-script])]
                                              ["engine-config :encoder-script" s])]))
                    ec-errors (vec (mapcat (fn [[lbl s]]
                                             (check-asset out-dir lbl s
                                                          {:allow-http? true
                                                           :parse-edn? false}))
                                           engine-scripts))]
                {:manifest m
                 :errors (vec (concat base-errors
                                      path-errors
                                      theme-errors
                                      i18n-errors
                                      ext-errors
                                      copy-errors
                                      ec-errors))}))))))))

(defn validate-registry-output [entries]
  (let [reg-file (io/file public-dir "registry.edn")]
    (if-not (.exists reg-file)
      ["Missing aggregated public/registry.edn"]
      (let [parsed (try
                     {:ok? true :reg (edn/read-string (slurp reg-file))}
                     (catch Exception e
                       {:ok? false :error (.getMessage e)}))]
        (if-not (:ok? parsed)
          [(str "Invalid public/registry.edn: " (:error parsed))]
          (let [reg (:reg parsed)]
            (if-not (map? reg)
              ["public/registry.edn must parse to a map"]
              (vec
               (for [{:keys [category slug]} entries
                     :let [item (get-in reg [(keyword category) (keyword slug)])]
                     :when (or (not (map? item))
                               (blank-str? (:manifest-url item)))]
                 (str "public/registry.edn missing aggregated entry or :manifest-url for "
                      category "/" slug))))))))))

(defn find-duplicate-ids [results]
  (->> results
       (filter #(some? (get-in % [:manifest :id])))
       (group-by (juxt :category #(get-in % [:manifest :id])))
       (keep (fn [[[category id] items]]
               (when (> (count items) 1)
                 (str "Duplicate manifest :id " id " in " category ": "
                      (str/join ", " (map :file-path items))))))
       vec))

(defn write-step-summary! [results global-errors schema-only?]
  (when-let [summary-file (not-empty (System/getenv "GITHUB_STEP_SUMMARY"))]
    (let [heading (if schema-only?
                    "## Registry Schema Validation"
                    "## Registry Full Validation")
          rows (for [{:keys [file-path manifest errors]} results
                     :let [ok? (empty? errors)
                           ver (or (:version manifest) "-")
                           id (or (some-> (:id manifest) str) "-")
                           detail (if ok?
                                    "OK"
                                    (str/replace (str/join "; " errors) "|" "\\|"))]]
                 (str "| `" file-path "` | `" id "` | `" ver "` | "
                      (if ok? "PASS" "FAIL") " | " detail " |"))
          lines (concat [heading
                         ""
                         "| Entry | ID | Version | Status | Details |"
                         "| --- | --- | --- | --- | --- |"]
                        rows
                        (when (seq global-errors)
                          (concat ["" "### Global Errors"]
                                  (map #(str "- " %) global-errors))))]
      (spit summary-file (str (str/join "\n" lines) "\n") :append true))))

(defn -main [& args]
  (let [schema-only? (boolean (some #{"--schema-only"} args))
        entries (->> module-dirs
                     (mapcat (fn [dir-name]
                               (let [dir (io/file dir-name)]
                                 (when (.exists dir)
                                   (->> (.listFiles dir)
                                        (filter #(str/ends-with? (.getName %) ".edn"))
                                        (sort-by #(.getName %))
                                        (map #(validate-entry-schema dir-name %)))))))
                     vec)
        results (mapv (fn [entry]
                        (if (or schema-only? (seq (:errors entry)))
                          entry
                          (let [{:keys [category slug data]} entry
                                out-dir (str public-dir "/" category "/" slug "/" (:commit data))
                                branch-errs (validate-commit-on-branch category slug data)
                                {:keys [manifest errors]} (validate-manifest category out-dir)]
                            (assoc entry
                                   :manifest manifest
                                   :errors (vec (concat (:errors entry) branch-errs errors))))))
                      entries)
        global-errors (if schema-only?
                        []
                        (vec (concat (validate-registry-output entries)
                                     (find-duplicate-ids results))))
        all-errors (concat (mapcat (fn [{:keys [file-path errors]}]
                                     (map #(str file-path ": " %) errors))
                                   results)
                           global-errors)]
    (println (str "Validating " (count results) " registry entries"
                  (when schema-only? " (schema-only)") "..."))
    (doseq [{:keys [file-path manifest errors]} results]
      (if (empty? errors)
        (println (str "  PASS " file-path
                      (when manifest
                        (str " (" (:id manifest) " v" (:version manifest) ")"))))
        (do
          (println (str "  FAIL " file-path))
          (doseq [err errors]
            (println (str "       - " err))))))
    (when (seq global-errors)
      (println "Global validation errors:")
      (doseq [err global-errors]
        (println (str "  - " err))))
    (write-step-summary! results global-errors schema-only?)
    (if (seq all-errors)
      (do
        (println (str "\nValidation failed with " (count all-errors) " error(s)."))
        (System/exit 1))
      (do
        (println "\nAll registry checks passed!")
        (System/exit 0)))))

(apply -main *command-line-args*)
