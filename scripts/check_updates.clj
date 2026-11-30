#!/usr/bin/env bb

(require '[clojure.edn :as edn]
         '[clojure.java.io :as io]
         '[clojure.java.shell :refer [sh]]
         '[clojure.string :as str])

(def module-dirs ["engines" "plugins"])
(def base-branch (or (not-empty (System/getenv "BASE_BRANCH")) "main"))
(def label-name "auto-bump")

(defn env-truthy? [k]
  (contains? #{"1" "true" "yes"}
             (some-> (System/getenv k) str/trim str/lower-case)))

(defn parse-args [args]
  (loop [remaining args
         opts {:mode :dry-run
               :force? (env-truthy? "FORCE_UPDATE")
               :filter (not-empty (some-> (System/getenv "FILTER_MODULE") str/trim))}]
    (if (empty? remaining)
      opts
      (let [[arg & more] remaining]
        (case arg
          "--dry-run"     (recur more (assoc opts :mode :dry-run))
          "--create-prs"  (recur more (assoc opts :mode (if (env-truthy? "DRY_RUN")
                                                          :dry-run
                                                          :create-prs)))
          "--apply-local" (recur more (assoc opts :mode :apply-local))
          "--force"       (recur more (assoc opts :force? true))
          "--filter"      (recur (rest more)
                                 (assoc opts :filter (not-empty (some-> (first more) str/trim))))
          (do
            (println "Unknown argument:" arg)
            (System/exit 2)))))))

(defn run-cmd
  "Runs a shell command and returns the result map from clojure.java.shell/sh."
  [& cmd]
  (apply sh cmd))

(defn run-cmd!
  "Runs a shell command and throws an ex-info on non-zero exit."
  [& cmd]
  (let [res (apply sh cmd)]
    (when-not (zero? (:exit res))
      (throw (ex-info (str "Command failed: " (str/join " " cmd))
                      {:cmd cmd
                       :exit (:exit res)
                       :out (:out res)
                       :err (:err res)})))
    res))

(defn normalize-repo [url]
  (-> (or url "")
      str/trim
      str/lower-case
      (str/replace #"\.git$" "")
      (str/replace #"/+$" "")))

(defn github-slug [repo-url]
  (when-let [[_ slug] (re-matches #"https?://github\.com/([^/]+/[^/]+?)(?:\.git)?/?$"
                                  (str/trim (or repo-url "")))]
    slug))

(defn matches-filter? [module filter-str]
  (if (str/blank? filter-str)
    true
    (let [needle (normalize-repo filter-str)
          slug (:slug module)
          module-key (:module-key module)
          repo-norm (normalize-repo (:repository module))
          gh-slug (some-> (github-slug (:repository module)) str/lower-case)]
      (or (= needle (str/lower-case module-key))
          (= needle (str/lower-case slug))
          (= needle repo-norm)
          (and gh-slug (= needle gh-slug))))))

(defn load-modules [filter-str]
  (->> module-dirs
       (mapcat (fn [dir-name]
                 (let [dir (io/file dir-name)]
                   (when (.exists dir)
                     (->> (.listFiles dir)
                          (filter #(str/ends-with? (.getName %) ".edn"))
                          (sort-by #(.getName %))
                          (keep (fn [file]
                                  (let [raw (slurp file)
                                        data (edn/read-string raw)
                                        slug (str/replace (.getName file) #"\.edn$" "")
                                        rel-path (str dir-name "/" (.getName file))
                                        module {:category dir-name
                                                :slug slug
                                                :module-key (str dir-name "/" slug)
                                                :file-path rel-path
                                                :raw raw
                                                :data data
                                                :name (or (:name data) slug)
                                                :repository (:repository data)
                                                :branch (or (:branch data) "main")
                                                :commit (:commit data)}]
                                    (cond
                                      (:local-path data)
                                      (do (println "Skipping local module:" rel-path)
                                          nil)

                                      (false? (:auto-update data))
                                      (do (println "Skipping opt-out module:" rel-path)
                                          nil)

                                      (or (str/blank? (:repository data))
                                          (str/blank? (:commit data)))
                                      (do (println "WARN: Missing :repository or :commit in"
                                                   rel-path)
                                          nil)

                                      (matches-filter? module filter-str)
                                      module

                                      :else nil)))))))))
       vec))

(defn remote-head-sha [repository branch]
  (let [ref (str "refs/heads/" branch)
        res (run-cmd "git" "ls-remote" "--heads" repository ref)]
    (if (zero? (:exit res))
      (let [sha (some-> (:out res) str/trim (str/split #"\s+") first)]
        (if (and sha (re-matches #"[0-9a-fA-F]{40}" sha))
          {:ok? true :sha (str/lower-case sha)}
          {:ok? false :error (str "Branch '" branch "' not found in " repository)}))
      {:ok? false :error (str "git ls-remote failed: " (str/trim (:err res)))})))

(defn strip-manifest-path [raw-path]
  (-> raw-path
      (str/replace #"^/+" "")
      (str/replace #"\?.*$" "")))

(defn read-manifest-at-sha [repo-dir sha]
  (let [res (run-cmd "git" "-C" repo-dir "show" (str sha ":dist/manifest.edn"))]
    (when (zero? (:exit res))
      (try
        (edn/read-string (:out res))
        (catch Exception _ nil)))))

(defn inspect-candidate [module new-sha]
  (let [tmp-dir (str (System/getProperty "java.io.tmpdir")
                     "/paradise-registry-check-"
                     (System/currentTimeMillis) "-"
                     (rand-int 1000000))
        {:keys [repository commit]} module]
    (try
      (let [clone-res (run-cmd "git" "clone" "--no-checkout" repository tmp-dir)]
        (if-not (zero? (:exit clone-res))
          {:valid? false
           :error (str "Failed to clone " repository ": " (str/trim (:err clone-res)))}
          (let [manifest-res (run-cmd "git" "-C" tmp-dir "show"
                                      (str new-sha ":dist/manifest.edn"))]
            (if-not (zero? (:exit manifest-res))
              {:valid? false
               :error (str "Missing dist/manifest.edn at commit " (subs new-sha 0 7))}
              (let [manifest (try
                               (edn/read-string (:out manifest-res))
                               (catch Exception e
                                 {:parse-error (.getMessage e)}))]
                (cond
                  (:parse-error manifest)
                  {:valid? false
                   :error (str "Invalid EDN in dist/manifest.edn: " (:parse-error manifest))}

                  (not (map? manifest))
                  {:valid? false
                   :error "dist/manifest.edn did not parse to a map"}

                  (or (not (string? (:path manifest)))
                      (str/blank? (:path manifest)))
                  {:valid? false
                   :error "dist/manifest.edn is missing a non-empty string :path"}

                  :else
                  (let [asset-path (strip-manifest-path (:path manifest))
                        asset-res (run-cmd "git" "-C" tmp-dir "cat-file" "-e"
                                           (str new-sha ":dist/" asset-path))]
                    (if-not (zero? (:exit asset-res))
                      {:valid? false
                       :error (str "Referenced dist/" asset-path
                                   " is missing at commit " (subs new-sha 0 7))}
                      (let [old-manifest (read-manifest-at-sha tmp-dir commit)
                            log-res (run-cmd "git" "-C" tmp-dir "log" "--oneline" "-n" "20"
                                             (str commit ".." new-sha))
                            commits (if (and (zero? (:exit log-res))
                                             (not (str/blank? (:out log-res))))
                                      (str/split-lines (str/trim (:out log-res)))
                                      (let [fallback (run-cmd "git" "-C" tmp-dir "log"
                                                              "--oneline" "-n" "10" new-sha)]
                                        (when (and (zero? (:exit fallback))
                                                   (not (str/blank? (:out fallback))))
                                          (str/split-lines (str/trim (:out fallback))))))]
                        {:valid? true
                         :old-version (:version old-manifest)
                         :new-version (:version manifest)
                         :asset-path (str "dist/" asset-path)
                         :commits (or commits [])})))))))))
      (finally
        (run-cmd "rm" "-rf" tmp-dir)))))

(defn replace-commit-sha [raw-text old-sha new-sha]
  (let [pattern (re-pattern (str "(:commit\\s+\")" (java.util.regex.Pattern/quote old-sha) "(\")"))
        updated (str/replace-first raw-text pattern (str "$1" new-sha "$2"))]
    (when (= updated raw-text)
      (throw (ex-info "Failed to locate :commit field with expected SHA"
                      {:old-sha old-sha :new-sha new-sha})))
    (let [parsed (edn/read-string updated)]
      (when-not (= new-sha (:commit parsed))
        (throw (ex-info "Updated EDN did not verify with new SHA"
                        {:expected new-sha :actual (:commit parsed)}))))
    updated))

(defn pr-marker [module-key new-sha]
  (str "<!-- auto-bump: " module-key " " new-sha " -->"))

(defn pr-branch-name [{:keys [category slug]}]
  (str "auto-bump/"
       (str/replace (str category "-" slug) #"[^a-zA-Z0-9._-]" "-")))

(defn pr-title [{:keys [category name]} {:keys [old-version new-version]} new-sha]
  (let [short-sha (subs new-sha 0 7)
        ver-changed? (and (not (str/blank? new-version))
                          (not= old-version new-version))]
    (if ver-changed?
      (str "chore(" category "): bump " name " to " new-version " (" short-sha ")")
      (str "chore(" category "): bump " name " to " short-sha))))

(defn pr-body [module info new-sha]
  (let [{:keys [name module-key file-path repository branch commit]} module
        {:keys [old-version new-version asset-path commits]} info
        old-short (subs commit 0 7)
        new-short (subs new-sha 0 7)
        gh-slug (github-slug repository)
        compare-cell (if gh-slug
                       (str "`" old-short "` -> `" new-short "` "
                            "([compare](https://github.com/" gh-slug
                            "/compare/" commit "..." new-sha "))")
                       (str "`" old-short "` -> `" new-short "`"))
        version-cell (cond
                       (and old-version new-version (not= old-version new-version))
                       (str "`" old-version "` -> `" new-version "`")

                       new-version
                       (str "`" new-version "` (unchanged)")

                       :else
                       "_not specified_")
        commits-section (if (seq commits)
                          (str "\n### Commits Included\n```\n"
                               (str/join "\n" (map #(str/replace % "```" "'''") commits))
                               "\n```\n")
                          "")]
    (str "Automated SHA update for **" name "** (`" file-path "`).\n\n"
         "| Field | Value |\n"
         "| --- | --- |\n"
         "| **Repository** | " repository " |\n"
         "| **Branch** | `" branch "` |\n"
         "| **Commit** | " compare-cell " |\n"
         "| **Manifest Version** | " version-cell " |\n"
         "| **Pre-flight Check** | `dist/manifest.edn` and `" asset-path "` validated |\n"
         commits-section
         "\n<sub>Closing this PR without merging will skip `" new-short "` until a newer commit "
         "is pushed to `" branch "`.</sub>\n"
         (pr-marker module-key new-sha) "\n")))

(defn find-open-pr [branch]
  (let [jq-expr "if length > 0 then \"\\(.[0].number)\\n\\(.[0].body)\" else \"\" end"
        res (run-cmd! "gh" "pr" "list"
                      "--state" "open"
                      "--head" branch
                      "--limit" "1"
                      "--json" "number,body"
                      "--jq" jq-expr)]
    (when-not (str/blank? (:out res))
      (let [[num-line & body-lines] (str/split-lines (:out res))]
        {:number (str/trim num-line)
         :body (str/join "\n" body-lines)}))))

(defn closed-unmerged-has-marker? [branch marker]
  (let [res (run-cmd! "gh" "pr" "list"
                      "--state" "closed"
                      "--head" branch
                      "--limit" "10"
                      "--json" "mergedAt,body"
                      "--jq" ".[] | select(.mergedAt == null) | .body")]
    (str/includes? (:out res) marker)))

(defn ensure-label! []
  (let [res (run-cmd "gh" "label" "create" label-name
                     "--color" "0e8a16"
                     "--description" "Automated registry SHA bump"
                     "--force")]
    (zero? (:exit res))))

(defn sync-module-pr! [module info new-sha {:keys [force?]}]
  (let [branch (pr-branch-name module)
        marker (pr-marker (:module-key module) new-sha)
        open-pr (find-open-pr branch)]
    (cond
      (and open-pr (not force?) (str/includes? (:body open-pr) marker))
      (do
        (println "  Open PR #" (:number open-pr) "already targets" (subs new-sha 0 7) "- skipping")
        {:status :pr-unchanged :pr (:number open-pr)})

      (and (nil? open-pr) (not force?) (closed-unmerged-has-marker? branch marker))
      (do
        (println "  SHA" (subs new-sha 0 7) "was previously closed without merging - skipping")
        {:status :skipped-closed})

      :else
      (let [title (pr-title module info new-sha)
            body (pr-body module info new-sha)
            updated-edn (replace-commit-sha (:raw module) (:commit module) new-sha)
            commit-msg (str title "\n\n"
                            "Repository: " (:repository module) "\n"
                            "Branch: " (:branch module) "\n"
                            "Commit: " (:commit module) " -> " new-sha)]
        (try
          (run-cmd! "git" "checkout" "-B" branch base-branch)
          (spit (:file-path module) updated-edn)
          (run-cmd! "git" "add" (:file-path module))
          (run-cmd! "git" "commit" "-m" commit-msg)
          (run-cmd! "git" "push" "--force" "origin" branch)
          (if open-pr
            (do
              (run-cmd! "gh" "pr" "edit" (:number open-pr)
                        "--title" title
                        "--body" body)
              (println "  Updated existing PR #" (:number open-pr))
              {:status :pr-updated :pr (:number open-pr)})
            (let [has-label? (ensure-label!)
                  create-args (cond-> ["gh" "pr" "create"
                                       "--base" base-branch
                                       "--head" branch
                                       "--title" title
                                       "--body" body]
                                has-label? (into ["--label" label-name]))
                  res (apply run-cmd! create-args)
                  pr-url (str/trim (:out res))]
              (println "  Opened PR:" pr-url)
              {:status :pr-created :pr pr-url}))
          (finally
            (run-cmd "git" "checkout" "--" ".")
            (run-cmd "git" "checkout" base-branch)))))))

(defn write-step-summary! [results]
  (when-let [summary-file (not-empty (System/getenv "GITHUB_STEP_SUMMARY"))]
    (let [lines (concat
                 ["## Registry Module Update Check"
                  ""
                  "| Module | Status | Details |"
                  "| --- | --- | --- |"]
                 (for [{:keys [module status details]} results]
                   (str "| `" (:module-key module) "` | `" (name status) "` | "
                        (str/replace (str details) "|" "\\|") " |")))]
      (spit summary-file (str (str/join "\n" lines) "\n") :append true))))

(defn process-module [module opts]
  (let [{:keys [module-key repository branch commit]} module]
    (println (str "Checking " module-key " (" repository " @ " branch ")..."))
    (let [head (remote-head-sha repository branch)]
      (if-not (:ok? head)
        (do
          (println "  WARN:" (:error head))
          {:module module :status :error :details (:error head)})
        (let [new-sha (:sha head)]
          (if (= new-sha (str/lower-case commit))
            (do
              (println "  Up to date at" (subs commit 0 7))
              {:module module :status :up-to-date :details (str "`" (subs commit 0 7) "`")})
            (do
              (println "  New commit detected:" (subs commit 0 7) "->" (subs new-sha 0 7))
              (let [info (inspect-candidate module new-sha)]
                (if-not (:valid? info)
                  (do
                    (println "  SKIPPED (validation failed):" (:error info))
                    {:module module :status :invalid :details (:error info)})
                  (let [ver-note (if (and (:old-version info)
                                          (:new-version info)
                                          (not= (:old-version info) (:new-version info)))
                                   (str " (`" (:old-version info) "` -> `" (:new-version info) "`)")
                                   "")]
                    (case (:mode opts)
                      :dry-run
                      (do
                        (println "  [dry-run] Validated update:"
                                 (pr-title module info new-sha))
                        {:module module
                         :status :update-available
                         :details (str "`" (subs commit 0 7) "` -> `" (subs new-sha 0 7) "`"
                                       ver-note)})

                      :apply-local
                      (do
                        (spit (:file-path module)
                              (replace-commit-sha (:raw module) commit new-sha))
                        (println "  Updated locally:" (:file-path module))
                        {:module module
                         :status :updated-local
                         :details (str "`" (subs commit 0 7) "` -> `" (subs new-sha 0 7) "`"
                                       ver-note)})

                      :create-prs
                      (let [pr-res (sync-module-pr! module info new-sha opts)]
                        {:module module
                         :status (:status pr-res)
                         :details (str "`" (subs commit 0 7) "` -> `" (subs new-sha 0 7) "`"
                                       ver-note
                                       (when (:pr pr-res) (str " (" (:pr pr-res) ")")))}))))))))))))

(defn -main [& args]
  (let [opts (parse-args args)
        modules (load-modules (:filter opts))]
    (println (str "Mode: " (name (:mode opts))
                  " | Modules matched: " (count modules)
                  (when (:filter opts) (str " | Filter: " (:filter opts)))
                  (when (:force? opts) " | Force: true")))
    (when (and (:filter opts) (empty? modules))
      (println "WARN: No registry entries matched filter:" (:filter opts)))
    (let [results (mapv #(try
                           (process-module % opts)
                           (catch Exception e
                             (println "  ERROR processing" (:module-key %) ":" (.getMessage e))
                             {:module % :status :error :details (.getMessage e)}))
                        modules)]
      (write-step-summary! results)
      (println "\nSummary:")
      (doseq [{:keys [module status details]} results]
        (println (str "  - " (:module-key module) ": " (name status) " (" details ")")))
      (let [errors (filter #(= :error (:status %)) results)]
        (when (seq errors)
          (println (str "\nCompleted with " (count errors) " error(s)."))
          (System/exit 1)))
      (System/exit 0))))

(apply -main *command-line-args*)
