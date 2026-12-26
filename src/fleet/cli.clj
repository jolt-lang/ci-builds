(ns fleet.cli
  "Command-line entry points behind the fleet:* tasks. Each *-main takes its
  arguments, an env map and a deps map (stubs for tests), and returns an exit
  code; the task wrapper in deps.edn passes it to System/exit. Failures print
  one line to stderr and exit 1. Usage errors exit 2."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [fleet.automerge :as automerge]
            [fleet.bump :as bump]
            [fleet.cascade :as cascade]
            [fleet.deps :as deps]
            [fleet.github :as github]))

(defn- err [& xs] (binding [*out* *err*] (println (str/join " " xs))))

(defn- usage-error [usage msg]
  (err (str "usage: " usage))
  (when msg (err msg))
  2)

(defn- guarded
  "Run f. An integer result is the exit code, anything else counts as 0; an
  exception prints one line and becomes exit 1."
  [who f]
  (try (let [r (f)] (if (integer? r) r 0))
       (catch Exception e
         (err (str who ":") (ex-message e))
         1)))

(defn- now-iso []
  (str (.truncatedTo (java.time.Instant/now) java.time.temporal.ChronoUnit/SECONDS)))

(defn load-fleet
  "fleet.json (or FLEET_JSON) as {:org \"jolt-lang\" :exclude #{names} :bump
  {..} :bump-requires-review-rule bool}. The file's exclude is a map of
  repository name to the reason it is left out; bump is the per-repo block
  bump/bump-config reads."
  [env]
  (let [f (json/parse-string (slurp (or (not-empty (get env "FLEET_JSON")) "fleet.json")) true)]
    {:org     (or (:org f) (first deps/orgs))
     :exclude (set (map name (keys (:exclude f))))
     :bump    (:bump f)
     :bump-requires-review-rule (true? (:bump_requires_review_rule f))}))

(defn- gh-of [deps] (or (:gh deps) (github/env-client)))

;;; ----------------------------------------------------------------- deps

(def ^:private deps-usage "deps [--out FILE]   (env: GH_TOKEN, FLEET_JSON)")

(defn deps-main
  "fleet:deps: collect the organization's dependency graph and write it as
  deps.json, to --out FILE or stdout."
  ([args] (deps-main args (into {} (System/getenv)) {}))
  ([args env deps]
   (let [out (when (= ["--out"] (take 1 args)) (second args))]
     (if (and (seq args) (not (and out (= 2 (count args)))))
       (usage-error deps-usage nil)
       (guarded "deps"
                #(let [{:keys [org]} (load-fleet env)
                       text (json/generate-string (deps/collect (gh-of deps) (now-iso) [org]) {:pretty true})]
                   (if out (spit out (str text "\n")) (println text))))))))

;;; -------------------------------------------------------------- cascade

(def ^:private cascade-usage
  "cascade [--dry-run]   (env: GH_TOKEN, FLEET_JSON, CASCADE_MINUTES, RUN_URL, GITHUB_STEP_SUMMARY)")

(defn- minutes [text dflt]
  (or (some-> text str/trim not-empty parse-long) dflt))

(defn cascade-main
  "fleet:cascade [--dry-run]: move every ready library's pins to its
  dependencies' latest tags through a pull request, merge and retag it, and
  keep going round until nothing moves or CASCADE_MINUTES (default 50) pass.
  --dry-run prints the plan and changes nothing. Exit 1 when a library ends
  the run on an error or a skipped rewrite (cascade/problems), so the failed
  run notifies someone; a pull request with failing checks does not count.
  deps may carry :gh, :sleep, :now-ms and :collect."
  ([args] (cascade-main args (into {} (System/getenv)) {}))
  ([args env deps]
   (if-not (contains? #{[] ["--dry-run"]} (vec args))
     (usage-error cascade-usage nil)
     (guarded "cascade"
              #(let [{:keys [org exclude]} (load-fleet env)
                     gh      (gh-of deps)
                     now-ms  (or (:now-ms deps) (fn [] (System/currentTimeMillis)))
                     dry-run (= ["--dry-run"] (vec args))
                     budget  (minutes (get env "CASCADE_MINUTES") 50)
                     result  (cascade/run!
                              {:gh          gh
                               :collect     (or (:collect deps) (fn [] (deps/collect gh (now-iso) [org])))
                               :exclude     exclude
                               :dry-run     dry-run
                               :now-ms      now-ms
                               :sleep       (or (:sleep deps) (fn [ms] (Thread/sleep ms)))
                               :deadline-ms (+ (now-ms) (* budget 60000))
                               :run-url     (get env "RUN_URL")})
                     text    (cascade/summary result dry-run)
                     bad     (cascade/problems result)]
                 (if-let [path (not-empty (get env "GITHUB_STEP_SUMMARY"))]
                   (spit path text :append true)
                   (println text))
                 ;; Red, so GitHub emails: these wait on a person.
                 (doseq [{:keys [id action detail]} bad]
                   (println (str "::error::" id " " (name action) ": " detail)))
                 (if (seq bad) 1 0))))))

;;; ------------------------------------------------- bump and automerge

(defn- require-env
  "The first of names that env lacks (unset or blank), or nil."
  [env names]
  (first (filter #(str/blank? (get env %)) names)))

(defn- read-status
  "The canary status at STATUS_JSON, or nil when unset: jolt-lang has no
  canary, so the Jolt pin moves to the latest release and CI is the check."
  [env]
  (when-let [f (not-empty (get env "STATUS_JSON"))]
    (json/parse-string (slurp f) true)))

(defn bump-repos-main
  "fleet:bump-repos [--automerge]: print the repositories to sweep as one JSON
  array line, for a matrix. With --automerge, only those whose fleet.json
  entry sets automerge. Env: FLEET_JSON, REPOS (blank means every configured
  repo). Unknown names print to stderr and exit 2."
  ([args] (bump-repos-main args (into {} (System/getenv)) {}))
  ([args env _deps]
   (try
     (let [config (bump/bump-config (load-fleet env))
           repos  (bump/select-repos config (get env "REPOS"))]
       (println (json/generate-string
                 (if (some #{"--automerge"} args)
                   (filterv #(:automerge (get config %)) repos)
                   repos)))
       0)
     (catch clojure.lang.ExceptionInfo e
       (if (:unknown (ex-data e))
         (do (err (ex-message e)) 2)
         (do (err "bump-repos:" (ex-message e)) 1)))
     (catch Exception e
       (err "bump-repos:" (ex-message e))
       1))))

(def ^:private bump-usage
  (str "bump <repo>   (env: GH_TOKEN BOT_LOGIN BOT_ID YEESUN_BIN WRITE_AUTH READ_AUTH"
       " [STATUS_JSON FLEET_JSON DRY_RUN RUNNER_TEMP])"))

(defn- git-env
  "Environment for git that sends each header in headers to github.com over
  https, and with rewrite? also rewrites git@github.com: URLs to https."
  [header rewrite?]
  (cond-> {"GIT_CONFIG_COUNT" (if rewrite? "2" "1")
           "GIT_CONFIG_KEY_0" "http.https://github.com/.extraheader"
           "GIT_CONFIG_VALUE_0" header
           "GIT_TERMINAL_PROMPT" "0"}
    rewrite? (assoc "GIT_CONFIG_KEY_1" "url.https://github.com/.insteadOf"
                    "GIT_CONFIG_VALUE_1" "git@github.com:")))

(defn- yeesun-bin?
  "True when path is absolute and names an executable file. The sweep runs it
  from inside each clone, so a relative path could pick up the clone's file."
  [path]
  (and (fs/absolute? path) (fs/regular-file? path) (fs/executable? path)))

(defn- bump-ctx [env deps fleet config]
  {:gh        (gh-of deps)
   :owner     (:org fleet)
   :config    config
   :status    (read-status env)
   :require-review-rule? (:bump-requires-review-rule fleet)
   :cascade-org (:org fleet)
   :bot       {:login (get env "BOT_LOGIN") :id (get env "BOT_ID")}
   ;; A standalone binary: it reads the cloned repo's files and never loads its
   ;; code or its :jolt/native libraries, as `jolt -M -m antq.core` would.
   :antq-cmd  [(get env "YEESUN_BIN")]
   :write-env (git-env (get env "WRITE_AUTH") false)
   :read-env  (git-env (get env "READ_AUTH") true)
   :work-dir  (or (not-empty (get env "RUNNER_TEMP")) (str (fs/create-temp-dir)))
   :dry-run?  (not= "false" (get env "DRY_RUN"))})

(defn bump-main
  "fleet:bump <repo>: run one repository through both lanes of the bump sweep,
  jolt then deps, and print each lane's result as one JSON line. Exit 1 when
  either lane is :failed, else 0.
  Env: GH_TOKEN, BOT_LOGIN, BOT_ID, YEESUN_BIN, WRITE_AUTH, READ_AUTH (all
  required), STATUS_JSON (a canary status; unset in jolt-lang), FLEET_JSON,
  DRY_RUN (only \"false\" makes a real run; anything else is a dry run),
  RUNNER_TEMP (work dir)."
  ([args] (bump-main args (into {} (System/getenv)) {}))
  ([args env deps]
   (if-let [v (require-env env ["GH_TOKEN" "BOT_LOGIN" "BOT_ID" "YEESUN_BIN"
                                "WRITE_AUTH" "READ_AUTH"])]
     (do (err (str "bump: " v " is required")) (usage-error bump-usage nil))
     (cond
       (not (yeesun-bin? (get env "YEESUN_BIN")))
       (do (err "bump: YEESUN_BIN must be the absolute path of an executable file")
           (usage-error bump-usage nil))

       (not= 1 (count args))
       (usage-error bump-usage nil)

       :else
       (guarded "bump"
                #(let [repo   (first args)
                       fleet  (load-fleet env)
                       config (bump/bump-config fleet)]
                   (if-not (contains? config repo)
                     (do (err (str "bump: unknown repo " repo)) 2)
                     (let [out *out*
                           ctx (bump-ctx env deps fleet config)
                           ;; A dry run prints the diff and PR body; keep them
                           ;; off stdout so it holds only the JSON lines.
                           results (binding [*out* *err*]
                                     (mapv #(bump/bump-repo! ctx repo %) [:jolt :deps]))]
                       (doseq [res results]
                         (when (= :skipped (:outcome res))
                           (err (str "::warning::bump " repo " (" (name (:lane res)) "): " (:reason res))))
                         (binding [*out* out] (println (json/generate-string res))))
                       (if (some #(= :failed (:outcome %)) results) 1 0)))))))))

(def ^:private automerge-usage
  "automerge <repo>   (env: GH_TOKEN BOT_LOGIN [STATUS_JSON FLEET_JSON DRY_RUN])")

(defn automerge-main
  "fleet:automerge <repo>: merge repo's open antq/jolt PR when every check in
  fleet.automerge holds, and print the result as one JSON line. Exit 1 for
  :failed, else 0; :refused and :blocked also print a ::warning. Env:
  GH_TOKEN, BOT_LOGIN (both required), STATUS_JSON (a canary status; unset
  in jolt-lang), FLEET_JSON, DRY_RUN (only \"false\" merges)."
  ([args] (automerge-main args (into {} (System/getenv)) {}))
  ([args env deps]
   (if-let [v (require-env env ["GH_TOKEN" "BOT_LOGIN"])]
     (do (err (str "automerge: " v " is required")) (usage-error automerge-usage nil))
     (if (not= 1 (count args))
       (usage-error automerge-usage nil)
       (guarded "automerge"
                #(let [repo   (first args)
                       fleet  (load-fleet env)
                       config (bump/bump-config fleet)]
                   (if-not (contains? config repo)
                     (do (err (str "automerge: unknown repo " repo)) 2)
                     (let [res (automerge/merge-repo!
                                {:gh       (gh-of deps)
                                 :owner    (:org fleet)
                                 :config   config
                                 :status   (read-status env)
                                 :bot      {:login (get env "BOT_LOGIN")}
                                 :now-ms   (or (:now-ms deps) (System/currentTimeMillis))
                                 :dry-run? (not= "false" (get env "DRY_RUN"))}
                                repo)]
                       (when (#{:refused :blocked :skipped} (:outcome res))
                         (err (str "::warning::automerge " repo ": " (:reason res))))
                       (println (json/generate-string res))
                       (if (= :failed (:outcome res)) 1 0)))))))))
