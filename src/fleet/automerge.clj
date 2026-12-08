(ns fleet.automerge
  "Merge the bump sweep's jolt-lane pull request (antq/jolt) in a repository
  opted in with fleet.json bump.<repo>.automerge, once every check below holds.
  Anything that fails a check is left open for a person, with the reason.

  The checks, all of which must hold:
  - the PR is open, not a draft, opened by the bot from antq/jolt in the same
    repository against the default branch, its body carries
    bump/automerge-marker, and the bot authored and committed every commit;
  - its title names a Jolt version bump/pin-decision allows: with a canary
    status, one the canary's latest cell passed for this repository; with
    none (jolt-lang), any, since the next check makes the PR's own CI the
    gate;
  - every changed file is a modified workflow file under .github/workflows/,
    and in each change block (a run of removed lines then a run of added
    lines) the lines pair up one to one, each pair the same except for x.y.z
    version words moved to that version. A dropped line, a moved line, a
    stripped trailing space or carriage return or any other edit fails this
    check, which is the point: green CI can't be trusted to notice a dropped
    `exit 1`. The check doesn't know which version words are Jolt's; that
    rests on the sweep running yeesun with --focus=jolt-lang/jolt;
  - the head commit and the PR's last update are at least min-age old, every
    Actions workflow run on the head sha completed as success, skipped or
    neutral, and at least one changed workflow file has a successful run.

  The merge itself is a squash pinned to the checked head sha, so a push after
  the checks makes GitHub refuse it."
  (:require [clojure.string :as str]
            [fleet.bump :as bump]
            [fleet.github :as github]))

(def branch "antq/jolt")

(def min-age-ms
  "How old the head commit must be before its workflow runs are trusted to
  have all been created."
  (* 10 60 1000))

;;; --------------------------------------------------------- the diff

(def ^:private word-re
  "A run of the characters a version can touch. A version word is one that is
  entirely v?x.y.z, so 0.8.32.5 and 0.8.32-rc1 are not versions here."
  #"[0-9A-Za-z._-]+")

(def ^:private version-word-re #"(v?)(\d+\.\d+\.\d+)")

(defn- versions [line]
  (keep #(some-> (re-matches version-word-re %) (nth 2)) (re-seq word-re line)))

(defn- skeleton [line]
  (str/replace line word-re
               (fn [w] (if-let [[_ v] (re-matches version-word-re w)] (str v "\u0000") w))))

(defn line-pair-ok?
  "True when added differs from removed only in x.y.z version words, at least
  one changed, and every changed one became target."
  [target removed added]
  (let [pairs (map vector (versions removed) (versions added))]
    (boolean
     (and (= (skeleton removed) (skeleton added))
          (some (fn [[a b]] (not= a b)) pairs)
          (every? (fn [[a b]] (or (= a b) (= b target))) pairs)))))

(defn change-blocks
  "The patch's change blocks as [{:removed [..] :added [..]}], plus :eof? when
  a line is a backslash No-newline marker. A block is a run of - lines followed by a
  run of + lines; a context line, a hunk header or a - line after a + line
  ends it. Lines split on newlines only, so a carriage return stays part of its
  line."
  [patch]
  (let [lines (str/split (str patch) #"\n")
        close (fn [acc cur] (if (or (seq (:removed cur)) (seq (:added cur))) (conj acc cur) acc))
        empty-block {:removed [] :added []}]
    (loop [[l & more :as ls] lines acc [] cur empty-block eof? false]
      (if (empty? ls)
        {:blocks (close acc cur) :eof? eof?}
        (cond
          (str/starts-with? l "-")
          (if (seq (:added cur))
            (recur more (close acc cur) {:removed [(subs l 1)] :added []} eof?)
            (recur more acc (update cur :removed conj (subs l 1)) eof?))

          (str/starts-with? l "+")
          (recur more acc (update cur :added conj (subs l 1)) eof?)

          (str/starts-with? l "\\")
          (recur more acc cur true)

          :else
          (recur more (close acc cur) empty-block eof?))))))

(defn- file-problem [target {:keys [filename status patch]}]
  (cond
    (not= "modified" status)
    (str filename " is " status ", not modified")

    (not (re-matches #"\.github/workflows/[^/]+\.ya?ml" (str filename)))
    (str filename " is not a workflow file")

    (str/blank? patch)
    (str filename " has no patch to check")

    :else
    (let [{:keys [blocks eof?]} (change-blocks patch)]
      (cond
        eof?
        (str filename " touches a line without a final newline")

        (empty? blocks)
        (str filename " changes no lines")

        :else
        (some (fn [{:keys [removed added]}]
                (if (not= (count removed) (count added))
                  (str filename ": a change removes " (count removed) " lines and adds " (count added))
                  (when-let [[a] (first (remove (fn [[a b]] (line-pair-ok? target a b))
                                                (map vector removed added)))]
                    (str filename ": a changed line differs in more than the Jolt version: "
                         (str/trim a)))))
              blocks)))))

(defn diff-problem
  "Nil when files (the body of GET pulls/{n}/files) change nothing but the
  Jolt version, to target, in workflow files. Else the first reason it
  doesn't."
  [files target]
  (if (empty? files)
    "the PR changes no files"
    (some #(file-problem target %) files)))

;;; ------------------------------------------------------------ checks

(def ^:private ok-conclusions #{"success" "skipped" "neutral"})

(defn- iso->ms [iso]
  (try (.toEpochMilli (java.time.Instant/parse (str iso))) (catch Exception _ nil)))

(def give-up-ms
  "How long to wait for a changed workflow to run before leaving the PR to a
  person."
  (* 2 60 60 1000))

(defn checks-problem
  "Nil when the PR is settled and green, else {:outcome :waiting|:refused
  :reason}. dates are ISO times (the head commit's and the PR's updated_at),
  the newest of which must be at least min-age-ms before now-ms. runs are
  every workflow run on the head sha: all must be completed as success,
  skipped or neutral, and at least one whose :path is in changed (the PR's
  workflow files) must have succeeded, so a run of some unrelated workflow
  can't stand in for CI. Without such a run it waits, and after give-up-ms
  refuses."
  [runs changed dates now-ms]
  (let [ts (map iso->ms dates)]
    (if (some nil? ts)
      {:outcome :refused :reason (str "can't read a date: " (str/join ", " dates))}
      (let [age (- now-ms (apply max ts))
            ran (filter #(and (contains? (set changed) (:path %)) (= "success" (:conclusion %))) runs)]
        (cond
          (< age min-age-ms)
          {:outcome :waiting :reason "the PR changed less than 10 minutes ago"}

          (some #(not= "completed" (:status %)) runs)
          {:outcome :waiting :reason "workflow runs still in progress"}

          (seq (remove #(ok-conclusions (:conclusion %)) runs))
          {:outcome :refused
           :reason (str "workflow runs did not pass: "
                        (str/join ", " (map #(str (:name %) " " (:conclusion %))
                                            (remove #(ok-conclusions (:conclusion %)) runs))))}

          (and (empty? ran) (>= age give-up-ms))
          {:outcome :refused
           :reason (str "no successful run of a changed workflow ("
                        (str/join ", " changed) ") after 2 hours")}

          (empty? ran)
          {:outcome :waiting
           :reason (str "no successful run yet of a changed workflow (" (str/join ", " changed) ")")})))))

;;; --------------------------------------------------------------- PR

(defn target-of
  "The Jolt version a jolt-lane PR title names, else nil."
  [title]
  (second (re-matches #"Bump Jolt to (\d+\.\d+\.\d+)" (str title))))

(defn pr-problem
  "Nil when pr (a pulls list entry) and commits (GET pulls/{n}/commits) are
  the bot's own clean jolt-lane PR against default, else the reason."
  [pr commits {:keys [owner repo bot-login default]}]
  (cond
    (true? (:draft pr)) "the PR is a draft"
    (not= default (get-in pr [:base :ref])) (str "the PR is not against " default)
    (not= bot-login (get-in pr [:user :login])) "the PR was not opened by the bot"
    (not= branch (get-in pr [:head :ref])) (str "the PR is not from " branch)
    (not= (str owner "/" repo) (get-in pr [:head :repo :full_name])) "the PR comes from another repository"
    (not (str/includes? (str (:body pr)) bump/automerge-marker))
    "the PR body has no automerge marker (the sweep found something to check by hand)"
    (empty? commits) "the PR has no commits"
    (some #(or (not= bot-login (get-in % [:author :login]))
               (not= bot-login (get-in % [:committer :login])))
          commits)
    "the PR has commits from someone other than the bot"))

;;; ------------------------------------------------------- merge-repo!

(defn- done! [result] (throw (ex-info "merge-repo! finished" {::result result})))

(defn- step [what f]
  (try (f)
       (catch Exception e
         (if (::result (ex-data e))
           (throw e)
           (done! {:outcome :failed
                   :reason (str what " failed: " (or (ex-message e) (str e)))})))))

(defn- merge! [{:keys [gh owner config status bot now-ms dry-run?]} repo]
  (let [conf (get config repo)
        _    (when (:error conf) (done! {:outcome :skipped :reason (:error conf)}))
        _    (when-not (:automerge conf)
               (done! {:outcome :skipped :reason "automerge is off in fleet.json"}))
        base (str "repos/" owner "/" repo)
        default (:default_branch (step "reading the repository" #((:get-json gh) base)))
        pr   (step "listing PRs"
                   #(first ((:get-json gh) (str base "/pulls?head=" owner ":" branch "&state=open"))))
        _    (when-not pr (done! {:outcome :none :reason nil}))
        n    (:number pr)
        url  (:html_url pr)
        refuse! (fn [reason] (done! {:outcome :refused :reason reason :pr-url url}))
        commits (step "listing commits" #((:get-paginated gh) (str base "/pulls/" n "/commits")))
        _    (some-> (pr-problem pr commits {:owner owner :repo repo :bot-login (:login bot)
                                       :default default}) refuse!)
        target (target-of (:title pr))
        _    (when-not target (refuse! (str "can't read a Jolt version from the title: " (:title pr))))
        pin  (bump/pin-decision status repo target)
        _    (when-not (:bump? pin) (refuse! (str "canary at jolt " target ": " (:reason pin))))
        files (step "listing files" #((:get-paginated gh) (str base "/pulls/" n "/files")))
        _    (some-> (diff-problem files target) refuse!)
        sha  (get-in pr [:head :sha])
        head (last commits)
        _    (when (not= sha (:sha head))
               (done! {:outcome :waiting :reason "the PR moved while it was being checked" :pr-url url}))
        runs (step "listing workflow runs"
                   #(vec (mapcat :workflow_runs
                                 ((:get-paginated gh) (str base "/actions/runs?head_sha=" sha)))))
        _    (some-> (checks-problem runs (map :filename files)
                                     [(get-in head [:commit :committer :date]) (:updated_at pr)]
                                     now-ms)
                     (assoc :pr-url url)
                     done!)]
    (when dry-run?
      (done! {:outcome :dry-run :reason (str "would merge at jolt " target) :pr-url url}))
    (try
      ((:put-json gh) (str base "/pulls/" n "/merge")
                      {:sha sha :merge_method "squash"
                       :commit_title (str (:title pr) " (#" n ")")})
      (catch Exception e
        (let [st (github/status-of e)]
          (done! {:outcome (if (= 409 st) :waiting :blocked)
                  :reason (str "GitHub refused the merge: " (or (ex-message e) (str e))
                               (when-let [b (:body (ex-data e))] (str " " b)))
                  :pr-url url}))))
    (let [del (try ((:delete gh) (str base "/git/refs/heads/" branch)) nil
                   (catch Exception e (str "merged, but deleting " branch " failed: "
                                           (or (ex-message e) (str e)))))]
      {:outcome :merged :reason del :pr-url url})))

(defn merge-repo!
  "Check repo's open antq/jolt PR and merge it when every check in the ns
  docstring holds. Returns {:repo :outcome :reason :pr-url}, outcome one of
  :skipped (not opted in), :none (no open PR), :waiting (checks not done yet),
  :refused (a check failed; a person decides), :blocked (GitHub refused the
  merge, such as the App missing from the review ruleset's bypass list),
  :dry-run, :merged or :failed. It never throws.

  ctx: :gh (client with :get-json :get-paginated :put-json :delete), :owner,
  :config (bump/bump-config), :status (parsed status.json, or nil when there
  is no canary), :bot {:login},
  :now-ms, :dry-run?."
  [ctx repo]
  (let [res (try (merge! ctx repo)
                 (catch Throwable e
                   (or (::result (ex-data e))
                       {:outcome :failed :reason (str "unexpected: " (or (ex-message e) (str e)))})))]
    (into {:repo repo :reason nil :pr-url nil} res)))
