(ns fleet.automerge-test
  "The jolt-lane merge pass. The canary fixture passes ebb at 0.8.32 and fails
  glitter there."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [fleet.automerge :as am]
            [fleet.bump :as bump]
            [cheshire.core]))

(defn- status [] (cheshire.core/parse-string (slurp "test/fixtures/bump/status.json") true))

(def ^:private pin-patch
  "@@ -12,7 +12,7 @@ env:\n   FOO: 1\n-  JOLT_VERSION: 0.8.27\n+  JOLT_VERSION: 0.8.32\n   BAR: 2")

(defn- file [& {:as over}]
  (merge {:filename ".github/workflows/ci.yml" :status "modified" :patch pin-patch} over))

;;; ------------------------------------------------------------- diff

(deftest line-pair-ok-test
  (is (am/line-pair-ok? "0.8.32" "  JOLT_VERSION: 0.8.27" "  JOLT_VERSION: 0.8.32"))
  (is (am/line-pair-ok? "0.8.32" "  version: v0.8.27" "  version: v0.8.32"))
  (is (am/line-pair-ok? "0.8.32" "a 1.2.3 b 0.8.27" "a 1.2.3 b 0.8.32"))
  (is (not (am/line-pair-ok? "0.8.32" "a 0.8.27" "a 0.8.27")) "nothing changed")
  (is (not (am/line-pair-ok? "0.8.32" "a 0.8.27" "a 0.8.33")) "changed to another version")
  (is (not (am/line-pair-ok? "0.8.32" "a 1.2.3 0.8.27" "a 1.2.4 0.8.32")) "another token moved")
  (is (not (am/line-pair-ok? "0.8.32" "  JOLT: 0.8.27  " "  JOLT: 0.8.32")) "trailing space stripped")
  (is (not (am/line-pair-ok? "0.8.32" "  JOLT: 0.8.27" "    JOLT: 0.8.32")) "indent changed")
  (is (not (am/line-pair-ok? "0.8.32" "  v: 0.8.27\r" "  v: 0.8.32")) "carriage return dropped")
  (is (not (am/line-pair-ok? "0.8.32" "v: 0.8.27-rc1" "v: 0.8.32-rc1")) "a pre-release is not the target")
  (is (not (am/line-pair-ok? "0.8.32" "v: 0.8.27.5" "v: 0.8.32.5")) "a four-part version is not the target")
  (is (not (am/line-pair-ok? "0.8.32" "v: 0.8.27" "v: v0.8.32")) "a v appeared"))

(deftest change-blocks-test
  (is (= {:blocks [{:removed ["a 1"] :added ["a 2"]} {:removed ["b"] :added []}] :eof? false}
         (am/change-blocks "@@ -1,3 +1,3 @@\n-a 1\n+a 2\n ctx\n-b"))))

(deftest diff-problem-test
  (is (nil? (am/diff-problem [(file)] "0.8.32")))
  (is (nil? (am/diff-problem [(file) (file :filename ".github/workflows/release.yaml")] "0.8.32")))
  (is (= "the PR changes no files" (am/diff-problem [] "0.8.32")))
  (is (= "deps.edn is not a workflow file" (am/diff-problem [(file :filename "deps.edn")] "0.8.32")))
  (is (= ".github/workflows/ci.yml is added, not modified"
         (am/diff-problem [(file :status "added")] "0.8.32")))
  (is (= ".github/workflows/ci.yml has no patch to check"
         (am/diff-problem [(file :patch nil)] "0.8.32")))
  (is (str/includes? (am/diff-problem [(file)] "0.8.33") "differs in more than the Jolt version")))

(deftest diff-problem-catches-a-dropped-line-test
  ;; yeesun 9ffc3fc dropped docs-engine's `exit 1` while moving the pin.
  (let [patch (str "@@ -10,8 +10,7 @@\n"
                   "-  JOLT_VERSION: 0.8.27\n+  JOLT_VERSION: 0.8.32\n"
                   "   if ! check; then\n-    exit 1\n   fi")]
    (is (= ".github/workflows/ci.yml: a change removes 1 lines and adds 0"
           (am/diff-problem [(file :patch patch)] "0.8.32")))))

(deftest diff-problem-catches-a-moved-line-test
  ;; the pin line removed in one hunk and a lookalike added in another
  (let [patch (str "@@ -1,3 +1,2 @@\n a\n-  v: 0.8.27\n b\n"
                   "@@ -20,2 +19,3 @@\n c\n+  v: 0.8.32\n d")]
    (is (= ".github/workflows/ci.yml: a change removes 1 lines and adds 0"
           (am/diff-problem [(file :patch patch)] "0.8.32")))))

(deftest diff-problem-catches-a-carriage-return-change-test
  (let [patch "@@ -1 +1 @@\n-  JOLT_VERSION: 0.8.27\r\n+  JOLT_VERSION: 0.8.32"]
    (is (str/includes? (am/diff-problem [(file :patch patch)] "0.8.32")
                       "differs in more than the Jolt version"))))

(deftest diff-problem-catches-stripped-whitespace-test
  (let [patch "@@ -1,2 +1,2 @@\n-  JOLT_VERSION: 0.8.27\n+  JOLT_VERSION: 0.8.32\n-  run: x  \n+  run: x"]
    (is (= ".github/workflows/ci.yml: a changed line differs in more than the Jolt version: run: x"
           (am/diff-problem [(file :patch patch)] "0.8.32")))))

(deftest diff-problem-refuses-a-final-newline-change-test
  (let [patch "@@ -1 +1 @@\n-JOLT: 0.8.27\n\\ No newline at end of file\n+JOLT: 0.8.32"]
    (is (= ".github/workflows/ci.yml touches a line without a final newline"
           (am/diff-problem [(file :patch patch)] "0.8.32")))))

;;; ----------------------------------------------------------- checks

(def ^:private now (.toEpochMilli (java.time.Instant/parse "2026-12-08T12:00:00Z")))
(def ^:private old-enough "2026-12-08T11:40:00Z")

(deftest checks-problem-test
  (let [ci  ".github/workflows/ci.yml"
        ok  {:name "CI" :path ci :status "completed" :conclusion "success"}
        cp  (fn [runs & [dates]] (am/checks-problem runs [ci] (or dates [old-enough old-enough]) now))]
    (is (nil? (cp [ok {:name "Site" :path ".github/workflows/site.yml" :status "completed" :conclusion "skipped"}])))
    (is (= :waiting (:outcome (cp [ok] [old-enough "2026-12-08T11:55:00Z"]))) "the PR was updated recently")
    (is (= :waiting (:outcome (cp [ok] ["2026-12-08T11:55:00Z" old-enough]))))
    (is (= :waiting (:outcome (cp []))))
    (is (= :waiting (:outcome (cp [ok {:name "CI2" :status "in_progress"}]))))
    (is (= {:outcome :refused :reason "workflow runs did not pass: CI failure"}
           (cp [{:name "CI" :path ci :status "completed" :conclusion "failure"}])))
    (is (= :refused (:outcome (cp [ok] ["yesterday" old-enough]))))
    (let [other [{:name "Site" :path ".github/workflows/site.yml" :status "completed" :conclusion "success"}]]
      (is (= :waiting (:outcome (cp other))) "an unrelated workflow can't stand in for CI")
      (is (= :refused (:outcome (cp other ["2026-12-08T09:00:00Z" "2026-12-08T09:00:00Z"])))
          "after two hours without a run it goes to a person")
      (is (= :waiting (:outcome (cp [(assoc ok :conclusion "skipped")]))) "a skipped CI is not a pass"))))

;;; --------------------------------------------------------------- PR

(defn- pr [& {:as over}]
  (merge {:number 13 :html_url "https://github.com/o/ebb/pull/13"
          :title "Bump Jolt to 0.8.32" :draft false
          :user {:login "ci-bot"} :updated_at old-enough
          :base {:ref "main"}
          :head {:ref "antq/jolt" :sha "h1" :repo {:full_name "o/ebb"}}
          :body (str "text\n\n" bump/automerge-marker)}
         over))

(def ^:private commits
  [{:sha "h1" :author {:login "ci-bot"} :committer {:login "ci-bot"}
    :commit {:committer {:date old-enough}}}])

(deftest target-of-test
  (is (= "0.8.32" (am/target-of "Bump Jolt to 0.8.32")))
  (is (nil? (am/target-of "Bump Jolt deps"))))

(deftest pr-problem-test
  (let [who {:owner "o" :repo "ebb" :bot-login "ci-bot" :default "main"}]
    (is (nil? (am/pr-problem (pr) commits who)))
    (is (= "the PR is not against main" (am/pr-problem (pr :base {:ref "dev"}) commits who)))
    (is (= "the PR has commits from someone other than the bot"
           (am/pr-problem (pr) [(assoc (first commits) :committer {:login "eve"})] who))
        "a human amend keeps the bot as author")
    (is (= "the PR is a draft" (am/pr-problem (pr :draft true) commits who)))
    (is (= "the PR was not opened by the bot" (am/pr-problem (pr :user {:login "eve"}) commits who)))
    (is (= "the PR is not from antq/jolt"
           (am/pr-problem (pr :head {:ref "x" :repo {:full_name "o/ebb"}}) commits who)))
    (is (= "the PR comes from another repository"
           (am/pr-problem (pr :head {:ref "antq/jolt" :repo {:full_name "eve/ebb"}}) commits who)))
    (is (str/starts-with? (am/pr-problem (pr :body "no marker") commits who) "the PR body has no automerge marker"))
    (is (= "the PR has commits from someone other than the bot"
           (am/pr-problem (pr) (conj commits {:author {:login "eve"}}) who)))
    (is (= "the PR has commits from someone other than the bot"
           (am/pr-problem (pr) [{:author nil}] who)))))

;;; ------------------------------------------------------ merge-repo!

(defn- http-error [status] (ex-info (str "HTTP " status) {:status status :body "msg"}))

(defn- ctx
  "A ctx over a fake gh. opts: :pulls :commits :files :runs :merge (fn) :config
  :dry-run?. Returns [ctx calls]."
  [& [{:keys [pulls files runs merge config dry-run?] cs :commits
       :or {files [(file)] runs [{:name "CI" :path ".github/workflows/ci.yml"
                                  :status "completed" :conclusion "success"}]
            config {"ebb" {:reviewers ["a"] :automerge true}}}}]]
  (let [calls (atom [])
        rec   (fn [& c] (swap! calls conj (vec c)))
        gh    {:get-json (fn [path] (rec :get path)
                           (cond (str/includes? path "/pulls?head=") (or pulls [(pr)])
                                 (re-matches #"repos/o/[^/]+" path) {:default_branch "main"}
                                 :else (throw (http-error 404))))
               :get-paginated (fn [path] (rec :get path)
                                (cond (str/ends-with? path "/commits") (or cs commits)
                                      (str/ends-with? path "/files") files
                                      ;; one map per page, as get-paginated returns
                                      (str/includes? path "/actions/runs")
                                      [{:workflow_runs (vec (butlast runs))}
                                       {:workflow_runs (if (seq runs) [(last runs)] [])}]))
               :put-json (fn [path data] (rec :put path data)
                           (if merge (merge) {:merged true}))
               :delete (fn [path] (rec :delete path) nil)}]
    [{:gh gh :owner "o" :config config :status (status) :bot {:login "ci-bot"}
      :now-ms now :dry-run? dry-run?}
     calls]))

(defn- run [& [opts repo]]
  (let [[c calls] (ctx opts)]
    [(am/merge-repo! c (or repo "ebb")) calls]))

(defn- writes [calls] (filter #(#{:put :delete} (first %)) @calls))

(deftest merge-repo-merges-a-clean-pr-test
  (let [[res calls] (run)
        [_ path data] (first (filter #(= :put (first %)) @calls))]
    (is (= {:repo "ebb" :outcome :merged :reason nil :pr-url "https://github.com/o/ebb/pull/13"} res))
    (is (= "repos/o/ebb/pulls/13/merge" path))
    (is (= {:sha "h1" :merge_method "squash" :commit_title "Bump Jolt to 0.8.32 (#13)"} data))
    (is (some #(= [:delete "repos/o/ebb/git/refs/heads/antq/jolt"] %) @calls))))

(deftest merge-repo-dry-run-writes-nothing-test
  (let [[res calls] (run {:dry-run? true})]
    (is (= :dry-run (:outcome res)))
    (is (= "would merge at jolt 0.8.32" (:reason res)))
    (is (empty? (writes calls)))))

(deftest merge-repo-needs-the-opt-in-test
  (let [[res calls] (run {:config {"ebb" {:reviewers ["a"] :automerge false}}})]
    (is (= {:repo "ebb" :outcome :skipped :reason "automerge is off in fleet.json" :pr-url nil} res))
    (is (empty? @calls))))

(deftest merge-repo-no-pr-test
  (is (= :none (:outcome (first (run {:pulls []}))))))

(deftest merge-repo-refuses-without-touching-anything-test
  (doseq [[why opts] [["dropped line" {:files [(file :patch (str pin-patch "\n-    exit 1"))]}]
                      ["foreign commit" {:commits (conj commits {:sha "h2" :author {:login "eve"}})}]
                      ["failed run" {:runs [{:name "CI" :path ".github/workflows/ci.yml"
                                              :status "completed" :conclusion "success"}
                                             {:name "Lint" :status "completed" :conclusion "failure"}]}]
                      ["wrong base" {:pulls [(pr :base {:ref "dev"})]}]
                      ["no marker" {:pulls [(pr :body "x")]}]
                      ["bad title" {:pulls [(pr :title "Bump Jolt deps")]}]]]
    (let [[res calls] (run opts)]
      (is (= :refused (:outcome res)) why)
      (is (empty? (writes calls)) why))))

(deftest merge-repo-refuses-a-version-the-canary-failed-test
  ;; the fixture canary fails glitter at 0.8.32
  (let [[c calls] (ctx {:config {"glitter" {:reviewers ["a"] :automerge true}}
                        :pulls [(pr :head {:ref "antq/jolt" :sha "h1" :repo {:full_name "o/glitter"}})]})
        res (am/merge-repo! c "glitter")]
    (is (= :refused (:outcome res)))
    (is (str/starts-with? (:reason res) "canary at jolt 0.8.32: "))
    (is (empty? (writes calls)))))

(deftest merge-repo-waits-for-runs-test
  (let [[res calls] (run {:runs [{:name "CI" :status "queued"}]})]
    (is (= :waiting (:outcome res)))
    (is (empty? (writes calls))))
  (let [[res _] (run {:commits [(assoc (first commits) :sha "h0")]})]
    (is (= :waiting (:outcome res)) "head moved between the PR and the commit list")))

(deftest merge-repo-reports-a-refused-merge-test
  (let [[res calls] (run {:merge #(throw (http-error 405))})]
    (is (= :blocked (:outcome res)))
    (is (str/starts-with? (:reason res) "GitHub refused the merge: HTTP 405"))
    (is (not-any? #(= :delete (first %)) @calls)))
  (is (= :waiting (:outcome (first (run {:merge #(throw (http-error 409))}))))))

(deftest merge-repo-api-error-fails-test
  (let [[c _] (ctx)
        c (assoc-in c [:gh :get-paginated] (fn [_] (throw (http-error 500))))
        res (am/merge-repo! c "ebb")]
    (is (= :failed (:outcome res)))
    (is (str/starts-with? (:reason res) "listing commits failed: "))))
