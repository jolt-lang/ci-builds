(ns fleet.bump-test
  "The bump sweep's pure parts: config, report classification and the Jolt
  pin decision. The report fixture is the antq fork's recording."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [are deftest is]]
            [fleet.bump :as bump]))

(def ^:private fx "test/fixtures/bump/")

(defn- read-json [f] (json/parse-string (slurp (str fx f)) true))
(defn- report [] (read-json "report.json"))
(defn- status [] (read-json "status.json"))

(defn- names [entries] (mapv :name entries))

(deftest bump-config-test
  (let [cfg (bump/bump-config {:bump {:ebb {:reviewers ["burinc"]}
                                      :raygui-jlt {:reviewers ["burinc"] :automerge true}
                                      :raylib-jlt {:reviewers ["burinc"] :automerge "yes"}
                                      :glitter {}
                                      :ensemble {:reviewers []}
                                      :ents {:reviewers [""]}}})]
    (is (= {:reviewers ["burinc"] :automerge false} (get cfg "ebb")))
    (is (= {:reviewers ["burinc"] :automerge true} (get cfg "raygui-jlt")))
    (is (= {:reviewers ["burinc"] :automerge false} (get cfg "raylib-jlt")) "only a literal true")
    (doseq [r ["glitter" "ensemble" "ents"]]
      (is (= {:error "no reviewers in fleet.json bump.<repo>"} (get cfg r)) r)))
  (is (= {} (bump/bump-config {})))
  (is (= {} (bump/bump-config {:bump nil}))))

(deftest select-repos-test
  (let [cfg {"ebb" {:reviewers ["a"]} "ensemble" {:reviewers ["a"]} "ents" {:reviewers ["a"]}}]
    (is (= ["ebb" "ensemble" "ents"] (bump/select-repos cfg nil)))
    (is (= ["ebb" "ensemble" "ents"] (bump/select-repos cfg "  ")))
    (is (= ["ensemble" "ebb"] (bump/select-repos cfg "ensemble, ebb")))
    (is (= ["ebb" "ensemble"] (bump/select-repos cfg "ebb ensemble, ebb")))
    (let [e (try (bump/select-repos cfg "ebb nope") (catch Exception e e))]
      (is (= "unknown repos in request: nope" (ex-message e)))
      (is (= {:unknown ["nope"]} (ex-data e))))))

(deftest classify-test
  (let [{:keys [bump held unresolved]} (bump/classify (report))]
    (is (= ["no-such/lib"] (names unresolved)))
    (is (= ["jolt-lang/jolt" "jolt-lang/jolt" "jolt-lang/nrepl"] (names bump)))
    (is (= ["actions/checkout" "example/sha-pinned" "selmer/selmer"] (names held)))))

(deftest jolt-upgradable-test
  (is (true? (bump/jolt-upgradable? {:name "jolt-lang/jolt" :project "github-action"
                                     :extra {:type "jolt-env-pin"}})))
  (is (false? (bump/jolt-upgradable? {:name "jolt-lang/jolt" :project "github-action"
                                      :extra {:type "uses"}})))
  (is (false? (bump/jolt-upgradable? {:name "x/y" :project "github-action"
                                      :extra {:type "jolt-env-pin"}})))
  (is (true? (bump/jolt-upgradable? {:name "x/y" :project "clojure" :type "git-tag-and-sha"})))
  (is (false? (bump/jolt-upgradable? {:name "x/y" :project "clojure" :type "git-sha"}))))

(deftest jolt-target-test
  (let [e (fn [v] {:name "jolt-lang/jolt" :project "github-action"
                   :extra {:type "jolt-env-pin"} :latest-version v})]
    (is (= "0.8.32" (bump/jolt-target {:bump [(e "v0.8.9") (e "v0.8.32")]})))
    (is (= "1.0" (bump/jolt-target {:bump [(e "v1.0") (e "v0.9.9")]})))
    (is (= "1.0" (bump/jolt-target {:bump [(e "v0.9.9") (e "v1.0")]})))
    (is (nil? (bump/jolt-target {:bump []})))
    (is (nil? (bump/jolt-target {:bump [{:name "jolt-lang/nrepl" :latest-version "v0.4.6"}]}))))
  (is (= "0.8.32" (bump/jolt-target (bump/classify (report))))))

(deftest pin-decision-test
  (let [s (status)]
    (is (= {:bump? true :reason nil} (bump/pin-decision s "ebb" "0.8.32")))
    (is (= {:bump? false :reason "canary at jolt 0.8.33: no result yet"}
           (bump/pin-decision s "ebb" "0.8.33")))
    (is (= {:bump? false :reason "canary at jolt 0.8.32: fail"}
           (bump/pin-decision s "glitter" "0.8.32")))
    (is (= {:bump? false :reason "not in the canary fleet, so the Jolt pin stays"}
           (bump/pin-decision s "raygui-jlt" "0.8.32")))
    (is (= {:bump? false :reason nil} (bump/pin-decision s "ebb" nil)))))

(deftest pin-decision-without-a-canary-leaves-it-to-ci
  (is (= {:bump? true :reason nil :basis :ci} (bump/pin-decision nil "glimmer" "0.8.34")))
  (is (= {:bump? false :reason nil} (bump/pin-decision nil "glimmer" nil)))
  (is (str/includes? (bump/jolt-pr-body {:bumped [] :target "0.8.34" :basis :ci})
                     "Jolt pin moved to 0.8.34, jolt's latest release. This PR's own CI is the check.")))

(deftest org-entries-are-left-to-the-cascade
  (are [e ok] (= ok (bump/org-entry? "jolt-lang" e))
    {:name "jolt-lang/glimmer"}                                 true
    {:name "io.github.jolt-lang/time"}                          true
    {:name "com.github.jolt-lang/time"}                         true
    {:name "weird/name" :extra {:url "https://github.com/jolt-lang/xml.git"}} true
    {:name "jolt-lang/jolt"}                                    false
    {:name "io.github.jlt-commons/duratom"}                     false
    {:name "org.clojure/data.json"}                             false
    {:name "actions/checkout"}                                  false)
  (is (false? (bump/org-entry? nil {:name "jolt-lang/glimmer"}))))

(deftest review-rule-ok?-test
  (let [pr (fn [params] [{:type "pull_request" :parameters params}])]
    (are [rules ok] (= ok (bump/review-rule-ok? rules))
      []                                                                       false
      (pr {:required_approving_review_count 1 :dismiss_stale_reviews_on_push true}) true
      (pr {:required_approving_review_count 1 :require_last_push_approval true})    true
      (pr {:required_approving_review_count 1 :dismiss_stale_reviews_on_push false
           :require_last_push_approval false})                                 false
      (pr {:required_approving_review_count 0 :dismiss_stale_reviews_on_push true}) false
      [{:type "deletion"}]                                                     false)))

(deftest branch-action-test
  (let [bot "ci-bot"
        in  (fn [m] (merge {:branch-exists? true :latest-pr nil :commit-logins [bot] :bot-login bot} m))]
    (is (= {:action :skip :pr-number 7
            :reason "bump PR #7 was closed without merging; delete antq/bump to re-enable"}
           (bump/branch-action (in {:latest-pr {:number 7 :state "closed" :merged_at nil}}))))
    (is (= {:action :skip :pr-number nil
            :reason "antq/bump has commits from someone other than the bot"}
           (bump/branch-action (in {:commit-logins [bot "alice"]}))))
    (is (= :skip (:action (bump/branch-action (in {:commit-logins [bot nil]})))))
    (is (= {:action :refresh :pr-number 9 :reason nil}
           (bump/branch-action (in {:latest-pr {:number 9 :state "open" :merged_at nil}}))))
    (is (= :create (:action (bump/branch-action (in {:branch-exists? false})))))
    (is (= :create (:action (bump/branch-action
                             (in {:latest-pr {:number 5 :state "closed" :merged_at "2026-12-01T00:00:00Z"}})))))
    (is (= :create (:action (bump/branch-action
                             (in {:branch-exists? false
                                  :latest-pr {:number 5 :state "closed" :merged_at nil}})))))))

(deftest pr-title-test
  (is (= "Bump Jolt deps" bump/pr-title)))

(def ^:private opening
  "Opened by the ci-builds bump sweep. It never merges. If you push to antq/bump (including Update branch), the sweep stops refreshing it. If you close this PR without merging, the sweep leaves this repo alone until the branch is deleted.")
(def ^:private closing
  "Green CI here means this project's checks passed on these versions. It doesn't mean the bump is safe to merge. The reviewer decides.")

(defn- body [pin]
  (let [c (bump/classify (report))]
    (bump/pr-body {:bumped (:bump c) :held (:held c) :unresolved (:unresolved c)
                   :pin pin :target (bump/jolt-target c)})))

(deftest pr-body-test
  (let [b (body {:bump? true :reason nil})]
    (is (str/starts-with? b opening))
    (is (str/ends-with? (str/trim b) closing))
    (is (str/includes? b "| dep | file | from | to | changes |"))
    (is (str/includes? b "| jolt-lang/nrepl | deps.edn | v0.4.5 | v0.4.6 | https://github.com/jolt-lang/nrepl/compare/v0.4.5...v0.4.6 |"))
    (is (str/includes? b "Jolt pin moved to 0.8.32; the fleet canary passed at that version (https://jlt-commons.github.io/fleet/)."))
    (is (str/includes? b "- example/sha-pinned: newer commits exist (pinned by sha, so the sweep leaves it)"))
    (is (str/includes? b "- selmer/selmer: 1.12.50 \u2192 1.13.5 (java, held back in Jolt mode)"))
    (is (str/includes? b "### Couldn't check\n\n- no-such/lib"))
    (is (< (str/index-of b "### Bumped") (str/index-of b "### Jolt")
           (str/index-of b "### Not bumped") (str/index-of b "### Couldn't check"))))
  (is (str/includes? (body {:bump? false :reason "not in the canary fleet, so the Jolt pin stays"})
                     "Jolt pin not moved: not in the canary fleet, so the Jolt pin stays."))
  (let [b (bump/pr-body {:bumped [] :held [] :unresolved [] :pin {:bump? false :reason nil} :target nil})]
    (is (not (str/includes? b "### Jolt")))
    (is (not (str/includes? b "### Not bumped")))
    (is (not (str/includes? b "### Couldn't check"))))
  (let [e (fn [url] {:name "x/y" :file "deps.edn" :version "v1" :latest-version "v2" :extra {:url url}})
        row (fn [url] (bump/pr-body {:bumped [(e url)] :held [] :unresolved [] :pin nil :target nil}))]
    (is (str/includes? (row "git@github.com:o/r.git") "https://github.com/o/r/compare/v1...v2"))
    (is (str/includes? (row "https://github.com/o/r.git") "https://github.com/o/r/compare/v1...v2"))
    (is (str/includes? (row "https://gitlab.com/o/r") "| x/y | deps.edn | v1 | v2 | - |"))))

(deftest pr-body-to-cell-matches-the-file-test
  (let [row (fn [from to] (bump/pr-body {:bumped [{:name "x/y" :file "f.yml" :version from :latest-version to}]
                                         :held [] :unresolved [] :pin nil :target nil}))]
    (is (str/includes? (row "0.8.27" "v0.8.32") "| x/y | f.yml | 0.8.27 | 0.8.32 | "))
    (is (str/includes? (row "v0.4.5" "v0.4.6") "| x/y | f.yml | v0.4.5 | v0.4.6 | "))
    (is (str/includes? (row "1.0" "2.0") "| x/y | f.yml | 1.0 | 2.0 | "))))

(deftest pr-body-not-rewritten-test
  (let [nr [{:name "jolt-lang/jolt" :file ".github/ci.yml" :version "0.8.27" :latest-version "v0.8.32"}]
        b  (bump/pr-body {:bumped [] :held [{:name "a/b" :version "1" :latest-version "2" :type "java"}]
                          :unresolved [] :not-rewritten nr :jolt-partial? true
                          :pin {:bump? true :reason nil} :target "0.8.32"})]
    (is (str/includes? b "### Not rewritten (update by hand)\n\n- jolt-lang/jolt in .github/ci.yml: 0.8.27 \u2192 0.8.32"))
    (is (str/includes? b "Jolt pin partly moved: some pins couldn't be rewritten (see Not rewritten)."))
    (is (not (str/includes? b "Jolt pin moved to")))
    (is (< (str/index-of b "### Bumped") (str/index-of b "### Not rewritten")
           (str/index-of b "### Jolt") (str/index-of b "### Not bumped"))))
  (is (not (str/includes? (body {:bump? true :reason nil}) "### Not rewritten"))))

;;; ------------------------------------------------------- bump-repo!

(def ^:private ok-rules
  [{:type "pull_request"
    :parameters {:required_approving_review_count 1 :dismiss_stale_reviews_on_push true}}])

(defn- http-error [status] (ex-info (str "HTTP " status) {:status status}))

(defn- fake-ctx
  "A ctx over fakes. opts override: :rules, :pulls, :compare (a value or a fn
  that throws), :report-exit, :porcelain (what `git status --untracked-files=no`
  prints; a plain status also lists an untracked .cpcache/), :status, :dry-run?,
  :repo (the GET repos/{o}/{r} body), :after (the report once antq has
  upgraded; default is every entry the Jolt upgrader doesn't rewrite).
  Returns [ctx calls] where calls is an atom of [:gh verb path data] /
  [:sh dir env args]. The ctx's :base-env holds the three secrets."
  [& [{:keys [rules pulls compare report-exit porcelain dry-run? ref upgrade-exit upgrade-out after repo] canary :status
       :or {rules ok-rules pulls [] report-exit 0 porcelain " M deps.edn\n"
            repo {:default_branch "main"}
            compare (fn [] (throw (http-error 404)))}}]]
  (let [calls (atom [])
        upgraded? (atom false)
        rec   (fn [& c] (swap! calls conj (vec c)))
        gh    {:get-json
               (fn [path]
                 (rec :gh :get path)
                 (cond
                   (str/ends-with? path "/rules/branches/main") rules
                   (str/includes? path "/pulls?head=") pulls
                   (str/includes? path "/compare/") (if (fn? compare) (compare) compare)
                   (str/includes? path "/git/ref/heads/antq/")
                   (cond (fn? ref) (ref)
                         ref ref
                         (fn? compare) (throw (http-error 404))
                         :else {:object {:sha "abc"}})
                   :else repo))
               :post-json  (fn [path data] (rec :gh :post path data)
                             (if (str/ends-with? path "/pulls")
                               {:number 12 :html_url "https://github.com/o/ebb/pull/12"}
                               {}))
               :patch-json (fn [path data] (rec :gh :patch path data)
                             {:number 7 :html_url "https://github.com/o/ebb/pull/7"})}
        sh    (fn [dir env & args]
                (rec :sh dir env (vec args))
                (let [a (vec args)]
                  (cond
                    (and (= "git" (first a)) (= "status" (second a)))
                    {:exit 0 :err ""
                     :out (if (some #{"--untracked-files=no"} a) porcelain (str porcelain "?? .cpcache/\n"))}
                    (some #{"--upgrade"} a)
                    (do (reset! upgraded? true)
                        {:exit (or upgrade-exit 0) :out (or upgrade-out "log\n[]") :err "ue1"})
                    (some #{"--reporter=json"} a)
                    {:exit report-exit :err "e1\ne2"
                     :out (str "noise\n"
                               (json/generate-string
                                (if @upgraded?
                                  (or after (remove bump/jolt-upgradable? (report)))
                                  (report))))}
                    :else {:exit 0 :out "" :err ""})))]
    [{:gh gh :sh sh :owner "o"
      :config {"ebb" {:reviewers ["alice" "bob"]}}
      :status (or canary (status))
      :bot {:login "ci-bot" :id 99}
      :base-env {"PATH" "/bin" "HOME" "/h" "GH_TOKEN" "t" "WRITE_AUTH" "w" "READ_AUTH" "r"}
      :antq-cmd ["antq"] :write-env {"W" "1"} :read-env {"R" "1"}
      :work-dir "/w" :dry-run? dry-run?}
     calls]))

(defn- sh-calls [calls] (filter #(= :sh (first %)) @calls))
(defn- gh-calls [calls] (filter #(= :gh (first %)) @calls))
(defn- find-sh [calls pred] (first (filter #(pred (nth % 3)) (sh-calls calls))))

(defn- with-out-str-result
  "Call f with stdout swallowed, return its value."
  [f]
  (let [r (atom nil)]
    (with-out-str (reset! r (f)))
    @r))

(defn- run-bump
  "Run ebb through one lane (opts :lane, default :deps) over fake-ctx."
  [opts]
  (let [[ctx calls] (fake-ctx opts)
        res (with-out-str-result #(bump/bump-repo! ctx "ebb" (or (:lane opts) :deps)))]
    [res calls]))

(deftest bump-repo-opens-pr-test
  (let [[res calls] (run-bump {})
        post (first (filter #(and (= :post (second %)) (str/ends-with? (nth % 2) "/pulls")) @calls))
        rev  (first (filter #(str/ends-with? (nth % 2) "/pulls/12/requested_reviewers") @calls))
        push (find-sh calls #(= "push" (second %)))
        upg  (find-sh calls #(some #{"--upgrade"} %))]
    (is (= {:repo "ebb" :lane :deps :outcome :opened :reason nil :pr-url "https://github.com/o/ebb/pull/12"} res))
    (is (= {:title bump/pr-title :head "antq/bump" :base "main"
            :body (bump/pr-body
                   (let [c (bump/classify (report))
                         no-jolt #(vec (remove (fn [e] (= "jolt-lang/jolt" (:name e))) %))]
                     {:bumped (no-jolt (:bump c)) :held (:held c) :unresolved (:unresolved c)
                      :not-rewritten [] :jolt-partial? false :pin nil :target nil}))}
           (nth post 3)))
    (is (not (str/includes? (:body (nth post 3)) "| jolt-lang/jolt | .github")))
    (is (not (str/includes? (:body (nth post 3)) "### Jolt")))
    (is (= {:reviewers ["alice" "bob"]} (nth rev 3)))
    (is (some #{"--force-with-lease=refs/heads/antq/bump:"} (nth push 3)))
    (is (not (some #{"--force"} (nth push 3))))
    (is (= {"R" "1"} (select-keys (nth upg 2) ["R" "W"])))
    (is (= {"R" "1"} (select-keys (nth (find-sh calls #(some #{"--reporter=json"} %)) 2) ["R" "W"])))
    (is (= {"W" "1"} (select-keys (nth (find-sh calls #(= "clone" (second %))) 2) ["R" "W"])))
    (is (some #{"HEAD:refs/heads/antq/bump"} (nth push 3)))
    (is (= {"W" "1"} (select-keys (nth push 2) ["R" "W"])))
    (is (some #{"--exclude=jolt-lang/jolt"} (nth upg 3)))
    (is (= "/w/ebb-deps" (nth push 1)))
    (is (some #{"https://github.com/o/ebb"} (nth (find-sh calls #(= "clone" (second %))) 3)))))

(deftest bump-repo-no-ruleset-test
  (let [[res calls] (run-bump {:rules []})]
    (is (= :skipped (:outcome res)))
    (is (= "default branch has no ruleset requiring an approving review that is re-required on push"
           (:reason res)))
    (is (empty? (sh-calls calls)))))

(deftest bump-repo-config-error-test
  (let [[ctx calls] (fake-ctx)
        res (bump/bump-repo! (assoc ctx :config {"ebb" {:error "no reviewers in fleet.json bump.<repo>"}}) "ebb")]
    (is (= :skipped (:outcome res)))
    (is (= "no reviewers in fleet.json bump.<repo>" (:reason res)))
    (is (empty? @calls))))

(deftest bump-repo-dry-run-test
  (let [[res calls] (run-bump {:dry-run? true})
        out (with-out-str (bump/bump-repo! (first (fake-ctx {:dry-run? true})) "ebb"))]
    (is (= :dry-run (:outcome res)))
    (is (nil? (find-sh calls #(= "push" (second %)))))
    (is (empty? (filter #(#{:post :patch} (second %)) (gh-calls calls))))
    (is (some? (find-sh calls #(some #{"commit"} %))))
    (is (str/includes? out "### Bumped"))))

(deftest bump-repo-no-change-test
  (let [[res calls] (run-bump {:porcelain ""})]
    (is (= :no-change (:outcome res)))
    (is (nil? (find-sh calls #(some #{"commit"} %))))))

(deftest bump-repo-nothing-rewritten-is-skipped-test
  (let [[res calls] (run-bump {:porcelain "" :after (report) :lane :jolt})]
    (is (= :skipped (:outcome res)))
    (is (str/starts-with? (:reason res) "antq couldn't rewrite any pin, update by hand: "))
    (is (str/includes? (:reason res) "jolt-lang/jolt in .github/workflows/ci.yml: 0.8.27 \u2192 0.8.32"))
    (is (nil? (find-sh calls #(some #{"commit"} %)))))
  (let [[res _] (run-bump {:porcelain "" :after (report)})]
    (is (= :skipped (:outcome res)))
    (is (not (str/includes? (:reason res) "jolt-lang/jolt in")) "the deps lane leaves the Jolt pin alone")))

(deftest bump-repo-antq-crash-test
  (let [[res _] (run-bump {:report-exit 2})]
    (is (= :failed (:outcome res)))
    (is (str/includes? (:reason res) "exit 2"))
    (is (str/includes? (:reason res) "e2"))))

(deftest bump-repo-pin-held-test
  ;; the fixture canary fails glitter at the target version 0.8.32
  (let [[ctx calls] (fake-ctx)
        res  (bump/bump-repo! (assoc-in ctx [:config "glitter"] {:reviewers ["a"]}) "glitter" :jolt)]
    (is (= :no-change (:outcome res)))
    (is (str/starts-with? (:reason res) "Jolt pin stays: canary at jolt 0.8.32: "))
    (is (nil? (find-sh calls #(some #{"--upgrade"} %))))
    (is (empty? (filter #(#{:post :patch} (second %)) (gh-calls calls))))))

(deftest bump-repo-jolt-lane-opens-its-own-pr-test
  (let [[ctx calls] (fake-ctx)
        ctx  (assoc-in ctx [:config "ebb" :automerge] true)
        res  (with-out-str-result #(bump/bump-repo! ctx "ebb" :jolt))
        upg  (find-sh calls #(some #{"--upgrade"} %))
        push (find-sh calls #(= "push" (second %)))
        commit (find-sh calls #(some #{"commit"} %))
        post (first (filter #(and (= :post (second %)) (str/ends-with? (nth % 2) "/pulls")) @calls))
        {:keys [title head body]} (nth post 3)]
    (is (= {:repo "ebb" :lane :jolt :outcome :opened :reason nil :pr-url "https://github.com/o/ebb/pull/12"} res))
    (is (some #{"--focus=jolt-lang/jolt"} (nth upg 3)))
    (is (not (some #{"--exclude=jolt-lang/jolt"} (nth upg 3))))
    (is (some #{"HEAD:refs/heads/antq/jolt"} (nth push 3)))
    (is (some #{"--force-with-lease=refs/heads/antq/jolt:"} (nth push 3)))
    (is (= "/w/ebb-jolt" (nth push 1)))
    (is (= "Bump Jolt to 0.8.32" (last (nth commit 3))))
    (is (= "Bump Jolt to 0.8.32" title))
    (is (= "antq/jolt" head))
    (is (str/includes? body "| jolt-lang/jolt | .github/workflows/ci.yml | 0.8.27 | 0.8.32 |"))
    (is (not (str/includes? body "jolt-lang/nrepl")))
    (is (str/includes? body "Jolt pin moved to 0.8.32"))
    (is (str/ends-with? body bump/automerge-marker))
    (is (some #(str/includes? (nth % 2) "/pulls?head=o:antq/jolt&state=all") (gh-calls calls)))))

(deftest jolt-pr-body-marker-test
  (let [e {:name "jolt-lang/jolt" :file "ci.yml" :version "0.8.27" :latest-version "0.8.32"}
        b #(bump/jolt-pr-body (merge {:bumped [e] :not-rewritten [] :jolt-partial? false
                                      :target "0.8.32" :automerge? true} %))]
    (is (str/includes? (b {}) bump/automerge-marker))
    (is (not (str/includes? (b {:automerge? false}) bump/automerge-marker)))
    (is (str/includes? (b {:automerge? false}) "The reviewer decides."))
    (is (not (str/includes? (b {:jolt-partial? true}) bump/automerge-marker)))
    (is (str/includes? (b {:jolt-partial? true}) "won't merge by itself"))
    (is (not (str/includes? (b {:not-rewritten [e]}) bump/automerge-marker)))))

(deftest bump-repo-fails-closed-on-compare-error-test
  (let [[res calls] (run-bump {:compare (fn [] (throw (http-error 500)))})]
    (is (= :failed (:outcome res)))
    (is (empty? (sh-calls calls)))))

(deftest bump-repo-foreign-commits-skip-test
  (let [[res calls] (run-bump {:compare {:commits [{:author {:login "ci-bot"}} {:author {:login "human"}}]}})]
    (is (= :skipped (:outcome res)))
    (is (empty? (sh-calls calls)))))

(deftest bump-repo-refreshes-open-pr-test
  (let [[res calls] (run-bump {:compare {:commits [{:author {:login "ci-bot"}}]}
                           :pulls [{:number 7 :state "open" :merged_at nil}]})
        patch (first (filter #(= :patch (second %)) @calls))]
    (is (= :refreshed (:outcome res)))
    (is (= "repos/o/ebb/pulls/7" (nth patch 2)))
    (is (= #{:title :body} (set (keys (nth patch 3)))))))

(deftest bump-repo-reviewer-failure-keeps-pr-test
  (let [[ctx _] (fake-ctx)
        gh (update (:gh ctx) :post-json
                   (fn [f] (fn [path data]
                             (if (str/ends-with? path "requested_reviewers")
                               (throw (http-error 422))
                               (f path data)))))
        res (bump/bump-repo! (assoc ctx :gh gh) "ebb")]
    (is (= :opened (:outcome res)))
    (is (str/starts-with? (:reason res) "PR opened but requesting reviewers failed: "))
    (is (= "https://github.com/o/ebb/pull/12" (:pr-url res)))))

(deftest bump-repo-one-bad-reviewer-keeps-the-rest-test
  ;; GitHub rejects the whole request with a 422 when one reviewer can't be
  ;; asked (read-only access, say), which used to drop every reviewer.
  (let [[ctx calls] (fake-ctx)
        gh (update (:gh ctx) :post-json
                   (fn [f] (fn [path data]
                             (if (and (str/ends-with? path "requested_reviewers")
                                      (some #{"bob"} (:reviewers data)))
                               (throw (http-error 422))
                               (f path data)))))
        res (bump/bump-repo! (assoc ctx :gh gh) "ebb")
        revs (->> (gh-calls calls)
                  (filter #(str/ends-with? (nth % 2) "/pulls/12/requested_reviewers"))
                  (map #(nth % 3)))]
    (is (= :opened (:outcome res)))
    (is (= [{:reviewers ["alice"]}] revs))
    (is (= "PR opened but requesting reviewers failed: bob: HTTP 422" (:reason res)))))

(deftest bump-repo-all-reviewers-fail-test
  (let [[ctx _] (fake-ctx)
        gh (update (:gh ctx) :post-json
                   (fn [f] (fn [path data]
                             (if (str/ends-with? path "requested_reviewers")
                               (throw (http-error 422))
                               (f path data)))))
        res (bump/bump-repo! (assoc ctx :gh gh) "ebb")]
    (is (= "PR opened but requesting reviewers failed: alice: HTTP 422; bob: HTTP 422" (:reason res)))))

(deftest bump-repo-never-merges-test
  (let [runs [{} {:rules []} {:dry-run? true} {:porcelain ""} {:report-exit 2}
              {:compare {:commits [{:author {:login "ci-bot"}}]}
               :pulls [{:number 7 :state "open" :merged_at nil}]}]
        paths (for [o runs
                    [_ _ path] (gh-calls (second (run-bump o)))]
                path)]
    (is (seq paths))
    (is (every? #(not (str/ends-with? % "/merge")) paths))))

(deftest bump-repo-upgrade-crash-test
  (let [[res calls] (run-bump {:upgrade-exit 1 :upgrade-out "Exception in thread main java.lang.Boom"})]
    (is (= :failed (:outcome res)))
    (is (str/includes? (:reason res) "exit 1"))
    (is (str/includes? (:reason res) "ue1"))
    (is (nil? (find-sh calls #(some #{"commit"} %))))
    (is (nil? (find-sh calls #(= "push" (second %)))))))

(deftest bump-repo-dirty-but-nothing-to-bump-test
  (let [[ctx calls] (fake-ctx)
        ;; ebb's canary passes at 0.8.32, so strip the report to held entries only
        held-only (json/generate-string (filter #(not (bump/jolt-upgradable? %)) (report)))
        sh  (fn [dir env & args]
              (if (and (some #{"--reporter=json"} args) (not (some #{"--upgrade"} args)))
                (do (swap! calls conj [:sh dir env (vec args)])
                    {:exit 1 :out held-only :err ""})
                (apply (:sh ctx) dir env args)))
        res (bump/bump-repo! (assoc ctx :sh sh) "ebb")]
    (is (= {:repo "ebb" :lane :deps :outcome :failed
            :reason "antq changed files but the report lists nothing to bump" :pr-url nil}
           res))
    (is (nil? (find-sh calls #(some #{"commit"} %))))
    (is (nil? (find-sh calls #(= "push" (second %)))))))

(deftest bump-repo-lease-on-existing-branch-test
  (let [[res calls] (run-bump {:compare {:commits [{:author {:login "ci-bot"}}]} :ref {:object {:sha "abc"}}})
        push (find-sh calls #(= "push" (second %)))]
    (is (= :opened (:outcome res)))
    (is (some #{"--force-with-lease=refs/heads/antq/bump:abc"} (nth push 3)))
    (is (some #{"HEAD:refs/heads/antq/bump"} (nth push 3)))))

(deftest bump-repo-fails-closed-on-ref-error-test
  (let [[res calls] (run-bump {:ref (fn [] (throw (http-error 500)))})]
    (is (= :failed (:outcome res)))
    (is (empty? (sh-calls calls)))))

(deftest bump-repo-push-rejected-test
  (let [[ctx _] (fake-ctx)
        sh (fn [dir env & args]
             (if (= "push" (second args))
               {:exit 1 :out "" :err "! [rejected] (stale info)"}
               (apply (:sh ctx) dir env args)))
        res (bump/bump-repo! (assoc ctx :sh sh) "ebb")]
    (is (= :failed (:outcome res)))
    (is (str/includes? (:reason res) "stale info"))))

(deftest bump-repo-ref-found-but-compare-404-test
  (let [[res calls] (run-bump {:ref {:object {:sha "abc"}}
                               :compare (fn [] (throw (http-error 404)))})]
    (is (= :failed (:outcome res)))
    (is (= "antq/bump exists but GitHub can't compare it with main; check it by hand"
           (:reason res)))
    (is (empty? (sh-calls calls)))))


(deftest bump-repo-child-env-drops-the-secrets-test
  (let [[res calls] (run-bump {})
        envs (map #(nth % 2) (sh-calls calls))]
    (is (= :opened (:outcome res)))
    (is (seq envs))
    (doseq [env envs]
      (is (not-any? #(contains? env %) ["GH_TOKEN" "WRITE_AUTH" "READ_AUTH"]))
      (is (= "/bin" (get env "PATH")))
      (is (= "/h" (get env "HOME"))))
    (is (every? #(= "1" (get (nth % 2) "R")) (filter #(some #{"--reporter=json" "--upgrade"} (nth % 3)) (sh-calls calls))))
    (is (every? #(= "1" (get (nth % 2) "W")) (filter #(#{"clone" "push"} (second (nth % 3))) (sh-calls calls))))))

(deftest bump-repo-status-ignores-untracked-files-test
  (let [[res calls] (run-bump {:porcelain ""})
        st (find-sh calls #(= "status" (second %)))]
    (is (some #{"--untracked-files=no"} (nth st 3)))
    (is (= :no-change (:outcome res)))))

(deftest bump-repo-lists-unrewritten-pins-test
  (let [leftover (first (filter #(and (= "jolt-lang/jolt" (:name %)) (= "0.8.27" (:version %))) (report)))
        after    (conj (vec (remove bump/jolt-upgradable? (report))) leftover)
        [res calls] (run-bump {:after after :lane :jolt})
        post (first (filter #(and (= :post (second %)) (str/ends-with? (nth % 2) "/pulls")) @calls))
        body (:body (nth post 3))
        bumped-section (subs body (str/index-of body "### Bumped") (str/index-of body "### Not rewritten"))]
    (is (= :opened (:outcome res)))
    (is (str/includes? body "### Not rewritten (update by hand)\n\n- jolt-lang/jolt in .github/workflows/ci.yml: 0.8.27 \u2192 0.8.32"))
    (is (str/includes? body "Jolt pin partly moved: some pins couldn't be rewritten (see Not rewritten)."))
    (is (not (str/includes? body "Jolt pin moved to")))
    (is (not (str/includes? bumped-section "| jolt-lang/jolt | .github/workflows/ci.yml | 0.8.27 |")))
    (is (str/includes? bumped-section "| jolt-lang/jolt | .github/workflows/ci.yml | 0.8.24 |"))
    (is (= 2 (count (filter #(some #{"--reporter=json"} (nth % 3)) (remove #(some #{"--upgrade"} (nth % 3)) (sh-calls calls))))))))

(deftest bump-repo-nothing-rewritten-is-not-a-pr-test
  ;; the report after the upgrade is the same as before: nothing was rewritten
  (let [[res calls] (run-bump {:after (report)})]
    (is (= :failed (:outcome res)))
    (is (= "antq changed files but the report lists nothing to bump" (:reason res)))
    (is (nil? (find-sh calls #(some #{"commit"} %))))))

(deftest bump-repo-second-report-failure-fails-test
  (let [[ctx _] (fake-ctx)
        n (atom 0)
        sh (fn [dir env & args]
             (if (and (some #{"--reporter=json"} args) (not (some #{"--upgrade"} args))
                      (= 2 (swap! n inc)))
               {:exit 2 :out "" :err "boom2"}
               (apply (:sh ctx) dir env args)))
        res (bump/bump-repo! (assoc ctx :sh sh) "ebb")]
    (is (= :failed (:outcome res)))
    (is (str/includes? (:reason res) "boom2"))))

(deftest bump-repo-refresh-rerequests-reviewers-test
  (let [opts {:compare {:commits [{:author {:login "ci-bot"}}]}
              :pulls [{:number 7 :state "open" :merged_at nil}]}
        [res calls] (run-bump opts)
        rev (first (filter #(str/ends-with? (nth % 2) "/pulls/7/requested_reviewers") @calls))
        verbs (map second (gh-calls calls))]
    (is (= :refreshed (:outcome res)))
    (is (nil? (:reason res)))
    (is (= {:reviewers ["alice" "bob"]} (nth rev 3)))
    (is (< (.indexOf (vec verbs) :patch) (.lastIndexOf (vec verbs) :post))))
  (let [[ctx _] (fake-ctx {:compare {:commits [{:author {:login "ci-bot"}}]}
                           :pulls [{:number 7 :state "open" :merged_at nil}]})
        gh (update (:gh ctx) :post-json
                   (fn [_] (fn [_ _] (throw (http-error 422)))))
        res (bump/bump-repo! (assoc ctx :gh gh) "ebb")]
    (is (= :refreshed (:outcome res)))
    (is (str/starts-with? (:reason res) "PR refreshed but requesting reviewers failed: "))
    (is (= "https://github.com/o/ebb/pull/7" (:pr-url res)))))

(deftest bump-repo-archived-repo-is-skipped-test
  (let [[res calls] (run-bump {:repo {:default_branch "main" :archived true}})]
    (is (= :skipped (:outcome res)))
    (is (= "repo is archived" (:reason res)))
    (is (empty? (sh-calls calls)))
    (is (empty? (filter #(str/includes? (nth % 2) "/rules/") (gh-calls calls))))))

;;; ------------------------------------------------------------ jolt-lang

(deftest deps-lane-leaves-org-libraries-to-the-cascade
  (let [[ctx calls] (fake-ctx {:rules [] :porcelain ""
                               :after (remove #(and (bump/jolt-upgradable? %)
                                                    (not= "jolt-lang/nrepl" (:name %)))
                                              (report))})
        ctx  (assoc ctx :require-review-rule? false :cascade-org "jolt-lang")
        res  (with-out-str-result #(bump/bump-repo! ctx "ebb" :deps))
        upg  (find-sh calls #(some #{"--upgrade"} %))]
    (is (not= :skipped (:outcome res)) "no ruleset needed when the flag is off")
    (is (some #{"--exclude=jolt-lang/nrepl"} (nth upg 3)))
    (is (some #{"--exclude=jolt-lang/jolt"} (nth upg 3)))
    (is (= :no-change (:outcome res))
        "nrepl was the only bump, and the cascade owns it")))

(deftest review-rule-still-required-by-default
  (let [[ctx _] (fake-ctx {:rules []})
        res (with-out-str-result #(bump/bump-repo! ctx "ebb" :deps))]
    (is (= :skipped (:outcome res)))))
