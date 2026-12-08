(ns fleet.cli-test
  "The command-line layer: argument handling, fleet.json and where output goes."
  (:require [babashka.fs :as fs]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [fleet.cascade :as cascade]
            [fleet.cli :as cli])
  (:import (java.io StringWriter)))

(defn- tmp-dir [] (str (fs/create-temp-dir)))

(defn- run
  "Call f with stdout and stderr captured; {:rc :out :err}."
  [f]
  (let [o (StringWriter.) e (StringWriter.)
        rc (binding [*out* o *err* e] (f))]
    {:rc rc :out (str o) :err (str e)}))

(defn- fleet-file [dir]
  (let [f (str dir "/fleet.json")]
    (spit f (json/generate-string {:org "o" :exclude {:skip "a reason"}}))
    f))

(defn- deps-gh
  "One page: a, and b pinning a."
  [asked]
  {:post-json (fn [_ {:keys [variables]}]
                (swap! asked conj (:org variables))
                (let [node (fn [n deps] {:name n :url (str "https://github.com/o/" n)
                                         :defaultBranchRef {:name "main" :target {:oid (apply str (repeat 40 "f"))}}
                                         :deps {:text deps} :refs {:nodes []}})]
                  {:data {:organization
                          {:repositories
                           {:pageInfo {:hasNextPage false}
                            :nodes [(node "a" "{}")
                                    (node "b" "{:deps {io.github.o/a {:git/sha \"ffff\"}}}")]}}}}))
   :get-json (fn [p] (throw (ex-info (str "unexpected " p) {})))})

(deftest fleet-json-names-the-org-and-the-excluded-repositories
  (is (= {:org "o" :exclude #{"skip"} :bump nil :bump-requires-review-rule false}
         (cli/load-fleet {"FLEET_JSON" (fleet-file (tmp-dir))})))
  (testing "the checked-in file"
    (let [{:keys [org exclude bump]} (cli/load-fleet {})]
      (is (= "jolt-lang" org))
      (is (contains? exclude "ci-builds"))
      (is (empty? (filter #(contains? exclude (name %)) (keys bump)))
          "no excluded repository is swept"))))

(defn- bump-fleet [dir]
  (let [f (str dir "/fleet.json")]
    (spit f (json/generate-string {:org "o"
                                   :bump {:a {:reviewers ["me"] :automerge true}
                                          :b {:reviewers ["me"]}}}))
    f))

(deftest bump-repos-prints-the-matrix
  (let [env {"FLEET_JSON" (bump-fleet (tmp-dir))}]
    (is (= "[\"a\",\"b\"]\n" (:out (run #(cli/bump-repos-main [] env {})))))
    (is (= "[\"a\"]\n" (:out (run #(cli/bump-repos-main ["--automerge"] env {})))))
    (is (= 2 (:rc (run #(cli/bump-repos-main [] (assoc env "REPOS" "zzz") {})))))))

(deftest bump-and-automerge-need-their-environment
  (is (= 2 (:rc (run #(cli/bump-main ["a"] {} {})))))
  (is (= 2 (:rc (run #(cli/automerge-main ["a"] {} {})))))
  (testing "STATUS_JSON is optional: jolt-lang has no canary"
    (let [r (run #(cli/automerge-main ["zzz"] {"GH_TOKEN" "t" "BOT_LOGIN" "b"
                                               "FLEET_JSON" (bump-fleet (tmp-dir))} {:gh {}}))]
      (is (= 2 (:rc r)))
      (is (str/includes? (:err r) "unknown repo zzz")))))

(deftest deps-writes-the-graph-of-the-configured-org
  (let [d (tmp-dir)
        f (str d "/deps.json")
        asked (atom [])
        r (run #(cli/deps-main ["--out" f] {"FLEET_JSON" (fleet-file d)} {:gh (deps-gh asked)}))
        g (json/parse-string (slurp f) true)]
    (is (= 0 (:rc r)))
    (is (= ["o"] @asked))
    (is (= ["o/a" "o/b"] (map :id (:libraries g))))
    (is (= [{:from "o/a" :to "o/b" :state "current"}]
           (map #(select-keys % [:from :to :state]) (:edges g))))))

(deftest deps-prints-to-stdout-without-out
  (let [r (run #(cli/deps-main [] {"FLEET_JSON" (fleet-file (tmp-dir))} {:gh (deps-gh (atom []))}))]
    (is (= 0 (:rc r)))
    (is (str/includes? (:out r) "\"o/b\""))))

(deftest usage-errors-exit-2
  (is (= 2 (:rc (run #(cli/deps-main ["--bogus"] {} {:gh (deps-gh (atom []))})))))
  (is (= 2 (:rc (run #(cli/cascade-main ["--now"] {} {}))))))

(deftest cascade-passes-the-config-and-writes-the-summary
  (let [d    (tmp-dir)
        sum  (str d "/summary.md")
        seen (atom nil)]
    (with-redefs [cascade/run! (fn [opts] (reset! seen opts) {:plan {:ready [] :waiting []} :log []})]
      (let [r (run #(cli/cascade-main ["--dry-run"]
                                      {"FLEET_JSON" (fleet-file d) "GITHUB_STEP_SUMMARY" sum
                                       "CASCADE_MINUTES" "2" "RUN_URL" "https://x/run/1"}
                                      {:gh {} :collect (constantly {}) :now-ms (constantly 1000)}))]
        (is (= 0 (:rc r)))
        (is (= #{"skip"} (:exclude @seen)))
        (is (true? (:dry-run @seen)))
        (is (= (+ 1000 120000) (:deadline-ms @seen)))
        (is (= "https://x/run/1" (:run-url @seen)))
        (is (str/includes? (slurp sum) "## cascade (dry run)"))))))

(deftest cascade-goes-red-only-for-what-needs-a-person
  (let [log (fn [& actions] {:plan {:ready [] :waiting []}
                             :log (map-indexed (fn [i a] {:round 1 :id (str "o/" i) :action a :detail "d"}) actions)})
        go  (fn [res] (with-redefs [cascade/run! (constantly res)]
                        (run #(cli/cascade-main [] {"FLEET_JSON" (fleet-file (tmp-dir))} {:gh {}}))))]
    (is (= 0 (:rc (go (log :tagged :failed :waiting :conflict))))
        "a failing PR says so on the PR; the run stays green")
    (let [r (go (log :tagged :error :skipped))]
      (is (= 1 (:rc r)))
      (is (str/includes? (:out r) "::error::o/1 error: d"))
      (is (str/includes? (:out r) "::error::o/2 skipped: d")))
    (testing "only the last action of a library counts"
      (is (= 0 (:rc (go {:plan {:ready [] :waiting []}
                          :log [{:id "o/a" :action :error} {:id "o/a" :action :opened}]})))))))

(deftest cascade-failure-is-one-line-and-exit-1
  (with-redefs [cascade/run! (fn [_] (throw (ex-info "GraphQL: rate limited" {})))]
    (let [r (run #(cli/cascade-main [] {"FLEET_JSON" (fleet-file (tmp-dir))} {:gh {}}))]
      (is (= 1 (:rc r)))
      (is (= "cascade: GraphQL: rate limited\n" (:err r))))))
