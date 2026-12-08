(ns fleet.cascade-test
  "The cascade. The planner runs over graphs built from inline deps.edn text,
  and step! and run! over a fake GitHub that answers by method and path and
  records every write, so nothing touches the network."
  (:require [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [fleet.cascade :as c]
            [fleet.deps :as deps]))

(defn- sha [ch] (apply str (repeat 40 ch)))

;;; ------------------------------------------------------------- next-tag

(deftest next-tag-bumps-the-patch-and-keeps-the-prefix
  (is (= "v0.2.3" (c/next-tag "v0.2.2")))
  (is (= "1.0.10" (c/next-tag "1.0.9")))
  (is (nil? (c/next-tag nil)))
  (is (nil? (c/next-tag "vnightly"))))

;;; --------------------------------------------------------- rewrite-deps

(def text
  ";; jolt-lang/glimmer {:git/sha \"nope\"} in a comment is not a pin
{:deps {jolt-lang/glimmer {:git/url \"https://github.com/jolt-lang/glimmer\"
                           :git/tag \"v0.1.8\"   ; the old release
                           :git/sha \"1111111111111111111111111111111111111111\"}
        jolt-lang/time {:git/sha \"2222222\"}
        other/lib {:git/url \"x\" :git/sha \"1111111111111111111111111111111111111111\"}}
 :aliases {:test {:extra-deps {jolt-lang/glimmer
                               ;; comment between the symbol and its map
                               {:git/tag \"v0.1.8\" :git/sha \"1111111111111111111111111111111111111111\"}}}
           :dev {:extra-deps {jolt-lang/glimmer {:git/sha \"3333333333333333333333333333333333333333\"}}}
           :doc {:main-opts [\"jolt-lang/glimmer {:git/sha \\\"x\\\"}\"]}}}")

(def glimmer-bump {:dep "jolt-lang/glimmer" :tag "v0.1.8" :sha (sha "1")
                   :target {:tag "v0.2.1" :sha (sha "a")}})

(deftest rewrite-moves-matching-pins-and-leaves-the-rest-as-written
  (let [out (c/rewrite-deps text [glimmer-bump])]
    (is (= 2 (count (re-seq #":git/tag \"v0.2.1\"" out))) "the :deps pin and the :test alias pin")
    (is (= 2 (count (re-seq (re-pattern (sha "a")) out))))
    (is (str/includes? out "; the old release") "comments survive")
    (is (str/includes? out "jolt-lang/glimmer {:git/sha \"nope\"} in a comment") "a comment is not a pin")
    (is (str/includes? out (str "other/lib {:git/url \"x\" :git/sha \"" (sha "1") "\"}"))
        "another dependency at the same sha is not touched")
    (is (str/includes? out (sha "3")) "a pin that did not match the old values stays")
    (is (str/includes? out "\"jolt-lang/glimmer {:git/sha \\\"x\\\"}\"") "a string is not a pin")
    (is (= (deps/read-deps out) (deps/read-deps (-> text
                                                    (str/replace "v0.1.8" "v0.2.1")
                                                    (str/replace (sha "1") (sha "a"))
                                                    (str/replace (str "other/lib {:git/url \"x\" :git/sha \"" (sha "a"))
                                                                 (str "other/lib {:git/url \"x\" :git/sha \"" (sha "1"))))))))
  (testing "a pin written by sha alone keeps that form"
    (let [out (c/rewrite-deps text [{:dep "jolt-lang/time" :tag nil :sha "2222222"
                                     :target {:tag "v0.0.21" :sha (sha "b")}}])]
      (is (str/includes? out (str "jolt-lang/time {:git/sha \"" (sha "b") "\"}")))))
  (testing "nothing matches, nothing changes"
    (is (= text (c/rewrite-deps text [(assoc glimmer-bump :tag "v9.9.9")])))))

;;; ----------------------------------------------------------------- plan

(defn- node
  "A repository node as the GraphQL query returns it."
  [name deps-text tags & {:keys [head]}]
  {:name name :url (str "https://github.com/o/" name)
   :defaultBranchRef {:name "main" :target {:oid (or head (sha "f"))}}
   :deps (when deps-text {:text deps-text})
   :refs {:nodes (mapv (fn [[t s]] {:name t :target {:oid s}}) tags)}})

(defn- pin [lib tag s & [where]]
  (let [coord (str "io.github.o/" lib " {:git/tag \"" tag "\" :git/sha \"" s "\"}")]
    (if (= where :test)
      (str "{:aliases {:test {:extra-deps {" coord "}}}}")
      (str "{:deps {" coord "}}"))))

(defn- graph [nodes]
  (deps/build-graph (map #(deps/repo-row "o" %) nodes) "t" {:orgs ["o"]}))

(def chain
  "a has a new tag v0.2.0. b pins the old a, c pins a and b, d pins b only in
  a test alias, u is untagged and pins a."
  [(node "a" "{}" [["v0.2.0" (sha "2")] ["v0.1.0" (sha "1")]])
   (node "b" (pin "a" "v0.1.0" (sha "1")) [["v1.0.0" (sha "3")]])
   (node "c" (str "{:deps {io.github.o/a {:git/tag \"v0.1.0\" :git/sha \"" (sha "1") "\"}"
                  " io.github.o/b {:git/tag \"v1.0.0\" :git/sha \"" (sha "3") "\"}}}")
         [["v0.0.1" (sha "4")]])
   (node "d" (pin "a" "v0.1.0" (sha "1") :test) [["v2.0.0" (sha "5")]])
   (node "u" (pin "a" "v0.1.0" (sha "1")) [])])

(deftest plan-waits-for-every-pending-upstream
  (let [p (c/plan (graph chain) {})]
    (is (= ["o/b" "o/d" "o/u"] (map :id (:ready p))))
    (is (= [{:id "o/c" :on ["o/b"]}] (:waiting p))
        "c pins a and b, and b is about to retag, so c moves once, after b")
    (let [{:keys [bumps retag? next-tag]} (first (:ready p))]
      (is (= [{:dep "io.github.o/a" :path ["deps"] :tag "v0.1.0" :sha (sha "1")
               :from "o/a" :target {:tag "v0.2.0" :sha (sha "2")}}]
             bumps))
      (is (true? retag?))
      (is (= "v1.0.1" next-tag)))
    (testing "a test-only pin merges without a tag"
      (is (= [false nil] ((juxt :retag? :next-tag) (second (:ready p))))))
    (testing "an untagged library merges without a tag"
      (is (false? (:retag? (nth (:ready p) 2)))))))

(deftest plan-leaves-excluded-repositories-alone
  (let [p (c/plan (graph chain) {:exclude #{"b"}})]
    (is (= ["o/c" "o/d" "o/u"] (map :id (:ready p)))
        "an excluded library never moves, so nothing waits on it")
    (is (= [] (:waiting p)))))

(deftest plan-with-everything-current-is-empty
  (is (= {:ready [] :waiting []}
         (c/plan (graph [(node "a" "{}" [["v0.2.0" (sha "2")]])
                         (node "b" (pin "a" "v0.2.0" (sha "2")) [])])
                 {}))))

;;; --------------------------------------------------------------- checks

(deftest checks-fold-into-one-state
  (let [run (fn [s c] {:status s :conclusion c})]
    (is (= :pending (c/checks-state [(run "completed" "success") (run "in_progress" nil)] 0 1)))
    (is (= :failed (c/checks-state [(run "completed" "success") (run "completed" "failure")] 0 1)))
    (is (= :green (c/checks-state [(run "completed" "success") (run "completed" "skipped")] 0 1)))
    (testing "no checks at all: wait out the grace period, then go"
      (is (= :pending (c/checks-state [] 1000 5000)))
      (is (= :green (c/checks-state [] 5000 5000))))))

;;; ------------------------------------------------------------ fake GitHub

(defn- b64 [s] (.encodeToString (java.util.Base64/getEncoder) (.getBytes s "UTF-8")))

(defn- fake-gh
  "A gh client over routes, a seq of [method regex (fn [path data match])].
  The first match answers; :calls records [method path data]."
  [routes]
  (let [calls (atom [])
        answer (fn [method path data]
                 (swap! calls conj [method path data])
                 (or (some (fn [[m re f]]
                             (when (= m method)
                               (when-let [hit (re-find re path)] (f path data hit))))
                           routes)
                     (throw (ex-info (str "unexpected " method " " path) {:status 404}))))]
    {:calls         calls
     :get-json      (fn [p] (answer :get p nil))
     :get-paginated (fn [p] (answer :get p nil))
     :post-json     (fn [p d] (answer :post p d))
     :patch-json    (fn [p d] (answer :patch p d))
     :put-json      (fn [p d] (answer :put p d))
     :delete        (fn [p] (answer :delete p nil) nil)}))

(defn- writes [gh] (remove #(= :get (first %)) @(:calls gh)))

(def lib {:id "o/b" :default_branch "main" :head (sha "f") :latest {:tag "v1.0.0"}})

(def ready (first (:ready (c/plan (graph chain) {}))))

(def b-deps (pin "a" "v0.1.0" (sha "1")))

(defn- base-routes [& {:keys [prs pr checks age-ms comments mergeable]
                       :or {prs [] checks [] age-ms 0 comments [] mergeable "clean"}}]
  [[:get #"/pulls\?state=open" (fn [& _] prs)]
   [:get #"/pulls/7$" (fn [& _] (merge {:number 7 :head {:sha (sha "e")} :mergeable_state mergeable} pr))]
   [:get #"/git/ref/heads/main" (fn [& _] {:object {:sha (sha "9")}})]
   [:get #"/contents/deps.edn\?ref=" (fn [& _] {:content (b64 b-deps) :sha "blob1"})]
   [:get #"/check-runs" (fn [& _] {:check_runs checks})]
   [:get #"/commits/e+$" (fn [& _] {:commit {:committer {:date (str (java.time.Instant/ofEpochMilli (- 1000000000 age-ms)))}}})]
   [:get #"/issues/7/comments" (fn [& _] comments)]
   [:post #"/git/refs$" (fn [& _] {})]
   [:put #"/contents/deps.edn$" (fn [& _] {:commit {:sha (sha "e")}})]
   [:post #"/pulls$" (fn [& _] {:number 7})]
   [:patch #"/pulls/7$" (fn [& _] {})]
   [:post #"/issues/7/comments" (fn [& _] {})]
   [:put #"/pulls/7/merge$" (fn [& _] {:sha (sha "d") :merged true})]
   [:put #"/pulls/7/update-branch$" (fn [& _] {})]
   [:delete #"/git/refs/heads/cascade$" (fn [& _] {})]])

(def opts {:now-ms 1000000000 :grace-ms 300000 :run-url "https://x/run/1"})

(defn- current-pr [] {:number 7 :body (c/targets-marker (:bumps ready))})

(deftest step-opens-a-pull-request-from-the-branch-head
  (let [gh (fake-gh (base-routes))
        r  (c/step! gh lib ready opts)
        [[_ _ ref] [_ _ put] [_ _ pr]] (writes gh)]
    (is (= {:action :opened :detail "#7"} r))
    (is (= {:ref "refs/heads/cascade" :sha (sha "9")} ref) "cut from the head read now, not the graph's")
    (is (= "cascade" (:branch put)))
    (is (= "blob1" (:sha put)))
    (is (str/includes? (String. (.decode (java.util.Base64/getDecoder) (:content put)) "UTF-8")
                       (str ":git/tag \"v0.2.0\" :git/sha \"" (sha "2") "\"")))
    (is (= "cascade: a v0.2.0" (:title pr) (:message put)))
    (is (= ["cascade" "main"] ((juxt :head :base) pr)))
    (is (str/includes? (:body pr) "tags the merge commit `v1.0.1`"))
    (is (str/includes? (:body pr) (c/targets-marker (:bumps ready))))))

(deftest step-rebuilds-a-stale-pull-request-and-forces-the-branch
  (let [routes (into [[:post #"/git/refs$" (fn [& _] (throw (ex-info "exists" {:status 422})))]
                      [:patch #"/git/refs/heads/cascade$" (fn [& _] {})]]
                     (base-routes :prs [{:number 7 :body "<!-- cascade-targets: o/a@old -->"}]))
        gh (fake-gh routes)
        r  (c/step! gh lib ready opts)]
    (is (= :refreshed (:action r)))
    (is (some #(= [:patch "repos/o/b/git/refs/heads/cascade" {:sha (sha "9") :force true}] %) (writes gh)))
    (is (some #(and (= :patch (first %)) (= "repos/o/b/pulls/7" (second %))) (writes gh)))
    (is (not-any? #(= "repos/o/b/pulls" (second %)) (writes gh)) "no second pull request")))

(deftest step-skips-when-no-pin-matches
  (let [gh (fake-gh (into [[:get #"/contents/deps.edn" (fn [& _] {:content (b64 "{:deps {}}") :sha "b"})]]
                          (base-routes)))]
    (is (= :skipped (:action (c/step! gh lib ready opts))))
    (is (= [] (writes gh)))))

(deftest step-waits-while-checks-run
  (let [gh (fake-gh (base-routes :prs [(current-pr)]
                                 :checks [{:status "queued"}]))]
    (is (= :waiting (:action (c/step! gh lib ready opts))))
    (is (= [] (writes gh)))))

(deftest step-merges-and-tags-a-green-pull-request
  (let [gh (fake-gh (base-routes :prs [(current-pr)]
                                 :checks [{:status "completed" :conclusion "success"}]))
        r  (c/step! gh lib ready opts)]
    (is (= {:action :tagged :detail "#7 merged, tagged v1.0.1"} r))
    (is (= [[:put "repos/o/b/pulls/7/merge" {:merge_method "squash" :sha (sha "e")
                                             :commit_title "cascade: a v0.2.0 (#7)"}]
            [:delete "repos/o/b/git/refs/heads/cascade" nil]
            [:post "repos/o/b/git/refs" {:ref "refs/tags/v1.0.1" :sha (sha "d")}]]
           (writes gh)))))

(deftest step-merges-without-a-tag-when-no-runtime-pin-moved
  (let [gh (fake-gh (base-routes :prs [(current-pr)] :age-ms 600000))
        r  (c/step! gh lib (assoc ready :retag? false :next-tag nil) opts)]
    (is (= :merged (:action r)) "no check runs past the grace period counts as green")
    (is (not-any? #(str/includes? (str (nth % 2)) "refs/tags") (writes gh)))))

(deftest step-comments-once-on-failed-checks
  (let [checks [{:status "completed" :conclusion "failure"}]
        gh1 (fake-gh (base-routes :prs [(current-pr)] :checks checks))
        gh2 (fake-gh (base-routes :prs [(current-pr)] :checks checks
                                  :comments [{:body (str "x <!-- cascade-failed: " (sha "e") " -->")}]))]
    (is (= :failed (:action (c/step! gh1 lib ready opts))))
    (is (= 1 (count (writes gh1))))
    (is (= :failed (:action (c/step! gh2 lib ready opts))))
    (is (= [] (writes gh2)) "already said, not said again")))

(deftest step-brings-a-behind-branch-up-to-date-before-merging
  (let [gh (fake-gh (base-routes :prs [(current-pr)] :mergeable "behind"
                                 :checks [{:status "completed" :conclusion "success"}]))]
    (is (= :updated (:action (c/step! gh lib ready opts))))
    (is (= [[:put "repos/o/b/pulls/7/update-branch" {:expected_head_sha (sha "e")}]] (writes gh)))))

;; A tag that fails after the merge would never be retried by a later round,
;; since the pins are current by then, so it retries now and then says so.
(deftest step-retries-a-tag-and-then-names-the-commit-to-tag-by-hand
  (let [tries (atom 0)
        flaky (fn [n] (fn [& _] (if (< (swap! tries inc) n) (throw (ex-info "500" {:status 500})) {})))
        gh    (fn [n] (fake-gh (into [[:post #"/git/refs$" (flaky n)]]
                                     (base-routes :prs [(current-pr)]
                                                  :checks [{:status "completed" :conclusion "success"}]))))]
    (is (= :tagged (:action (c/step! (gh 2) lib ready opts))))
    (reset! tries 0)
    (let [e (try (c/step! (gh 9) lib ready opts) nil (catch Exception e e))]
      (is (= 3 @tries))
      (is (str/includes? (ex-message e) (str "merged as " (sha "d") " but tagging v1.0.1 failed"))))))

;;; ------------------------------------------------------------------ run

(deftest run-goes-round-until-nothing-moves
  (let [rounds (atom 0)
        ;; Round 1 sees chain; round 2 sees b already moved and tagged, so
        ;; only c is left, and it has an open green PR.
        g1 (graph chain)
        g2 (graph [(node "a" "{}" [["v0.2.0" (sha "2")]])
                   (node "b" (pin "a" "v0.2.0" (sha "2")) [["v1.0.1" (sha "6")] ["v1.0.0" (sha "3")]])
                   (node "c" (str "{:deps {io.github.o/b {:git/tag \"v1.0.0\" :git/sha \"" (sha "3") "\"}}}")
                         [["v0.0.1" (sha "4")]])])
        step (atom [])
        slept (atom [])]
    (with-redefs [c/step! (fn [_ lib r _] (swap! step conj [@rounds (:id lib) (:id r)])
                            {:action (if (= 1 @rounds) :tagged :failed)})]
      (let [res (c/run! {:gh {} :collect (fn [] (swap! rounds inc) (if (= 1 @rounds) g1 g2))
                         :now-ms (constantly 0) :deadline-ms 1 :sleep #(swap! slept conj %)})]
        (is (= [[1 "o/b" "o/b"] [1 "o/d" "o/d"] [1 "o/u" "o/u"] [2 "o/c" "o/c"]] @step))
        (is (= [60000] @slept) "one pause between the rounds, none after the last")
        (is (= [:tagged :tagged :tagged :failed] (map :action (:log res))))
        (is (str/includes? (c/summary res false) "- o/c: failed"))))))

(deftest run-stops-at-the-deadline
  (with-redefs [c/step! (fn [& _] {:action :waiting})]
    (let [n (atom 0)
          res (c/run! {:gh {} :collect (fn [] (swap! n inc) (graph chain))
                       :now-ms (constantly 10) :deadline-ms 5 :sleep (fn [_])})]
      (is (= 1 @n))
      (is (= 3 (count (:log res)))))))

(deftest a-dry-run-plans-and-touches-nothing
  (with-redefs [c/step! (fn [& _] (throw (ex-info "must not step" {})))]
    (let [res (c/run! {:gh {} :collect (fn [] (graph chain)) :dry-run true
                       :now-ms (constantly 0) :deadline-ms 1 :sleep (fn [_])})
          md  (c/summary res true)]
      (is (= [] (:log res)))
      (is (str/includes? md "## cascade (dry run)"))
      (is (str/includes? md "| o/b | a v0.2.0 | tag v1.0.1 |"))
      (is (str/includes? md "| o/d | a v0.2.0 | merge only |"))
      (is (str/includes? md "- o/c waits for o/b")))))

(deftest a-step-that-throws-is-logged-and-the-rest-go-on
  (with-redefs [c/step! (fn [_ lib _ _] (if (= "o/b" (:id lib))
                                          (throw (ex-info "GitHub API 500" {}))
                                          {:action :failed}))]
    (let [res (c/run! {:gh {} :collect (fn [] (graph chain))
                       :now-ms (constantly 0) :deadline-ms 1 :sleep (fn [_])})]
      (is (= [:error :failed :failed] (map :action (:log res))))
      (is (= "GitHub API 500" (:detail (first (:log res))))))))

(deftest pr-text-names-every-move
  (is (= "cascade: a v0.2.0, time 2222222"
         (c/title [{:from "o/a" :target {:tag "v0.2.0"}} {:from "o/time" :target {:sha "2222222abc"}}])))
  (is (json/generate-string (c/body ready "u"))))
