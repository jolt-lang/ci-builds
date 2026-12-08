(ns fleet.cascade
  "Roll a library's new tag through everything downstream of it.

  Each round reads the dependency graph (fleet.deps) and finds the libraries
  whose deps.edn pins another library of the organization behind that
  library's latest tag. Such a library is pending. A pending library is ready
  once nothing upstream of it is pending, so a library that pins two moving
  libraries waits for the later one and is bumped and tagged once, not twice.

  For a ready library the cascade keeps one pull request on a branch named
  `cascade`: it moves the behind pins to the latest tags, waits for the pull
  request's checks, squash-merges it and, when a pin under the top-level :deps
  moved, tags the merge commit with the next patch version. That tag makes the
  next libraries down pending, and the next round picks them up. A failing pull
  request stays open with a comment and holds back everything downstream of it
  until someone fixes it on the branch, or closes it.

  The pure parts (rewrite-deps, plan, checks-state, next-tag) take data; the
  effectful step! and run! take a gh client map (fleet.github) so tests stub
  the network."
  (:refer-clojure :exclude [run!])
  (:require [clojure.string :as str]
            [fleet.deps :as deps]))

(def branch "The branch every cascade pull request is opened from." "cascade")

(defn- warn [& msg] (binding [*out* *err*] (println (str "cascade: " (str/join " " msg)))))

;;; ------------------------------------------------------------- versions

(defn next-tag
  "The next patch version after tag, keeping a leading v: v0.2.2 -> v0.2.3.
  nil when tag is not a semver release."
  [tag]
  (when-let [[a b c] (deps/semver tag)]
    (str (when (str/starts-with? tag "v") "v") a "." b "." (inc c))))

;;; ------------------------------------------------------ deps.edn editing

(def ^:private ws? #{\space \tab \newline \return \formfeed \,})

(def ^:private delim? #{\( \) \[ \] \{ \} \" \; \@ \^ \` \~ \\})

(defn- skip-comment [^String s i]
  (if-let [j (str/index-of s "\n" i)] (inc j) (count s)))

(defn- skip-string
  "Index just past the string literal whose opening quote is at i."
  [^String s i]
  (loop [j (inc i)]
    (cond (>= j (count s))      j
          (= \\ (nth s j))      (recur (+ j 2))
          (= \" (nth s j))      (inc j)
          :else                 (recur (inc j)))))

(defn- skip-blank
  "The index of the next character at or after i that is not whitespace, a
  comma or part of a ; comment."
  [^String s i]
  (loop [i i]
    (cond (>= i (count s))     i
          (ws? (nth s i))      (recur (inc i))
          (= \; (nth s i))     (recur (skip-comment s i))
          :else                i)))

(defn- tokens
  "Every bare token (symbol, keyword, number) of s outside strings, comments
  and character literals, as [text start end]."
  [^String s]
  (let [n (count s)]
    (loop [i 0 acc []]
      (if (>= i n)
        acc
        (let [c (nth s i)]
          (cond
            (= \" c) (recur (skip-string s i) acc)
            (= \; c) (recur (skip-comment s i) acc)
            (= \\ c) (recur (+ i 2) acc)
            (or (ws? c) (delim? c)) (recur (inc i) acc)
            :else (let [j (loop [j i] (if (and (< j n) (not (ws? (nth s j))) (not (delim? (nth s j))))
                                        (recur (inc j))
                                        j))]
                    (recur j (conj acc [(subs s i j) i j])))))))))

(defn- form-end
  "Index just past the balanced form whose opening bracket is at i, or nil
  when it never closes."
  [^String s i]
  (let [n (count s)]
    (loop [j i depth 0]
      (if (>= j n)
        nil
        (let [c (nth s j)]
          (cond
            (= \" c)       (recur (skip-string s j) depth)
            (= \; c)       (recur (skip-comment s j) depth)
            (= \\ c)       (recur (+ j 2) depth)
            (#{\( \[ \{} c) (recur (inc j) (inc depth))
            (#{\) \] \}} c) (if (= 1 depth) (inc j) (recur (inc j) (dec depth)))
            :else          (recur (inc j) depth)))))))

(defn- coord-maps
  "[start end] of every map literal that directly follows the symbol dep in
  deps.edn text s."
  [s dep]
  (keep (fn [[tok _ end]]
          (when (= tok dep)
            (let [i (skip-blank s end)]
              (when (and (< i (count s)) (= \{ (nth s i)))
                (when-let [j (form-end s i)] [i j])))))
        (tokens s)))

(defn- set-value
  "Replace the string value of key k (e.g. \":git/sha\") in map text m."
  [m k v]
  (str/replace m (re-pattern (str "(" k "\\s+)\"[^\"]*\""))
               (fn [[_ lead]] (str lead "\"" v "\""))))

(defn- rewrite-coord
  "The coordinate map text m moved to target {:tag :sha}. Its :git/sha always
  moves; its :git/tag moves when it has one, and is never added, so a pin
  written by sha alone stays that way."
  [m {:keys [tag sha]}]
  (let [form (deps/read-deps m)]
    (cond-> (set-value m ":git/sha" sha)
      (and tag (contains? form :git/tag)) (set-value ":git/tag" tag))))

(defn rewrite-deps
  "deps.edn text with each bump applied, everything else (layout, comments)
  left as it was. A bump is {:dep \"sym\" :tag old-tag :sha old-sha :target
  {:tag :sha}}: every coordinate of dep whose :git/tag and :git/sha read as
  old-tag and old-sha moves to the target. A coordinate that does not match,
  such as one already past the latest tag, is left alone."
  [text bumps]
  (reduce
   (fn [text {:keys [dep tag sha target]}]
     (reduce (fn [text [i j]]
               (let [m    (subs text i j)
                     form (deps/read-deps m)]
                 (if (and (map? form) (= tag (:git/tag form)) (= sha (:git/sha form)))
                   (str (subs text 0 i) (rewrite-coord m target) (subs text j))
                   text)))
             text
             ;; Right to left, so a rewrite never shifts a span still to come.
             (reverse (coord-maps text dep))))
   text
   bumps))

;;; ----------------------------------------------------------------- plan

(defn- libs-by-id [g] (into {} (map (juxt :id identity)) (:libraries g)))

(defn behind-pins
  "Every pin of library id that is behind, as {:from dep-id :dep sym :path
  :tag :sha :target {:tag :sha}}, the target being the dependency's latest
  release (or its head, for an untagged one)."
  [g id]
  (let [libs (libs-by-id g)]
    (vec (for [e (:edges g)
               :when (= id (:to e))
               p (:pins e)
               :when (= "behind" (:state p))]
           (-> (select-keys p [:dep :path :tag :sha])
               (assoc :from (:from e)
                      :target (select-keys (:latest (libs (:from e))) [:tag :sha])))))))

(defn plan
  "What the cascade would do with graph g now. opts: :exclude, a set of
  repository names never changed. {:ready [{:id :bumps :retag? :next-tag}]
  :waiting [{:id :on [ids]}]}, both sorted by id. Only behind pins count: a
  :git/ref or otherwise unknown pin never moves. A library with an unreadable
  deps.edn is left alone, and one in a dependency cycle always waits."
  [g {:keys [exclude] :or {exclude #{}}}]
  (let [libs    (libs-by-id g)
        bumps   (into {}
                      (keep (fn [{:keys [id name unreadable]}]
                              (when-not (or unreadable (contains? exclude name))
                                (when-let [b (seq (behind-pins g id))] [id (vec b)]))))
                      (:libraries g))
        pending (set (keys bumps))]
    (reduce (fn [acc id]
              (let [on (vec (sort (filter pending (deps/upstream g id))))]
                (if (seq on)
                  (update acc :waiting conj {:id id :on on})
                  (let [tag    (get-in libs [id :latest :tag])
                        retag? (boolean (and (next-tag tag)
                                             (some #(= ["deps"] (:path %)) (bumps id))))]
                    (update acc :ready conj {:id       id
                                             :bumps    (bumps id)
                                             :retag?   retag?
                                             :next-tag (when retag? (next-tag tag))})))))
            {:ready [] :waiting []}
            (sort pending))))

;;; ----------------------------------------------------------------- text

(defn- short-name [id] (last (str/split id #"/")))

(defn- target-label [{:keys [tag sha]}] (or tag (subs sha 0 (min 7 (count sha)))))

(defn targets-marker
  "A hidden line naming every dependency and the commit it moves to. A pull
  request whose body carries a different marker is stale: an upstream moved
  again since it was opened."
  [bumps]
  (str "<!-- cascade-targets: "
       (str/join " " (sort (distinct (map #(str (:from %) "@" (get-in % [:target :sha])) bumps))))
       " -->"))

(defn title
  "cascade: http-client v0.1.14, time v0.0.21"
  [bumps]
  (str "cascade: "
       (str/join ", " (sort (distinct (map #(str (short-name (:from %)) " " (target-label (:target %)))
                                           bumps))))))

(defn body [{:keys [bumps retag? next-tag]} run-url]
  (str/join
   "\n"
   (concat
    ["Moves the pins below to their dependency's latest release."
     ""
     "| dependency | where | from | to |"
     "|---|---|---|---|"]
    (for [{:keys [dep path tag sha target]} bumps]
      (str "| `" dep "` | " (str/join " " path) " | " (or tag (subs (str sha) 0 (min 7 (count (str sha)))))
           " | " (target-label target) " |"))
    [""
     (if retag?
       (str "Once its checks pass, the cascade squash-merges this and tags the merge commit `" next-tag
            "`, which moves everything downstream of this library next.")
       "Once its checks pass, the cascade squash-merges this. No runtime dependency moved, so no tag follows.")
     ""
     "If the checks fail, push a fix to this branch: the cascade merges it once they pass. Close the pull request to skip this release; the cascade opens a new one when the dependency moves again."
     ""
     (str "Opened by the [cascade](" run-url ") in ci-builds.")
     (targets-marker bumps)])))

;;; --------------------------------------------------------------- checks

(def ^:private bad-conclusions
  #{"failure" "cancelled" "timed_out" "action_required" "startup_failure" "stale"})

(defn checks-state
  "Fold a commit's check runs into :pending, :failed or :green. With no runs
  at all, the commit counts as :green once it is grace-ms old (a repository
  without CI has nothing to wait for) and :pending before that."
  [runs age-ms grace-ms]
  (cond
    (some #(not= "completed" (:status %)) runs)        :pending
    (some #(bad-conclusions (:conclusion %)) runs)     :failed
    (seq runs)                                         :green
    (and age-ms (>= age-ms grace-ms))                  :green
    :else                                              :pending))

;;; ----------------------------------------------------------- GitHub I/O

(defn- b64-decode [s]
  (String. (.decode (java.util.Base64/getMimeDecoder) (str s)) "UTF-8"))

(defn- b64-encode [^String s]
  (.encodeToString (java.util.Base64/getEncoder) (.getBytes s "UTF-8")))

(defn- read-deps-edn
  "{:text :blob} of id's deps.edn at ref."
  [gh id ref]
  (let [r ((:get-json gh) (str "repos/" id "/contents/deps.edn?ref=" ref))]
    {:text (b64-decode (:content r)) :blob (:sha r)}))

(defn- open-pr
  "The open pull request from the cascade branch of id, or nil."
  [gh id]
  (first ((:get-json gh) (str "repos/" id "/pulls?state=open&head=" (first (str/split id #"/")) ":" branch))))

(defn- point-branch!
  "Create the cascade branch at sha, or force it there when it exists."
  [gh id sha]
  (try ((:post-json gh) (str "repos/" id "/git/refs") {:ref (str "refs/heads/" branch) :sha sha})
       (catch Exception e
         (if (= 422 (:status (ex-data e)))
           ((:patch-json gh) (str "repos/" id "/git/refs/heads/" branch) {:sha sha :force true})
           (throw e)))))

(defn- commit-age-ms [gh id sha now-ms]
  (let [c ((:get-json gh) (str "repos/" id "/commits/" sha))
        t (get-in c [:commit :committer :date])]
    (when t (- now-ms (.toEpochMilli (java.time.Instant/parse t))))))

(defn- check-runs [gh id sha]
  (:check_runs ((:get-json gh) (str "repos/" id "/commits/" sha "/check-runs?per_page=100"))))

(defn- comment-once!
  "Comment on pull request n unless a comment already carries marker."
  [gh id n marker text]
  (let [path     (str "repos/" id "/issues/" n "/comments")
        comments ((:get-paginated gh) path)]
    (when-not (some #(str/includes? (str (:body %)) marker) comments)
      ((:post-json gh) path {:body (str text "\n\n" marker)}))))

(defn- open-or-refresh!
  "Build the cascade branch from the default branch head with the bumps
  applied, and open (or retitle) the pull request."
  [gh lib {:keys [bumps] :as ready} pr run-url]
  (let [id   (:id lib)
        ;; The branch head as of now, not as of the graph: the graph can lag a
        ;; merge by a little, and a branch cut from before it would undo it.
        head (get-in ((:get-json gh) (str "repos/" id "/git/ref/heads/" (:default_branch lib)))
                     [:object :sha])
        {:keys [text blob]} (read-deps-edn gh id head)
        new  (rewrite-deps text bumps)]
    (if (= new text)
      {:action :skipped
       :detail "no pin in deps.edn matches the graph: already moved, or written in a form the cascade cannot edit"}
      (let [msg (title bumps)]
        (point-branch! gh id head)
        ((:put-json gh) (str "repos/" id "/contents/deps.edn")
         {:message msg :content (b64-encode new) :sha blob :branch branch})
        (if pr
          (do ((:patch-json gh) (str "repos/" id "/pulls/" (:number pr))
               {:title msg :body (body ready run-url)})
              {:action :refreshed :detail (str "#" (:number pr) " rebuilt for moved upstreams")})
          (let [p ((:post-json gh) (str "repos/" id "/pulls")
                   {:title msg :head branch :base (:default_branch lib) :body (body ready run-url)})]
            {:action :opened :detail (str "#" (:number p))}))))))

(defn- merge-and-tag!
  [gh id pr {:keys [retag? next-tag bumps]}]
  (let [n (:number pr)
        r ((:put-json gh) (str "repos/" id "/pulls/" n "/merge")
           {:merge_method "squash" :sha (get-in pr [:head :sha])
            :commit_title (str (title bumps) " (#" n ")")})
        sha (:sha r)]
    (try ((:delete gh) (str "repos/" id "/git/refs/heads/" branch))
         (catch Exception e (warn id "could not delete the branch:" (ex-message e))))
    (if retag?
      ;; Once merged the library's pins are current, so no later round would
      ;; come back for a tag that failed here: retry a passing hiccup now.
      (let [tag! #((:post-json gh) (str "repos/" id "/git/refs") {:ref (str "refs/tags/" next-tag) :sha sha})]
        (loop [n-try 1]
          (when-let [e (try (tag!) nil (catch Exception e e))]
            (if (and (< n-try 3) (not= 422 (:status (ex-data e))))
              (recur (inc n-try))
              (throw (ex-info (str "#" n " merged as " sha " but tagging " next-tag " failed: " (ex-message e)
                                   ". Tag it by hand, or nothing downstream moves.")
                              {:status (:status (ex-data e))})))))
        {:action :tagged :detail (str "#" n " merged, tagged " next-tag)})
      {:action :merged :detail (str "#" n " merged, no runtime pin moved so no tag")})))

(defn step!
  "Move ready library lib one step along: open or refresh its pull request,
  wait on its checks, bring it up to date, or merge and tag it. Returns
  {:action kw :detail str}. opts: :now-ms, :grace-ms, :run-url."
  [gh lib ready {:keys [now-ms grace-ms run-url]}]
  (let [id (:id lib)
        pr (open-pr gh id)]
    (if (or (nil? pr) (not (str/includes? (str (:body pr)) (targets-marker (:bumps ready)))))
      (open-or-refresh! gh lib ready pr run-url)
      (let [pr  ((:get-json gh) (str "repos/" id "/pulls/" (:number pr)))
            sha (get-in pr [:head :sha])
            st  (checks-state (check-runs gh id sha) (commit-age-ms gh id sha now-ms) grace-ms)
            n   (str "#" (:number pr))]
        (case st
          :pending {:action :waiting :detail (str n " checks running")}
          :failed  (do (comment-once! gh id (:number pr) (str "<!-- cascade-failed: " sha " -->")
                                      (str "Checks failed on " (subs sha 0 7) ". The cascade holds this library, and everything "
                                           "downstream of it, until they pass. Push a fix to `" branch "`."))
                       {:action :failed :detail (str n " checks failed")})
          :green
          (case (:mergeable_state pr)
            "behind" (do ((:put-json gh) (str "repos/" id "/pulls/" (:number pr) "/update-branch")
                          {:expected_head_sha sha})
                         {:action :updated :detail (str n " brought up to date with its base")})
            "dirty"  (do (comment-once! gh id (:number pr) (str "<!-- cascade-conflict: " sha " -->")
                                        (str "This conflicts with its base. Resolve it on `" branch "`, or close it "
                                             "and the cascade opens a fresh one."))
                         {:action :conflict :detail (str n " conflicts with its base")})
            "blocked" {:action :blocked :detail (str n " is blocked by branch protection")}
            ("unknown" nil) {:action :waiting :detail (str n " mergeability not computed yet")}
            (merge-and-tag! gh id pr ready)))))))

;;; ------------------------------------------------------------------ run

(def ^:private moving #{:opened :refreshed :updated :waiting :merged :tagged})

(defn- report-line [round {:keys [id action detail]}]
  (str "round " round ": " id " " (name action) (when detail (str ": " detail))))

(defn run!
  "Rounds of collect, plan and step! until nothing moves or the deadline
  passes. opts:
    :gh        client map (fleet.github)
    :collect   fn of no args returning a fresh graph
    :exclude   set of repository names never changed
    :dry-run   plan once and change nothing
    :now-ms    fn returning epoch millis
    :sleep     fn of millis
    :deadline-ms epoch millis after which no new round starts
    :poll-ms   pause between rounds (default 60000)
    :grace-ms  how long a commit with no check runs waits (default 300000)
    :run-url   linked from each pull request
  Returns {:plan last-plan :log [{:round :id :action :detail}]}."
  [{:keys [gh collect exclude dry-run now-ms sleep deadline-ms poll-ms grace-ms run-url]
    :or   {poll-ms 60000 grace-ms 300000 exclude #{}}}]
  (loop [round 1 log []]
    (let [g (collect)
          p (plan g {:exclude exclude})]
      (println (str "round " round ": " (count (:ready p)) " ready, " (count (:waiting p)) " waiting"))
      (if dry-run
        {:plan p :log log}
        (let [libs    (libs-by-id g)
              results (mapv (fn [r]
                              (merge {:round round :id (:id r)}
                                     (try (step! gh (libs (:id r)) r
                                                 {:now-ms (now-ms) :grace-ms grace-ms :run-url run-url})
                                          (catch Exception e
                                            {:action :error :detail (ex-message e)}))))
                            (:ready p))
              log     (into log results)]
          (doseq [r results] (println (report-line round r)))
          (if (and (some (comp moving :action) results) (< (now-ms) deadline-ms))
            (do (sleep poll-ms) (recur (inc round) log))
            {:plan p :log log}))))))

(defn- last-by-id
  "The last log entry of each library, sorted by id."
  [log]
  (vals (reduce (fn [m r] (assoc m (:id r) r)) (sorted-map) log)))

(def needs-a-person
  "Last actions that only a person can clear: an error (a refused API call, a
  missing permission) or a deps.edn the cascade could not rewrite. A pull
  request with failing checks is not one of them: it says so on the pull
  request, and failing the run for it would repeat every tick until fixed."
  #{:error :skipped})

(defn problems
  "The libraries whose last action in run!'s log is in needs-a-person."
  [{:keys [log]}]
  (vec (filter (comp needs-a-person :action) (last-by-id log))))

(defn summary
  "Markdown for the job summary from run!'s result."
  [{:keys [plan log]} dry-run]
  (let [last-by-id (last-by-id log)]
    (str/join
     "\n"
     (concat
      [(str "## cascade" (when dry-run " (dry run)")) ""]
      (if (seq (:ready plan))
        (concat ["Ready now:" ""
                 "| library | moves | then |" "|---|---|---|"]
                (for [{:keys [id bumps retag? next-tag]} (:ready plan)]
                  (str "| " id " | " (str/join ", " (distinct (map #(str (short-name (:from %)) " " (target-label (:target %))) bumps)))
                       " | " (if retag? (str "tag " next-tag) "merge only") " |")))
        ["Nothing is ready to move."])
      (when (seq (:waiting plan))
        (concat ["" "Waiting on an upstream:" ""]
                (for [{:keys [id on]} (:waiting plan)] (str "- " id " waits for " (str/join ", " on)))))
      (when (seq log)
        (concat ["" "Last action per library:" ""]
                (for [{:keys [id action detail]} last-by-id]
                  (str "- " id ": " (name action) (when detail (str ", " detail))))))
      [""]))))
