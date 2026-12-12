;; SPDX-FileCopyrightText: The aro Authors
;; SPDX-License-Identifier: 0BSD

(ns aro.main-test
  (:require [aro.git :as git]
            [aro.main :as main]
            [aro.support :as s :refer [path]]
            [babashka.fs :as fs]
            [briko.cli :as cli]
            [briko.http.fake :as http-fake]
            [briko.inventory :as inventory]
            [briko.json :as json]
            [briko.process :as process]
            [briko.process.fake :as fake]
            [briko.terminal.fake :as terminal-fake]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- forge
  "A briko.http fake transport answering a GET of each URL of `pages`,
  {url body}, with the JSON of its body, or with the body itself when it
  is an answer map such as {:status 404}, and of any other URL with an
  empty list."
  [pages]
  (http-fake/transport
   [[(constantly true)
     (fn [{:keys [url]}]
       (let [body (get pages url [])]
         (if (map? body) body {:status 200 :body (json/write-string body)})))]]))

(deftest unknown-options-are-refused
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--dryrun" (main/parse ["prune" "--dryrun" "github.com:metio/aro"])))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--verbose" (main/parse ["--verbose" "fetch"]))))

(deftest cloning-stops-at-the-maximum
  (let [upstreams (mapv #(s/upstream! % {"README" "hello\n"}) ["a" "b" "c"])
        repositories (mapv (fn [name upstream] {:id name :url (:url upstream) :dir (path "clones" name) :layout :plain :branch "main"})
                           ["a" "b" "c"] upstreams)
        cloned #(set (filter (fn [name] (fs/exists? (path "clones" name ".git"))) ["a" "b" "c"]))]
    (is (main/clone-all! (s/io) {} repositories 2 nil))
    (is (= #{"a" "b"} (cloned)))
    (is (main/clone-all! (s/io) {} repositories 2 nil))
    (is (= #{"a" "b" "c"} (cloned)))))

(deftest cloning-waits-the-delay-between-two-clones
  (let [repositories (mapv (fn [name] {:id name :url (:url (s/upstream! name {"README" "hello\n"})) :dir (path "clones" name) :layout :plain :branch "main"})
                           ["a" "b" "c"])
        sleeps (atom [])]
    (is (main/clone-all! (s/io) {} repositories nil 30 :sleep! #(swap! sleeps conj %)))
    (is (= [30 30] @sleeps))))

(defn- recorder!
  "An executable that appends its arguments to `file`, separated by tabs,
  one line per run, and exits with 1 when its first argument is `fail`."
  [file]
  (let [program (path "record")]
    (spit program (str "#!/bin/sh\n"
                       "for a in \"$@\"; do printf '%s\\t' \"$a\" >> '" file "'; done\n"
                       "printf '\\n' >> '" file "'\n"
                       "[ \"$1\" != fail ]\n"))
    (.setExecutable (fs/file program) true)
    program))

(defn- recorded
  "The runs `recorder!` wrote to `file`, each a vector of its arguments."
  [file]
  (if (fs/exists? file)
    (mapv #(vec (str/split % #"\t")) (str/split-lines (slurp file)))
    []))

(defn- missing-repositories
  "Repositories named `names`, each with an upstream of its own and a
  directory below clones that does not exist yet."
  [names]
  (mapv (fn [name] {:id name :url (:url (s/upstream! name {"README" "hello\n"})) :dir (path "clones" name) :layout :plain :branch "main"})
        names))

(deftest the-cloned-hook-gets-the-path-and-the-repo-of-each-clone
  (let [record (recorder! (path "runs"))
        repositories (missing-repositories ["github.com:a/x" "github.com:a/y"])
        config {:hooks {:cloned [record "{repo}" "--dir={path}" "{unknown}"]}}]
    (binding [*out* (java.io.StringWriter.)]
      (is (true? (main/clone-all! (s/io) config repositories nil nil))))
    (is (= [["github.com:a/x" (str "--dir=" (path "clones" "github.com:a/x")) "{unknown}"]
            ["github.com:a/y" (str "--dir=" (path "clones" "github.com:a/y")) "{unknown}"]]
           (recorded (path "runs"))))))

(deftest the-cloned-hook-runs-only-for-clones-this-run-made
  (let [record (recorder! (path "runs"))
        [old new :as repositories] (missing-repositories ["old" "new"])
        config {:hooks {:cloned [record "{repo}"]}}]
    (git/clone! (s/io) old)
    (binding [*out* (java.io.StringWriter.)]
      (is (true? (main/clone-all! (s/io) config repositories nil nil)))
      (is (= [["new"]] (recorded (path "runs"))) "the existing clone gets no run")
      (is (true? (main/clone-all! (s/io) config repositories nil nil)))
      (is (true? (main/update-all! (s/io) config repositories 2))))
    (is (= [["new"]] (recorded (path "runs"))) "neither a second clone nor an update runs it")
    (is (fs/exists? (path "clones" (:id new) ".git")))))

(deftest the-cloned-hook-is-not-run-through-a-shell
  (let [record (recorder! (path "runs"))
        repositories (missing-repositories ["a"])
        config {:hooks {:cloned [record "{repo}" (str "$(touch " (path "boom") ")") "; touch boom" "*"]}}]
    (binding [*out* (java.io.StringWriter.)]
      (is (true? (main/clone-all! (s/io) config repositories nil nil))))
    (is (= [["a" (str "$(touch " (path "boom") ")") "; touch boom" "*"]] (recorded (path "runs"))))
    (is (not (fs/exists? (path "boom"))))))

(deftest the-cloned-hook-runs-through-the-runner-of-io
  ;; git runs for real behind the fake, which answers only the hook
  (let [runner (fake/runner [[(fn [argv] (= "ready" (first argv))) {:exit 0 :out "made ready\n"}]]
                            {:unmatched (fn [argv opts] (select-keys (process/run argv (select-keys opts [:dir :env :extra-env :in :timeout-ms])) [:exit :out :err]))})
        repositories (missing-repositories ["a"])
        config {:hooks {:cloned ["ready" "{path}"]}}
        out (java.io.StringWriter.)]
    (binding [*out* out]
      (is (true? (main/clone-all! (s/io {:runner runner}) config repositories nil nil))))
    (let [hook (last (fake/calls runner))]
      (is (= ["ready" (path "clones" "a")] (:argv hook)))
      (is (= {:timeout-ms :none :in nil :err :inherit} (select-keys (:opts hook) [:timeout-ms :in :err]))))
    (is (str/ends-with? (str out) "made ready\n") "the hook's stdout is printed")))

(deftest a-failing-cloned-hook-fails-that-clone-and-the-others-are-made
  (let [record (recorder! (path "runs"))
        repositories (missing-repositories ["fail" "b" "c"])
        config {:hooks {:cloned [record "{repo}"]}}
        err (java.io.StringWriter.)]
    (binding [*out* (java.io.StringWriter.) *err* err]
      (is (false? (main/clone-all! (s/io) config repositories nil nil))))
    (is (= [["fail"] ["b"] ["c"]] (recorded (path "runs"))))
    (is (every? #(fs/exists? (path "clones" % ".git")) ["fail" "b" "c"]))
    (is (= "[ERROR] fail: the cloned hook exited with 1\n" (str err)))))

(deftest a-cloned-hook-that-cannot-start-fails-every-clone
  (let [repositories (missing-repositories ["a" "b"])
        config {:hooks {:cloned [(path "no-such-hook") "{path}"]}}
        err (java.io.StringWriter.)]
    (binding [*out* (java.io.StringWriter.) *err* err]
      (is (false? (main/clone-all! (s/io) config repositories nil nil))))
    (is (every? #(fs/exists? (path "clones" % ".git")) ["a" "b"]))
    (is (= [(str "[ERROR] a: the cloned hook cannot run: " (path "no-such-hook") " cannot be started")
            (str "[ERROR] b: the cloned hook cannot run: " (path "no-such-hook") " cannot be started")]
           (str/split-lines (str err))))))

(deftest a-failing-cloned-hook-makes-aro-clone-exit-non-zero
  (let [upstream (s/upstream! "x" {"README" "hello\n"})]
    ;; aro clones example.org:a/x, which git's own config sends to the upstream
    (s/git (path) "config" "--file" (path "gitconfig") (str "url." (:url upstream) ".insteadOf") "example.org:a/x")
    (spit (path "config.edn")
          (pr-str {:git-root (path "git") :inventory (path "inventory.edn") :manifest (path "generated")
                   :airmux-dir (path "airmux") :sesh-file (path "sesh.toml") :ttt-dir (path "ttt")
                   :add [{:id "example.org:a/x"}]
                   :repositories {"example.org:a/x" {:dir (path "clones" "x")}}
                   :hooks {:cloned ["false"]}}))
    (binding [*out* (java.io.StringWriter.) *err* (java.io.StringWriter.)]
      (is (= 1 (main/run ["--config" (path "config.edn") "clone"] (s/io)))))
    (is (fs/exists? (path "clones" "x" ".git")))))

(deftest a-failing-source-keeps-its-previous-records
  (let [config {:inventory (path "inventory.edn")
                :hooks {:fetched ["sh" "-c" (str "echo {inventory} >> " (path "hook"))]}
                :sources [{:id "a" :github {:org "a"}} {:id "b" :github {:org "b"}}]}
        old {:host "github.com" :path "b/old" :name "old" :namespace "b" :default-branch "main" :archived false :fork false :topics []}]
    (inventory/write! (:inventory config) {:header "" :sources {"b" [old]}})
    (is (false? (main/fetch! (s/io {:transport (forge {"https://api.github.com/orgs/a/repos?type=all&per_page=100&page=1"
                                                       [{:name "x" :full_name "a/x" :default_branch "main" :topics []}]
                                                       "https://api.github.com/orgs/b/repos?type=all&per_page=100&page=1"
                                                       {:status 404}})})
                             config [])))
    (is (= {"a" ["a/x"] "b" ["b/old"]} (update-vals (:sources (inventory/read-file (:inventory config))) #(map :path %))))
    (is (= (str (path "inventory.edn") "\n") (slurp (path "hook"))))))

(deftest unknown-sources-are-refused
  (is (thrown-with-msg? Exception #"unknown sources: c" (main/fetch! (s/io) {:sources [{:id "a"}]} ["c"]))))

(deftest options-follow-the-command-and-its-arguments
  (is (= {:command "generate" :args [] :opts {:config "c" :out "o" :jobs 4}} (main/parse ["--config" "c" "generate" "--out" "o"])))
  (is (= {:command "update" :args ["a" "b"] :opts {:jobs 2}} (main/parse ["update" "a" "--jobs" "2" "b"])))
  (is (= {:command "compare" :args [] :opts {:toml ["x" "y"] :jobs 4}} (main/parse ["compare" "--toml" "x" "--toml" "y"])))
  (is (= {:command "prune" :args ["x"] :opts {:dry-run true :jobs 4}} (main/parse ["prune" "--dry-run" "x"])))
  (is (= {:command "prune" :args ["x"] :opts {:switch-merged true :jobs 4}} (main/parse ["prune" "--switch-merged" "x"])))
  (is (= {:command "maintain" :args [] :opts {:schedule "daily" :jobs 4}} (main/parse ["maintain" "--schedule" "daily"])))
  (is (= {:command "clone" :args ["--odd"] :opts {:help true :jobs 4}} (main/parse ["clone" "-h" "--" "--odd"]))))

(deftest options-that-would-read-a-mistake-are-refused
  (testing "a valued option never takes the next option as its value"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--config needs a value" (main/parse ["--config" "--dry-run" "prune"]))))
  (testing "a switch takes no value; --no-dry-run turns it off"
    (is (thrown? clojure.lang.ExceptionInfo (main/parse ["prune" "--dry-run=false"])))
    (is (false? (:dry-run (:opts (main/parse ["prune" "--no-dry-run"]))))))
  (testing "an option given twice"
    (is (thrown? clojure.lang.ExceptionInfo (main/parse ["update" "--jobs" "2" "--jobs" "3"]))))
  (testing "a count below 1"
    (doseq [jobs ["0" "-1" "+4" "x" "1234567"]]
      (is (thrown? clojure.lang.ExceptionInfo (main/parse ["update" (str "--jobs=" jobs)])) jobs)))
  (testing "a command aro does not have"
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"fetchh" (main/parse ["fetchh"])))))

(deftest the-help-fits-the-terminal-it-goes-to
  (let [lines #(str/split-lines (main/usage {:terminal (terminal-fake/terminal %)}))
        widest #(reduce max (map count %))]
    (is (< (widest (lines {:tty {:stdout true} :size [40 60]}))
           (widest (lines {:tty {:stdout true} :size [40 200]}))))
    (is (= (str/split-lines (cli/help main/spec {:width 200})) (lines {:tty {:stdout true} :size [40 200]})))
    (testing "captured output gets 80 columns, whatever the terminal says"
      (is (= (str/split-lines (cli/help main/spec {:width 80})) (lines {:tty {:stdout false} :size [40 200]}))))))

(deftest a-message-cannot-steer-the-terminal
  (let [err (java.io.StringWriter.)]
    (binding [*out* (java.io.StringWriter.) *err* err]
      (is (= 1 (main/run ["--config" (path "\u001b]0;owned\u0007gone\u202e") "list"] (s/io)))))
    (is (not (re-find #"\u001b|\u0007|\u202e" (str err))))
    (is (str/includes? (str err) "gone\\u202E"))))

(deftest repositories-run-at-most-jobs-at-a-time
  (let [running (atom 0)
        peak (atom 0)
        reported (atom [])
        work (fn [r]
               (swap! peak max (swap! running inc))
               (Thread/sleep 20)
               (swap! running dec)
               (if (= "b" r) (throw (ex-info "broken" {})) {:status :done}))]
    (is (false? (main/run-all! ["a" "b" "c" "d" "e"] 2 work (fn [r result] (swap! reported conj [r (:status result)])))))
    (is (<= @peak 2))
    (is (= #{["a" :done] ["b" :failed] ["c" :done] ["d" :done] ["e" :done]} (set @reported))
        "a repository that throws fails alone, and every other one runs")))

(defn- with-mirror
  "An upstream `name`, an empty bare mirror beside it and the repository
  record of a clone of the upstream naming that mirror."
  [name]
  (let [upstream (s/upstream! name {"README" "hello\n"})
        mirror (path (str name "-mirror.git"))]
    (s/git s/*root* "init" "--quiet" "--bare" mirror)
    {:upstream upstream
     :mirror mirror
     :repository {:id name :url (:url upstream) :dir (path "clones" name) :layout :plain :branch "main" :mirrors [mirror]}}))

(defn- branches-of
  "The full names of the branches of the repository `bare`, one per line."
  [bare]
  (s/git bare "for-each-ref" "--format=%(refname)" "refs/heads"))

(deftest updating-syncs-mirrors-only-with-push-mirrors
  (let [{:keys [upstream mirror repository]} (with-mirror "app")]
    (git/clone! (s/io) repository)
    (is (main/update-all! (s/io) {} [repository] 1))
    (is (= "" (branches-of mirror)))
    (is (main/update-all! (s/io) {:push-mirrors false} [repository] 1))
    (is (= "" (branches-of mirror)))
    (s/push! upstream "second" {"README" "two\n"})
    (is (main/update-all! (s/io) {:push-mirrors true} [repository] 1))
    (is (= (s/git (:url upstream) "rev-parse" "main") (s/git mirror "rev-parse" "main")))))

(deftest the-mirror-command-fetches-and-syncs
  (let [{:keys [upstream mirror repository]} (with-mirror "app")
        plain {:id "plain" :url (:url (s/upstream! "plain" {"README" "x\n"})) :dir (path "clones" "plain") :layout :plain :branch "main" :mirrors []}
        missing (assoc repository :id "missing" :dir (path "clones" "missing"))]
    (git/clone! (s/io) repository)
    (git/clone! (s/io) plain)
    (s/push! upstream "second" {"README" "two\n"})
    (is (main/mirror-all! (s/io) [repository plain missing] 2))
    (is (= (s/git (:url upstream) "rev-parse" "main") (s/git mirror "rev-parse" "main")))
    (testing "a mirror that cannot be synced is a warning"
      (is (main/mirror-all! (s/io) [(update repository :mirrors conj (path "nowhere.git"))] 1)))
    (testing "a failed fetch fails"
      (s/git (path "clones" "plain") "remote" "set-url" "origin" (path "gone.git"))
      (is (false? (main/mirror-all! (s/io) [(assoc repository :dir (path "clones" "plain"))] 1))))))

(deftest listing-directories-prints-every-checkout-once
  (let [plain {:id "plain" :url (:url (s/upstream! "plain" {"README" "x\n"})) :dir (path "clones" "plain") :layout :plain :branch "main"}
        trees {:id "trees" :url (:url (s/upstream! "trees" {"README" "y\n"})) :dir (path "clones" "trees") :layout :worktrees :branch "main"}
        missing {:id "missing" :url "nowhere" :dir (path "clones" "missing") :layout :plain :branch "main"}
        canonical #(str (fs/canonicalize %))]
    (git/clone! (s/io) plain)
    (git/clone! (s/io) trees)
    (s/git (:dir plain) "worktree" "add" "--quiet" "-b" "topic" (path "clones" "plain-topic"))
    (fs/create-sym-link (path "link") (path "clones"))
    (let [out (with-out-str (is (main/list-dirs! (s/io) [plain trees missing (assoc plain :id "again" :dir (path "link" "plain"))])))]
      (is (= (sort (map canonical [(path "clones" "plain") (path "clones" "plain-topic")
                                   (path "clones" "trees" "main") (path "clones" "trees" git/development)]))
             (str/split-lines out))))))

(deftest a-config-file-that-does-not-exist-is-refused
  ;; generate! is stubbed: on the fallback to defaults it would rewrite the
  ;; sessions of this machine's real manifest
  (let [ran (atom false)]
    (with-redefs [aro.main/generate! (fn [& _] (reset! ran true) true)]
      (binding [*out* (java.io.StringWriter.) *err* (java.io.StringWriter.)]
        (is (= 1 (main/run ["--config" (path "missing.edn") "generate"])))
        (is (= 1 (main/run ["generate" "--config"])))))
    (is (false? @ran) "no command runs on the built-in defaults"))
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"--config needs a value" (main/parse ["generate" "--config"]))))

(deftest an-existing-config-file-is-read
  (spit (path "config.edn") (pr-str {:git-root (path "git")}))
  (let [seen (atom nil)]
    (with-redefs [aro.main/generate! (fn [config _] (reset! seen (:git-root config)) true)]
      (is (= 0 (main/run ["--config" (path "config.edn") "generate"]))))
    (is (= (path "git") @seen))))

(deftest a-failing-fetched-hook-fails-the-fetch
  (doseq [hook [["false"] [(path "no-such-hook")]]]
    (fs/delete-if-exists (path "inventory.edn"))
    (let [config {:inventory (path "inventory.edn") :hooks {:fetched hook}
                  :sources [{:id "a" :github {:org "a"}}]}]
      (binding [*out* (java.io.StringWriter.) *err* (java.io.StringWriter.)]
        (is (false? (main/fetch! (s/io {:transport (forge {"https://api.github.com/orgs/a/repos?type=all&per_page=100&page=1"
                                                           [{:name "x" :full_name "a/x" :default_branch "main" :topics []}]})})
                                 config []))
            (pr-str hook))))))

(deftest the-fetched-hook-runs-through-the-runner-of-io
  (let [runner (fake/runner [[(fn [_] true) {:exit 0 :out "pushed\n"}]])
        config {:inventory (path "inventory.edn") :hooks {:fetched ["commit-and-push" "{inventory}" "{unknown}"]}
                :sources [{:id "a" :github {:org "a"}}]}
        out (java.io.StringWriter.)]
    (binding [*out* out]
      (is (true? (main/fetch! (s/io {:runner runner
                                     :transport (forge {"https://api.github.com/orgs/a/repos?type=all&per_page=100&page=1"
                                                        [{:name "x" :full_name "a/x" :default_branch "main" :topics []}]})})
                              config []))))
    (is (= [["commit-and-push" (path "inventory.edn") "{unknown}"]] (mapv :argv (fake/calls runner)))
        "known placeholders are replaced, unknown ones stay")
    (is (= {:timeout-ms :none :in nil :err :inherit}
           (select-keys (:opts (first (fake/calls runner))) [:timeout-ms :in :err])))
    (is (str/ends-with? (str out) "pushed\n") "the hook's stdout is printed")))

(deftest a-hook-prints-its-lines-while-it-runs
  (let [config {:inventory (path "inventory.edn")
                :hooks {:fetched ["sh" "-c" (str "echo first; while [ ! -e " (path "go") " ]; do sleep 0.05; done; echo second")]}
                :sources [{:id "a" :github {:org "a"}}]}
        out (java.io.StringWriter.)
        transport (forge {"https://api.github.com/orgs/a/repos?type=all&per_page=100&page=1"
                          [{:name "x" :full_name "a/x" :default_branch "main" :topics []}]})
        done (future (binding [*out* out] (main/fetch! (s/io {:transport transport}) config [])))]
    (loop [n 0]
      (when (and (< n 200) (not (str/includes? (str out) "first")))
        (Thread/sleep 50)
        (recur (inc n))))
    (is (str/includes? (str out) "first\n") "the first line arrived before the hook ended")
    (is (not (realized? done)))
    (spit (path "go") "")
    (is (true? (deref done 10000 ::timeout)))
    (is (str/ends-with? (str out) "first\nsecond\n"))))

(deftest a-hook-value-holding-a-placeholder-arrives-as-written
  (let [runner (fake/runner [[(fn [_] true) {:exit 0 :out ""}]])
        inventory (path "{inventory}.edn")
        config {:inventory inventory :hooks {:fetched ["commit-and-push" "{inventory}"]}
                :sources [{:id "a" :github {:org "a"}}]}]
    (binding [*out* (java.io.StringWriter.)]
      (is (true? (main/fetch! (s/io {:runner runner
                                     :transport (forge {"https://api.github.com/orgs/a/repos?type=all&per_page=100&page=1"
                                                        [{:name "x" :full_name "a/x" :default_branch "main" :topics []}]})})
                              config []))))
    (is (= [["commit-and-push" inventory]] (mapv :argv (fake/calls runner))))))

(deftest the-token-command-runs-through-the-runner-of-io
  (let [runner (fake/runner [[["pass" "show" "a"] {:out "tok\n"}]])
        config {:inventory (path "inventory.edn")
                :sources [{:id "a" :github {:org "a"} :token-command ["pass" "show" "a"]}]}]
    (binding [*out* (java.io.StringWriter.)]
      (is (true? (main/fetch! (s/io {:runner runner
                                     :transport (forge {"https://api.github.com/orgs/a/repos?type=all&per_page=100&page=1"
                                                        [{:name "x" :full_name "a/x" :default_branch "main" :topics []}]})})
                              config []))))
    (is (= [["pass" "show" "a"]] (mapv :argv (fake/calls runner))))))

(deftest a-hook-that-cannot-start-fails-the-fetch
  (let [runner (fake/runner [[(fn [_] true) (fake/not-launched)]])
        config {:inventory (path "inventory.edn") :hooks {:fetched ["no-such-hook"]}
                :sources [{:id "a" :github {:org "a"}}]}
        err (java.io.StringWriter.)]
    (binding [*out* (java.io.StringWriter.) *err* err]
      (is (false? (main/fetch! (s/io {:runner runner :transport (forge {})}) config []))))
    (is (str/includes? (str err) "[ERROR] the fetched hook cannot run: no-such-hook cannot be started"))))

(defn- forwarding-ssh
  "A briko.process.fake runner whose ssh accepts on the local port its -L
  argument names, as a forward does."
  []
  (fake/runner [[(fn [argv] (= "ssh" (first argv)))
                 (fn [argv _]
                   (let [forward (second (drop-while #(not= "-L" %) argv))]
                     {:ports #{(parse-long (second (str/split forward #":")))}}))]]))

(deftest a-tunnelled-source-is-listed-through-its-forward
  (let [runner (forwarding-ssh)
        transport (forge {"https://git.example.org/api/v4/groups/g/projects?include_subgroups=true&with_shared=false&order_by=path&sort=asc&per_page=100&page=1"
                          [{:path "a" :path_with_namespace "g/a" :namespace {:full_path "g"} :topics []}]})
        config {:inventory (path "inventory.edn")
                :sources [{:id "gl" :gitlab {:url "https://git.example.org" :group "g"}
                           :tunnel {:ssh "admin@git.example.org" :target "localhost:443"}}]}]
    (binding [*out* (java.io.StringWriter.)]
      (is (true? (main/fetch! (s/io {:runner runner :transport transport}) config []))))
    (let [[ssh] (fake/calls runner)
          port (parse-long (second (str/split (second (drop-while #(not= "-L" %) (:argv ssh))) #":")))]
      (is (= :start (:op ssh)))
      (is (= ["--" "admin@git.example.org"] (take-last 2 (:argv ssh))))
      (is (some #{(str "127.0.0.1:" port ":localhost:443")} (:argv ssh)) "the forward binds loopback only")
      (is (seq (http-fake/calls transport)))
      (is (every? #(= {:host "127.0.0.1" :port port} (:connect-to %)) (http-fake/calls transport))))
    (is (= ["g/a"] (map :path (get-in (inventory/read-file (path "inventory.edn")) [:sources "gl"]))))))

(deftest a-tunnelled-plain-http-forge-is-asked-at-the-forwarded-loopback-port
  (testing "briko.http sends plain http to loopback only, and the forge's Link header names its external URL"
    (let [runner (forwarding-ssh)
          transport (http-fake/transport
                     [[(constantly true)
                       (fn [{:keys [url]}]
                         (if (str/ends-with? url "&page=1")
                           {:status 200
                            :headers {"content-type" "application/json"
                                      "link" "<http://git.example.org:443/api/v4/groups/g/projects?page=2>; rel=\"next\""}
                            :body "[{\"path\":\"a\",\"path_with_namespace\":\"g/a\",\"namespace\":{\"full_path\":\"g\"},\"topics\":[]}]"}
                           {:status 200 :headers {"content-type" "application/json"} :body "[]"}))]])
          config {:inventory (path "inventory.edn")
                  :sources [{:id "gl" :gitlab {:url "http://git.example.org" :group "g"}
                             :tunnel {:ssh "admin@git.example.org" :target "127.0.0.1:8080"}}]}]
      (binding [*out* (java.io.StringWriter.)]
        (is (true? (main/fetch! (s/io {:runner runner :transport transport}) config []))))
      (let [[ssh] (fake/calls runner)
            port (parse-long (second (str/split (second (drop-while #(not= "-L" %) (:argv ssh))) #":")))
            calls (http-fake/calls transport)]
        (is (= [(str "http://127.0.0.1:" port "/api/v4/groups/g/projects?include_subgroups=true&with_shared=false&order_by=path&sort=asc&per_page=100&page=1")
                (str "http://127.0.0.1:" port "/api/v4/groups/g/projects?include_subgroups=true&with_shared=false&order_by=path&sort=asc&per_page=100&page=2")]
               (mapv :url calls))
            "pages are counted on the forwarded port instead of following the external Link")
        (is (not-any? :connect-to calls)))
      (is (= [{:host "git.example.org" :path "g/a"}]
             (map #(select-keys % [:host :path]) (get-in (inventory/read-file (path "inventory.edn")) [:sources "gl"])))
          "the records keep the forge's host"))))

(deftest a-tunnel-that-fails-fails-its-source
  (let [runner (fake/runner [[(fn [argv] (= "ssh" (first argv))) {:exit 255 :err "Permission denied (publickey)."}]])
        transport (forge {})
        err (java.io.StringWriter.)
        config {:inventory (path "inventory.edn")
                :sources [{:id "gl" :gitlab {:url "https://git.example.org" :group "g"}
                           :tunnel {:ssh "admin@git.example.org" :target "localhost:443"}}]}]
    (binding [*out* (java.io.StringWriter.) *err* err]
      (is (false? (main/fetch! (s/io {:runner runner :transport transport}) config []))))
    (is (str/includes? (str err) "[ERROR] gl: "))
    (is (str/includes? (str err) "Permission denied (publickey)."))
    (is (empty? (http-fake/calls transport)) "no request left without the forward")))

(deftest a-source-without-tunnel-starts-no-process
  (testing "the token travels in this process only, never on a command line or a child's stdin"
    (let [runner (fake/runner [])
          config {:inventory (path "inventory.edn") :sources [{:id "a" :github {:org "a"}}]}]
      (binding [*out* (java.io.StringWriter.)]
        (is (true? (main/fetch! (s/io {:runner runner :transport (forge {})}) config []))))
      (is (empty? (fake/calls runner))))))

(deftest a-missing-command-fails
  (binding [*out* (java.io.StringWriter.) *err* (java.io.StringWriter.)]
    (is (= 1 (main/run [])))
    (is (= 1 (main/run ["--config" "generate"])) "--config took the command as its value")
    (is (= 0 (main/run ["--help"])))))

(deftest listing-shows-only-the-repositories-named
  (spit (path "config.edn") (pr-str {:git-root (path "git") :inventory (path "inventory.edn")
                                     :manifest (path "generated")
                                     :add [{:id "github.com:metio/aro" :source "x"}
                                           {:id "codeberg.org:metio/aro" :source "x"}]}))
  (let [out (java.io.StringWriter.)]
    (binding [*out* out *err* (java.io.StringWriter.)]
      (is (= 0 (main/run ["--config" (path "config.edn") "list" "github.com:metio/aro"]))))
    (is (= ["github.com:metio/aro"] (map #(first (str/split % #"\t")) (str/split-lines (str out))))))
  (binding [*out* (java.io.StringWriter.) *err* (java.io.StringWriter.)]
    (is (= 1 (main/run ["--config" (path "config.edn") "list" "github.com:metio/typo"])) "an unknown repository is refused")))

(defn- run-list
  "The exit code, stdout and stderr of `aro list` with a config holding
  `config` and the state paths of this test."
  [config]
  (spit (path "config.edn") (pr-str (merge {:git-root (path "git") :inventory (path "inventory.edn")
                                            :manifest (path "generated")}
                                           config)))
  (let [out (java.io.StringWriter.) err (java.io.StringWriter.)]
    (binding [*out* out *err* err]
      [(main/run ["--config" (path "config.edn") "list"]) (str out) (str err)])))

(deftest a-missing-inventory-lists-no-repositories
  (is (= [0 "" ""] (run-list {}))))

(deftest a-malformed-inventory-fails-with-the-file-named
  (doseq [text ["{\"metio\" [{:host \"github.com\" :path \"metio/aro\"}]}\n"
                "{\"metio\" [] \"metio\" []}\n"
                "{\"metio\" [#inst \"2026-01-01\"]}\n"]]
    (spit (path "inventory.edn") text)
    (let [[exit out err] (run-list {})]
      (is (= 1 exit) text)
      (is (= "" out) text)
      (is (str/starts-with? err (str "[ERROR] " (path "inventory.edn") ": ")) text))))

(deftest a-fetch-refuses-to-write-a-record-the-inventory-cannot-hold
  (let [config {:inventory (path "inventory.edn") :sources [{:id "a" :github {:org "a"}}]}]
    (binding [*out* (java.io.StringWriter.) *err* (java.io.StringWriter.)]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #":topics"
                            (main/fetch! (s/io {:transport (forge {"https://api.github.com/orgs/a/repos?type=all&per_page=100&page=1"
                                                                   [{:name "x" :full_name "a/x" :default_branch "main" :topics [1]}]})})
                                         config []))))
    (is (not (fs/exists? (path "inventory.edn"))))))

(deftest a-source-id-must-be-a-non-blank-string
  (doseq [id [:metio "" "  " nil 7]]
    (let [[exit _ err] (run-list {:sources [{:id id :github {:org "metio"}}]})]
      (is (= 1 exit) (pr-str id))
      (is (str/includes? err "the :id of every source must be a non-blank string") (pr-str id)))))
