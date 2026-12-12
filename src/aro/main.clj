;; SPDX-FileCopyrightText: The aro Authors
;; SPDX-License-Identifier: 0BSD

(ns aro.main
  "aro's command line. Every function that reaches git, a forge, ssh, a
  hook or the process list takes `io` first, a map of the implementations
  it uses; `run` defaults it to the real ones:

    - :runner, the briko.process runner of git, ssh, the hooks and the
      token commands.
    - :env, :extra-env and :processes, as aro.git describes.
    - :transport and :clock, the briko.http transport of forge requests
      and the briko.http.json clock their retries wait on.
    - :terminal, the briko.terminal Terminal that sizes the help."
  (:require [aro.compare :as compare]
            [aro.config :as config]
            [aro.forge :as forge]
            [aro.git :as git]
            [aro.managers :as managers]
            [aro.model :as model]
            [aro.orphans :as orphans]
            [aro.sessions :as sessions]
            [babashka.fs :as fs]
            [briko.cli :as cli]
            [briko.concurrent :as concurrent]
            [briko.inventory :as inventory]
            [briko.process :as process]
            [briko.ssh-tunnel :as ssh-tunnel]
            [briko.template :as template]
            [briko.terminal :as terminal]
            [briko.text :as text]
            [clojure.pprint :as pprint]
            [clojure.string :as str]))

(defn- positive
  "The count of at least 1 that `text`, a command line value of at most
  six digits, names, or nil, which briko.cli refuses as an invalid value."
  [text]
  (when (re-matches #"[1-9][0-9]{0,5}" text) (parse-long text)))

(def spec
  "The command line of aro, read by briko.cli and rendered as its help."
  {:usage "aro [--config FILE] COMMAND [ARGS]"
   :commands [{:name "fetch" :usage "fetch [SOURCE...]"
               :desc "List the repositories of the sources from their forges into the inventory"}
              {:name "list" :usage "list [REPO...] [--dirs]"
               :desc "Print every repository with its layout and directory, and with --dirs the canonical directory of every checkout of the cloned ones, one per line"}
              {:name "generate" :usage "generate [--out DIR]"
               :desc "Write the sessions of :session-managers and the ttt workspaces"}
              {:name "compare" :usage "compare [--toml FILE]..."
               :desc "Compare the generated files with those on disk and print suggested overrides"}
              {:name "clone" :usage "clone [REPO...] [--max N] [--delay SECONDS]"
               :desc "Clone the repositories that are missing, one at a time, at most N of them"}
              {:name "update" :usage "update [REPO...] [--jobs N]"
               :desc "Fetch every clone and bring its branches up to date, keeping local changes, and with :push-mirrors sync the mirrors"}
              {:name "mirror" :usage "mirror [REPO...] [--jobs N]"
               :desc "Fetch every clone with :mirrors and push origin's default branch and tags to them"}
              {:name "maintain" :usage "maintain --schedule hourly|daily|weekly [REPO...] [--jobs N]"
               :desc "Run git's maintenance tasks for the schedule in every clone"}
              {:name "prune" :usage "prune [REPO...] [--dry-run] [--switch-merged] [--jobs N]"
               :desc "Delete local branches whose commits the default branch of origin holds, and with --switch-merged first return checkouts on merged branches to their home branch"}
              {:name "orphans" :usage "orphans [--delete]"
               :desc "List the clones below the git root that no repository names, and with --delete remove those without local work"}
              {:name "layout" :usage "layout REPO worktrees|plain [--keep BRANCH]"
               :desc "Switch a clone between the worktrees and the plain layout"}]
   :options [{:name :config :ref "FILE" :desc "The config file"}
             {:name :out :ref "DIR" :desc "Write generated files below this directory"}
             {:name :toml :ref "FILE" :repeat? true :desc "chezmoi data files listing repositories"}
             {:name :jobs :ref "N" :coerce positive :default 4 :desc "Work on at most N repositories at a time"}
             {:name :max :ref "N" :coerce positive :desc "Clone at most N repositories"}
             {:name :delay :ref "SECONDS" :coerce :long :desc "Seconds between two clones"}
             {:name :keep :ref "BRANCH" :desc "The branch whose worktree becomes the plain clone"}
             {:name :schedule :desc "hourly, daily or weekly"}
             {:name :dry-run :coerce :boolean :desc "Report what would be deleted"}
             {:name :switch-merged :coerce :boolean :desc "Return checkouts on merged branches to their home branch before pruning"}
             {:name :delete :coerce :boolean :desc "Remove the orphans that hold no local work"}
             {:name :dirs :coerce :boolean :desc "Print the directory of every checkout, one per line"}
             {:name :help :aliases [:h] :coerce :boolean :desc "Print this help"}]
   :notes "REPO is an id like github.com:metio/aro or a directory inside a clone."})

(defn usage
  "The help of aro, wrapped to the width of the terminal stdout is, else
  to 80 columns, both decided through the :terminal of `io`."
  [io]
  (let [opts (select-keys io [:terminal])]
    (cli/help spec {:width (if (terminal/terminal? :stdout opts) (terminal/width opts) 80)})))

(defn- printable
  "`parts` joined, every line made printable by briko.text: escape
  sequences removed and hidden code points shown, so a message carrying
  git's or a forge's text cannot steer the terminal."
  [parts]
  (str/join "\n" (map text/printable (str/split-lines (str/join parts)))))

(defn- ok
  "Prints `parts` as one [OK] line on stdout."
  [& parts]
  (println (str "[OK] " (printable parts))))

(defn- skipped
  "Prints `parts` as one [SKIP] line on stdout."
  [& parts]
  (println (str "[SKIP] " (printable parts))))

(defn- warn
  "Prints `parts` as one [WARN] line on stdout."
  [& parts]
  (println (str "[WARN] " (printable parts))))

(defn- error
  "Prints `parts` as one [ERROR] line on stderr."
  [& parts]
  (binding [*out* *err*] (println (str "[ERROR] " (printable parts)))))

(defn- run-hook!
  "Runs the hook of `event`, if any, through briko.process with the :runner
  of `io`, and returns whether it succeeded. The hook is an argv whose
  `{key}` placeholders take the values of `replacements` in one pass
  (briko.template), so a value holding `{inventory}` arrives as written, and
  any other `{name}` stays as written; it runs without a shell, without a
  deadline and with stdin closed, its stderr goes to aro's stderr and each
  line of its stdout is printed as the hook writes it. A program that cannot
  be started fails like one that exits non-zero. The error names `subject`,
  when given, as what the hook ran for."
  [io config event replacements & {:keys [subject]}]
  (if-let [command (get-in config [:hooks event])]
    (let [argv (template/render-argv (mapv str command) (update-vals replacements str)
                                     {:keys (set (keys replacements)) :unknown :keep})
          ;; Only the lines are wanted, so nothing is captured.
          {:keys [exit launched?]} (process/run argv {:runner (:runner io) :timeout-ms :none :err :inherit
                                                      :max-out-bytes 0
                                                      :on-out-line (bound-fn [line] (println line) (flush))})]
      (let [prefix (str (when subject (str subject ": ")) "the " (name event) " hook ")]
        (cond
          (not launched?) (do (error prefix "cannot run: " (first argv) " cannot be started") false)
          (zero? exit) true
          :else (do (error prefix "exited with " exit) false))))
    true))

(defn- read-inventory
  "The inventory at `path`; a missing file is an inventory without sources,
  as before the first `aro fetch`."
  [path]
  (inventory/read-file path {:missing :empty}))

(defn fetch!
  "Fetches the sources named in `ids`, every source without, and writes the
  inventory. A source that fails keeps its previous records. A source's
  :tunnel is opened by briko.ssh-tunnel with the :runner of `io` for the
  time of its listing. Returns whether every source and the :fetched hook
  succeeded."
  [io config ids]
  (let [known (set (map :id (:sources config)))
        unknown (remove known ids)]
    (when (seq unknown)
      (throw (ex-info (str "unknown sources: " (str/join ", " unknown)) {:aro/problem :unknown-source})))
    (let [path (:inventory config)
          before (read-inventory path)
          results (for [source (:sources config)
                        :when (or (empty? ids) (some #{(:id source)} ids))]
                    (try
                      (let [records (ssh-tunnel/with-tunnel (:tunnel source) {:runner (:runner io)}
                                      (fn [port]
                                        (let [[listed route] (forge/through-tunnel source port)]
                                          (forge/list-repositories listed
                                                                   (merge (select-keys io [:transport :clock]) route)
                                                                   (forge/token source (:runner io))))))]
                        (ok (:id source) ": " (count records) " repositories")
                        [(:id source) records])
                      (catch Exception e
                        (error (:id source) ": " (ex-message e))
                        [(:id source) nil])))
          results (doall results)
          after (reduce (fn [inv [id records]] (if records (assoc-in inv [:sources id] records) inv))
                        before results)]
      (let [hook-ok (if (inventory/write! path after)
                      (do (ok "wrote " path)
                          (run-hook! io config :fetched {:inventory path}))
                      true)]
        (and (every? second results) hook-ok)))))

(defn- repositories
  "The repositories of `config` and the inventory it names."
  [config]
  (model/repositories config (:sources (read-inventory (:inventory config)))))

(defn- list!
  "Prints the id, layout, branch and directory of each of `repositories`,
  one per line, and returns true."
  [repositories]
  (doseq [r repositories]
    (println (str (:id r) "\t" (name (:layout r)) "\t" (:branch r) "\t" (:dir r))))
  true)

(defn list-dirs!
  "Prints the directory of every checkout of `repositories` once, with every
  symlink resolved, one per line, for tools that read the checkouts aro
  manages."
  [io repositories]
  (doseq [dir (->> repositories
                   (mapcat (comp (partial git/checkouts io) :dir))
                   (map #(str (fs/canonicalize %)))
                   distinct
                   sort)]
    (println dir))
  true)

(defn- generate!
  "Writes the sessions of :session-managers and the ttt workspaces, below
  `out` when given, and deletes those the manifest lists that are no longer
  generated. Returns true."
  [config {:keys [out]}]
  (let [config (cond-> config
                 out (assoc :airmux-dir (str (fs/path out "airmux")) :ttt-dir (str (fs/path out "ttt"))
                            :sesh-file (str (fs/path out "sesh" "aro.toml")) :manifest (str (fs/path out "generated"))))
        plan (sessions/plan config (repositories config))
        {:keys [files warnings]} (managers/files config (:sessions plan))
        _ (sessions/migrate-manifest! (:airmux-dir config) (:manifest config))
        {:keys [written deleted]} (sessions/write! (merge files (sessions/workspace-files plan)) (:manifest config))]
    (doseq [w warnings] (println (str "[WARN] " w)))
    (doseq [path written] (ok "wrote " path))
    (doseq [path deleted] (ok "deleted " path))
    true))

(defn- print-edn
  "Prints `value` as EDN under the comment `label`, unless it is empty."
  [label value]
  (when (seq value)
    (println)
    (println (str ";; " label))
    (pprint/pprint value)))

(defn- compare!
  "Prints how the generated files differ from those on disk and the
  overrides that would close the gap, reading the chezmoi data files
  `toml`. Returns true."
  [io config {:keys [toml]}]
  (let [result (compare/compare-all io config
                                    (:sources (read-inventory (:inventory config)))
                                    (compare/read-toml-repositories toml))]
    (doseq [[status text] (sort-by first (:report result))]
      (println (str "[" (str/upper-case (name status)) "] " text)))
    (print-edn ":repositories overrides" (:repositories result))
    (print-edn ":groups changes" (:groups result))
    (print-edn ":add entries" (:add result))
    (print-edn ":sessions to keep verbatim" (:sessions result))
    true))

(defn clone-all!
  "Clones the repositories of `repositories` that are missing, one at a time
  and at most `max` of them, so that a run with many missing ones leaves the
  rest to later runs. `delay` seconds pass between two clones. After each
  clone the :cloned hook of `config` runs with the clone's absolute path as
  {path} and the repository's id as {repo}; a hook that fails fails that
  clone, and the next one is still made. Returns whether none failed."
  [io config repositories max delay & {:keys [sleep!] :or {sleep! #(Thread/sleep (long (* 1000 %)))}}]
  (let [missing (remove (comp (partial git/layout-on-disk io) :dir) repositories)
        [now later] (if max (split-at max missing) [missing []])
        success (reduce (fn [success [i r]]
                          (when (and (pos? i) delay (pos? delay))
                            (sleep! delay))
                          (try
                            (git/clone! io r)
                            (ok "cloned " (:id r) " into " (:dir r))
                            (and (run-hook! io config :cloned {:path (str (fs/absolutize (:dir r))) :repo (:id r)}
                                            :subject (:id r))
                                 success)
                            (catch Exception e
                              (error (:id r) ": " (ex-message e))
                              false)))
                        true
                        (map-indexed vector now))]
    (when (seq later)
      (ok (count later) " more missing, left for the next run"))
    success))

(defn- report-update
  "Prints the result of updating the repository `id`, nothing for a
  checkout that was already current."
  [{:keys [id]} {:keys [status message checkouts]}]
  (case status
    :missing (skipped id ": " message)
    :failed (error id ": " message)
    :done (doseq [{:keys [status message checkout]} checkouts]
            (case status
              :current nil
              :updated (ok id " (" checkout "): " message)
              :skipped (skipped id " (" checkout "): " message)
              :failed (error id " (" checkout "): " message)))))

(defn- report-mirrors
  "Prints the update result of `repository`, then the result of each of
  its mirrors."
  [{:keys [id] :as repository} {:keys [mirrors] :as result}]
  (report-update repository result)
  (doseq [{:keys [status message]} mirrors]
    (case status
      :updated (ok id ": " message)
      :warned (warn id ": " message))))

(defn- report-maintain
  "Prints a failed maintenance run of the repository `id`, nothing else."
  [{:keys [id]} {:keys [status message]}]
  (case status
    :missing nil
    :failed (error id ": " message)
    :done nil))

(defn- report-prune
  "Prints the switches, deleted and kept branches of pruning the repository
  `id`, as would-be deletions with `dry-run`."
  [{:keys [id]} {:keys [status message switches deleted tips kept]} dry-run]
  (case status
    :missing nil
    :failed (error id ": " message)
    :done (do (doseq [{:keys [status message]} switches]
                (if (= :switched status) (ok id ": " message) (skipped id ": " message)))
              (doseq [branch deleted]
                (ok id ": " (if dry-run "would delete " "deleted ") branch " (at " (get tips branch) "), which origin holds"))
              (doseq [{:keys [branch message]} kept]
                (skipped id ": kept " branch ": " message)))))

(defn- failed?
  "Whether a result, or one of its checkouts, failed."
  [{:keys [status checkouts]}]
  (or (= :failed status) (some #(= :failed (:status %)) checkouts)))

(defn run-all!
  "Runs `work` on each of `repositories` with briko.concurrent, at most
  `jobs` at a time, and passes each repository and its result to `report`
  once it is done, one report at a time. A `work` that throws yields
  {:status :failed :message}, so every repository runs. Returns whether
  none failed."
  [repositories jobs work report]
  (let [lock (Object.)]
    (not-any? failed?
              (concurrent/map-all (fn [r]
                                    (let [result (try (work r)
                                                      (catch Exception e {:status :failed :message (ex-message e)}))]
                                      (locking lock (report r result))
                                      result))
                                  repositories
                                  {:parallelism jobs}))))

(defn- with-mirrors
  "`update` followed, once it is done, by the sync of the mirrors, whose
  results go under :mirrors."
  [io update]
  (fn [repository]
    (let [result (update repository)]
      (if (= :done (:status result))
        (assoc result :mirrors (:mirrors (git/sync-mirrors! io repository)))
        result))))

(defn update-all!
  "Updates each of `repositories`, at most `jobs` at a time, and syncs their
  mirrors when the config sets :push-mirrors. Returns whether none failed."
  [io config repositories jobs]
  (run-all! repositories jobs (cond->> (partial git/update! io) (:push-mirrors config) (with-mirrors io)) report-mirrors))

(defn mirror-all!
  "Fetches each of `repositories` that has :mirrors and pushes origin's
  default branch and tags to them, at most `jobs` at a time. A mirror that
  cannot be synced is a warning; only a failed fetch fails. Returns whether
  none failed."
  [io repositories jobs]
  (run-all! (filter (comp seq :mirrors) repositories) jobs
            (with-mirrors io (fn [{:keys [dir]}]
                            (if (git/layout-on-disk io dir)
                              (or (git/fetch! io dir) {:status :done})
                              {:status :missing :message "not cloned"})))
            report-mirrors))

(defn- maintain-all!
  "Runs git maintenance for `schedule` in each of `repositories`, at most
  `jobs` at a time. Refuses a schedule outside aro.git/schedules. Returns
  whether none failed."
  [io repositories {:keys [schedule jobs]}]
  (when-not (git/schedules schedule)
    (throw (ex-info (str "--schedule is one of " (str/join ", " (sort git/schedules)))
                    {:aro/problem :usage})))
  (run-all! repositories jobs #(git/maintain! io % schedule) report-maintain))

(defn- prune-all!
  "Prunes each of `repositories`. --switch-merged returns checkouts on merged
  branches to their home branches right away; :switch-merged in the config
  does so once their HEAD has rested for :quiet-hours, which suits a timer."
  [io config repositories {:keys [dry-run switch-merged jobs]}]
  (run-all! repositories jobs
            #(git/prune-branches! io % dry-run
                                  :switch-merged (or switch-merged (:switch-merged %))
                                  :quiet-seconds (if switch-merged 0 (* 3600 (:quiet-hours config))))
            #(report-prune %1 %2 dry-run)))

(defn orphans!
  "Prints the clones below the git root that no repository names, with what
  each holds only locally, and with `delete` removes those holding nothing.
  Returns whether every orphan is gone or was only listed."
  [io config repositories delete]
  (reduce (fn [success dir]
            (if delete
              (let [{:keys [status reasons]} (orphans/remove! io dir (:git-root config))]
                (if (= :removed status)
                  (do (ok "removed " dir) success)
                  (do (skipped dir " kept: " (str/join "; " reasons)) false)))
              (let [reasons (git/local-work io dir)]
                (println (str dir (when (seq reasons) (str "  (" (str/join "; " reasons) ")"))))
                success)))
          true
          (orphans/orphans io config repositories)))

(defn- layout!
  "Switches the clone of `repo` to the `target` layout, worktrees or plain,
  keeping the worktree of `keep` for plain, and says how to record the new
  layout in the config. Returns true."
  [io config [repo target] {:keys [keep]}]
  (let [[r] (model/find-repositories (repositories config) [repo])]
    (case target
      "worktrees" (ok "moved the checkout into " (git/to-worktrees! io (:dir r) (:branch r)))
      "plain" (ok (git/to-plain! io (:dir r) (or keep (:branch r))) " is a plain clone of " (or keep (:branch r)))
      (throw (ex-info (str "the layout is worktrees or plain, not " target) {:aro/problem :usage})))
    (when (not= (keyword target) (:layout r))
      (println (str "Set {:repositories {" (pr-str (:id r)) " {:layout " (keyword target) "}}} in the config so sessions and clones follow.")))
    true))

(defn parse
  "{:command :args :opts} of `argv`, read by briko.cli with `spec`: options
  anywhere around the command and its arguments, everything after -- an
  argument."
  [argv]
  (cli/parse argv spec))

(defn- load-config
  "The config at the --config path, which must exist, or at the default path,
  which may be missing and then means all defaults."
  [opts]
  (if-let [path (:config opts)]
    (if (fs/exists? path)
      (config/load-config path)
      (throw (ex-info (str "no config file at " path) {:aro/problem :usage})))
    (config/load-config (config/default-path))))

(defn run
  "Runs the command `argv` names and returns the process exit code. `io`
  holds the implementations aro reaches the system through, as the
  namespace docstring lists them. Without `io`, or with an empty map, aro
  runs the real programs and talks to the real forges."
  ([argv] (run argv {}))
  ([argv io]
    (try
      (let [{:keys [command args opts]} (parse argv)]
        (cond
          (:help opts) (do (println (usage io)) 0)
          (nil? command) (do (error "no command given") (println (usage io)) 1)
          :else
          (let [config (load-config opts)
                success (case command
                          "fetch" (fetch! io config args)
                          "list" (let [found (model/find-repositories (repositories config) args)]
                                   (if (:dirs opts) (list-dirs! io found) (list! found)))
                          "generate" (generate! config opts)
                          "compare" (compare! io config opts)
                          "clone" (clone-all! io config (model/find-repositories (repositories config) args) (:max opts) (or (:delay opts) (:delay config)))
                          "update" (update-all! io config (model/find-repositories (repositories config) args) (:jobs opts))
                          "mirror" (mirror-all! io (model/find-repositories (repositories config) args) (:jobs opts))
                          "maintain" (maintain-all! io (model/find-repositories (repositories config) args) opts)
                          "prune" (prune-all! io config (model/find-repositories (repositories config) args) opts)
                          "orphans" (orphans! io config (repositories config) (:delete opts))
                          "layout" (layout! io config args opts))]
            (if success 0 1))))
      (catch clojure.lang.ExceptionInfo e
        (error (ex-message e))
        (when (or (= :usage (:aro/problem (ex-data e)))
                  (contains? cli/refusal-types (:type (ex-data e))))
          (println (usage io)))
        1))))

(defn -main
  "Runs aro with the command line `argv` and exits with its code."
  [& argv]
  (let [code (run argv)]
    (shutdown-agents)
    (System/exit code)))
