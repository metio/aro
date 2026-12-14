;; SPDX-FileCopyrightText: The aro Authors
;; SPDX-License-Identifier: 0BSD

(ns aro.git
  "Clones in one of two layouts, updates that never lose local work, and
  switching a clone between the layouts.

  The plain layout is an ordinary clone. The worktrees layout is a bare
  repository in `.git` with a worktree per branch beside it: the default
  branch tracking its upstream, and `development` started from it without
  one.

  Every function that reaches git or the process list takes `io` as its
  first argument, a map of the implementations it uses:

    - :runner, :env and :extra-env go to briko.git: the briko.process
      runner that starts git (the local one when absent), the environment
      briko.git's decisions read (the process environment when absent) and
      variables added to every git call.
    - :processes, a function returning the running processes as
      [{:pid :command :cwd}], or nil when they cannot be listed (the
      processes of /proc when absent).

  An empty map runs the real git in the process environment. git runs as
  briko.git runs it: without a deadline, with stdin closed and without
  ever prompting."
  (:require [babashka.fs :as fs]
            [briko.git :as bgit]
            [clojure.string :as str]))

(def development
  "The branch the worktrees layout starts from the default branch, without
  an upstream."
  "development")

(defn- git-options
  "The briko.git options of `io`."
  [io]
  (select-keys io [:runner :env :extra-env]))

(defn- git
  "Runs git with `args` through briko.git and returns its result map
  {:exit :out :err ...}. A stdout cut at its limit reads as a failure with
  exit 1, since every caller parses it and would read an incomplete answer
  as a complete one."
  [io & args]
  (let [{:keys [out-truncated?] :as result} (bgit/git (mapv str args) (git-options io))]
    (if out-truncated?
      (assoc result :exit 1 :err (str "the output of git exceeds its limit\n" (:err result)))
      result)))

(defn- git-out!
  "Runs git with `args` and returns its output as it came, throwing
  briko.git's refusal on failure or truncated output."
  [io & args]
  (bgit/git! (mapv str args) (git-options io)))

(defn- git!
  "Runs git with `args` and returns its trimmed output, throwing on failure."
  [io & args]
  (str/trim (apply git-out! io args)))

(defn- rev
  "The object id `spec` names in the repository at `dir`, or nil when it
  names none. A git that fails, rather than finding no such object, throws
  briko.git's ::failed, so a broken clone is never read as a missing ref."
  [io dir spec]
  (bgit/rev (str dir) spec (git-options io)))

(defn- rev!
  "The object id `spec` names in the repository at `dir`. Throws when it
  names none, as for a HEAD without commits."
  [io dir spec]
  (or (rev io dir spec)
      (throw (ex-info (str dir " has no " spec) {:aro/problem :git}))))

(defn- ancestor?
  "Whether commit `a` is an ancestor of commit `b` in the repository at
  `dir`. A revision that names no commit, or a git that fails, throws
  briko.git's ::failed instead of answering false."
  [io dir a b]
  (bgit/ancestor? (str dir) a b (git-options io)))

(defn- changes
  "The changes git reports for the work tree at `dir`, see
  briko.git/changes; `untracked` is how untracked files are listed."
  [io dir untracked]
  (bgit/changes (str dir) (assoc (git-options io) :untracked untracked)))

(defn- changed-paths
  "The paths the diff `range` touches in `checkout`, read NUL-separated:
  without -z, git quotes a name with non-ASCII characters, which then names
  no file."
  [io checkout range]
  (remove empty? (str/split (git-out! io "-C" checkout "diff" "--name-only" "--no-renames" "-z" range) #"\u0000")))

(defn- current-branch
  "The branch checked out in `dir`, or nil for a detached HEAD. git's short
  form would read heads/<name> for a branch whose name a tag or a remote ref
  shares, so the full ref is stripped of refs/heads/ instead."
  [io dir]
  (bgit/current-branch (str dir) (git-options io)))

(defn- lines
  "The lines of `s` that are not blank; none for nil."
  [s]
  (remove str/blank? (str/split-lines (or s ""))))

(defn- git-dir
  "The `.git` path of the clone at `dir`."
  [dir]
  (str (fs/path dir ".git")))

(defn layout-on-disk
  "The layout of the clone at `dir`, or nil when there is none."
  [io dir]
  (let [dot-git (fs/path dir ".git")]
    (cond
      (not (fs/directory? dot-git)) nil
      (= "true" (str/trim (:out (git io "--git-dir" dot-git "config" "--bool" "core.bare")))) :worktrees
      :else :plain)))

(defn common-dir
  "The repository a linked worktree at `dir` belongs to, canonical, or nil
  when `dir` is no linked worktree: there `.git` is a file pointing into the
  common directory instead of the repository itself."
  [io dir]
  (when (fs/regular-file? (fs/path dir ".git") {:nofollow-links true})
    (when-let [common (try (bgit/common-dir (str dir) (git-options io))
                           (catch clojure.lang.ExceptionInfo e
                             (when-not (= :briko.git/not-a-repository (:type (ex-data e)))
                               (throw e))))]
      (str (fs/canonicalize common)))))

(defn clone-url
  "The URL `repository` is cloned from: its :url, else the scp-style
  host:path, as briko.git/clone-url writes and checks it. Refuses a host or
  path git could read as an option or that leaves the repository's
  directory. A :url may name a repository on this machine; aro's records
  come with a host and a path, and an explicit :url is the way to clone a
  local one."
  [repository]
  (bgit/clone-url repository {:allow-local? true}))

(defn- remove-push-urls!
  "Removes the push URLs of origin, so that a push goes to its fetch URL
  alone. Mirrors receive their commits from `sync-mirrors!`."
  [io dir]
  (let [gd (git-dir dir)]
    (when (seq (lines (:out (git io "--git-dir" gd "config" "--get-all" "remote.origin.pushurl"))))
      (git! io "--git-dir" gd "config" "--unset-all" "remote.origin.pushurl"))))

(defn- ensure-empty!
  "Creates `dir`, refusing one that exists and holds anything."
  [dir]
  (when (and (fs/exists? dir) (seq (fs/list-dir dir)))
    (throw (ex-info (str dir " is not empty") {:aro/problem :not-empty})))
  (fs/create-dirs dir))

(defn- add-development!
  "Adds the worktree of `development` beside the bare repository `gd` in
  `dir`: its existing branch, else a new one started from origin's
  `branch` without an upstream."
  [io gd dir branch]
  (let [has-branch (zero? (:exit (git io "--git-dir" gd "show-ref" "--verify" "--quiet" (str "refs/heads/" development))))]
    (if has-branch
      (git! io "--git-dir" gd "worktree" "add" (fs/path dir development) development)
      (git! io "--git-dir" gd "worktree" "add" "--no-track" "-b" development (fs/path dir development) (str "origin/" branch)))))

(defn- add-default!
  "Adds the worktree of the default `branch` beside the bare repository
  `gd` in `dir`: its existing branch, else a new one tracking origin's."
  [io gd dir branch]
  (let [has-branch (zero? (:exit (git io "--git-dir" gd "show-ref" "--verify" "--quiet" (str "refs/heads/" branch))))]
    (if has-branch
      (git! io "--git-dir" gd "worktree" "add" (fs/path dir branch) branch)
      (git! io "--git-dir" gd "worktree" "add" "--track" "-b" branch (fs/path dir branch) (str "origin/" branch)))))

(defn- clone-into!
  "Clones `repository` into its empty :dir in its :layout."
  [io {:keys [dir layout branch] :as repository}]
  (if (= :worktrees layout)
    (let [gd (git-dir dir)]
      (git! io "clone" "--bare" "--quiet" (clone-url repository) gd)
      (git! io "--git-dir" gd "config" "remote.origin.fetch" "+refs/heads/*:refs/remotes/origin/*")
      (git! io "--git-dir" gd "config" "core.logallrefupdates" "true")
      (git! io "--git-dir" gd "fetch" "--quiet" "--no-recurse-submodules" "origin")
      (doseq [ref (lines (git! io "--git-dir" gd "for-each-ref" "--format=%(refname)" "refs/heads"))]
        (git! io "--git-dir" gd "update-ref" "-d" ref))
      (add-default! io gd dir branch)
      (add-development! io gd dir branch))
    (git! io "clone" "--quiet" "--branch" branch (clone-url repository) dir)))

(defn clone!
  "Clones `repository` into its :dir in its :layout. Returns :cloned, or
  :exists when the directory already holds a clone. A clone that fails
  partway is removed, so the next run tries again instead of finding a
  clone without checkouts."
  [io {:keys [dir] :as repository}]
  (if (layout-on-disk io dir)
    :exists
    (do
      (ensure-empty! dir)
      (try
        (clone-into! io repository)
        (catch Exception e
          (fs/delete-tree dir)
          (throw e)))
      :cloned)))

(declare worktrees)

(defn- strays
  "The entries of the worktrees layout at `dir` that are neither its .git nor
  one of `checkouts`."
  [dir checkouts]
  (let [dir (fs/canonicalize dir)
        paths (set (map :path checkouts))]
    (remove #(or (= ".git" (str (fs/file-name %))) (paths %)) (map str (fs/list-dir dir)))))

(defn local-work
  "What deleting the clone at `dir` would lose: uncommitted changes or
  untracked files in a checkout, stash entries, and commits no remote-tracking
  branch holds, whether a branch, a tag, a note or a detached HEAD reaches
  them. A git call that fails counts as local work, so a clone git
  cannot read is never taken for an empty one. Ignored files do not count."
  [io dir]
  (let [run (fn [& args]
              (let [{:keys [exit out err]} (apply git io "-C" (str dir) args)]
                (if (zero? exit) {:lines (vec (lines out))} {:failed (str "git " (first args) " fails: " (str/trim err))})))
        worktrees-layout (= :worktrees (layout-on-disk io dir))
        checkouts (if worktrees-layout (map :path (worktrees io dir)) [(str dir)])
        beside (when worktrees-layout (strays dir (worktrees io dir)))
        dirty (for [checkout checkouts
                    :let [found (try (seq (changes io checkout :normal))
                                     (catch clojure.lang.ExceptionInfo e
                                       (or (not-empty (:err (ex-data e))) (ex-message e))))]
                    :when found]
                (if (string? found)
                  (str "git status fails in " checkout ": " found)
                  (str checkout " has uncommitted changes or untracked files")))
        stash-ref (run "for-each-ref" "refs/stash")
        stash (cond
                (:failed stash-ref) stash-ref
                (seq (:lines stash-ref)) (run "reflog" "show" "--format=%H" "refs/stash")
                :else {:lines []})
        unpushed (run "rev-list" "--exclude=refs/prefetch/*" "--exclude=refs/stash" "--all" "--not" "--remotes")]
    (cond-> (vec dirty)
      (seq beside) (conj (str dir " holds files outside its worktrees: " (str/join ", " (sort beside))))
      (:failed stash) (conj (:failed stash))
      (seq (:lines stash)) (conj (str (count (:lines stash)) " stash " (if (< 1 (count (:lines stash))) "entries" "entry")))
      (:failed unpushed) (conj (:failed unpushed))
      (seq (:lines unpushed)) (conj (str (count (:lines unpushed)) " commit" (when (< 1 (count (:lines unpushed))) "s") " on no remote-tracking branch")))))

(defn worktrees
  "The checkouts of the worktrees layout at `dir`: [{:path :branch}]."
  [io dir]
  (->> (str/split (git! io "--git-dir" (git-dir dir) "worktree" "list" "--porcelain") #"\n\n")
       (map (fn [entry]
              (let [fields (into {} (for [line (lines entry)]
                                      (let [[k v] (str/split line #" " 2)] [k (or v true)])))]
                {:path (get fields "worktree")
                 :branch (some-> (get fields "branch") (str/replace-first "refs/heads/" ""))
                 :bare (contains? fields "bare")
                 :prunable (contains? fields "prunable")})))
       (remove #(or (:bare %) (:prunable %)))
       vec))

(defn checkouts
  "The directories of every checkout of the clone at `dir`: its own and its
  linked worktrees for the plain layout, each worktree for the worktrees
  layout, and none when `dir` holds no clone."
  [io dir]
  (if (layout-on-disk io dir) (mapv :path (worktrees io dir)) []))

(defn- in-progress?
  "Whether a rebase, merge, cherry-pick or revert is in progress in
  `checkout`."
  [io checkout]
  (some #(fs/exists? (git! io "-C" checkout "rev-parse" "--path-format=absolute" "--git-path" %))
        ["rebase-merge" "rebase-apply" "MERGE_HEAD" "CHERRY_PICK_HEAD" "REVERT_HEAD"]))

(defn- local-paths
  "The paths with uncommitted changes in `checkout`, untracked ones included."
  [io checkout]
  (into #{} (comp (mapcat (fn [{:keys [path from]}] [path from])) (remove nil?)) (changes io checkout :all)))

(defn- ignored-in-the-way
  "The ignored files of `checkout` that `target` starts tracking, which a
  fast-forward or rebase onto it would overwrite. A `target` that is a range
  such as HEAD..branch names the change itself."
  [io checkout target]
  (let [incoming (changed-paths io checkout (if (str/includes? target "..") target (str "HEAD..." target)))]
    ;; every ignored file, intersected here: passed on the command line the
    ;; incoming paths could exceed the argument limit, and git would read
    ;; each as a pattern
    (when (seq incoming)
      (->> (str/split (git-out! io "-C" checkout "ls-files" "--others" "--ignored" "--exclude-standard" "-z") #"\u0000")
           (filter (set incoming))
           sort))))

(defn- target-of
  "The ref `branch` follows: its upstream, or for the default and the
  development branch without one, the default branch of origin."
  [io checkout branch default-branch]
  (let [upstream (git io "-C" checkout "rev-parse" "--abbrev-ref" "--symbolic-full-name" "@{upstream}")
        track (git! io "-C" checkout "for-each-ref" "--format=%(upstream:track)" (str "refs/heads/" branch))]
    (cond
      (= "[gone]" track) {:skip "its upstream is gone"}
      (zero? (:exit upstream)) {:target (str/trim (:out upstream))}
      (#{default-branch development} branch) {:target (str "origin/" default-branch)}
      :else {:skip "it has no upstream"})))

(defn- integrate!
  "Moves `checkout` onto `target`: a fast-forward when it has no commits of
  its own, else a rebase, which is aborted when it conflicts. Returns whether
  the branch moved."
  [io checkout ahead target]
  (if (zero? ahead)
    (zero? (:exit (git io "-C" checkout "merge" "--ff-only" "--quiet" target)))
    (or (zero? (:exit (git io "-C" checkout "rebase" "--quiet" target)))
        (do (git io "-C" checkout "rebase" "--abort") false))))

(defn- stash!
  "Stashes the uncommitted changes of `checkout`, untracked files included,
  and returns the stash commit, or nil when git found nothing to stash. The
  top of the stash is compared before and after, so an older entry is never
  taken for this one."
  [io checkout]
  (let [top #(rev io checkout "refs/stash")
        before (top)]
    (git! io "-C" checkout "stash" "push" "--include-untracked" "--quiet" "--message" "aro update")
    (let [after (top)]
      (when (and (seq after) (not= before after)) after))))

(defn- drop-stash!
  "Drops the stash entry `stash`, wherever it is in the list by now."
  [io checkout stash]
  (let [i (.indexOf ^java.util.List (lines (git! io "-C" checkout "stash" "list" "--format=%H")) stash)]
    (when-not (neg? i)
      (git! io "-C" checkout "stash" "drop" "--quiet" (str "stash@{" i "}")))))

(defn- unstash!
  "Applies `stash` with its staged changes; returns whether it applied cleanly."
  [io checkout stash]
  (zero? (:exit (git io "-C" checkout "stash" "apply" "--index" "--quiet" stash))))

(defn- roll-back!
  "Puts `checkout` back at `head` with the changes of `stash` as they were.
  The untracked files of the stash are removed first, since a failed apply
  may have restored some of them and git refuses to overwrite untracked
  files. On `head` the stash applies cleanly, because it was made there."
  [io checkout head stash]
  (git! io "-C" checkout "reset" "--hard" "--quiet" head)
  (when stash
    (when (rev io checkout (str stash "^3"))
      (doseq [file (remove str/blank? (str/split (git! io "-C" checkout "ls-tree" "-r" "-z" "--name-only" (str stash "^3")) #"\u0000"))]
        (fs/delete-if-exists (fs/path checkout file))))
    (when-not (unstash! io checkout stash)
      (throw (ex-info (str "the uncommitted changes could not be restored; they are kept in the stash as " stash)
                      {:aro/problem :stash :stash stash})))
    (drop-stash! io checkout stash)))

(defn sync-checkout!
  "Brings the branch checked out at `checkout` up to its target without
  losing uncommitted work: the changes are stashed, the branch fast-forwards
  or rebases its own commits onto the target, and the changes are applied
  again. When the rebase or the reapplied changes conflict, the checkout goes
  back to the commit it was on with its changes as they were. Returns
  {:status :current|:updated|:skipped :message}."
  [io checkout default-branch]
  (let [branch (current-branch io checkout)
        skip (fn [why] {:status :skipped :message (str (or branch "HEAD") " left as it is: " why)})]
    (cond
      (nil? branch) (skip "detached")
      (in-progress? io checkout) (skip "a merge or rebase is in progress")
      :else
      (let [{:keys [target] :as followed} (target-of io checkout branch default-branch)]
        (cond
          (:skip followed) (skip (:skip followed))
          (nil? (rev io checkout (str target "^{commit}"))) (skip (str target " does not exist"))
          :else
          (let [[ahead behind] (map parse-long (str/split (git! io "-C" checkout "rev-list" "--left-right" "--count" (str "HEAD..." target)) #"\s+"))]
            (cond
              (zero? behind)
              {:status :current :message (str branch " is up to date with " target)}

              (seq (ignored-in-the-way io checkout target))
              (skip (str target " starts tracking ignored files it would overwrite: " (str/join ", " (ignored-in-the-way io checkout target))))

              :else
              (let [head (rev! io checkout "HEAD")
                    changed (local-paths io checkout)
                    stash (when (seq changed) (stash! io checkout))
                    moved (try (integrate! io checkout ahead target)
                               (catch Exception e (roll-back! io checkout head stash) (throw e)))
                    moved-message (if (zero? ahead)
                                    (str branch " fast-forwarded " behind " commits to " target)
                                    (str branch " rebased " ahead " commits onto " target))]
                (cond
                  (not moved)
                  (do (roll-back! io checkout head stash)
                      (skip (str "rebasing its " ahead " commits onto " target " conflicts")))

                  (or (nil? stash) (unstash! io checkout stash))
                  (do (when stash (drop-stash! io checkout stash))
                      {:status :updated :message moved-message})

                  :else
                  (let [incoming (set (changed-paths io checkout (str head "..." target)))]
                    (roll-back! io checkout head stash)
                    (skip (str "its uncommitted changes to " (str/join ", " (sort (filter incoming changed)))
                               " conflict with " target))))))))))))

(defn fetch!
  "Fetches origin into the clone at `dir`. Returns nil, or {:status :failed
  :message} when the fetch fails."
  [io dir]
  (let [{:keys [exit err]} (git io "--git-dir" (git-dir dir) "fetch" "--prune" "--quiet" "--no-recurse-submodules" "origin")]
    (when-not (zero? exit)
      {:status :failed :message (str "fetch failed: " (str/trim err))})))

(defn update!
  "Removes the push URLs of origin in the clone of `repository`, fetches it
  and syncs each of its checkouts. Returns
  {:status :missing|:failed|:done :message :checkouts [result]}."
  [io {:keys [dir branch]}]
  (if-let [layout (layout-on-disk io dir)]
    (do (remove-push-urls! io dir)
        (or (fetch! io dir)
            {:status :done
             :checkouts (vec (for [checkout (if (= :plain layout) [(str dir)] (map :path (worktrees io dir)))]
                               (assoc (try (sync-checkout! io checkout branch)
                                           (catch Exception e {:status :failed :message (ex-message e)}))
                                      :checkout checkout)))}))
    {:status :missing :message "not cloned"}))

(defn- remote-refs
  "The refs of `url` matching `patterns`: {:refs {ref sha}}, or {:failed
  message} when `url` cannot be read."
  [io gd url & patterns]
  (let [{:keys [exit out err]} (apply git io "--git-dir" gd "ls-remote" "--refs" url patterns)]
    (if (zero? exit)
      {:refs (into {} (for [line (lines out)] (vec (reverse (str/split line #"\s+" 2)))))}
      {:failed (str/trim err)})))

(defn- object?
  "Whether the repository `gd` holds the object `sha`."
  [io gd sha]
  (zero? (:exit (git io "--git-dir" gd "cat-file" "-e" sha))))

(defn branch-state
  "How the commit `mirror` of a mirror's branch relates to `origin`, the
  commit of origin's: :missing without one, else :equal, :behind, :ahead or
  :diverged. Both commits must be in the clone at `gd`."
  [io gd origin mirror]
  (cond
    (nil? mirror) :missing
    (= origin mirror) :equal
    (ancestor? io gd mirror origin) :behind
    (ancestor? io gd origin mirror) :ahead
    :else :diverged))

(defn tag-plan
  "The tags of `origin-tags` to push to a mirror holding `mirror-tags`, both
  {ref sha}: {:push {ref sha}} for those the mirror lacks, and :differ
  [{:ref :origin :mirror}] for those it holds at another object, which are
  never overwritten."
  [origin-tags mirror-tags]
  {:push (into (sorted-map) (remove (comp (set (keys mirror-tags)) key)) origin-tags)
   :differ (vec (for [[ref sha] (sort origin-tags)
                      :let [theirs (get mirror-tags ref)]
                      :when (and theirs (not= sha theirs))]
                  {:ref ref :origin sha :mirror theirs}))})

(defn- fetch-mirror-branch!
  "Fetches `branch` of `mirror` into the clone at `gd` through a private
  ref, which is deleted again so that no ref keeps the mirror's commits.
  Returns {:sha} of the fetched commit, or {:failed message}."
  [io gd n mirror branch]
  (let [private (str "refs/aro/mirrors/" n "/" branch)
        {:keys [exit err]} (git io "--git-dir" gd "fetch" "--quiet" "--no-tags" "--no-recurse-submodules" "--no-write-fetch-head"
                                mirror (str "+refs/heads/" branch ":" private))]
    (if (zero? exit)
      (let [sha (rev! io gd private)]
        (git! io "--git-dir" gd "update-ref" "-d" private)
        {:sha sha})
      {:failed (str/trim err)})))

(defn- push-refs!
  "Pushes `refs`, {ref sha}, to `url` without forcing any of them and
  without running the clone's hooks. Returns nil, or the error of git."
  [io gd url refs]
  (when (seq refs)
    (let [{:keys [exit err]} (apply git io "--git-dir" gd "push" "--quiet" "--no-verify" url
                                    (for [[ref sha] refs] (str sha ":" ref)))]
      (when-not (zero? exit) (str/trim err)))))

(defn- short-ref
  "`ref` without its refs/heads/ or refs/tags/ prefix."
  [ref]
  (str/replace ref #"^refs/(heads|tags)/" ""))

(defn- sync-branch!
  "Brings `branch` of `mirror` to `origin` by creating or fast-forwarding it,
  and leaves a mirror that is ahead or has diverged as it is."
  [io gd n mirror branch origin mirror-sha]
  (let [{:keys [sha failed]} (if (or (nil? mirror-sha) (object? io gd mirror-sha))
                               {:sha mirror-sha}
                               (fetch-mirror-branch! io gd n mirror branch))
        warn (fn [& parts] {:status :warned :message (str/join parts)})
        [state compare-failed] (when-not failed
                                 (try [(branch-state io gd origin sha)]
                                      (catch clojure.lang.ExceptionInfo e [:failed (ex-message e)])))
        pushed (fn [message]
                 (if-let [err (push-refs! io gd mirror {(str "refs/heads/" branch) origin})]
                   (warn "pushing " branch " to " mirror " failed: " err)
                   {:status :updated :message message}))]
    (case state
      nil (warn "fetching " branch " of " mirror " failed: " failed)
      :failed (warn "comparing " branch " of " mirror " with origin's failed: " compare-failed)
      :equal nil
      :missing (pushed (str "created " branch " on " mirror " at " origin))
      :behind (pushed (str "fast-forwarded " branch " on " mirror " from " sha " to " origin))
      :ahead (warn branch " on " mirror " left as it is: its " sha " is ahead of origin's " origin)
      :diverged (warn branch " on " mirror " left as it is: its " sha " and origin's " origin " have diverged"))))

(defn- sync-tags!
  "Pushes the tags of `origin-tags` that `mirror-tags` lacks to `mirror` and
  reports those it holds at another object."
  [io gd mirror origin-tags mirror-tags]
  (let [{:keys [push differ]} (tag-plan origin-tags mirror-tags)
        err (push-refs! io gd mirror push)]
    (concat
     (cond
       err [{:status :warned :message (str "pushing " (count push) " tags to " mirror " failed: " err)}]
       (seq push) [{:status :updated :message (str "pushed " (count push) (if (= 1 (count push)) " tag" " tags") " to " mirror)}])
     (for [d differ]
       {:status :warned
        :message (str "tag " (short-ref (:ref d)) " on " mirror " left as it is: it points at " (:mirror d) ", origin's at " (:origin d))}))))

(defn- sync-mirror!
  "Brings `mirror`, the `n`th mirror of the clone at `gd`, up to origin's
  `branch` at `origin` and its `origin-tags`. A mirror starting with `-`
  is never handed to git, which would read it as an option such as
  --upload-pack, and is warned about. Returns [{:status :updated|:warned
  :message :mirror}]."
  [io gd n mirror branch origin origin-tags]
  (let [operand? (try (bgit/operand mirror) true (catch clojure.lang.ExceptionInfo _ false))
        {:keys [refs failed]} (if operand?
                                (remote-refs io gd mirror (str "refs/heads/" branch) "refs/tags/*")
                                {:failed "it starts with -, which git reads as an option"})]
    (mapv #(assoc % :mirror mirror)
          (if failed
            [{:status :warned :message (str mirror " cannot be reached: " failed)}]
            (let [mirror-tags (into {} (filter (comp #(str/starts-with? % "refs/tags/") key)) refs)]
              (concat (remove nil? [(sync-branch! io gd n mirror branch origin (get refs (str "refs/heads/" branch)))])
                      (sync-tags! io gd mirror origin-tags mirror-tags)))))))

(defn- origin-tags!
  "The tags of origin, {ref sha}, with their objects fetched into the clone
  at `gd` where it lacks them, or {:failed message}."
  [io gd]
  (let [{:keys [refs failed] :as result} (remote-refs io gd "origin" "refs/tags/*")]
    (if failed
      result
      (let [missing (remove (partial object? io gd) (distinct (vals refs)))
            {:keys [exit err]} (if (seq missing)
                                 (apply git io "--git-dir" gd "fetch" "--quiet" "--no-tags" "--no-recurse-submodules" "--no-write-fetch-head" "origin" missing)
                                 {:exit 0})]
        (if (zero? exit) {:refs refs} {:failed (str "fetching the tags of origin failed: " (str/trim err))})))))

(defn sync-mirrors!
  "Pushes the commit origin's default branch is at in the clone of
  `repository`, and origin's tags, to each of its :mirrors. No push is
  forced: a mirror whose branch is ahead or has diverged, or that holds a
  tag at another object, keeps it and is warned about, as is a mirror that
  cannot be reached or rejects the push. Returns {:status :missing|:done
  :message :mirrors [{:status :updated|:warned :message :mirror}]}."
  [io {:keys [dir branch mirrors]}]
  (cond
    (empty? mirrors) {:status :done :mirrors []}
    (not (layout-on-disk io dir)) {:status :missing :message "not cloned"}
    :else
    (let [gd (git-dir dir)
          origin (rev io gd (str "refs/remotes/origin/" branch "^{commit}"))
          warned (fn [message] {:status :done :mirrors [{:status :warned :message message}]})]
      (if (str/blank? origin)
        (warned (str "origin/" branch " does not exist, so no mirror is synced"))
        (let [{:keys [refs failed]} (origin-tags! io gd)]
          (if failed
            (warned failed)
            {:status :done
             :mirrors (vec (mapcat (fn [n mirror] (sync-mirror! io gd n mirror branch origin refs))
                                   (range) mirrors))}))))))

(def schedules #{"hourly" "daily" "weekly"})

(defn maintain!
  "Runs git's maintenance tasks for `schedule`, one of `schedules`, in the
  clone of `repository`. The tasks are those of the incremental strategy,
  because without a strategy a scheduled run has none, minus prefetch:
  `update!` does the fetching, and an hourly fetch of every clone would
  multiply the traffic by the number of clones. Returns
  {:status :missing|:failed|:done :message}."
  [io {:keys [dir]} schedule]
  (if (layout-on-disk io dir)
    (let [{:keys [exit err]} (git io "--git-dir" (git-dir dir) "-c" "maintenance.strategy=incremental"
                                  "-c" "maintenance.prefetch.enabled=false" "maintenance" "run" (str "--schedule=" schedule) "--quiet")]
      (if (zero? exit)
        {:status :done :message (str schedule " maintenance done")}
        {:status :failed :message (str schedule " maintenance failed: " (str/trim err))}))
    {:status :missing :message "not cloned"}))

(defn- checked-out
  "The branches some worktree of the clone at `dir` has checked out; for a
  plain clone that is its own checkout and its linked worktrees."
  [io dir]
  (set (keep :branch (worktrees io dir))))

(def shells
  "Programs that may sit in a checkout at a prompt without holding it: a
  shell idle at its prompt picks up the switched branch with its next
  command."
  #{"bash" "zsh" "fish" "sh" "dash" "ksh" "nu" "xonsh" "elvish"})

(defn- proc-processes
  "The processes of /proc as [{:pid :command :cwd}], or nil where there is no
  /proc. A process whose working directory is unreadable, such as one of
  another user, has no :cwd. slurp cannot read the files of /proc, whose
  size reads as zero, so they are read whole."
  []
  (when (fs/directory? "/proc")
    (vec (for [entry (fs/list-dir "/proc")
               :let [pid (parse-long (str (fs/file-name entry)))]
               :when pid]
           {:pid pid
            :command (try (str/trim (String. (java.nio.file.Files/readAllBytes (fs/path entry "comm")))) (catch Exception _ nil))
            :cwd (try (str (fs/read-link (fs/path entry "cwd"))) (catch Exception _ nil))}))))

(defn- busy
  "Why `checkout` is in use, or nil: a process other than an idle shell, aro
  and its git calls has its working directory in it. Without a process list
  the checkout counts as in use."
  [io checkout]
  (if-let [processes ((:processes io proc-processes))]
    (let [root (str (fs/canonicalize checkout))
          own (into #{(.pid (java.lang.ProcessHandle/current))}
                    (map #(.pid ^java.lang.ProcessHandle %))
                    (iterator-seq (.iterator (.descendants (java.lang.ProcessHandle/current)))))
          inside? #(or (= root %) (str/starts-with? % (str root "/")))
          holders (for [{:keys [pid command cwd]} processes
                        :when (and cwd (inside? cwd) (not (own pid)) (not (shells command)))]
                    (str command " (" pid ")"))]
      (when (seq holders)
        (str (str/join ", " (sort holders)) " " (if (next holders) "run" "runs") " in it")))
    "the running processes cannot be listed"))

(defn- last-moved
  "When HEAD of `checkout` last moved, in seconds since the epoch: its newest
  reflog entry, else the commit time of HEAD."
  [io checkout]
  (let [{:keys [exit out]} (git io "-C" checkout "reflog" "show" "-1" "--date=unix" "--format=%gd" "HEAD")]
    (or (when (zero? exit) (some->> out (re-find #"\{(\d+)\}") second parse-long))
        (parse-long (git! io "-C" checkout "log" "-1" "--format=%ct" "HEAD")))))

(defn- lacking
  "How many commits of `ref` carry a change `target` lacks, in the
  repository git reaches with the arguments `at`. A commit whose patch
  `target` holds under another id, as a rebasing merge queue lands it, does
  not count. Every merge commit counts, since git cherry passes over merges
  and a merge can hold a conflict resolution found nowhere else."
  [io at ref target]
  (+ (count (filter #(str/starts-with? % "+") (lines (apply git! io (concat at ["cherry" target ref])))))
     (count (lines (apply git! io (concat at ["rev-list" "--merges" (str target ".." ref) "--"]))))))

(defn- merged-into?
  "Whether `branch` of `checkout` was merged into `target`. When `target`
  holds its tip, the branch must carry work of its own that got there, or
  the merge must have left a trace: its reflog shows commits made on it;
  else a merge commit put the tip off the first-parent history of
  `target`, or the upstream of the branch is gone. A branch started from
  the default branch and only fast-forwarded since has none of these, so
  it never counts as merged. When `target` lacks the tip, the branch counts
  as merged once `target` holds the patch of each of its commits, see
  `lacking`."
  [io checkout branch target]
  (let [ref (str "refs/heads/" branch)
        tip (rev! io checkout ref)]
    (if-not (ancestor? io checkout tip target)
      (zero? (lacking io ["-C" checkout] ref target))
      (or (some #(re-find #"^(commit|cherry-pick|revert)" %)
                (lines (:out (git io "-C" checkout "reflog" "show" "--format=%gs" ref))))
          (= "[gone]" (git! io "-C" checkout "for-each-ref" "--format=%(upstream:track)" ref))
          (not (some #{tip} (lines (git! io "-C" checkout "rev-list" "--first-parent" target "--not" (str tip "^@")))))))))

(defn- home-branch
  "The branch `checkout` returns to once its branch is merged: the default
  branch for a plain clone, and in the worktrees layout the branch the
  worktree is named after, when it exists."
  [io layout checkout default-branch]
  (if (= :plain layout)
    default-branch
    (let [name (str (fs/file-name checkout))]
      (when (rev io checkout (str "refs/heads/" name))
        name))))

(defn switch-merged!
  "Moves `checkout` from a branch origin merged into `default-branch` back to
  its home branch, see `home-branch`, and brings that up to date as `aro
  update` does, so pruning can delete the merged branch. The checkout stays
  as it is during a merge or rebase, with uncommitted changes to tracked
  files, when another worktree has the home branch checked out, when the
  switch would overwrite ignored files, while a process other than an idle
  shell works in it, or when its HEAD moved within the last `quiet-seconds`.
  With `dry-run`, nothing changes. Returns nil when the checkout is not on a
  merged branch, else {:status :switched|:skipped :branch :tip :message}."
  [io layout dir checkout default-branch dry-run quiet-seconds]
  (let [branch (current-branch io checkout)
        home (home-branch io layout checkout default-branch)
        target (str "refs/remotes/origin/" default-branch)
        where (str (fs/file-name checkout))]
    (when (and branch home (not= branch home) (not= branch development) (not= branch default-branch)
               (rev io checkout target)
               (merged-into? io checkout branch target))
      (let [tip (subs (rev! io checkout "HEAD") 0 12)
            home-ref (str "refs/heads/" home)
            has-home (some? (rev io checkout home-ref))
            skip (fn [why] {:status :skipped :branch branch :tip tip
                            :message (str where " stays on " branch ", which origin merged: " why)})
            others (set (for [{:keys [path branch]} (worktrees io dir)
                              :when (not= (fs/canonicalize path) (fs/canonicalize checkout))]
                          branch))
            idle (- (quot (System/currentTimeMillis) 1000) (last-moved io checkout))]
        (cond
          (in-progress? io checkout) (skip "a merge or rebase is in progress")
          (others home) (skip (str home " is checked out in another worktree"))
          (seq (changes io checkout :no)) (skip "it has uncommitted changes")
          (and has-home (seq (ignored-in-the-way io checkout (str "HEAD.." home-ref))))
          (skip (str home " tracks ignored files the switch would overwrite: " (str/join ", " (ignored-in-the-way io checkout (str "HEAD.." home-ref)))))
          (busy io checkout) (skip (busy io checkout))
          (< idle quiet-seconds) (skip (str "its HEAD moved " (quot idle 3600) " hours ago, within the last " (quot quiet-seconds 3600)))
          dry-run {:status :switched :branch branch :tip tip :message (str "would switch " where " from " branch " to " home)}
          :else
          (do (when-not has-home
                (git! io "-C" checkout "branch" "--quiet" "--track" home (str "origin/" default-branch)))
              (let [{:keys [exit err]} (git io "-C" checkout "switch" "--quiet" home)]
                (if-not (zero? exit)
                  (skip (str "git switch failed: " (str/trim err)))
                  (let [{:keys [message]} (sync-checkout! io checkout default-branch)]
                    {:status :switched :branch branch :tip tip
                     :message (str "switched " where " from " branch " to " home "; " message)})))))))))

(defn prune-branches!
  "Deletes the local branches of the clone of `repository` whose changes the
  default branch of origin holds, keeping the default branch, development
  and every branch a checkout has checked out. A branch counts as merged
  when origin holds its tip or, as a rebasing merge queue lands commits
  under new ids, the patch of each of its commits, see `lacking`. A
  worktree whose directory is gone no longer keeps its branch: git refuses
  to delete a branch any registered worktree holds, so those registrations
  are pruned first. Every other branch is kept and reported with the number
  of commits origin lacks. With `switch-merged`, each checkout on a merged
  branch first returns to its home branch, see `switch-merged!`, unless its
  HEAD moved within the last `quiet-seconds`. With `dry-run`, nothing
  changes. Returns
  {:status :missing|:failed|:done :message :switches [{:status :branch :tip
  :message}] :deleted [branch] :tips {branch sha} :kept [{:branch :message}]}."
  [io {:keys [dir branch]} dry-run & {:keys [switch-merged quiet-seconds] :or {quiet-seconds 0}}]
  (if-let [layout (layout-on-disk io dir)]
    (let [gd (git-dir dir)
          target (str "refs/remotes/origin/" branch)
          ready (some? (rev io gd target))
          _ (when-not dry-run (git! io "--git-dir" gd "worktree" "prune"))
          checkouts (if (= :plain layout) [(str dir)] (map :path (worktrees io dir)))
          switches (when (and switch-merged ready)
                     (vec (keep #(try (switch-merged! io layout dir % branch dry-run quiet-seconds)
                                      (catch Exception e {:status :skipped :message (str (fs/file-name %) ": " (ex-message e))}))
                                checkouts)))
          default branch
          protected (reduce disj (into #{default development} (checked-out io dir))
                            (when dry-run (keep #(when (= :switched (:status %)) (:branch %)) switches)))]
      (if-not ready
        {:status :failed :message (str "origin/" default " does not exist")}
        (let [local (for [line (lines (git! io "--git-dir" gd "for-each-ref" "--format=%(refname:lstrip=2)%00%(upstream)%00%(upstream:track)" "refs/heads"))
                          :let [[name upstream track] (str/split line #"\u0000" -1)]
                          :when (not (protected name))]
                      {:name name
                       :upstream (cond (= "[gone]" track) :gone (str/blank? upstream) :none :else :present)
                       :lacking (lacking io ["--git-dir" gd] (str "refs/heads/" name) target)})
              {deleted true others false} (group-by #(zero? (:lacking %)) local)
              tips (into {} (for [{:keys [name]} deleted]
                              [name (subs (rev! io gd (str "refs/heads/" name)) 0 12)]))]
          (when-not dry-run
            (doseq [{:keys [name]} deleted]
              (git! io "--git-dir" gd "branch" "--delete" "--force" name)))
          {:status :done
           :switches (or switches [])
           :deleted (mapv :name deleted)
           :tips tips
           :kept (vec (for [{:keys [name upstream lacking]} others]
                        {:branch name
                         :message (str (case upstream
                                         :gone "its upstream is gone and it holds "
                                         :none "it has no upstream and holds "
                                         :present "it holds ")
                                       lacking (if (= 1 lacking) " commit" " commits")
                                       " origin/" default " lacks")}))})))
    {:status :missing :message "not cloned"}))

(defn- move-children!
  "Moves every entry of the directory `from` into the directory `to`."
  [from to]
  (doseq [child (fs/list-dir from)]
    (fs/move child (fs/path to (fs/file-name child)))))

(defn- worktree-admin-dir
  "The directory in the common git dir that `checkout`'s .git file names."
  [checkout]
  (str/trim (str/replace-first (slurp (str (fs/path checkout ".git"))) #"^gitdir:\s*" "")))

(defn- branch-dir
  "The worktree directory name of `branch`, its slashes made dashes."
  [branch]
  (str/replace branch "/" "-"))

(defn to-worktrees!
  "Turns the plain clone at `dir` into the worktrees layout. The checkout
  moves as it is, uncommitted changes, ignored files and index included,
  into a worktree named after its branch; worktrees for `default-branch` and
  development are added beside it."
  [io dir default-branch]
  (let [dir (str (fs/canonicalize dir))
        branch (current-branch io dir)
        parking (str dir ".aro-layout")]
    (when-not (= :plain (layout-on-disk io dir))
      (throw (ex-info (str dir " is not a plain clone") {:aro/problem :layout})))
    (when-not branch
      (throw (ex-info (str dir " has a detached HEAD; check out a branch first") {:aro/problem :layout})))
    (when (in-progress? io dir)
      (throw (ex-info (str dir " has a merge or rebase in progress") {:aro/problem :layout})))
    (when (fs/exists? (fs/path dir ".gitmodules"))
      (throw (ex-info (str dir " has submodules, which aro does not move") {:aro/problem :layout})))
    (when (fs/exists? parking)
      (throw (ex-info (str parking " exists; remove it first") {:aro/problem :layout})))
    (fs/move dir parking)
    (fs/create-dirs dir)
    (fs/move (fs/path parking ".git") (fs/path dir ".git"))
    (let [gd (git-dir dir)
          checkout (str (fs/path dir (branch-dir branch)))
          index (fs/path gd "index")]
      (git! io "--git-dir" gd "config" "core.bare" "true")
      (git! io "--git-dir" gd "config" "core.logallrefupdates" "true")
      (git! io "--git-dir" gd "worktree" "add" "--no-checkout" checkout branch)
      (when (fs/exists? index)
        (fs/move index (fs/path (worktree-admin-dir checkout) "index") {:replace-existing true}))
      (move-children! parking checkout)
      (fs/delete parking)
      (let [checked-out (set (map :branch (worktrees io dir)))]
        (when-not (checked-out default-branch) (add-default! io gd dir default-branch))
        (when-not (checked-out development) (add-development! io gd dir default-branch)))
      checkout)))

(defn to-plain!
  "Turns the worktrees layout at `dir` into a plain clone of the worktree of
  `keep`. The other worktrees are removed and their branches remain. A
  worktree to remove that holds uncommitted changes, untracked or ignored
  files refuses the switch before anything changes, since removing it would
  delete them."
  [io dir keep]
  (let [dir (str (fs/canonicalize dir))]
    (when-not (= :worktrees (layout-on-disk io dir))
      (throw (ex-info (str dir " is not in the worktrees layout") {:aro/problem :layout})))
    (let [gd (git-dir dir)
          all (worktrees io dir)
          kept (or (first (filter #(= keep (:branch %)) all))
                   (throw (ex-info (str "no worktree of " dir " has " keep " checked out") {:aro/problem :layout})))
          others (remove #{kept} all)
          strays (strays dir all)]
      (when-not (= dir (str (fs/parent (:path kept))))
        (throw (ex-info (str (:path kept) " is not directly inside " dir) {:aro/problem :layout})))
      (when (seq strays)
        (throw (ex-info (str dir " holds files outside its worktrees: " (str/join ", " (sort strays))) {:aro/problem :layout})))
      (when (in-progress? io (:path kept))
        (throw (ex-info (str (:path kept) " has a merge or rebase in progress") {:aro/problem :layout})))
      (when-let [held (seq (for [{:keys [path]} others
                                 file (concat (for [{:keys [status from] changed :path} (changes io path :all)]
                                                (str status " " (when from (str from " -> ")) changed))
                                              (map #(str "!! " %) (remove str/blank? (str/split-lines (git! io "-C" path "ls-files" "--others" "--ignored" "--exclude-standard" "--directory")))))]
                             (str path ": " file)))]
        (throw (ex-info (str dir " has worktrees whose files removing them would delete:\n  " (str/join "\n  " held))
                        {:aro/problem :layout})))
      (when-let [detached (seq (for [{:keys [path]} others
                                     :when (seq (lines (git! io "-C" path "rev-list" "HEAD" "--not" "--branches" "--remotes")))]
                                 path))]
        (throw (ex-info (str dir " has worktrees whose HEAD holds commits no branch holds: " (str/join ", " detached))
                        {:aro/problem :layout})))
      (doseq [{:keys [path]} others]
        (git! io "--git-dir" gd "worktree" "remove" path))
      (let [checkout (:path kept)
            admin (worktree-admin-dir checkout)
            parking (str (fs/path dir ".aro-layout"))]
        (when (fs/exists? (fs/path admin "index"))
          (fs/copy (fs/path admin "index") (fs/path gd "index") {:replace-existing true}))
        (git! io "--git-dir" gd "symbolic-ref" "HEAD" (str "refs/heads/" keep))
        (git! io "--git-dir" gd "config" "core.bare" "false")
        (fs/delete (fs/path checkout ".git"))
        (fs/move checkout parking)
        (move-children! parking dir)
        (fs/delete parking)
        (fs/delete-tree admin)
        (git! io "-C" dir "worktree" "prune")
        dir))))
