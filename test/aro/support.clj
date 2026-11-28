;; SPDX-FileCopyrightText: The aro Authors
;; SPDX-License-Identifier: 0BSD

(ns aro.support
  (:require [babashka.fs :as fs]
            [briko.git :as bgit]
            [clojure.string :as str]))

(def ^:dynamic *root* nil)

(defn path
  "The path of `parts` below this test's directory."
  [& parts]
  (str (apply fs/path *root* parts)))

(defn git-env
  "The variables that make git read only this test's own config."
  []
  {"GIT_CONFIG_GLOBAL" (path "gitconfig") "GIT_CONFIG_NOSYSTEM" "1"})

(defn io
  "The `io` of aro.git for this test: the real git, reading only this
  test's own config, and `more` merged over it."
  ([] (io {}))
  ([more] (merge {:extra-env (git-env)} more)))

(defn with-root
  "Runs `f` in a fresh directory, with git reading only a config of this
  test's own, so commits need no signing key and identity of the machine."
  [f]
  (let [root (str (fs/canonicalize (fs/create-temp-dir {:prefix "aro-test"})))
        gitconfig (str (fs/path root "gitconfig"))]
    (spit gitconfig "[user]\n\tname = aro\n\temail = aro@example.org\n[init]\n\tdefaultBranch = main\n[commit]\n\tgpgsign = false\n[advice]\n\tdetachedHead = false\n")
    (try
      (binding [*root* root]
        (f))
      (finally (fs/delete-tree root)))))

(defn git
  "Runs git in `dir` and returns its trimmed output, throwing on failure."
  [dir & args]
  (str/trimr (bgit/git! (mapv str args) {:dir (str dir) :extra-env (git-env)})))

(defn commit!
  "Writes `files`, {relative-path content}, in `dir` and commits them."
  [dir message files]
  (doseq [[file content] files]
    (fs/create-dirs (fs/parent (fs/path dir file)))
    (spit (str (fs/path dir file)) content))
  (git dir "add" "--all")
  (git dir "commit" "--quiet" "--message" message))

(defn upstream!
  "A bare repository at `name`.git whose main holds `files`, and a work
  clone of it at `name`-work for pushing more commits."
  [name files]
  (let [bare (path (str name ".git"))
        work (path (str name "-work"))]
    (git *root* "init" "--quiet" "--bare" bare)
    (git *root* "clone" "--quiet" bare work)
    (commit! work "initial" files)
    (git work "push" "--quiet" "origin" "main")
    {:url bare :work work}))

(defn push!
  "Commits `files` with `message` in the :work clone of an upstream and pushes
  them to its main."
  [{:keys [work]} message files]
  (commit! work message files)
  (git work "push" "--quiet" "origin" "main"))
