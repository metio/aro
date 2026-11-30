;; SPDX-FileCopyrightText: The aro Authors
;; SPDX-License-Identifier: 0BSD

(ns aro.orphans-test
  (:require [aro.git :as git]
            [aro.orphans :as orphans]
            [aro.support :as s :refer [path]]
            [babashka.fs :as fs]
            [clojure.test :refer [deftest is testing use-fixtures]]))

(use-fixtures :each s/with-root)

(defn- clone!
  "Clones `upstream` to the directory `segments` name below git, returned
  as its path."
  [upstream & segments]
  (let [dir (apply path "git" segments)]
    (fs/create-dirs (fs/parent dir))
    (s/git s/*root* "clone" "--quiet" (:url upstream) dir)
    dir))

(deftest orphans-are-the-clones-no-repository-or-group-names
  (let [upstream (s/upstream! "app" {"README" "hello\n"})
        managed (clone! upstream "example.org" "team" "app")
        _ (clone! upstream "example.org" "notes" "inside")
        orphan (clone! upstream "example.org" "old" "app")
        config {:git-root (path "git") :groups [{:id "g" :dirs [(path "git" "example.org" "notes")]}]}]
    (fs/create-dirs (path "git" "example.org" "empty"))
    (is (= [orphan] (orphans/orphans (s/io) config [{:dir managed}])))))

(deftest a-linked-worktree-of-a-managed-clone-is-no-orphan
  (let [upstream (s/upstream! "app" {"README" "hello\n" ".gitignore" ".env\n"})
        managed (clone! upstream "example.org" "team" "app")
        worktree (path "git" "example.org" "team" "app-feature")
        orphan (clone! upstream "example.org" "old" "app")
        orphan-worktree (path "git" "example.org" "old" "app-feature")]
    (s/git managed "worktree" "add" "--quiet" "-b" "feature" worktree)
    (s/git orphan "worktree" "add" "--quiet" "-b" "feature" orphan-worktree)
    (spit (path "git" "example.org" "team" "app-feature" ".env") "SECRET=1\n")
    (is (= [orphan orphan-worktree] (orphans/orphans (s/io) {:git-root (path "git")} [{:dir managed}])))))

(deftest orphans-skip-files-and-links-in-the-git-root
  (let [upstream (s/upstream! "app" {"README" "hello\n"})
        outside (path "outside")
        _ (s/git s/*root* "clone" "--quiet" (:url upstream) outside)
        orphan (clone! upstream "example.org" "old" "app")]
    (spit (path "git" "README") "notes\n")
    (fs/create-sym-link (path "git" "link") outside)
    (is (= [orphan] (orphans/orphans (s/io) {:git-root (path "git")} [])))))

(deftest removing-keeps-clones-with-local-work
  (let [upstream (s/upstream! "app" {"README" "hello\n"})
        root (path "git")]
    (testing "a clone origin holds entirely goes, with the directories it leaves empty"
      (let [dir (clone! upstream "example.org" "old" "deep" "app")]
        (is (= {:status :removed} (orphans/remove! (s/io) dir root)))
        (is (not (fs/exists? (path "git" "example.org"))))
        (is (fs/exists? root))))
    (testing "untracked files"
      (let [dir (clone! upstream "a" "untracked")]
        (spit (path "git" "a" "untracked" "notes") "mine\n")
        (is (= :kept (:status (orphans/remove! (s/io) dir root))))
        (is (fs/exists? dir))))
    (testing "untracked files the clone's config hides from git status"
      (let [dir (clone! upstream "a" "hidden")]
        (s/git dir "config" "status.showUntrackedFiles" "no")
        (spit (path "git" "a" "hidden" "notes") "mine\n")
        (is (= [(str dir " has uncommitted changes or untracked files")]
               (:reasons (orphans/remove! (s/io) dir root))))
        (is (fs/exists? (path "git" "a" "hidden" "notes")))))
    (testing "commits on no remote"
      (let [dir (clone! upstream "a" "ahead")]
        (spit (path "git" "a" "ahead" "README") "changed\n")
        (s/git dir "commit" "--quiet" "--all" "--message" "mine")
        (is (= ["1 commit on no remote-tracking branch"] (:reasons (orphans/remove! (s/io) dir root))))))
    (testing "commits only a detached HEAD holds"
      (let [dir (clone! upstream "a" "detached")]
        (s/git dir "checkout" "--quiet" "--detach")
        (spit (path "git" "a" "detached" "README") "changed\n")
        (s/git dir "commit" "--quiet" "--all" "--message" "mine")
        (is (= :kept (:status (orphans/remove! (s/io) dir root))))))
    (testing "commits only a detached worktree of the worktrees layout holds"
      (let [r {:id "example.org:team/detached" :url (:url upstream) :dir (path "git" "d" "detached") :layout :worktrees :branch "main"}
            development (path "git" "d" "detached" "development")]
        (git/clone! (s/io) r)
        (s/git development "checkout" "--quiet" "--detach")
        (spit (path "git" "d" "detached" "development" "README") "changed\n")
        (s/git development "commit" "--quiet" "--all" "--message" "mine")
        (is (= :kept (:status (orphans/remove! (s/io) (:dir r) root))))))
    (testing "stash entries"
      (let [dir (clone! upstream "a" "stashed")]
        (spit (path "git" "a" "stashed" "README") "changed\n")
        (s/git dir "stash" "--quiet")
        (is (= ["1 stash entry"] (:reasons (orphans/remove! (s/io) dir root))))))
    (testing "a repository without remote"
      (let [dir (path "git" "a" "local")]
        (fs/create-dirs dir)
        (s/git dir "init" "--quiet" "--initial-branch" "main")
        (spit (path "git" "a" "local" "README") "x\n")
        (s/git dir "add" "README")
        (s/git dir "commit" "--quiet" "--message" "first")
        (is (= :kept (:status (orphans/remove! (s/io) dir root))))))
    (testing "a clean clone of the worktrees layout goes"
      (let [r {:id "example.org:team/clean" :url (:url upstream) :dir (path "git" "c" "clean") :layout :worktrees :branch "main"}]
        (git/clone! (s/io) r)
        (is (= {:status :removed} (orphans/remove! (s/io) (:dir r) root)))))
    (testing "a stash of the worktrees layout"
      (let [r {:id "example.org:team/stashed" :url (:url upstream) :dir (path "git" "c" "stashed") :layout :worktrees :branch "main"}]
        (git/clone! (s/io) r)
        (spit (path "git" "c" "stashed" "main" "README") "changed\n")
        (s/git (path "git" "c" "stashed" "main") "stash" "--quiet")
        (is (= ["1 stash entry"] (:reasons (orphans/remove! (s/io) (:dir r) root))))))
    (testing "a file beside the worktrees of the worktrees layout"
      (let [r {:id "example.org:team/stray" :url (:url upstream) :dir (path "git" "e" "stray") :layout :worktrees :branch "main"}]
        (git/clone! (s/io) r)
        (spit (path "git" "e" "stray" "TODO.md") "mine\n")
        (is (= :kept (:status (orphans/remove! (s/io) (:dir r) root))))))
    (testing "a note"
      (let [dir (clone! upstream "e" "noted")]
        (s/git dir "notes" "add" "--message" "mine")
        (is (= :kept (:status (orphans/remove! (s/io) dir root))))))
    (testing "a changed worktree of the worktrees layout"
      (let [r {:id "example.org:team/app" :url (:url upstream) :dir (path "git" "b" "app") :layout :worktrees :branch "main"}]
        (git/clone! (s/io) r)
        (spit (path "git" "b" "app" "development" "README") "changed\n")
        (is (= :kept (:status (orphans/remove! (s/io) (:dir r) root))))))))

(deftest a-clone-holding-a-managed-clone-is-no-orphan
  (let [outer (s/upstream! "outer" {"README" "hello\n" ".gitignore" "vendor/\n"})
        inner (s/upstream! "inner" {"README" "hello\n"})
        holder (clone! outer "example.org" "team" "holder")
        managed (clone! inner "example.org" "team" "holder" "vendor" "app")
        config {:git-root (path "git")}]
    (is (= [] (orphans/orphans (s/io) config [{:dir managed}])))
    (testing "removing a clone keeps it while another clone is nested inside"
      (is (= {:status :kept :reasons [(str "it holds the clone " managed)]}
             (orphans/remove! (s/io) holder (path "git"))))
      (is (fs/exists? (fs/path managed ".git"))))))

(deftest a-clone-nested-in-a-worktree-keeps-the-worktrees-clone
  (let [outer (s/upstream! "outer" {"README" "hello\n" ".gitignore" "vendor/\n"})
        inner (s/upstream! "inner" {"README" "hello\n"})
        dir (path "git" "example.org" "team" "outer")]
    (git/clone! (s/io) {:id "example.org:team/outer" :url (:url outer) :dir dir :layout :worktrees :branch "main"})
    (let [nested (path "git" "example.org" "team" "outer" "main" "vendor" "lib")]
      (fs/create-dirs (fs/parent nested))
      (s/git s/*root* "clone" "--quiet" (:url inner) nested)
      (is (= {:status :kept :reasons [(str "it holds the clone " nested)]}
             (orphans/remove! (s/io) dir (path "git")))))))
