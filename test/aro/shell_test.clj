;; SPDX-FileCopyrightText: The aro Authors
;; SPDX-License-Identifier: 0BSD

(ns aro.shell-test
  (:require [aro.shell :as shell]
            [babashka.process :as process]
            [clojure.test :refer [deftest is testing]]))

(defn- words
  "The words sh makes of `line`, with HOME set to /home/me."
  [line]
  (:out (process/shell {:out :string :extra-env {"HOME" "/home/me"}}
                       "sh" "-c" (str "for w in " line "; do printf '%s|' \"$w\"; done"))))

(deftest a-literal-is-one-word-meaning-its-text
  (doseq [s ["main" "release/1.x" "" "a b" "it's" "x$(id)" "x`id`" "x${IFS}y" "a\"b\\c" "~/x" "*"]]
    (testing s
      (is (= (str (if (= "~/x" s) "/home/me/x" s) "|") (words (shell/literal s)))))))

(deftest a-path-expands-only-the-variable-it-starts-from
  (is (= "/home/me/my dir|" (words (shell/path "${HOME}/my dir"))))
  (is (= "/home/me/x|" (words (shell/path "$HOME/x"))))
  (is (= "/home/me|" (words (shell/path "$HOME"))))
  (is (= "/srv/x$(id)${IFS}y|" (words (shell/path "/srv/x$(id)${IFS}y"))))
  (is (= "/home/me/b$HOME|" (words (shell/path "$HOME/b$HOME")))))
