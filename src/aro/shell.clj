;; SPDX-FileCopyrightText: The aro Authors
;; SPDX-License-Identifier: 0BSD

(ns aro.shell
  "Words for the sh lines aro writes into sessions. Branch names and
  directories come from forges and git, which allow quotes, `$`, backticks
  and parentheses in them, so a word is quoted to mean exactly its text."
  (:require [clojure.string :as str]))

(defn literal
  "`s` as one sh word meaning exactly `s`: bare when every character is one
  the shell takes literally, else in single quotes, inside which nothing
  expands; a single quote is written '\\''."
  [s]
  (if (re-matches #"[A-Za-z0-9_./~+@%:,=-]+" s)
    s
    (str "'" (str/replace s "'" "'\\''") "'")))

(defn path
  "`path` as one sh word in which a leading $NAME or ${NAME}, the variable a
  user's directory starts from, still expands, and the rest is `literal`.
  Only the start of a path may name a variable: the rest can hold a branch
  name, and a reference such as ${IFS} there would move the directory."
  [path]
  (if-let [[_ variable rest] (re-matches #"(\$[A-Za-z_][A-Za-z0-9_]*|\$\{[A-Za-z_][A-Za-z0-9_]*\})(/.*)?" path)]
    (str "\"" variable "\"" (some-> rest literal))
    (literal path)))
