;; SPDX-FileCopyrightText: The aro Authors
;; SPDX-License-Identifier: 0BSD

(ns aro.forge
  "Listing the repositories of a source from its forge: a GitHub or Forgejo
  organization or user, a GitLab group with its subgroups, a GitLab user, or
  every GitLab project the token's account is a member of. Each repository
  becomes a
  record of what the rest of aro needs: host, path, name, namespace, default
  branch, whether it is archived or a fork, its topics, and on GitHub the
  values of its custom properties.

  Pages are requested by briko.http.json in this process, so the token
  never reaches a command line or a child process. It follows a forge's
  Link header to the next page, else counts pages until one is empty or
  shorter than the first, repeats transient answers, and refuses every
  other answer with briko.http.json's or briko.http's refusals."
  (:require [briko.http.json :as hjson]
            [briko.secret :as secret]
            [briko.ssh-tunnel :as ssh-tunnel]
            [clojure.string :as str])
  (:import (java.net URI URLEncoder)
           (java.nio.charset StandardCharsets)))

(defn- encode
  "`s` encoded for a URL path segment or query value."
  [s]
  (URLEncoder/encode (str s) StandardCharsets/UTF_8))

(defn host-of
  "The host of the URL `url`."
  [url]
  (.getHost (URI. url)))

(defn source-host
  "The host `source` records for its repositories: its :host, else the host
  of its forge's URL, which for GitHub is github.com unless the URL names a
  GitHub Enterprise server."
  [{:keys [host github gitlab forgejo]}]
  (or host
      (when github
        (let [api (some-> (:url github) host-of)]
          (if (or (nil? api) (= "api.github.com" api)) "github.com" api)))
      (some-> (or (:url gitlab) (:url forgejo)) host-of)))

(defn- forge-key
  "The key of `source` naming its forge: :github, :gitlab or :forgejo."
  [source]
  (some #(when (get source %) %) [:github :gitlab :forgejo]))

(defn through-tunnel
  "[source opts]: the source to list and the briko.http.json options that
  reach it through a tunnel forwarding the loopback `port`, or `source`
  and {} without a port.

  An https forge is dialled at the port, while TLS still verifies its
  name. briko.http sends plain http to loopback alone, so a plain http
  forge is asked at http://127.0.0.1:PORT with the path of its URL,
  keeping its host in the records. Between the two ends the request
  travels inside the SSH connection, whose host key ssh checked. Such a
  forge writes its own external URL into its Link headers, an origin the
  request did not go to, so its pages are counted instead of followed."
  [source port]
  (let [k (forge-key source)
        url (some-> (get-in source [k :url]) URI.)]
    (cond
      (nil? port) [source {}]

      (and url (= "http" (some-> (.getScheme url) str/lower-case)))
      [(-> source
           (assoc :host (source-host source))
           (assoc-in [k :url] (str "http://127.0.0.1:" port (.getRawPath url))))
       {:links :ignore}]

      :else [source (ssh-tunnel/connect-to port)])))

(defn token
  "The token of `source`: the first line its :token-command prints, or nil
  without one. briko.secret runs the command through the briko.process
  runner `runner` (nil for the local one), a vector without a shell or a
  string through `sh -c`, with a deadline of 60 seconds, its stderr going
  to aro's, and refuses a command that fails or prints a blank first line;
  its refusals never carry the command's output."
  ([source] (token source nil))
  ([{:keys [token-command id]} runner]
   (when (seq token-command)
     (secret/resolve1 (str "the token of " id) {:command token-command} {:runner runner}))))

(def limits
  "The bounds of one forge request. A page of 100 repositories measured
  298 KB to 559 KB on GitHub and gitlab.com (2026-11-28), its largest
  repository 7 KB, so 8 MiB leaves room for repositories with long
  descriptions and many topics or properties while keeping a runaway
  answer out of memory. A forge that redirects, as GitHub does for a
  renamed organization, gets a few hops."
  {:max-bytes (* 8 1024 1024)
   :connect-timeout-ms 10000
   :timeout-ms 60000
   :max-redirects 5})

(defn- pages
  "Every item of the paginated list at `url` with the `query` and
  `headers`, asked for through briko.http.json with `opts` over `limits`."
  [opts url query headers]
  (hjson/get-pages url (merge limits opts {:headers headers :query query :page-param "page"})))

(defn- github-record
  "The record of a GitHub or Forgejo repository as the API lists it, on
  `host`, with the custom properties that have a value."
  [host {:keys [name full_name default_branch archived fork topics custom_properties]}]
  (let [properties (into (sorted-map) (remove (comp nil? val)) custom_properties)]
    (cond-> {:host host
             :path full_name
             :name name
             :namespace (first (str/split full_name #"/"))
             :default-branch default_branch
             :archived (boolean archived)
             :fork (boolean fork)
             :topics (vec (sort topics))}
      (seq properties) (assoc :properties properties))))

(defn- gitlab-record
  "The record of a GitLab project as the API lists it, on `host`."
  [host {:keys [path path_with_namespace namespace default_branch archived topics forked_from_project]}]
  {:host host
   :path path_with_namespace
   :name path
   :namespace (:full_path namespace)
   :default-branch default_branch
   :archived (boolean archived)
   :fork (some? forked_from_project)
   :topics (vec (sort topics))})

(defn- base-url
  "`url` without trailing slashes."
  [url]
  (str/replace url #"/+$" ""))

(defn- owned-by
  "The records of `records` in the namespace of `user`. The listing of the
  token's own repositories names nobody, so a token of another account
  yields none instead of that account's repositories."
  [user records]
  (filterv #(= (str/lower-case user) (str/lower-case (:namespace %))) records))

(declare listed-repositories)

(defn list-repositories
  "The repository records of `source`, each path once, since a repository
  created or deleted during the listing shifts the pages under it. `opts`
  are briko.http.json options laid over `limits`, such as :transport, the
  options `through-tunnel` answers or the :clock retries wait on. A source's :host
  replaces the host
  of its URL in the records, for a forge reached through another address.
  A GitHub, Forgejo or GitLab user with a token lists the repositories the
  token's account owns, private ones included; without one, only the public
  ones.
  Disabled repositories, and those without commits, cannot be cloned and
  are left out; a later fetch lists them once they have some. GitLab only
  reports an empty repository to a token."
  [source opts token]
  (loop [[record & more :as records] (listed-repositories source opts token) seen #{} kept []]
    (cond
      (empty? records) kept
      (seen (:path record)) (recur more seen kept)
      :else (recur more (conj seen (:path record)) (conj kept record)))))

(defn- listed-repositories
  "The repository records `source` lists, duplicates included, requested
  with the briko.http.json options `opts` and `token`."
  [{:keys [github gitlab forgejo] :as source} opts token]
  (cond
    github
    (let [headers (cond-> {"Accept" "application/vnd.github+json"}
                    token (assoc "Authorization" (str "Bearer " token)))
          url (base-url (:url github "https://api.github.com"))
          [path query] (cond
                         (:org github) [(str "/orgs/" (encode (:org github)) "/repos") {"type" "all"}]
                         token ["/user/repos" {"affiliation" "owner"}]
                         :else [(str "/users/" (encode (:user github)) "/repos") {"type" "owner"}])]
      (cond->> (mapv #(github-record (source-host source) %)
                     (remove :disabled (pages opts (str url path) (assoc query "per_page" 100) headers)))
        (and token (not (:org github))) (owned-by (:user github))))

    forgejo
    (let [headers (cond-> {} token (assoc "Authorization" (str "token " token)))
          url (base-url (:url forgejo))
          path (cond
                 (:org forgejo) (str "/api/v1/orgs/" (encode (:org forgejo)) "/repos")
                 token "/api/v1/user/repos"
                 :else (str "/api/v1/users/" (encode (:user forgejo)) "/repos"))]
      (cond->> (mapv #(github-record (source-host source) %)
                     (remove :empty (pages opts (str url path) {"limit" 50} headers)))
        (and token (not (:org forgejo))) (owned-by (:user forgejo))))

    gitlab
    (let [headers (cond-> {} token (assoc "Authorization" (str "Bearer " token)))
          url (base-url (:url gitlab))
          sorted {"order_by" "path" "sort" "asc"}
          [path query] (cond
                         (:group gitlab) [(str "/api/v4/groups/" (encode (:group gitlab)) "/projects")
                                          (merge {"include_subgroups" "true" "with_shared" "false"} sorted)]
                         (:membership gitlab) (if token
                                                ["/api/v4/projects" (merge {"membership" "true"} sorted)]
                                                (throw (ex-info (str "the source " (:id source) " lists the projects of its token's account and needs a :token-command")
                                                                {:aro/problem :invalid-source :source (:id source)})))
                         token ["/api/v4/projects" (merge {"owned" "true"} sorted)]
                         :else [(str "/api/v4/users/" (encode (:user gitlab)) "/projects") sorted])]
      (cond->> (mapv #(gitlab-record (source-host source) %)
                     (remove #(or (:empty_repo %) (= "disabled" (:repository_access_level %)))
                             (pages opts (str url path) (assoc query "per_page" 100) headers)))
        (and token (:user gitlab)) (owned-by (:user gitlab))))

    :else
    (throw (ex-info (str "the source " (:id source) " names none of :github, :gitlab or :forgejo")
                    {:aro/problem :invalid-source :source (:id source)}))))
