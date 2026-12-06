;; SPDX-FileCopyrightText: The aro Authors
;; SPDX-License-Identifier: 0BSD

(ns aro.forge-http-test
  "Listings against scripted forges that page the way GitHub, Gitea or
  Forgejo (Codeberg) and GitLab do: a page size the server caps, a page
  number, Link headers and, past the end, an empty list. The forges answer
  through a briko.http.fake transport, so briko.http checks, redirects and
  bounds every request as it does for a real one."
  (:require [aro.forge :as forge]
            [briko.http.fake :as http-fake]
            [briko.http.json :as hjson]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]])
  (:import (java.net URI URLDecoder)
           (java.nio.charset StandardCharsets)))

(def ^:private token
  "A token assembled at run time, so no credential-shaped literal sits in
  the source."
  (apply str "tok" (repeat 3 "-x9")))

(def ^:private origin
  "The origin of the scripted forges, a name nothing resolves."
  "https://forge.aro.test")

(defn- path-of
  "The path of the URL `url`."
  [url]
  (.getRawPath (URI. url)))

(defn- query
  "The query parameters of the URL `url` as {name value}."
  [url]
  (into {} (for [pair (some-> (.getRawQuery (URI. url)) (str/split #"&"))
                 :let [[k v] (str/split pair #"=" 2)]]
             [(URLDecoder/decode ^String k StandardCharsets/UTF_8) (URLDecoder/decode (str v) StandardCharsets/UTF_8)])))

(defn- target
  "The path and query of the URL `url`, as a server sees them."
  [url]
  (let [uri (URI. url)]
    (str (.getRawPath uri) (some->> (.getRawQuery uri) (str "?")))))

(defn- serve
  "The forge options of a fake transport answering every hop with
  `handler`, a function of the hop {:method :url :headers}, plus `more`."
  ([handler] (serve handler {}))
  ([handler more]
   (merge {:transport (http-fake/transport [[(constantly true) handler]])} more)))

(defn- hops
  "The hops `opts`'s transport was handed, with lower-cased header names."
  [opts]
  (mapv (fn [hop] (update hop :headers #(update-keys % str/lower-case)))
        (http-fake/calls (:transport opts))))

(defn- page-of
  "The items of 1-based `page` of `items` in pages of `size`."
  [items page size]
  (vec (take size (drop (* (dec page) size) items))))

(defn- link-header
  "A Link header in the shape the three forges send, next and last."
  [path params page last-page]
  (str/join ", " (cond-> []
                   (< page last-page) (conj (str "<" origin path "?" params "&page=" (inc page) ">; rel=\"next\""))
                   true (conj (str "<" origin path "?" params "&page=" last-page ">; rel=\"last\"")))))

(defn- json-array
  "A JSON array of the JSON texts `items`."
  [items]
  (str "[" (str/join "," items) "]"))

(defn- github-repo
  "The JSON of GitHub's repository `i`."
  [i]
  (str "{\"id\":" i ",\"name\":\"r" i "\",\"full_name\":\"metio/r" i "\",\"default_branch\":\"main\","
       "\"archived\":" (= 0 (mod i 7)) ",\"fork\":false,\"disabled\":" (= 3 i) ",\"topics\":[\"b\",\"a\"],"
       "\"custom_properties\":{\"release\":\"maven-central\",\"unset\":null},"
       "\"owner\":{\"login\":\"metio\",\"id\":1},\"description\":\"Größe \\\"quoted\\\" \\u00e9\"}"))

(defn- github
  "GitHub: per_page up to 100, page from 1, Link with next and last, an
  empty list after the last page."
  [total]
  (let [items (mapv github-repo (range total))]
    (fn [{:keys [url]}]
      (let [q (query url)
            size (min 100 (parse-long (get q "per_page" "30")))
            page (parse-long (get q "page" "1"))
            last-page (max 1 (long (Math/ceil (/ total (double size)))))]
        (if (= "/orgs/metio/repos" (path-of url))
          {:status 200
           :headers {"content-type" "application/json; charset=utf-8"
                     "link" (link-header "/orgs/metio/repos" (str "type=all&per_page=" size) page last-page)}
           :body (json-array (page-of items page size))}
          {:status 404 :body "{\"message\":\"Not Found\"}"})))))

(defn- forgejo-repo
  "The JSON of Forgejo's repository `i`."
  [i]
  (str "{\"id\":" i ",\"name\":\"r" i "\",\"full_name\":\"o/r" i "\",\"default_branch\":\"main\","
       "\"archived\":false,\"fork\":" (= 1 i) ",\"empty\":" (= 2 i) ",\"topics\":[],\"owner\":{\"login\":\"o\"}}"))

(defn- forgejo
  "Gitea and Forgejo: limit capped at the server's MAX_RESPONSE_ITEMS
  without saying so (`cap`), page from 1, Link and X-Total-Count; with
  `link?` false, no Link header."
  [total cap & {:keys [link?] :or {link? true}}]
  (let [items (mapv forgejo-repo (range total))]
    (fn [{:keys [url]}]
      (let [q (query url)
            size (min cap (parse-long (get q "limit" "30")))
            page (parse-long (get q "page" "1"))
            last-page (max 1 (long (Math/ceil (/ total (double size)))))]
        {:status 200
         :headers (cond-> {"content-type" "application/json;charset=utf-8"
                           "x-total-count" (str total)}
                    link? (assoc "link" (link-header (path-of url) (str "limit=" size) page last-page)))
         :body (json-array (page-of items page size))}))))

(defn- gitlab-project
  "The JSON of GitLab's project `i`."
  [i]
  (str "{\"id\":" i ",\"path\":\"p" i "\",\"path_with_namespace\":\"g/sub/p" i "\","
       "\"namespace\":{\"id\":9,\"full_path\":\"g/sub\",\"kind\":\"group\"},\"default_branch\":\"main\","
       "\"archived\":false,\"topics\":[\"z\"],\"empty_repo\":" (= 5 i) ","
       "\"repository_access_level\":\"" (if (= 6 i) "disabled" "enabled") "\""
       (when (= 7 i) ",\"forked_from_project\":{\"id\":1}") "}"))

(defn- gitlab
  "GitLab: per_page up to 100, page from 1, Link, X-Next-Page, X-Total and
  X-Total-Pages."
  [total]
  (let [items (mapv gitlab-project (range total))]
    (fn [{:keys [url]}]
      (let [q (query url)
            size (min 100 (parse-long (get q "per_page" "20")))
            page (parse-long (get q "page" "1"))
            last-page (max 1 (long (Math/ceil (/ total (double size)))))]
        {:status 200
         :headers {"content-type" "application/json"
                   "x-total" (str total)
                   "x-total-pages" (str last-page)
                   "x-next-page" (if (< page last-page) (str (inc page)) "")
                   "link" (link-header (path-of url) (str "per_page=" size) page last-page)}
         :body (json-array (page-of items page size))}))))

(defn- github-source
  "A source listing the GitHub organization `org` at the scripted origin."
  ([] (github-source "metio"))
  ([org] {:id "m" :github {:url origin :org org}}))

(defn- refusal-of
  "The ex-info `f` throws, or nil."
  [f]
  (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(defn- no-token?
  "Whether the refusal `e` carries the token neither in its message nor in
  its data."
  [e]
  (not (str/includes? (pr-str (ex-message e) (ex-data e)) token)))

(deftest github-pages-to-the-end
  (let [opts (serve (github 250))
        records (forge/list-repositories (github-source) opts token)]
    (is (= 249 (count records)) "every repository but the disabled one")
    (is (= {:host "forge.aro.test" :path "metio/r0" :name "r0" :namespace "metio" :default-branch "main"
            :archived true :fork false :topics ["a" "b"] :properties {:release "maven-central"}}
           (first records)))
    (is (= ["/orgs/metio/repos?type=all&per_page=100&page=1"
            "/orgs/metio/repos?type=all&per_page=100&page=2"
            "/orgs/metio/repos?type=all&per_page=100&page=3"]
           (map (comp target :url) (hops opts))))
    (is (every? #(= (str "Bearer " token) (get-in % [:headers "authorization"])) (hops opts)))
    (is (every? #(= "application/vnd.github+json" (get-in % [:headers "accept"])) (hops opts)))
    (is (not-any? #(str/includes? (:url %) token) (hops opts)))))

(deftest forgejo-pages-past-a-capped-limit
  (testing "by its Link header"
    (let [opts (serve (forgejo 75 30))
          records (forge/list-repositories {:id "cb" :forgejo {:url (str origin "/") :org "o"}} opts token)]
      (is (= 74 (count records)) "every repository but the empty one")
      (is (true? (:fork (second records))))
      (is (= ["/api/v1/orgs/o/repos?limit=50&page=1"
              "/api/v1/orgs/o/repos?limit=30&page=2"
              "/api/v1/orgs/o/repos?limit=30&page=3"]
             (map (comp target :url) (hops opts))))
      (is (every? #(= (str "token " token) (get-in % [:headers "authorization"])) (hops opts)))))
  (testing "without one, by counting pages until one is shorter than the first"
    (let [opts (serve (forgejo 75 30 :link? false))]
      (is (= 74 (count (forge/list-repositories {:id "cb" :forgejo {:url origin :org "o"}} opts token))))
      (is (= ["/api/v1/orgs/o/repos?limit=50&page=1"
              "/api/v1/orgs/o/repos?limit=50&page=2"
              "/api/v1/orgs/o/repos?limit=50&page=3"]
             (map (comp target :url) (hops opts)))))))

(deftest gitlab-pages-to-the-last-link
  (let [opts (serve (gitlab 200))
        records (forge/list-repositories {:id "gl" :gitlab {:url origin :group "g"}} opts token)]
    (is (= 198 (count records)) "every project but the empty and the disabled one")
    (is (= {:host "forge.aro.test" :path "g/sub/p7" :name "p7" :namespace "g/sub" :default-branch "main"
            :archived false :fork true :topics ["z"]}
           (nth records 5)))
    (is (= ["/api/v4/groups/g/projects?include_subgroups=true&with_shared=false&order_by=path&sort=asc&per_page=100&page=1"
            "/api/v4/groups/g/projects?per_page=100&page=2"]
           (map (comp target :url) (hops opts)))
        "the second page is the one the Link header names")
    (is (every? #(= (str "Bearer " token) (get-in % [:headers "authorization"])) (hops opts)))))

(deftest a-listing-without-token-sends-no-authorization
  (let [opts (serve (github 3))]
    (is (= 3 (count (forge/list-repositories (github-source) opts nil))))
    (is (= 1 (count (hops opts))) "a Link header without a next page ends the listing")
    (is (not-any? #(contains? (:headers %) "authorization") (hops opts)))))

(deftest a-failed-request-names-the-status-and-the-forge-message-but-not-the-token
  (let [e (refusal-of #(forge/list-repositories (github-source)
                                                (serve (constantly {:status 401 :headers {"content-type" "application/json"}
                                                                    :body "{\"message\":\"Bad credentials\",\"documentation_url\":\"https://docs.github.com/rest\"}"}))
                                                token))]
    (is (= ::hjson/auth (:type (ex-data e))))
    (is (str/starts-with? (ex-message e) "GET https://forge.aro.test/orgs/metio/repos answered 401: "))
    (is (str/includes? (ex-message e) "Bad credentials"))
    (is (no-token? e))))

(deftest a-body-that-is-no-json-fails-the-listing
  (let [e (refusal-of #(forge/list-repositories (github-source)
                                                (serve (constantly {:status 200 :headers {"content-type" "text/html"} :body "<html>sign in</html>"}))
                                                nil))]
    (is (= ::hjson/decode (:type (ex-data e))))))

(deftest a-tunnel-to-a-plain-http-forge-is-refused-before-connecting
  (testing "briko.http connects to a forwarded address for https only, so the forge's name is always verified"
    (let [opts (serve (gitlab 2) {:connect-to {:host "127.0.0.1" :port 9}})
          e (refusal-of #(forge/list-repositories {:id "gl" :gitlab {:url "http://forge.test" :group "g"}} opts token))]
      (is (some? e))
      (is (no-token? e))
      (is (empty? (hops opts))))))

(deftest plain-http-to-a-remote-forge-is-refused-before-connecting
  (let [opts (serve (github 1))
        e (refusal-of #(forge/list-repositories {:id "m" :github {:url "http://forge.invalid" :org "metio"}} opts token))]
    (is (re-find #"plain http is refused" (ex-message e)))
    (is (no-token? e))
    (is (empty? (hops opts)))))

(deftest an-answer-over-the-limit-is-refused
  (let [limit (:max-bytes forge/limits)]
    (testing "by its declared length, before the body is read"
      (is (thrown-with-msg? clojure.lang.ExceptionInfo (re-pattern (str "larger than " limit " bytes"))
                            (forge/list-repositories (github-source)
                                                     (serve (constantly {:status 200 :headers {"content-length" (str (inc limit))}}))
                                                     nil))))
    (testing "while it is read"
      (is (thrown? clojure.lang.ExceptionInfo
                   (forge/list-repositories (github-source)
                                            (serve (constantly {:status 200 :body (http-fake/sized-body (inc limit))}))
                                            nil))))
    (testing "a negative control: a page within the limit lists"
      (is (= 1 (count (forge/list-repositories (github-source) (serve (github 1)) nil)))))))

(deftest a-renamed-organization-is-followed-with-its-token
  (let [opts (serve (fn [{:keys [url] :as hop}]
                      (if (str/includes? url "/orgs/old/")
                        {:status 301 :headers {"location" (str/replace url "/orgs/old/" "/orgs/metio/")}}
                        ((github 2) hop))))]
    (is (= 2 (count (forge/list-repositories (github-source "old") opts token))))
    (is (= 2 (count (hops opts))))
    (is (every? #(= (str "Bearer " token) (get-in % [:headers "authorization"])) (hops opts)))))

(deftest a-redirect-to-another-origin-drops-the-token
  (let [other "https://other.aro.test"
        opts (serve (fn [{:keys [url] :as hop}]
                      (if (str/starts-with? url origin)
                        {:status 302 :headers {"location" (str/replace url origin other)}}
                        ((github 2) (update hop :url str/replace other origin)))))]
    (is (= 2 (count (forge/list-repositories (github-source) opts token))))
    (is (= [origin other] (map #(subs (:url %) 0 (count origin)) (hops opts))))
    (is (not (contains? (:headers (second (hops opts))) "authorization")))))

(deftest endless-redirects-end
  (let [opts (serve (fn [{:keys [url]}] {:status 302 :headers {"location" url}}))]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"more than 5 redirects"
                          (forge/list-repositories (github-source) opts nil)))
    (is (= 6 (count (hops opts))))))

(deftest a-page-naming-a-key-twice-is-refused
  (let [e (refusal-of #(forge/list-repositories (github-source)
                                                (serve (constantly {:status 200 :body "[{\"name\":\"a\",\"name\":\"b\",\"full_name\":\"m/a\"}]"}))
                                                nil))]
    (is (= ::hjson/decode (:type (ex-data e))))))

(deftest a-forge-message-reaches-the-error-on-one-line
  (let [message (ex-message (refusal-of #(forge/list-repositories
                                          (github-source)
                                          (serve (constantly {:status 500 :body (str "line one\n\u001b[31mred\u001b[0m " (apply str (repeat 400 "x")))})
                                                 {:clock (http-fake/clock)})
                                          nil)))]
    (is (str/includes? message "answered 500: line one red"))
    (is (not (re-find #"[\p{Cc}]" message)))
    (is (< (count message) 300))))

(deftest a-transient-answer-is-repeated-after-a-pause
  (let [clock (http-fake/clock)
        answers (atom [{:status 503 :body "busy"} {:status 502 :body "busy"}])
        opts (serve (fn [hop]
                      (if-let [answer (first @answers)]
                        (do (swap! answers rest) answer)
                        ((github 2) hop)))
                    {:clock clock})]
    (is (= 2 (count (forge/list-repositories (github-source) opts token))))
    (is (= [2000 10000] (http-fake/sleeps clock)))
    (testing "a third failure in a row fails the listing"
      (let [e (refusal-of #(forge/list-repositories (github-source) (serve (constantly {:status 503}) {:clock (http-fake/clock)}) token))]
        (is (= ::hjson/server (:type (ex-data e))))))))

(deftest through-tunnel-picks-the-route-by-the-forge-scheme
  (testing "without a port the source goes as it is"
    (is (= [(github-source) {}] (forge/through-tunnel (github-source) nil))))
  (testing "an https forge is dialled at the port, its name kept for TLS"
    (is (= [(github-source) {:connect-to {:host "127.0.0.1" :port 4711}}]
           (forge/through-tunnel (github-source) 4711))))
  (testing "a plain http forge is asked at the loopback port, its host kept for the records"
    (is (= [{:id "gl" :host "git.aro.test" :gitlab {:url "http://127.0.0.1:4711/gitlab" :group "g"}} {:links :ignore}]
           (forge/through-tunnel {:id "gl" :gitlab {:url "http://git.aro.test:8080/gitlab" :group "g"}} 4711)))
    (is (= "clone.aro.test"
           (:host (first (forge/through-tunnel {:id "f" :host "clone.aro.test" :forgejo {:url "HTTP://git.aro.test" :org "o"}} 4711))))
        "a :host the source names wins")))

(deftest a-tunnel-reaches-a-plain-http-forge-on-loopback-and-counts-its-pages
  (let [[source route] (forge/through-tunnel {:id "gl" :gitlab {:url "http://git.aro.test" :group "g"}} 4711)
        opts (serve (gitlab 200) route)
        records (forge/list-repositories source opts token)]
    (is (= 198 (count records)))
    (is (every? #(= "git.aro.test" (:host %)) records))
    (is (= [1 2 3] (map #(parse-long (get (query (:url %)) "page")) (hops opts)))
        "the Link header names another origin, so pages are counted to the empty one")
    (is (every? #(str/starts-with? (:url %) "http://127.0.0.1:4711/api/v4/") (hops opts)))
    (is (every? #(= (str "Bearer " token) (get-in % [:headers "authorization"])) (hops opts)))))

(deftest a-tunnel-reaches-an-https-forge-by-its-own-name
  (testing "the request goes to the forwarded port, while TLS, SNI and Host use the forge's name"
    (let [opts (serve (gitlab 150) {:connect-to {:host "127.0.0.1" :port 4711}})
          records (forge/list-repositories {:id "gl" :gitlab {:url origin :group "g"}} opts token)]
      (is (= 148 (count records)))
      (is (= "forge.aro.test" (:host (first records))))
      (is (= 2 (count (hops opts))))
      (is (every? #(= {:host "127.0.0.1" :port 4711} (:connect-to %)) (hops opts)))
      (is (every? #(str/starts-with? (:url %) origin) (hops opts)))
      (is (every? #(= (str "Bearer " token) (get-in % [:headers "authorization"])) (hops opts))))))

(deftest a-tunnel-follows-a-same-origin-redirect-with-its-token
  (let [opts (serve (fn [{:keys [url] :as hop}]
                      (if (str/includes? url "/orgs/old/")
                        {:status 301 :headers {"location" (str/replace url "/orgs/old/" "/orgs/metio/")}}
                        ((github 2) hop)))
                    {:connect-to {:host "127.0.0.1" :port 4711}})]
    (is (= 2 (count (forge/list-repositories (github-source "old") opts token))))
    (is (every? #(= (str "Bearer " token) (get-in % [:headers "authorization"])) (hops opts)))))

(deftest a-tunnel-refuses-a-redirect-to-another-origin
  (testing "the forwarded address is for the forge's own origin only"
    (let [opts (serve (fn [{:keys [url]}] {:status 302 :headers {"location" (str/replace url origin "https://other.aro.test")}})
                      {:connect-to {:host "127.0.0.1" :port 4711}})
          e (refusal-of #(forge/list-repositories (github-source) opts token))]
      (is (some? e))
      (is (no-token? e))
      (is (= 1 (count (hops opts))) "the other origin was never asked"))))

(deftest a-tunnel-keeps-the-port-the-forge-url-names
  (let [opts (serve (github 2) {:connect-to {:host "127.0.0.1" :port 4711}})]
    (is (= 2 (count (forge/list-repositories {:id "m" :github {:url (str origin ":8443") :org "metio"}} opts token))))
    (is (every? #(str/starts-with? (:url %) (str origin ":8443/")) (hops opts)))))
