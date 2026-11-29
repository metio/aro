;; SPDX-FileCopyrightText: The aro Authors
;; SPDX-License-Identifier: 0BSD

(ns aro.forge-test
  (:require [aro.forge :as forge]
            [briko.http.fake :as http-fake]
            [briko.process.fake :as process-fake]
            [briko.json :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]))

(defn- fake
  "The forge options of a briko.http fake transport answering each GET
  with the JSON of `pages`, {url body}, an empty list for any other URL,
  and recording each call as [url headers] in `calls`, without the
  Accept-Encoding briko.http adds."
  [calls pages]
  {:transport (http-fake/transport
               [[(constantly true)
                 (fn [{:keys [url headers]}]
                   (swap! calls conj [url (dissoc headers "Accept-Encoding")])
                   {:status 200 :body (json/write-string (get pages url []))})]])})

(deftest github-organizations-are-paged-until-a-short-page
  (let [calls (atom [])
        full (vec (for [i (range 100)] {:name (str "r" i) :full_name (str "metio/r" i) :default_branch "main" :topics []}))
        pages {"https://api.github.com/orgs/metio/repos?type=all&per_page=100&page=1" full
               "https://api.github.com/orgs/metio/repos?type=all&per_page=100&page=2"
               [{:name "aro" :full_name "metio/aro" :default_branch "main" :archived false :fork false :topics ["tmux" "clojure"]}]}
        records (forge/list-repositories {:id "metio" :github {:org "metio"}} (fake calls pages) "secret")]
    (is (= 101 (count records)))
    (is (= {:host "github.com" :path "metio/aro" :name "aro" :namespace "metio" :default-branch "main"
            :archived false :fork false :topics ["clojure" "tmux"]}
           (last records)))
    (is (= 2 (count @calls)))
    (is (= "Bearer secret" (get-in @calls [0 1 "Authorization"])))))

(deftest github-records-carry-the-custom-properties-that-have-values
  (let [pages {"https://api.github.com/orgs/metio/repos?type=all&per_page=100&page=1"
               [{:name "a" :full_name "metio/a" :default_branch "main" :topics []
                 :custom_properties {:release "maven-central" :features ["website" "docs"] :unset nil}}
                {:name "b" :full_name "metio/b" :default_branch "main" :topics [] :custom_properties {}}]}
        [a b] (forge/list-repositories {:id "metio" :github {:org "metio"}} (fake (atom []) pages) nil)]
    (is (= {:features ["website" "docs"] :release "maven-central"} (:properties a)))
    (is (not (contains? b :properties)))))

(deftest github-users-list-their-own-repositories
  (let [calls (atom [])]
    (forge/list-repositories {:id "me" :github {:user "sebhoss"}} (fake calls {}) nil)
    (is (= [["https://api.github.com/users/sebhoss/repos?type=owner&per_page=100&page=1" {"Accept" "application/vnd.github+json"}]]
           @calls))))

(deftest a-token-lists-the-private-repositories-of-its-user
  (let [calls (atom [])
        pages {"https://api.github.com/user/repos?affiliation=owner&per_page=100&page=1"
               [{:name "zoo" :full_name "sebhoss/zoo" :default_branch "main" :private true :topics []}
                {:name "gone" :full_name "sebhoss/gone" :default_branch "main" :disabled true :topics []}
                {:name "other" :full_name "someone/other" :default_branch "main" :topics []}]}
        records (forge/list-repositories {:id "me" :github {:user "SebHoss"}} (fake calls pages) "t")]
    (is (= ["sebhoss/zoo"] (map :path records)))
    (is (= "Bearer t" (get-in @calls [0 1 "Authorization"]))))
  (testing "a Forgejo user with a token lists the token's repositories too"
    (let [calls (atom [])]
      (forge/list-repositories {:id "cb" :forgejo {:url "https://codeberg.org" :user "sebhoss"}} (fake calls {}) "t")
      (is (= "https://codeberg.org/api/v1/user/repos?limit=50&page=1" (ffirst @calls)))
      (is (= "token t" (get-in @calls [0 1 "Authorization"]))))))

(deftest gitlab-groups-include-subgroups-and-leave-out-shared-projects
  (let [calls (atom [])
        pages {"https://git.example.org/api/v4/groups/infra.run/projects?include_subgroups=true&with_shared=false&order_by=path&sort=asc&per_page=100&page=1"
               [{:path "fahrplan" :path_with_namespace "infra.run/tools/fahrplan" :namespace {:full_path "infra.run/tools"}
                 :default_branch "main" :archived true :topics ["go"] :forked_from_project {:id 1}}]}
        records (forge/list-repositories {:id "infra" :gitlab {:url "https://git.example.org/" :group "infra.run"}} (fake calls pages) "t")]
    (is (= [{:host "git.example.org" :path "infra.run/tools/fahrplan" :name "fahrplan" :namespace "infra.run/tools"
             :default-branch "main" :archived true :fork true :topics ["go"]}]
           records))
    (is (= {"Authorization" "Bearer t"} (get-in @calls [0 1])))))

(deftest gitlab-users-list-their-own-projects
  (let [calls (atom [])
        pages {"https://gitlab.com/api/v4/projects?owned=true&order_by=path&sort=asc&per_page=100&page=1"
               [{:path "zoo" :path_with_namespace "sebastian.hoss/zoo" :namespace {:full_path "sebastian.hoss"} :topics []}
                {:path "x" :path_with_namespace "someone/x" :namespace {:full_path "someone"} :topics []}]}
        records (forge/list-repositories {:id "gl" :gitlab {:url "https://gitlab.com" :user "sebastian.hoss"}} (fake calls pages) "t")]
    (is (= ["sebastian.hoss/zoo"] (map :path records)))
    (is (= {"Authorization" "Bearer t"} (get-in @calls [0 1]))))
  (testing "without a token, the public projects of the user"
    (let [calls (atom [])]
      (forge/list-repositories {:id "gl" :gitlab {:url "https://gitlab.com" :user "sebastian.hoss"}} (fake calls {}) nil)
      (is (= "https://gitlab.com/api/v4/users/sebastian.hoss/projects?order_by=path&sort=asc&per_page=100&page=1" (ffirst @calls))))))

(deftest gitlab-membership-lists-every-project-of-the-token
  (let [calls (atom [])
        pages {"https://gitlab.com/api/v4/projects?membership=true&order_by=path&sort=asc&per_page=100&page=1"
               [{:path "zoo" :path_with_namespace "sebastian.hoss/zoo" :namespace {:full_path "sebastian.hoss"} :topics []}
                {:path "x" :path_with_namespace "genix.net/x" :namespace {:full_path "genix.net"} :topics []}]}
        records (forge/list-repositories {:id "gl" :gitlab {:url "https://gitlab.com" :membership true}} (fake calls pages) "t")]
    (is (= ["sebastian.hoss/zoo" "genix.net/x"] (map :path records)))))

(deftest forgejo-pages-by-fifty
  (let [calls (atom [])]
    (forge/list-repositories {:id "cb" :forgejo {:url "https://codeberg.org" :user "sebhoss"}} (fake calls {}) nil)
    (is (= "https://codeberg.org/api/v1/users/sebhoss/repos?limit=50&page=1" (ffirst @calls)))))

(deftest a-server-capping-the-page-size-is-paged-to-the-end
  (let [repo (fn [i] {:name (str "r" i) :full_name (str "sebhoss/r" i) :default_branch "main" :topics [] :owner {:login "sebhoss"}})
        pages {"https://codeberg.org/api/v1/users/sebhoss/repos?limit=50&page=1" (mapv repo (range 0 30))
               "https://codeberg.org/api/v1/users/sebhoss/repos?limit=50&page=2" (mapv repo (range 30 45))}]
    (is (= 45 (count (forge/list-repositories {:id "cb" :forgejo {:url "https://codeberg.org" :user "sebhoss"}} (fake (atom []) pages) nil))))))

(deftest a-repository-on-two-pages-is-listed-once
  (let [repo (fn [i] {:name (str "r" i) :full_name (str "metio/r" i) :default_branch "main" :topics []})
        pages {"https://api.github.com/orgs/metio/repos?type=all&per_page=100&page=1" (mapv repo (range 0 100))
               "https://api.github.com/orgs/metio/repos?type=all&per_page=100&page=2" (mapv repo (range 99 120))}]
    (is (= 120 (count (forge/list-repositories {:id "m" :github {:org "metio"}} (fake (atom []) pages) nil))))))

(deftest a-membership-listing-needs-a-token
  (is (thrown-with-msg? clojure.lang.ExceptionInfo #"token"
                        (forge/list-repositories {:id "gl" :gitlab {:url "https://gitlab.com" :membership true}} (fake (atom []) {}) nil))))

(deftest a-host-override-names-the-records
  (testing "a forge reached at another address keeps its own host"
    (let [pages {"https://localhost:8443/api/v4/groups/g/projects?include_subgroups=true&with_shared=false&order_by=path&sort=asc&per_page=100&page=1"
                 [{:path "a" :path_with_namespace "g/a" :namespace {:full_path "g"} :topics []}]}]
      (is (= "git.example.org"
             (:host (first (forge/list-repositories {:id "x" :host "git.example.org" :gitlab {:url "https://localhost:8443" :group "g"}}
                                                    (fake (atom []) pages) nil))))))))

(deftest a-source-without-forge-is-refused
  (is (thrown-with-msg? Exception #"names none of" (forge/list-repositories {:id "x"} (fake (atom []) {}) nil))))

(deftest a-token-command-prints-the-token
  (let [runner (process-fake/runner [[["pass" "show" "forge"] {:out "  abc  \nrest"}]])]
    (is (= "abc" (forge/token {:id "x" :token-command ["pass" "show" "forge"]} runner)))
    (is (= [["pass" "show" "forge"]] (mapv :argv (process-fake/calls runner)))))
  (is (nil? (forge/token {:id "x"} (process-fake/runner []))))
  (is (nil? (forge/token {:id "x" :token-command []} (process-fake/runner [])))))

(deftest a-token-command-string-runs-through-sh
  (let [runner (process-fake/runner [[["sh" "-c" "gh auth token"] {:out "abc\n"}]])]
    (is (= "abc" (forge/token {:id "x" :token-command "gh auth token"} runner)))))

(deftest a-failing-token-command-names-the-source-and-program-never-its-output
  (let [runner (process-fake/runner [[["sh" "-c" "echo leaked; exit 3"] {:exit 3 :out "leaked\n"}]])
        e (try (forge/token {:id "x" :token-command ["sh" "-c" "echo leaked; exit 3"]} runner) nil
               (catch clojure.lang.ExceptionInfo e e))]
    (is (= :briko.secret/command-failed (:type (ex-data e))))
    (is (= "the token of x command sh exited with 3" (ex-message e)))
    (is (not (str/includes? (pr-str (ex-data e)) "leaked")))))

(deftest a-blank-first-token-line-is-refused-rather-than-skipped
  (let [runner (process-fake/runner [[["t"] {:out "\nsecret"}]])]
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"the token of x"
                          (forge/token {:id "x" :token-command ["t"]} runner)))))

(deftest a-token-command-gets-a-deadline-of-a-minute
  (let [runner (process-fake/runner [[["t"] {:out "abc"}]])]
    (forge/token {:id "x" :token-command ["t"]} runner)
    (is (= 60000 (:timeout-ms (:opts (first (process-fake/calls runner))))))))

(deftest projects-without-commits-are-left-out
  (let [gitlab {"https://gitlab.com/api/v4/projects?membership=true&order_by=path&sort=asc&per_page=100&page=1"
                [{:path "kept" :path_with_namespace "g/kept" :namespace {:full_path "g"} :topics [] :empty_repo false}
                 {:path "empty" :path_with_namespace "g/empty" :namespace {:full_path "g"} :topics [] :empty_repo true}
                 {:path "off" :path_with_namespace "g/off" :namespace {:full_path "g"} :topics [] :repository_access_level "disabled"}]}
        forgejo {"https://codeberg.org/api/v1/orgs/o/repos?limit=50&page=1"
                 [{:name "kept" :full_name "o/kept" :default_branch "main" :topics []}
                  {:name "empty" :full_name "o/empty" :default_branch "main" :topics [] :empty true}]}]
    (is (= ["g/kept"] (map :path (forge/list-repositories {:id "gl" :gitlab {:url "https://gitlab.com" :membership true}}
                                                          (fake (atom []) gitlab) "t"))))
    (is (= ["o/kept"] (map :path (forge/list-repositories {:id "cb" :forgejo {:url "https://codeberg.org" :org "o"}}
                                                          (fake (atom []) forgejo) nil))))))

(deftest github-enterprise-records-name-the-enterprise-host
  (let [pages {"https://ghe.example.com/api/v3/orgs/corp/repos?type=all&per_page=100&page=1"
               [{:name "a" :full_name "corp/a" :default_branch "main" :topics []}]}
        source {:id "e" :github {:url "https://ghe.example.com/api/v3" :org "corp"}}]
    (is (= ["ghe.example.com"] (map :host (forge/list-repositories source (fake (atom []) pages) nil))))
    (is (= "ghe.example.com" (forge/source-host source)))
    (is (= "github.com" (forge/source-host {:github {:org "metio"}})))
    (is (= "github.com" (forge/source-host {:github {:url "https://api.github.com" :org "metio"}})))
    (is (= "git.example.org" (forge/source-host {:host "git.example.org" :github {:url "https://ghe.example.com/api/v3"}})))))
