<!--
SPDX-FileCopyrightText: The aro Authors
SPDX-License-Identifier: 0BSD
-->

# aro

aro lists the repositories of GitHub organizations and users, GitLab groups and Forgejo instances, clones them in one of two layouts, keeps every clone up to date without losing local work, and generates tmux sessions for [airmux](https://github.com/dermoumi/airmux) or [sesh](https://github.com/joshmedeski/sesh) and [ttt](https://github.com/eugenioenko/ttt) workspaces for them. It runs on [babashka](https://babashka.org) and calls `git` and, for tunnels, `ssh`.

## Commands

```shell
aro fetch [SOURCE...]                       # list the sources' repositories into the inventory
aro list                                    # print every repository with layout, branch and directory
aro list --dirs [REPO...]                   # print the canonical directory of every checkout, one per line, e.g. for breto
aro generate [--out DIR]                    # write the sessions and ttt workspaces
aro compare [--toml FILE]...                # compare with the files on disk, print suggested config
aro clone [REPO...] [--max N]               # clone what is missing, one at a time, at most N
aro update [REPO...] [--jobs N]             # fetch and update every clone
aro mirror [REPO...] [--jobs N]             # fetch and push origin's default branch and tags to the mirrors
aro maintain --schedule S [REPO...]         # run git's maintenance tasks for hourly, daily or weekly
aro prune [REPO...] [--dry-run]             # delete local branches origin's default branch holds
aro prune [REPO...] --switch-merged         # first return checkouts on merged branches home
aro orphans [--delete]                      # list clones no repository names, remove those without local work
aro layout REPO worktrees|plain [--keep B]  # switch a clone between the layouts
```

`aro clone --max N` clones at most N missing repositories and leaves the rest to the next run, so a timer works through a large backlog over several days instead of saturating the link in one go. `--delay SECONDS`, or `:delay` in the config, waits between two clones.

`REPO` is an id such as `github.com:metio/aro`, a clone URL, or a directory inside a clone, so `aro layout . worktrees` works from within a repository. The config is read from `$XDG_CONFIG_HOME/aro/config.edn` unless `--config` names another file. It holds one EDN map without tagged literals, at most 1 mebibyte long, and the `:id` of every source is a non-blank string. The home directory is `$HOME` when that is an absolute path, else the `user.home` of the JVM. An `XDG_*` variable holding a relative path is ignored, as the XDG Base Directory Specification asks, and its default under the home directory applies.

## Fetching and the inventory

`aro fetch` is the only command that talks to a forge. It writes what each source listed to the inventory file, and every other command reads that file. A source that fails keeps the records of its last successful fetch, so a forge that is unreachable for the moment changes nothing. Several machines can share one inventory: point `:inventory` at a file in a repository they all pull, and let one machine run `aro fetch` with a `:fetched` hook that commits and pushes it.

```clojure
{:inventory "/home/me/dotfiles/aro-inventory.edn"
 :hooks {:fetched ["/home/me/.local/bin/git-commit-and-push-file" "{inventory}" "chore: update the aro inventory"]}}
```

The `:fetched` hook runs after every `aro fetch` that changed the inventory, with `{inventory}` replaced by the inventory's path. A hook that cannot be started or that fails makes `aro fetch` fail.

Comment lines at the top of the inventory, such as a license header, survive a rewrite. The format comes from [briko](https://github.com/metio/briko)'s `briko.inventory`, which [krei](https://github.com/metio/krei) reads as well. A rewrite goes to a temporary file `.inventory.edn.briko-<32 hex digits>.tmp` beside the inventory. That file reaches the disk before it replaces the inventory in one rename, and it gets the mode the umask allows. Reading is strict. The command fails, naming the file, on an inventory larger than 8 mebibytes or holding a tagged literal. It fails the same way on a record missing a key or holding a value of the wrong type, and on a source listing one repository twice. `aro fetch` refuses to write records the inventory could not read back. A missing inventory reads as one without repositories.

## Hooks

`:hooks` maps an event to a program and its arguments, which aro runs when the event happens. aro knows two events: `:fetched`, after `aro fetch` wrote the inventory, and `:cloned`, after `aro clone` made a clone.

```clojure
{:hooks {:fetched ["/home/me/.local/bin/git-commit-and-push-file" "{inventory}" "chore: update the aro inventory"]
         :cloned ["/home/me/.local/bin/clone-ready" "{path}" "{repo}"]}}
```

The `:cloned` hook runs once for every clone that this run of `aro clone` made, never for a clone that existed before and never on `aro update`. `{path}` is replaced by the absolute path of the clone's directory, and `{repo}` by the repository's id, such as `github.com:metio/aro`. A `:cloned` hook that cannot be started or that fails marks its clone as failed with an `[ERROR]` line naming the repository; `aro clone` still makes the remaining clones and then exits with 1.

A hook is a vector of strings, the program first, run as it is without a shell, so `["sh" "-c" "…"]` is the way to use shell syntax. Every argument has its placeholders replaced in one pass, so a path holding `{repo}` arrives as written, and a placeholder the event does not know, such as `{unknown}`, stays as written. The hook runs without a deadline and with its standard input closed, its error output goes to aro's, and aro prints each line of its output as the hook writes it. aro refuses a config whose `:hooks` names another event or holds anything but a vector of one or more strings for one, before any command runs.

## Sources

```clojure
{:sources
 [{:id "metio" :github {:org "metio"} :token-command ["gh" "auth" "token"]}
  {:id "me" :github {:user "sebhoss"}}
  {:id "codeberg" :forgejo {:url "https://codeberg.org" :user "sebhoss"} :session-dir "me"}
  {:id "work" :gitlab {:url "https://git.example.org" :group "team"}
   :token-command ["passage" "show" "git.example.org/token"]
   :tunnel {:ssh "admin@git.example.org" :target "localhost:443"}
   :layout :worktrees}]}
```

| Key | Meaning |
| --- | --- |
| `:github`, `:gitlab`, `:forgejo` | The forge and the organization, user or group to list: `:org` or `:user` on GitHub and Forgejo, `:group` or `:user` on GitLab, or `:membership true` for every GitLab project the token's account is a member of. GitLab groups include their subgroups, and leave out projects of other namespaces shared with the group. GitLab and Forgejo take the instance's `:url`; GitHub takes one only for a GitHub Enterprise server, as its API URL such as `https://ghe.example.org/api/v3`, and its repositories are then recorded under that server's host. |
| `:token-command` | A command printing a token on its first line, for private repositories: a vector runs without a shell, a string through `sh -c`. It may run for 60 seconds and print at most 64 kibibytes; its error output goes to aro's, and a blank first line fails the source. A `:user` with a token lists the repositories the token's account owns, private ones included; a token of another account lists none. |
| `:tunnel` | An SSH port forward for a forge API that only listens on its own host: `:ssh`, the destination, `:target`, the host and port the forward reaches from there, and optionally `:ssh-port`, the port sshd listens on. |
| `:host` | The host recorded for the repositories, when the URL differs from the host used for cloning. |
| `:archived`, `:forks` | `true` keeps archived repositories or forks, which are left out otherwise. Disabled GitHub repositories, which cannot be cloned, are always left out. |
| `:layout` | The layout of the source's clones, overriding the top-level `:layout` (default `:plain`). |
| `:root` | The namespace session files are relative to. Defaults to the organization, user or group. |
| `:session-dir` | The directory below the airmux directory for the source's sessions. Defaults to the id. |

A `:tunnel` runs `ssh -N -L 127.0.0.1:PORT:TARGET -- SSH` in batch mode, without agent or X11 forwarding and without a shared connection, on a free local port for the duration of the fetch, and aro sends its requests for the forge's URL to that port. For an `https` URL the request keeps the forge's host name, so TLS still checks the forge's own certificate. For a plain `http` URL, such as a forge whose application server listens on its own host behind a proxy, aro asks `http://127.0.0.1:PORT` with the path of the URL instead, and records the repositories under the URL's host; the request travels inside the SSH connection, whose host key ssh checked. Such a forge names its own external URL in its `Link` headers, so aro counts its pages instead of following them. A redirect to another host, port or scheme fails the source, since it would leave the tunnel. The SSH destination must be an account that may forward ports; the `git` account of a forge usually may not. aro waits up to 15 seconds for the forwarded port to accept connections and counts the tunnel as open once ssh still runs a second later. When ssh ends before that, the source fails with the last line of its error output; when another program took the port first, aro tries a fresh one, three ports in all. ssh is stopped when the source is done and when aro itself ends, also on `SIGTERM`, `SIGHUP` or `SIGINT`.

aro asks the forge itself for every source, with or without a tunnel, so the token stays inside aro's own process. The forge's URL must use `https`; plain `http` works only for a forge on the same machine (`localhost`, `127.0.0.0/8` or `[::1]`) or behind a `:tunnel`. Each request may take 10 seconds to connect and 60 seconds in all, follow 5 redirects, and bring a page of at most 8 mebibytes, compressed or not. aro follows the next page the forge's `Link` header names, and without one asks for pages until one is empty or shorter than the first; a listing longer than 100 pages fails instead of being cut short. An answer of 500, 502, 503 or 504, or a rate limit, is repeated after 2 and then 10 seconds, or after the wait the forge asks for, up to a minute. A redirect to another host, port or scheme drops the token, and a redirect from `https` to `http` fails the source. A page must be strict JSON: an object naming a key twice fails the source as well.

## Repositories

Overrides go in `:repositories`, keyed by id; repositories the forges do not list go in `:add`. An id may be written in any spelling `REPO` accepts, in overrides, `:mirrors` and a group's `:include` and `:exclude` alike.

```clojure
{:repositories {"github.com:metio/aro" {:layout :worktrees :branch "main"}
                "github.com:sebhoss/dotfiles" {:dir "~/.local/share/chezmoi"
                                               :session {:pane_commands ["alias s='nix develop'"]}}
                "github.com:metio/old" {:include true}
                "github.com:metio/noise" {:exclude true}}
 :add [{:id "gitlab.com:someone/project" :source "me" :default-branch "master"}]}
```

`:dir` is absolute, starts with `~`, or is relative to `:git-root` (default `~/git`). Without one, a clone lives at `<git-root>/<host>/<path>`. `:mirrors` lists the ids of copies of the repository on other forges, such as `["gitlab.com:someone/project" "codeberg.org:someone/project"]`, which `aro mirror` keeps in line with the repository, as described under [Mirror sync](#mirror-sync). A GitHub repository can name its mirrors in a custom property `mirrors` as well, a string of ids separated by whitespace such as `"gitlab.com:someone/project codeberg.org:someone/project"`; its ids come first, followed by those of `:mirrors`, and an id both list counts once. A mirror gets no clone or session of its own, even when a source lists it. `aro update` removes any push URL of `origin`, so `git push` reaches the repository alone. `:session` replaces keys of the generated session, a `nil` value removes one, and `:session false` generates none. `:session-file` moves the session to another path below the airmux directory. Repositories of the same name in different namespaces get the last segment of their namespace in front of the generated `session_name`, such as `charts-grafana` and `dashboards-grafana`, unless `:session` sets one.

## Groups and custom sessions

A group collects repositories into a ttt workspace and, with `:session`, a session opening it.

```clojure
{:groups [{:id "helm-charts"
           :match [{:namespace "team/helm-charts"} {:topic "helm"}]
           :include ["git.example.org:team/tools/chart-tests"]
           :exclude ["git.example.org:team/helm-charts/attic"]
           :dirs ["~/notes/helm"]
           :ttt "team-helm-charts.ttt"
           :session {:file "work/helm-charts/all.yml" :session_name "team helm charts"}}]
 :sessions {"metio/jaas.yml" {:session_name "jaas" :windows [...]}}}
```

Each map in `:match` selects the repositories for which all its keys hold: `:namespace`, `:namespace-prefix`, `:topic`, `:property`, `:host` or `:source`. `:property` maps custom property names to values, such as `{:property {:release "maven-central"}}`, and holds when the repository has each of them; a multi-select property holds when one of its values is the one named. Custom properties come from GitHub, which lists them with each repository of an organization. `:dirs` adds folders that are no repository to the workspace, resolved like a repository's `:dir`. `:sessions` are written as they are, for sessions spanning several repositories.

## Layouts

The plain layout is an ordinary clone. The worktrees layout is a bare repository in `.git` with a worktree per branch next to it: the default branch tracking its upstream, and `development` started from it without an upstream.

`aro layout REPO worktrees` moves the checkout as it is into a worktree named after its branch, with uncommitted changes, the index, untracked and ignored files included, and adds the default branch and `development` next to it. `aro layout REPO plain` keeps the worktree of the default branch, or of `--keep`, as the plain clone. The other worktrees are removed and their branches remain. A worktree to remove that holds uncommitted changes, untracked or ignored files, or a detached HEAD with commits no branch holds, refuses the switch before anything changes, and the error lists them. Both directions refuse a clone with a merge or rebase in progress, and switching to worktrees refuses one with submodules. Set the repository's `:layout` in the config afterwards, so sessions and new clones follow.

## Orphans

`aro orphans` lists every clone below `:git-root` that is neither the clone of a configured repository nor inside a group's `:dirs`, such as clones of repositories that were archived, moved or deleted on their forge. Each line names what the clone holds only locally. `aro orphans --delete` removes the orphans holding nothing of that kind, along with the directories they leave empty, and keeps the rest with the reason. A clone counts as holding local work when a checkout has uncommitted changes or untracked files, when it has stash entries, when a branch, tag, note or detached HEAD reaches commits no remote-tracking branch holds, or when git cannot read it. Ignored files do not count, so build output and editor settings are removed with the clone.

## Updating

`aro update` fetches every clone and brings each checked-out branch up to date with its upstream, or, for the default branch and `development` without an upstream, with the default branch of `origin`. It never loses local work:

- Uncommitted changes, staged and untracked files included, are stashed first and applied again afterwards, with the index as it was.
- A branch without commits of its own is fast-forwarded, and a branch with commits of its own is rebased.
- When the rebase conflicts, or the changes do not apply cleanly on the updated branch, the checkout goes back to the commit it was on with its changes as they were, and the branch is skipped. Changes to a file the update also changes stay in place when they merge without conflict.
- An update that starts tracking a file the clone holds as an ignored file, such as a local `.env`, is skipped, since it would overwrite that file.
- A detached HEAD, a merge or rebase in progress, a branch without upstream, and a branch whose upstream is gone are skipped.

With `:push-mirrors true` in the config, `aro update` also syncs the mirrors of each repository after fetching it, as `aro mirror` does.

Skipped branches print `[SKIP]` with the reason. A failed fetch prints `[ERROR]` and makes the command exit non-zero, which suits a systemd timer with `OnFailure=`. Git runs with its standard input closed and never asks for input: terminal prompts, askpass programs, Git Credential Manager dialogs, editors, and pagers are switched off, and git's messages are in English (`LC_ALL=C`). Credential helpers from your git config still answer. Unless `GIT_SSH_COMMAND`, `GIT_SSH` or a `core.sshCommand` for the checkout is set, ssh runs as `ssh -o BatchMode=yes`, so a run without a terminal fails instead of waiting for input. A configured ssh command is used as it is, so add `-o BatchMode=yes` to it for unattended runs. A mirror that starts with `-` is never passed to git, which would read it as an option, and is reported as a warning.

## Mirror sync

`aro mirror` fetches each clone whose repository has mirrors, from `:mirrors` or the custom property `mirrors`, and pushes the commit of origin's default branch to the default branch of every mirror, along with origin's tags. Other branches stay on origin. No push is forced:

- A mirror without the branch gets it, and one whose branch is behind origin's is fast-forwarded.
- A mirror whose branch is ahead of origin's or has diverged from it is left as it is and reported with `[WARN]`, naming the repository, the mirror and both commits.
- Tags the mirror lacks are pushed, and a tag the mirror holds at another object is left as it is and reported with `[WARN]`.
- A mirror that cannot be reached or rejects the push is reported with `[WARN]`, and the other mirrors and repositories are synced all the same.

Warnings leave the exit code at zero; a failed fetch of origin prints `[ERROR]` and makes the command exit non-zero. The sync pushes from the clone's own objects, so commits that reach origin's default branch on the forge, through a merge queue, the web interface or a bot, reach the mirrors on the next run. `aro update` syncs the mirrors only with `:push-mirrors true` in the config (default `false`), so that one machine pushes to them while the others only fetch:

```clojure
{:push-mirrors true
 :repositories {"github.com:metio/ilo" {:mirrors ["gitlab.com:metio.wtf/ilo"]}}}
```

A custom property `mirrors` on the repository, holding `gitlab.com:metio.wtf/ilo`, names the same mirror without the override. The property is read from the inventory, so a change of it takes effect with the next `aro fetch`.

## Maintenance and pruning

`aro maintain --schedule hourly|daily|weekly` runs `git maintenance run` for that schedule in every clone, with the tasks of git's incremental strategy except `prefetch`, which `aro update` makes redundant: `commit-graph` hourly, `loose-objects` and `incremental-repack` daily, and `pack-refs` weekly. Without a strategy, a scheduled run has no tasks, and aro sets it for the run instead of in each clone's config. Clones that do not exist yet are skipped, so the list of clones comes from the config and the inventory alone. A templated systemd service running `aro maintain --schedule=%i`, started by a timer per schedule, keeps every clone maintained.

`aro prune` deletes the local branches whose changes the default branch of origin already holds, such as branches merged upstream and branches never committed to. A merge queue that rebases lands each commit under a new id, so a branch also counts as merged when origin holds the patch of every one of its commits, as `git cherry` compares them. A merge commit on the branch keeps it, since it may hold a conflict resolution found nowhere else. The default branch, `development` and every branch a checkout has checked out stay. Every other branch stays too and is reported with `[SKIP]` and the number of its commits origin lacks, such as one squash-merged into a single commit whose patch differs from each of its own, or one never pushed. `--dry-run` lists what would be deleted.

A checkout left on a feature branch keeps that branch, so with `--switch-merged`, `aro prune` first returns each checkout whose branch origin has merged to its home branch: the default branch in a plain clone, and in the worktrees layout the branch the worktree is named after. The `development` worktree goes back to `development`, `main` stays on `main`, and a worktree you added for a branch of its own has that branch as its home and stays as it is. The home branch then catches up with origin as in `aro update`, its own commits rebased, and the merged branch is deleted with the others; every deletion prints the commit the branch pointed at.

A branch counts as merged when origin's default branch holds its tip and the branch shows how it got there: its reflog records commits made on it, a merge commit brought it in, or its upstream is gone. A branch started from the default branch and only fast-forwarded since stays. A branch whose tip origin lacks counts as merged when origin holds the patch of each of its commits. A checkout keeps its branch, reported with `[SKIP]`, during a merge or rebase, with uncommitted changes to tracked files, when another worktree has its home branch checked out, when the switch would overwrite ignored files, or while a process other than an idle shell has its working directory inside it. Untracked files carry over. Without `/proc` aro cannot see the processes and switches nothing.

`--switch-merged` on the command line switches right away. `:switch-merged true` in the config, or on a source or under `:repositories`, makes every `aro prune` switch, such as the one a timer runs, but only checkouts whose HEAD has not moved for `:quiet-hours` (default 24), so a branch you worked on recently stays checked out while you might still have it open:

```clojure
{:switch-merged true
 :quiet-hours 24}
```

## Generating and comparing

`aro generate` writes a session per repository and group for each session manager `:session-managers` names, by default `[:airmux]`, and the workspaces to `:ttt-dir` (default `$XDG_DATA_HOME/ttt`). A manifest at `:manifest` (default `$XDG_STATE_HOME/aro/generated`) records what aro wrote, so a later run deletes files it no longer generates, those of a session manager taken off the list included, and leaves other files alone. A workspace holds its folder paths as written, except that control, bidirectional, and zero-width characters appear as `\uXXXX` escapes.

Sessions, their `:session` overrides and the custom `:sessions` are written in airmux's keys, and each session manager renders them in its own format:

| Session manager | Output |
| --- | --- |
| `:airmux` | A YAML file per session below `:airmux-dir` (default `$XDG_CONFIG_HOME/airmux`), at its session file. |
| `:sesh` | One TOML file, `:sesh-file` (default `$XDG_CONFIG_HOME/sesh/aro.toml`), for `sesh.toml` to read with `import = ["~/.config/sesh/aro.toml"]`, so the rest of `sesh.toml` stays the user's. |

`[:airmux :sesh]` generates both. sesh opens a session's first window in its path and types its `startup_command` there; a first window without commands, such as `{"shell" nil}`, gets `disable_startup_command`, so the `startup_command` of sesh's `[default_session]` stays out of it. sesh opens every further window as a `[[window]]` that starts in the session's path, so aro gives that window a `cd` into its directory. sesh has no panes: a window keeps the first pane of its airmux window, its commands follow the session's and window's `pane_commands`, and `aro generate` warns about every pane and key that sesh cannot express, such as `layout` or `on_start`, and about sessions sharing a name, since sesh connects to the first of them. Windows written the same in several sessions, such as the worktree of the default branch, become one `[[window]]`. aro writes every clone's session, so sesh's `[[wildcard]]` patterns are only needed for directories aro does not manage.

`aro compare` reads the sessions and workspaces on disk and prints the config that would make aro generate them: layout overrides from the clones on disk, session keys that differ, files that match no repository, and group includes and excludes. A hand-written session naming directories that do not exist is reported as stale, and the generated keys are kept for it. A workspace on disk must be strict JSON of at most 1 mebibyte; one that is not fails the comparison, naming the file. `--toml` reads chezmoi data files listing repositories as `[[x_git_repos]]` tables with `upstream`, `worktrees`, `branch` and `local`.

## Development

The `.breto.edn` names the `metio/toolchains` groups that pin babashka and the lint tools CI runs. With that registry under the `:registries` of the [breto](https://github.com/metio/breto) config, `breto env` links them into the project:

```shell
eval "$(breto env)"
bb test
```

aro depends on briko as a git dependency in `bb.edn`, pinned to a commit; babashka fetches it on the first run.

## License

[0BSD](LICENSES/0BSD.txt).
