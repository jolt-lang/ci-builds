# ci-builds

Release cascade for [jolt-lang](https://github.com/jolt-lang). When a library
gets a new tag, every library that depends on it moves its pin, passes its own
checks and gets a new tag, then the libraries that depend on those do the same,
until the whole organization has caught up.

It also runs a daily **bump sweep** that opens pull requests moving each
library's Jolt pin and its other dependencies, and an **automerge** pass that
merges the Jolt-pin pull requests once their CI is green.

Adapted from [jlt-commons/ci-builds](https://github.com/jlt-commons/ci-builds),
whose dependency graph (`fleet.deps`), bump sweep (`fleet.bump`) and automerge
(`fleet.automerge`) this reuses. The jolt canary, fan-out and dashboard from
there are left out: jolt-lang libraries take no `jolt-version` dispatch input,
and jolt's own nightly already gates on its libraries.

## How it works

The `cascade` workflow runs twice an hour and on demand. Each run goes round in
a loop:

1. **Read the graph.** One GraphQL query per 25 repositories returns each
   repository's root `deps.edn`, its tags and its default branch head. Every
   git coordinate that names another jolt-lang repository is an edge, and each
   pin is judged `current`, `behind` or `unknown` (see below).
2. **Plan.** A library is *pending* when it pins another jolt-lang library
   behind that library's latest tag (or, for an untagged library, behind its
   head). A pending library is *ready* once nothing upstream of it is
   pending. So a library that pins two moving libraries waits for the later
   one, and moves and retags once, not twice.
3. **Step each ready library** through one pull request from a branch named
   `cascade`:
   - No pull request yet: cut `cascade` from the default branch head, rewrite
     the behind pins in `deps.edn` (`:git/sha`, and `:git/tag` where the pin
     has one; layout and comments are kept), and open the pull request.
   - Checks still running: wait.
   - Checks failed: comment once and hold. The library stays pending, so
     everything downstream of it waits too.
   - Branch behind its base: update the branch so the commit that gets
     tagged is one that was tested, then wait for the checks again.
   - Checks green: squash-merge, delete the branch, and tag the merge commit
     with the next patch version (`v0.2.2` → `v0.2.3`).
4. **Go round again** after a minute. The new tags make the next libraries
   down ready. The run ends when no library moved in a round or
   `CASCADE_MINUTES` (default 50) have passed. A scheduled run then picks up
   where it left off.

Details:

- **Retag only when it matters.** A library is tagged only when a pin under its
  top-level `:deps` moved. A bump in an alias (`:test`, `:examples`, ...)
  changes nothing its users get, so it is merged without a tag.
- **Untagged libraries** (no semver tag yet) are merged but never tagged.
  Their dependents pin a commit, and follow the new head on the next round.
- **No checks.** A pull request with no check runs at all counts as green 5
  minutes after its commit, so a repository without CI does not block the
  cascade.
- **An upstream moves again** while a pull request is open: the pull request's
  body carries a hidden marker naming the commits it moves to. When that no
  longer matches, the branch is cut again from the default branch with the new
  targets. **That drops any fix pushed to the branch**, which then has to be
  redone against the new upstream.
- **Fixing a held library.** Push the fix to its `cascade` branch. The cascade
  merges and tags it once the checks pass. To skip a release instead, close
  the pull request. A new one opens when the dependency moves again.
- **Excluded repositories** (`fleet.json`) are never changed, and nothing waits
  on them.
- **Cycles.** A library in a dependency cycle has itself upstream, so it is
  never ready. It shows in the run summary as waiting.
- **Other organizations.** Only jolt-lang repositories are read and changed. A
  pin of a jlt-commons library is not an edge.

Each run writes what it planned and did to the job summary. A run fails, and
GitHub emails whoever last changed the workflow's schedule, when a library ends
it on an `error` (a refused API call, say) or `skipped` (a `deps.edn` the
cascade could not rewrite). A pull request with failing checks does not fail
the run: it says so on the pull request, and failing for it would repeat every
tick until someone fixes it.

## Bump sweep and automerge

`bump.yml` runs daily (05:23 UTC) over every repository under `bump` in
`fleet.json`. It runs [yeesun](https://github.com/jlt-commons/yeesun), an antq
fork that understands Jolt pins, in two lanes, each with its own branch and
pull request:

| lane | branch | moves | merged by |
|---|---|---|---|
| jolt | `antq/jolt` | only the Jolt pin in workflows (`setup-jolt` input, `JOLT_VERSION`), to jolt's latest release | `automerge.yml`, when the repo has `"automerge": true` |
| deps | `antq/bump` | every other dependency with a git tag and sha, **except jolt-lang's own libraries** | a person (the configured reviewers are requested) |

jolt-lang libraries are left out of the deps lane because the cascade moves
them, and retags afterwards. Two lanes moving the same pin would fight.

The workflow downloads yeesun as a standalone binary. `YEESUN_VERSION` and
`YEESUN_SHA256` in `bump.yml` pin the release, so move both to take a newer one.

The sweep never merges. `automerge.yml` (twice an hour) merges an `antq/jolt`
pull request only when all of these hold: the bot opened it and wrote every
commit, its diff changes nothing but `x.y.z` version words in
`.github/workflows/*.yml`, the head is at least 10 minutes old, every workflow
run on it passed, and at least one changed workflow ran green. Upstream, the
Jolt pin also had to pass the fleet canary first. jolt-lang has no canary, so
the pull request's own CI is the check. Anything that fails a check is left
open with the reason in the log.

A pull request the sweep opened stops being refreshed once anyone else pushes
to its branch. If you close one without merging, that lane leaves the repo
alone until you delete the branch. Hand-run dispatches of either workflow are
dry runs unless `dry-run` is unticked.

`fleet.json`:

```json
{"bump_requires_review_rule": false,
 "bump": {"glimmer": {"reviewers": ["yogthos"], "automerge": true}}}
```

With `bump_requires_review_rule` set to `true`, a repo is skipped unless its
default branch has a ruleset requiring an approving review that is re-required
on push. That is upstream's rule. It is off here because no jolt-lang repo has
such a ruleset.

## Pin states

| state | meaning |
|---|---|
| current | the latest semver tag, its commit, the default branch head, or a commit that contains the latest tag |
| behind | an older tag, or a commit the latest tag is not in. For an untagged library, anything but the head |
| unknown | a `:git/ref`, a tag the library does not have, or a commit that could not be compared |

Only `behind` pins move. A bare sha that matches no tag and is not the head is
checked with GitHub's compare API, since it may sit after the last release.

## Using it

Tag a library as usual (`git tag v0.2.2 && git push --tags`). Within half an
hour the cascade picks it up. To start it now, or to see what it would do:

```
gh workflow run cascade.yml --repo jolt-lang/ci-builds
gh workflow run cascade.yml --repo jolt-lang/ci-builds -f dry-run=true
```

Locally, with your own token. A dry run only reads:

```
GH_TOKEN=$(gh auth token) jolt fleet:cascade --dry-run
GH_TOKEN=$(gh auth token) jolt fleet:deps --out deps.json
```

`deps.json` is the whole graph. For each library it carries `latest`,
`upstream`, the `waves` its dependents retag in, and every edge with each pin's
`dep`, `path`, `tag`, `sha` and `state`.

## Setup

The cascade writes to other repositories and needs their checks to run on what
it pushes. `GITHUB_TOKEN` can do neither, so it runs as a GitHub App:

1. Create an App under the organization
   (`https://github.com/organizations/jolt-lang/settings/apps/new`), with
   webhooks off and these repository permissions:
   - Contents: read and write (branches, commits, tags)
   - Pull requests: read and write
   - Checks: read
   - Actions: read (automerge reads the workflow runs)
   - Workflows: read and write (the Jolt-pin pull requests change workflow
     files, and update-branch may bring in a base that changed one)
   - Metadata: read (mandatory)
2. Generate a private key, and install the App on **all repositories** of
   jolt-lang. A repository outside the installation is invisible to the graph.
3. In `jolt-lang/ci-builds`, add the repository secrets `APP_CLIENT_ID` (the
   App's Client ID) and `APP_PRIVATE_KEY` (the `.pem`).
4. Optional repository variables: `CASCADE_MINUTES` (default `50`) and
   `TOOLS_JOLT_VERSION` (default `0.8.28`, the jolt that runs these tools,
   never the one under test).

Branch protection that requires a review blocks the merge. The cascade reports
such a pull request as `blocked` and leaves it to a person.

## Configuration

`fleet.json`:

```json
{"org": "jolt-lang",
 "exclude": {"jolt": "the runtime itself; it pins no library"}}
```

`exclude` maps a repository name to the reason it is never changed by the
cascade. `bump` and `bump_requires_review_rule` are described under the bump
sweep above.

## Working on it

```
jolt test           # run the suite, exit 1 on any failure
jolt tasks          # list every task with its doc
jolt nrepl-server   # a REPL for editors, writes .nrepl-port
```

Code is in `src/fleet/`: `deps` reads the graph, `cascade` plans and acts,
`bump` and `automerge` are the sweep and its merge pass, `github` is the REST
client and `cli` holds the task entry points. Tests are
in `test/fleet/`. The network sits behind an injected client map, so the suite
runs offline.

## Licence

Copyright (c) 2026 Burin Choomnuan.

Distributed under the Eclipse Public License 2.0. The full text is in
`LICENSE`. SPDX identifier: `EPL-2.0`.
