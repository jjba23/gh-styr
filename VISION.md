# Vision

gh-styr reads a Scheme file that says what each of your GitHub repositories
should look like, compares it with what the forge actually holds, and applies
the difference. This document says what that premise should eventually buy,
and which refusals are worth keeping.

## Where gh-styr is today

Fourteen modules under `src/gh-styr/`, about four thousand lines of Guile 3, MIT
licensed, with no build step. It configures repositories that already exist: a
`PATCH` of the settings a file names, a `PUT` of its topics, the analysis
switches that live on the code scanning endpoints, one `POST` or `PUT` per
ruleset and one `PUT` per protected branch, through the `gh` the operator has
already signed in.

What exists and is tested:

- **A configuration that is Scheme.** `defaults` states what every repository
  shares, `repository` states what one says, and the forms are values rather
  than a parser's output, so `map`, `let` and a lambda work the way they do
  everywhere else in a program. A key nothing declares is a key nothing
  manages.
- **A closed vocabulary.** Every key, every enum and every topic character is
  checked before a request is built, and an error names the key it is about.
  `#:merge-methods` expands into the three booleans it means, and writing both
  is refused rather than resolved.
- **A plan that is the whole reason to trust it.** `plan` prints the diff and
  changes nothing; `apply` sends only the keys that differ, in one `PATCH`, one
  `PUT` for topics, one `PATCH` per analysis endpoint and one `POST` or `PUT`
  per ruleset and per drifted branch protection; `check` exits non-zero when
  anything drifted, which is what makes it a gate in a pipeline.
- **Branch protection, stated as part of the repository.** A `branch` form
  declares the checks, reviews and switches of one branch. Because GitHub's
  endpoint replaces a branch's whole protection in one request, the form states
  all of it: an unwritten key is its default and the plan shows turning a live
  switch off. `fetch` reads every branch that has a classic protection back
  into the same form, and a snapshot plans clean.
- **Rulesets, stated whole.** A `ruleset` form declares a repository's ruleset:
  its target, enforcement, the ref patterns it covers, the rules it applies and
  the actors that may bypass it. A rule type this version cannot state is not
  guessed at — `capture-ruleset` answers `#f` and `plan` reports it — and a
  ruleset the forge does not hold is created rather than silently skipped.
- **The analysis a repository runs.** `#:codeql?`, `#:ai-scan?` and
  `#:ai-repository-scan?` compare the code scanning default setup and the two
  AI Scan switches, each on the endpoint it lives on, because none of them is a
  repository setting.
- **A terminal that reads well.** The plan, the apply and the summaries carry
  a banner, aligned keys and colour where the port can read it, and fall back
  to plain ASCII text on a pipe. `--repo` narrows a run to the repositories a
  text pattern names, and a pattern that matches none is an error rather than
  an empty pass.
- **The same comparison as a window.** `gh-styr gui` builds a GTK 4 window out
  of g-golf in Guile Scheme: the repositories on one side, the selected
  repository's description and diff on the other, a filter that scopes the
  list and the actions, progress one repository at a time, and Plan, Apply and
  Fetch calling the same procedures the command line calls.
- **A transport with no secret of its own.** The requests go through `gh api`,
  so authentication is `gh`'s, and a JSON body reaches it as a file rather than
  as words on a command line.
- **A suite that answers offline.** `gh-program` is a parameter; the transport
  specs point it at a fake `gh` in `test/fixtures/`, so a spec asserts on the
  exact argv and body a run would send, without a network and without a token.
- **A file made from what exists.** `fetch` reads every repository the token can
  see and writes it as a configuration, every setting stated — its topics, its
  analysis, its branches and its rulesets — so a file can start from the
  account as it is rather than from what somebody remembers. The written file
  plans clean: what it says is what the forge holds.

What it does not do is stated as plainly. It does not create, delete, rename or
transfer a repository. It does not touch labels, collaborators, files, releases
or actions permissions, and it does not manage the toggles GitHub keeps behind
its own settings page, such as Dependabot malware alerts, which no API field or
endpoint carries. The window is a view of the file, not an editor: it does not
change a setting behind the file's back.

## The vision

1. **The file is the whole truth about a repository, or it is honest about
   being part of it.** Today a key that is absent is a key gh-styr leaves
   alone, which makes a file a patch. The other reading — the file is complete,
   and a setting it does not name is set back to its default — is what a
   repository actually wants from "declarative" once every key is covered.
   Choosing between them per file, or per key, is the design question this
   project has to answer before it grows.
2. **A drift is found before a human notices it.** `check` in a scheduled
   pipeline, on the account's own repositories, turns "the wiki has been on
   since 2019" into a failing job with a diff in it. Nothing about the program
   changes; what changes is that somebody reads the answer.
3. **The account, not the repository.** A file that describes sixty
   repositories is read by a person deciding what the account is: which ones
   are archived, which ones have a discussion board, which ones still accept a
   merge commit. That is a shape a settings page cannot show and a table of
   sixty rows can.

## Features that are in scope and not built yet

- **Labels.** Declared as a list of name, colour and description, applied by
  creating, updating and deleting. Deletion is the hard part: a repository
  accumulates labels nobody declared, and removing them is a decision a file
  should make explicitly.
- **Adopting a whole account at once.** `fetch` writes one file from every
  repository the token can see; what it does not yet do is the same for the
  settings that are not per repository, below.
- **Creating repositories.** `gh repo create` is one line away, which is why
  this is not built: a program that creates is a program that deletes, and the
  refusal to touch a repository that does not exist is what keeps a typo in a
  file from making a new one.
- **The account-wide settings that are not per repository.** The profile, the
  default branch name for new repositories, the merge defaults applied to
  everything created from now on. These belong to the same file and to a
  different endpoint, and they are the half of "my GitHub" a repository file
  cannot see.

## Compared to related projects

| Project | What it is | Where gh-styr differs |
| --- | --- | --- |
| Terraform's GitHub provider | Repository settings, branch protection, teams, webhooks, as HCL | Enormous and complete, with a state file to keep and a provider to install. This is one endpoint's worth of settings, read by the language the rest of the account is written in |
| Probot's `safe-settings` | Settings as YAML, applied by a GitHub App across an organisation | Closest in spirit. Needs an App, a deployment and a running service; gh-styr is a command somebody runs, and the file is a program |
| `gh repo edit` | The settings you can change from the command line | One repository, one flag at a time, from memory. This is the file that remembers |
| `.github` repository settings files | What a repository says about itself, committed in it | Says what the repository's own files mean, not what the forge's settings are |
| Clicking through the web UI | The usual state of an account | Correct once, silent afterwards |

The others each solve a piece. What is missing from all of them for one
person's account of sixty repositories is a file that is small enough to read
in a sitting, is checked as it is written, and answers with a diff.

## In the long run

- **A plan that can be trusted blind.** The value of `plan` and `check` is
  that a human reads the diff and believes it. Every feature should be judged
  by whether it keeps that true; a setting gh-styr cannot read back is a
  setting it cannot diff, and belongs in a warning rather than in the plan.
- **One file per account, not per project.** The settings that make a
  collection of repositories a collection are the ones nobody writes down:
  which merge button, which topics, which analysis. A file that says them once
  is a file that makes a new repository obvious in its absence.
- **Small on purpose.** The program reads a file, asks a question twice and
  writes one answer. A feature that doubles it needs an argument first.

## Closing

The in-scope items are ordered by what a repository needs next: labels. The
design question in the vision — whether a file is a patch or a whole truth —
decides the shape of each, and deserves an answer before a patch. Branch
protection answered it for one object: a `branch` form states the whole
protection of that branch, because the endpoint replaces it whole, while
repository settings stay a patch. Rulesets answered it the same way: a
`ruleset` form states the whole ruleset, and the three analysis switches state
one field each on the endpoint that owns it.

*This document describes intent, not commitments.*
