<!--
 This file is auto-generated.

 Edit the files in the `docs/` directory and run `make README.md` and `make
 manpage` to regenerate those respective files.
-->

# NAME
Harmony - Harmonize with coworkers around GitHub reviewing

# INDEX

- [NAME](#name)
- [SYNOPSIS](#synopsis)
- [DESCRIPTION](#description)
- [Dependencies](#dependencies)
- [Installation](#installation)
- [Bash completion](#bash-completion)
- [Zsh completion](#zsh-completion)
- [Initial configuration](#initial-configuration)
- [Usage](#usage)
- [Developing](#developing)
- [SUBCOMMANDS](#subcommands)

# SYNOPSIS
`harmony [-v/--verbose] <subcommand>`

`harmony branch` \
`harmony config [property] [value]` \
`harmony contribute [options]` \
`harmony graph {team-slug} [options]` \
`harmony health` \
`harmony help [subcommand]` \
`harmony label {label} [...]` \
`harmony list [team-slug]` \
`harmony pr [options]` \
`harmony quick [options] [issue-title | #gh-issue-number | %jira-slug] [...]` \
`harmony reflect` \
`harmony request {team-slug | +user-login} [options]` \
`harmony rq {team-slug | +user-login} [options]` \
`harmony slow [options] [issue-title | #issue-number]` \
`harmony sync` \
`harmony version` \
`harmony whoami`

# DESCRIPTION
Harmony is a tool that helps teams keep GitHub reviews running smoothly.
It takes the work out of picking someone from a pool of developers to review a
new PR. Harmony does this by determining who on a particular GitHub Team has the
least current/recent review workload.

Harmony offers a heuristic for PR review requests that is different than
GitHub's round robin or weighted algorithms, but Harmony can also work well even
if your team uses GitHub's automatic PR review requests ([see below](#deferring-to-github)).

Harmony has grown over time to also offer shortcuts that make working with pull
requests and their tickets and branches easier (an admittedly subjective thing).
If the opinionated decisions made in building this tool end up working for you
(e.g. using slugs in branch names to tie branches to issues, using comments in
issues to determine if downstream PRs should close them, etc.) then you may find
that harmony automates much of the glue for you without requiring as much manual
work (or relying as much on GenAI skills).

## Dependencies
### Runtime
Running Harmony requires NodeJS 24+ (and a local installation of `git`) or
alternatively Nix with flakes enabled. It may work on older NodeJS versions, but
its good not to fall too far behind the EOL for NodeJS anyway!

If you'd like to try Harmony out without even "installing" it and you have Nix
installed with flakes enabled, you can run it as 
`nix run github:mattpolzin/harmony`. This will take quite a while if you don't
use the harmony binary cache (see the install section below).

### Build time
Harmony can be built with `nix` or using `make` which in turn requires you have
the `pack` Idris2 package manager installed.

Building the latest commits of Harmony is only tested to work against the latest
package collection but may work from one that is sufficiently recent as well.

## Installation
You can install Harmony in several different ways, though by far the easiest is
to install it via the Node Package Manager (NPM).

### NPM
You can install Harmony via npm directly by running 
`npm install -g @mattpolzin/harmony`.

### GitHub Release
You can install any Harmony release by downloading the `harmony-npm.tar.gz` file
from the GitHub Release page, unzipping it, and running `npm install --global`.

### Nix Flake
You can add Harmony to your Flake inputs as follows:
```nix
  inputs = {
    ...
    harmony.url = "github:mattpolzin/harmony";
    harmony.inputs.nixpkgs.follows = "nixpkgs";
  };
```

Then, in your outputs, bring Harmony into a package install list as
`harmony.packages.<system>.harmony`.

Harmony builds are cached in Cachix. You can take advantage of those builds by
_not_ making the harmony input follow your nixpkgs and then adding
`https://gh-harmony.cachix.org` to the list of `substituters` and
`gh-harmony.cachix.org-1:KX5tTtEt3Y6an8pywe3Cy6jR9bUo+1Cl7hJmh+5eI4I=` to the
list of `trusted-public-keys`.

### From Source
The build script assumes `pack` with a recent version of the package collection
is installed on your system.

Build Harmony from source with a call to `make`. Then install it globally with
`make install`.

## Bash completion
Set up Bash completion by adding the following to your Bash resource file or
profile:
```shell
eval "$(harmony --bash-completion-script)"
```

## Zsh completion
Set up Zsh completion by adding the
following to your Zsh resource file or profile:
```shell
eval "$(harmony --zsh-completion-script)"
```

## Initial configuration
For most things harmony does, you need to have a GitHub 
[Personal Access Token](https://docs.github.com/en/github/authenticating-to-github/keeping-your-account-and-data-secure/creating-a-personal-access-token).

Your Personal Access Token should have the following permissions:
- `repo` (Full control of private repositories)
- `read:org` (Read org and team membership, read org projects)
- `read:project`
- `read:user`
- `user:email`
- `read:discussion`
- `read:enterprise` (Read enterprise profile data)

You can either add the PAT to your environment as the `GITHUB_PAT` (or
alternatively `GH_TOKEN`) variable (perhaps exporting it from your shell
resource file or profile) or you can store your PAT in Harmony's config file.
The first time you start Harmony, it will ask you to configure your PAT if you
don't want to use the Environment variable. You only need one of (a) the ENV var
and (b) the config property and the environment variable will take precedence if
you have both set.

The first time you start Harmony in any particular folder, you will be asked to
provide some information about the GitHub repository you are working with. This
information is stored in a file named `harmony.json` in the current working
directory. You generally probably want one harmony config per repo so the best
place to initialize it from is the repository root folder. You can move
`harmony.json` there by hand after the fact as well.

Note that the GitHub organization and repository are both slugs, not names.
These are the values you find in a GitHub URL pointing to your repository.
Harmony works with personal repositories but some of Harmony's features are not
available for these repos because they do not have teams or members.
```
$ harmony sync
Creating a new configuration (storing in harmony.json)...

Harmony uses a GitHub Personal Access Token (PAT) to communicate with GitHub.
You can set this via the $GITHUB_PAT or $GH_TOKEN environment variables or a config property.
If you don't set in your config now, you can set later with `harmony config githubPAT abcdefg`.
The ENV var will always take precedence over the config property.

What PAT would you like to set in the config file (ENTER for default: unset)?

What GitHub org would you like to use harmony for (ENTER for default: myorg)?

What repository would you like to use harmony for (ENTER for default: myrepo)?

What GitHub remote repo would you like to use harmony for (ENTER for default: origin)?

Would you like harmony to comment when it requests reviewers? [Y/n] 
Would you like harmony to request team reviews in addition to individuals when it requests reviewers? [Y/n] 
Creating config...
```

## Usage
Once configured, Harmony supports the following commands that are documented
below: `config`, `branch`, `pr`, `quick`, `slow`, `label`, `request` (also
aliased to `rq`), `contribute`, `whoami`, `reflect`, `list`, `graph`, `health`,
and `sync`.

Some of Harmony's features will request you to enter titles, descriptions, etc.
at the CLI. You can walk through these prompts and enter values interactively
from the shell, but the experience of entering longer descriptions via a text
editor is much more pleasant. Make sure you have the `$EDITOR` environment
variable set to your preferred editor if you want Harmony to redirect you to
the editor to enter longer text values. This is highly recommended.

**Example `$EDITOR` Values:**

- Vim: `export EDITOR=vim`
- VS Code: `export EDITOR='code --new-window --wait'`

**Note on color output:**
Harmony uses colored output for some commands. You can adjust these colors
slightly with the `theme` configuration option. You can also use the `NO_COLOR`
environment variable to disable all colored output. Lastly, Harmony will avoid
colored output when it determines `stdout` is not a TTY device (as is the case
for e.g. redirecting harmony output into a file or piping into `cat`: 
`harmony ... | cat`).

**Getting more details:**
Harmony supports a `-v/--verbose` flag that can be used with any subcommand to
print more detailed information while the command runs. This flag can be
specified multiple times (`harmony -v -v`) to get even more granular output.
### Jira
Harmony is primarily focused on on the GitHub aspects of collaboration but it
has some support for Jira tickets as an alternative to GitHub tickets.

All Jira functionality is optional and can be ignored if your org does not use
Jira to track issues.

To set Jira up, tell harmony about your org's Jira domain and your Jira username
(email):
```shell
harmony config jiraDomain me.atlassian.net
harmony config jiraUser my-email@me.com
```

Next, generate a personal API Key for Jira and either pass it to
`harmony config jiraPAT <api-key>` or export it into your shell environment as
`$JIRA_API_TOKEN` or `$ATLASSIAN_API_TOKEN`.

You more than likely want harmony to parse branch names looking for Jira slugs
which can be set up with:
```shell
harmony config branchParsing jira
```

Now create your branches with a Jira slug anywhere in the name to have harmony
pick up information about the ticket when you run `harmony pr` commands. If you
use `harmony quick %PROJ-123` then harmony will create a branch for you that
references the slug. Using the `quick` command has the benefit of knowing right
away if you have a typo in your slug and tab-completion can also help you fill
in the slug if you aren't copy-pasting it into the shell. Note that tab
completion will only find Jira tickets that are currently open and assigned to
you.

## Developing

### Testing
Tests are written in two distinct ways.

#### Golden Tests
Golden Tests can be run with `make test`. You'll need a few common tools (in
addition to the tools required to build harmony) in your `PATH` to run all the
tests:
  - `realpath`
  - `sed`
  - `xargs`

#### Inline Tests
Some tests are written into the Harmony codebase. These tests live in `Test.idr`
files located in a subfolder for the module being tested. For example,
`src/Commands/Graph/Test.idr` contains the `Commands.Graph.Test` module which
has tests for the `Commands.Graph` module.

These tests are always going to come in one of two forms of equality check.
First, compile-time equality checks:
`testSometing : someFun "some string" === "some other string"`. These test that
certain inputs to functions result in expected outputs. They require the
function to be able to be evaluated at compile time. In cases where a function
cannot be fully evaluated at compile time, the second variant can be used:
`testSomethingElse : someFun "some string" ==> "some other string"`. In this
second variant, the test will be run by `make type-test` rather than at compile
time.

# SUBCOMMANDS

## `branch`
Print the URI for accessing the currently checked out branch on GitHub.

Many operating systems have an `open` command (though the name "open" is not
ubiquitous); this means you can run something like `open $(harmony branch)` to
open a web browser to the current branch on GitHub.

## `config [property] [value]`
Read a given configuration property or show all current configuration.
`harmony config <property> <value>` will set the configuration property.

Not all configuration properties can be read/set with this command.

### Properties

`requestTeams` (`true`/`false`) 
: When picking a team to review, request review from the whole team, not just one user on the team. If you have GitHub configured to pick a member of a team to review when the team is requested, you probably want to set this to `true` so harmony tells GitHub the team from which GitHub should then pick an individual.

`requestUsers` (`true`/`false`) 
: When requesting a team to review, pick a user from the team to review as well. If you have GitHub configured to pick a member of a team to review when the team is requested, you probably want to set this to `false` so harmony does not also pick a user.

`commentOnRequest` (`none`/`name`/`at-mention`) 
: When requesting a reviewer chosen by Harmony, comment on the pull request or not.

`branchParsing` (`none`/`jira`/`github`/`both`) 
: Optionally extract a Jira ticket slug or GitHub issue number from the branch name and prepend it to the PR title or body to link the PR and ticket/issue.

`titleSlugPosition` (`prefix`/`suffix`) 
: If a Jira ticket slug is found in the branch name, whether to prepend or append it to the PR title.

`bugfixPRTitlePrefix` (optional string) 
: A string to prefix default PR titles with when the branch the PR is being created from is determined to be a bugfix branch (branch name starts with 'bugfix'). For example, a common prefix is '[fix]'.

`addPrTreeDescription` (`true`/`false`)
: Determines whether to add a tree of PRs to the description for any PR that is into a branch other than the `mainBranch` configured.

`defaultRemote` (optional string) 
: When pushing new branches, what remote destination should be used.

`mainBranch` (optional string) 
: When creating a PR, this is the default base branch.

`defaultProject` (optional number) 
: A project to add new issues to. If unset, new issues aren't added to any projects.

`defaultParentIssue` (optional number) 
: An issue to add new issues to. If unset, new issues aren't added to any parent issue.

`theme` (`dark`/`light`) 
: Use colors suited better for either a dark or light Terminal background.

`githubPAT` (optional string) 
: If the `$GITHUB_PAT` and `$GH_TOKEN` environment variables are not set, this Personal Access Token is used to authenticate with GitHub.

`jiraPAT` (optional string)
: If the `$JIRA_API_TOKEN` and `$ATLASSIAN_API_TOKEN` environment variables are not set, this Personal Access Token is used to authenticate with Jira. You don't need Jira configured if your org does not use Jira.

`jiraUser` (uptional string)
: The username to use to authenticate with Jira.

`jiraDomain` (optional string)
: The Jira domain to use.

## `contribute [-c/--checkout | -l/--list] [-<num>] [-i/--ignore {<uri> | <pr-number>}]`
Print the URI of the oldest non-draft PR waiting for your review. If you are not
requested for review on any PRs, Harmony will suggest a PR that your review is
not requested on.

You can skip PRs and retrieve the next-oldest one by passing a dash followed by
the number to skip (e.g. `-2` to skip the two oldest waiting PRs).

You can also more permanently ignore a particular PR (perhaps it has gone
stagnant but your org does not want to close it for whatever reason). To do
this, use the `--ignore` or `-i` option and pass it the GitHub URI or the Pull
Request Number of a PR to ignore. This PR will be omitted from consideration for
the `contribute` command from then on. This only impacts your local machine
where the ignore list is stored in Harmony's config file.

You can simultaneously get the URI for a PR to review and checkout the branch
needing review by passing the `--checkout` or `-c` option to the `contribute`
command.

Many operating systems have an `open` command (though the name "open" is not
ubiquitous); this means you can run something like `open $(harmony contribute)`
to open a web browser to the PR that Harmony is suggesting.

You can also run `harmony contribute --list` if you want to list out a few PRs
to consider reviewing them instead of choosing just one PR to look into and
printing that PRs URI.

### Examples
Retrieve a URI for the oldest unreviewed and open PR (prioritizing PRs for which
you are a requested reviewer):
```shell
harmony contribute
```

Retrieve a URI for a PR to contribute a review, skipping over the first 3
suggestions:
```shell
harmony contribute -3
```

Retrieve a URI for a PR to contribute a review and check the git branch out as
well:
```shell
harmony contribute --checkout
```

Permanently ignore a PR by URI:
```shell
harmony contribute --ignore https://github.com/myorg/myrepo/pull/1234
```

Permanently ignore a PR by its number:
```shell
harmony contribute --ignore 1234
```

## `graph [--completed] {team-slug}`
Graph the relative review workload of each of the members of the given GitHub
Team.

You can optionally graph completed PR reviews with the `--completed` flag as
well, though these are not considered for Harmony's weighting algorithm for
review workload.

## `health`
Graph all open PRs grouped by the month when each was created.

The idea is that a healthy repository does not have many old PRs still open
because those PRs represent effort spent by developers that hasn't yet paid off.

<!-- image location is intentionally relative to repository root -->
![Health Screenshot](./docs/images/health.png)

## `help [subcommand]`
Print help.

## `label {label} [...]`
Helps you create a PR if one does not exist yet and then it will apply the given
labels to the PR.

Note that labels are _not_ prefixed with '#' for this command. There is no need
to differentiate labels from other kinds of arguments to `harmony label`.

## `list [team-slug]`
Running `harmony list` will list all the teams for the configured GitHub
organization.

Running `harmony list <team>` will list the members of the given GitHub Team.

## `pr [--draft | --ready] [--issue] [--project {<project-number> | <project-title>}] [-i/--into {<branch-name>}] [-o/--output {format}] [--print-tree] [#label, ...]`
With a branch checked out will reach out to GitHub to determine if there is an
open PR for that branch. If there is a PR, Harmony will print a URI that can be
used to view the PR. If there is not a PR, Harmony will help you create one. The
`--print-tree` flag will print a tree of PRs for branches between the current
one and the `mainBranch` of the repository and between the current PR and any
downstream PRs instead of just printing the URI for the current branch's PR. New
and existing PRs can be marked as drafts by specifying the `--draft` flag with
the `pr` command or they can be marked as ready for review with the `--ready`
flag. The default behavior for new PRs is to mark them ready.

When creating a new PR interactively, `--issue` creates a GitHub issue first,
uses its title as the default PR title, and adds the usual `Related to #N` link
to the PR body. `--issue` can create issues for existing PRs and add a comment
on the PR referring to the new issue -- It cannot set the issue up to
automatically close when the PR merges but this can be set up afterwards in the
GitHub web app.

When creating a new issue (see `--issue`), the `--project` option can be used to
associate the new issue with an existing project.

Issue creation is not supported for Jira issues yet.

By default this command outputs to a shell format that is colored (if supported)
but you can use the `--output markdown` option to output to a markdown syntax
instead.

If you need to create a PR still, you will be prompted for a branch to open the
PR against (merge into, eventually), a title for the PR, and a description for
the PR. If you have an `EDITOR` environment variable set, Harmony will use that
editor to get the PR description from you. If you have a PR template at
`.github/PULL_REQUEST_TEMPLATE.md`, Harmony will also preload that into your
editor. If you do not have an `EDITOR` environment variable set, you will still
be able to enter a description from the command line but PR templates are only
supported when an `EDITOR` is specified.

If you are creating a new PR from a branch that refers to a GitHub or Jira
issue (and you have GitHub or Jira branch parsing or both enabled in your
harmony config) then harmony will prepend the issue information onto your new
PR description in a commented out block for you to reference or copy into the
PR description as needed.

You can specify the branch to merge into via the `--into` CLI argument if you
want to as an alternative to the interactive prompt.

You can also specify any number of labels to apply by prefixing them with '#'.
For example, `harmony pr \#backport \#bugfix` would create a PR and apply the
`backport` and `bugfix` labels. Note that some shells will require you to escape
the `#` or else it will be considered a comment and not passed to harmony as an
argument.

If you are using harmony from a script or some other environment without TTY
support, harmony will print a GitHub URL that can be used to create the PR. This
mode of operation will ignore the `--draft` and `#label` options. `--issue` is
interactive-only because it prompts for issue details.

Many operating systems have an `open` command (though the name "open" is not
ubiquitous); this means you can run something like `open $(harmony pr)` to open
a web browser to an existing PR for the current branch.

### Examples
Create a draft pull request for the current branch:
```shell
harmony pr --draft
```

Create a PR for the current branch and add the `urgent` label:
```shell
harmony pr \#urgent
```

Create a pull request that will merge into the hypothetical pre-existing
`release/2_0` branch:
```shell
harmony pr --into release/2_0
```

Create a GitHub issue and then create a PR linked to that issue or comment on
an existing PR with reference to the new issue:
```shell
harmony pr --issue
```

Print a PR Tree:
```shell
harmony pr --print-tree
```

<!-- image location is intentionally relative to repository root -->
![PR Tree Screenshot](./docs/images/pr-tree.png)

Print a PR Tree in Markdown (well suited to GitHub PR descriptions):
```shell
harmony pr --print-tree --output markdown 
```
> ⨀ `main`
>> ↖ `feature/352/test-a` (https://github.com/mattpolzin/harmony/pull/357)
>> **Test A**
>>> ↖ `feature/353/test-b` (https://github.com/mattpolzin/harmony/pull/358)
>>> **[[** -> _you are here_ <- **]]**
>>> **Test B**
>>>> ↖ `feature/354/test-c` (https://github.com/mattpolzin/harmony/pull/359)
>>>> **Test c**
>>>>> ↖ `feature/362/test-c2` (https://github.com/mattpolzin/harmony/pull/363)
>>>>> **Test C2**

>>>> ↖ `feature/355/test-d` (https://github.com/mattpolzin/harmony/pull/360)
>>>> **Test D**
>>>>> ↖ `feature/356/test-e` (https://github.com/mattpolzin/harmony/pull/361)
>>>>> **Test E**

## `quick [--bugfix] [--project {<project-number> | <project-title>}] [issue-title | #<gh-issue-number> | %<jira-slug>] [...]`
Helps you create a new GitHub issue and a branch to work on that issue all in
one go. The branch name will be structured such that if you have GitHub branch
parsing on then the PR you create for the branch later on will refer to the
issue created now.

By default the branch created will be prefixed with `feature` but if you specify
the `--bugfix` flag then the branch's prefix will be `bugfix`.

By default the issue created will not be associated with any projects. If you
specify the `--project` option with either a project number or project title
then that project will be looked up and associated with the new issue. You
cannot create new projects this way; only existing projects are supported.

If your only argument (possibly in addition to the bugfix flag) is
`#<issue-number>` for an existing GitHub issue or `%<jira-slug>` for an existing
Jira issue then the new branch will point at that existing issue. Otherwise, all
additional arguments other than `--bugfix` and `--project {ref}` will be used as
the issue title. If you don't specify a title at the CLI then you will be
prompted to enter the issue title interactively. You will also be prompted for
the issue description interactively regardless.

Issue creation is not yet supported for Jira issues, only referencing existing
Jira issues.

### Examples
Create an issue and bugfix branch:
```shell
harmony quick --bugfix
```

Create an issue with the title 'widget fails to create' and bugfix branch:
```shell
harmony quick --bugfix widget fails to create
```

Create a branch for the existing issue with GitHub issue number `345`:
```shell
harmony quick \#345
```

Create a branch for the existing issue with Jira slug `PROJ-345`:
```shell
harmony quick %PROJ-345
```

Create an issue (and branch) and associate it with the 'Cool Features' project:
```shell
harmony quick --project "Cool Features"
```

## `reflect`
Show a summary of your review requests and authored pull requests.

<!-- image location is intentionally relative to repository root -->
![Reflect Screenshot](./docs/images/reflect.png)

## `request {<team-slug> | +<user-login>} [#<label>] [...]`
Helps you create a PR if one does not exist yet and then it will request reviews
from teams and/or users.

There is also a `harmony rq` alias for `harmony request`.

If `harmony config requestUsers` is `True` (defualt) then harmony will pick
someone to review the PR (from one of the listed teams). If `harmony config
requestTeams` is `True` (default) then harmony will request reviews from the
teams you listed. If `harmony config commentOnRequest` is `True` then harmony
will comment on the Pull Request indicating that teams & users were
"harmoniously requested" -- this comment will @mention requested users so it may
be useful or annoying depending on the requested user's GitHub notification
settings.

You can also require that specific additional users (on top of the one Harmony
will pick for you) are requested to review the PR. You do this by specifying
those users' logins prefixed with '+' as arguments to Harmony. This will request
review from those specific additional users regardless of the `requestUsers`
setting; that setting controls whether Harmony picks users from each Team you
specify to review PRs.

You can optionally apply any number of labels to the PR at the same time as
requesting reviewers by prefixing the labels with '#'.

### Deferring to GitHub
If your team has GitHub set up to auto-request reviews from individuals when a
team is requested for review, you probably want to tell harmony not to also pick
someone using its heuristics. You can run the following `config` commands to
tell harmony to request a team but not also pick an individual from that team:
```shell
harmony config requestTeams true
harmony config requestUsers false
```
This does not prevent you from requesting specific individuals with the
`+<user>` syntax described above.

### Examples
Request review from the most available reviewer from the "developers" GitHub
Team:
```shell
harmony request developers
```

Request review from the most available reviewer from either the "frontend" or
"backend" GitHub Team:
```shell
harmony request frontend backend
```

Request review from the most available reviewer from the "web" team and
additionally request review from the users with logins "carl001" and "emmaham":
```shell
harmony request web +carl001 +emmaham
```
## `slow [-s/--stub] [issue-title | #<issue-number>]`
Set an issue to be the parent of upcoming `quick` issues and optionally stub out
any number of sub-issues immediately.

## `sync`
Sync the locally configured team slugs and user logins that are used by
auto-completion for Harmony. This sync is also performed automatically the first
time you run Harmony after more than a day without the configuration being
synced.

## `version [-s/--short]`
Print Harmony's version.

To print a shortened output more useful from scripts, pass `-s` or `--short`.

## `whoami`
Print information about the currently configured and authenticated user.

