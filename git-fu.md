# Git repository and version helpers

```scheme
(import :clan/git-fu)
```

Utilities used by build scripts to inspect a checkout and derive a version identifier.

## URL and version parsing

```scheme
(normalize-git-url (url : :string)) => :string
(parse-git-description (description : :string)) => :list
(tag-versions-from-git-remote-line (line : :string)) => :list
```

Normalize supported HTTPS, SSH, and scp-style Git URLs to HTTPS. A description
ending in a commit count and seven hex digits splits into tag, count and hash. A
bare tag yields count zero and false for its hash. The line parser extracts
numeric version tags from `git ls-remote` output.

```scheme
(parse-git-description "v0.4-2-g012abcd") ;; => ("v0.4" 2 "012abcd")
```

## Repository metadata

```scheme
(gerbil.pkg)
(git-origin-repo)
(git-origin-branch)
(git-base-tag)
(git-repo-url repo)
(git-merge-base . revisions)
(git-commit-hash . args)
(git-commit-date . args)
```

Read package metadata in the working directory, resolve a configured remote, or
invoke Git to retrieve a merge base, commit hash or short commit date.

## Remote history

```scheme
(git-shallow depth: (depth 1) . args)
(git-unshallow)
(git-remote-tags)
(git-remote-version-tags)
(git-latest-version)
(git-remote-head (origin (git-origin-repo)) (branch (git-origin-branch)))
(git-up-to-date-with-branch? (commit (git-commit-hash)) (origin (git-origin-repo)) (branch (git-origin-branch)))
```

The shallow helpers fetch history. The tag and head helpers can contact the
remote. The ancestry check tests whether the remote branch head is a merge base of
the supplied commit and that head.

## Generating version information

```scheme
(number-of-commits-from-gitlab repo from to)
(git-describe commit: (commit #f)) => :string
(update-version-from-git name: name repo: (repo #f) path: (path #f) deps: (deps []))
```

The GitLab helper reads a comparison page. The version writer emits a Gerbil
source file registering the project name and version. If Git metadata is
unavailable, it keeps an existing file or writes an unknown version.
