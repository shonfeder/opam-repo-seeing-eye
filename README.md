# Opam Repo Seeing Eye

An assemblage of utilities to oversee the [opam repo CI](https://github.com/ocurrent/opam-repo-ci).

Just some hacks to help expedite triage of results at the moment. The current
status of this is rough, idiosyncratic utility for pragmatic personal use.

# Build

This project using dune package management, so, assuming a recent version of
dune (>= 3.24) you should just be able to clone it and run

```
dune duild
```

# Usage

## Have two opam-ci result locally

First, you must have saved the html result of the job status page from an older
and a newer run of opam-repo-ci locally, as HTML.

These will be pages from URLs like
`https://opam.ci.ocaml.org/github/ocaml/opam-repository/commit/742ee7e29c6671a1ba56acc49e195cced67246a3`,
which summarize the passing and failing results of a PR into the opam repo.

Note that you probably have to download these results from your browser, since
opam-repo-ci recently put guards up making naive use of `curl` fail.

## Produce a diff of the newer error results

Assume you have these results locally:

- `dune-3-23-0-Opam-CI.html`
- `dune-3-24-0-Opam-CI.html`

To produce a markdown report of the failures in the newer release which where
not reported in the older release, run

```
dune exec opam-repo-seeing-eye -- diff --older dune-3-23-0-Opam-CI.html --newer dune-3-24-0-Opam-CI.html > result.md
```

Certain classes of common irrelevant errors (such as missing package sources or
common internal errors from the opam CI system) are filtered out.
