# Opam Repo Seeing Eye

An assemblage of utilities to oversee the [opam repo
CI](https://github.com/ocurrent/opam-repo-ci).

# TODO
- [x] load results from file
- [x] parse results into structure:

    ``` ocaml
    type result =
    { package : string
    ; results : { kind = string list; result: string option } list 
    }
    ```

  where `result` is `None` if it passed or `Some msg` if it failed with the
  error message `msg`.
- [x] Compare two results, showing summary of new failures
- [x] fetch results from URL :: https://opam.ci.ocaml.org/github/ocaml/opam-repository/commit/f5aa06af0536fd71fe2fa400c30bf2a83f6bb8de
- [ ] cache results based on CI hash :: `f5aa06af0536fd71fe2fa400c30bf2a83f6bb8de`
- [ ] Fetch data from PR:
  - Date published
  - Title (for saving results)
  - Packages published (meta-data)
- [ ] Use PR derived data to create index of newer/older results, stored by
      fetching
- [ ] Interface for running thru triage and diagnosing issues?
