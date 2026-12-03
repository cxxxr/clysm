# Instructions for Claude

Work on a branch and open a pull request for each piece of verified work
(`gh pr create`); do not push to main directly. Commit, push the branch and
open the PR without being asked (no force push to main). Before opening it,
run the checks the change needs (`make test`; for compiler or runtime changes
also `make ansi` and `make test-all`, which includes the self-hosting check).

Merge such a pull request yourself once its checks pass (CI and the checks
above), so that later branches build on it.

## The native GUI engine

Clairn (github.com/cxxxr/clairn, `~/src/clairn`) builds native desktop GUI
applications (like Zed or Figma's desktop app) with Clysm's `--target
native`: its GUI framework Stele (Clairn's `stele/ui/`, which was `ui/`
here; the system `stele`, the package `STELE/UI`) and its core as the
engine that styles, lays out and draws them. The plan is
`docs/gui-engine.md` in Clairn (Japanese); its section 6 lists the changes
it asks of Clysm (C files of one's own in a native build, structures by
value in CFFI, OS threads).  The framework, its tests and its manual are
no longer here: change them in Clairn.
