---
synopsis: "The help of a v2 command lists only the shared options of its tier"
packages: [cabal-install]
prs: 0
---

The v2 commands share a large set of options, and the help of every command
listed all of them. A command now has a tier, for how far it goes, and its
help lists the shared options of its tier and of the tiers before it.

- Project tier: `update`, `outdated` and `path` find the project and do not
  make a plan. Their help lists the options for reporting, for the build
  directory and for choosing the project.
- Plan tier: `freeze`, `gen-bounds`, `target`, `list-bin` and `exec` make a
  plan and do not build. Their help adds the options that a plan depends on.
- Build tier: `build`, `configure`, `repl`, `run`, `test`, `bench`,
  `haddock` and `install` list every shared option, as before.

Every command still accepts every shared option, so no command line stops
working.

Shell completion follows the help, as both come from the same list. A
command completes the shared options that its help lists.

In the help of the build tier commands, the options that affect a build and
not the plan, such as `--jobs`, `--keep-going` and `--dry-run`, are now
listed together, after the project options.
