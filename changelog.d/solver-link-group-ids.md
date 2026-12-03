---
synopsis: Speed up the solver for packages that share build tools
packages: [cabal-install-solver]
prs: 0
---

The solver links the goals for a package that it has to solve for more than
once, such as the dependencies of a build tool that several packages use, so
that they all get the same version. Adding a goal to a group of linked goals
took time in proportion to the size of the group. It no longer does, which
makes the solver several times faster for projects where many packages use the
same build tools or have a custom setup.
