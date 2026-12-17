---
synopsis: Decode the path of a file URL in `packages`
packages: [cabal-install]
prs: 0
issues: 0
---

A path with spaces or non-ASCII characters is percent-encoded in a `file:` URL.
Such a URL is now recognised when it is listed under `packages` in a project,

```
packages:
  file:///srv/source%20archive/foo-1.0.tar.gz
```
