---
description: Toys searches channel packages; guix-pull-ready selects paired Guix/Nonguix CI commits
category: guix
sources:
  - https://toys.whereis.social/
  - https://toys.whereis.social/api/packages?search=paseo&page=1&limit=20
  - https://toys.whereis.social/api/packages?search=codex&page=1&limit=20
  - https://github.com/whhone/guix-pull-ready
  - https://github.com/whhone/guix-pull-ready/blob/5bfdf95325fb8c64bda6eada9353090f91ba1145/internal/resolver/resolver.go
  - https://cuirass.nonguix.org/eval/14166
checked: 2026-12-04
---

# Guix channel search and substitute readiness

Toys and guix-pull-ready answer different questions. Neither proves that an arbitrary
local package's full closure has substitutes.

## Find package definitions with Toys

[Toys](https://toys.whereis.social/) indexes packages, services and public symbols
from participating channels. Its documented package API is
`GET /api/packages?search=hello&page=1&limit=20`; results include channel, module,
version, origin hash and a link to the definition at the indexed commit.

On 2026-12-04, searching `paseo` returned `[]`. Control searches for `hello` and
`codex` returned definitions; the coding-agent Codex was in the `panther` channel
at 0.166.0. This means Paseo was absent from this index, not that no public channel
could contain it. Indexed versions also need not be a channel's latest revision.

## Select candidate commits with guix-pull-ready

[guix-pull-ready](https://github.com/whhone/guix-pull-ready) caches Cuirass
evaluations and job states. In coordinated mode it obtains the Guix checkout from
the Nonguix evaluation and finds the matching Guix evaluation, rather than choosing
independent tips. The service also requires the Guix jobset to be ready where that
jobset is supported.

```sh
curl -fG 'https://guix-pull-ready.whhone.com/channels.scm' \
  --data-urlencode 'system=x86_64-linux' \
  --data-urlencode 'additional_channels=nonguix' \
  --data-urlencode 'pkgs=bash,coreutils,git,nss-certs,procps,util-linux,python,paseo,codex' \
  -o ready-channels.scm
```

This query returned Guix `75f5915409a6343ce3d0803d2d469fe3b7aad2ff` and Nonguix
`c34986e6b23c50844cf7153596322a1e89714640`, with `Skipped local: paseo codex`.
Both checkouts matched [Nonguix evaluation 14166](https://cuirass.nonguix.org/eval/14166).

Resolver limitations verified in source at `5bfdf953`:

- Default mode requires no pending jobs; failed jobs may remain.
- Package mode checks requested specs tracked by CI. Untracked specs are skipped
  and listed as `Skipped local`; adding them does not establish substitute coverage.
- Matching uses CI package specs and statuses, not evaluation of the caller's full
  manifest, transformations, local definitions or resulting store outputs.

Keep authentication introductions when adopting the candidate. Then evaluate the
actual manifest or Home with that lock and the configured substitute servers:

```sh
guix time-machine -C ready-channels.scm -- build --dry-run -m manifest.scm
guix time-machine -C ready-channels.scm -- home build --dry-run -L src/guix home.scm
```

Inspect which derivations still require building; success of a dry run alone does
not mean all outputs can be substituted. Complete the build and relevant runtime
checks before treating a selected revision pair as usable.
