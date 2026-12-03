---
description: Independent Guix profiles, service activation, reconfigure scope, and per-manifest NVIDIA transforms
category: guix
sources:
  - https://guix.gnu.org/cookbook/en/guix-cookbook.pdf
  - https://www.gnu.org/software/shepherd/manual/shepherd.pdf
  - https://guix.gnu.org/manual/devel/en/guix.pdf
  - https://gitlab.com/nonguix/nonguix/-/raw/master/README.org
checked: 2026-12-03
---

# Guix profiles and service deployment

## Packages and activation are separate

The Guix cookbook's multi-profile example uses `guix package -m MANIFEST -p PROFILE`.
Each profile has its own generations and rollback. Pin channel revisions as well
as the manifest to reproduce a package set; a manifest of names alone does not pin
versions. Profiles share the store and can reuse identical package outputs.

A profile supplies programs and search paths, not process isolation or permission
boundaries. Installing a package does not apply a Guix System/Home service graph.
Shepherd can load service definitions with `herd load root FILE` and start them
separately; `root` here names Shepherd's control service, not the Unix account.
Use the user's Shepherd for user services. Automatic startup needs an entry in the
supervisor's startup configuration or another login/boot mechanism.

The Shepherd manual's `make-forkexec-constructor` accepts `#:user`, `#:group`,
`#:directory` and `#:environment-variables`. A system Shepherd can therefore launch
a foreground program as an existing unprivileged account without that account
logging in or running a separate Home Shepherd. Accounts and host permissions
still need to be provisioned separately. Inference: a host service that stores only
a runtime profile path need not depend on that profile's package derivation; verify
startup ordering, missing-profile errors and generation retention on the target.

Profile rollback does not roll back mutable service data or replace running
processes. Keep the generations used by running services rooted against GC and
arrange service reload/restart explicitly.

## What splitting can save

Guix System builds a generation from an operating-system declaration and its
service dependencies. `guix-home-service-type` embeds Home activation into that
graph; it is optional. Guix Home can instead be deployed independently. Separate
profile package updates can also be used on Guix System.

Inference: smaller independent update inputs can avoid evaluating, transforming,
building profile metadata for, or activating unrelated environments. They do not
make each package faster to build. Unchanged store outputs are already reused.
Merely naming an embedded profile separately does not remove it from an enclosing
System/Home dependency graph. No performance comparison was run.

System services can require accounts, `/etc` files, privileged helpers, kernel
configuration and other service extensions beyond an executable. A profile alone
does not deploy these. Building a System generation remains distinct from loading
a standalone Shepherd service definition.

## NVIDIA scope

Nonguix's current README, “Configure applications for NVIDIA proprietary driver”,
explicitly shows applying `nonguix-transformation-nvidia` to the package list passed
to `packages->manifest`. This permits selecting transformed applications per
manifest without transforming the whole System or Home. Older pinned channels may
have a different interface; check their implementation before using that example.

This scope concerns userspace packages. It does not create a separate kernel
driver for each profile. Select userspace libraries compatible with the loaded
host driver, and keep graphics-related search paths in the application's launch
environment. Sourcing every profile into one global environment can let those
variables affect applications from other profiles. The README's application
example was checked; deployment, driver compatibility and application rendering
were not tested.
