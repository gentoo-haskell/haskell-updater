---
title: HASKELL-UPDATER
section: 1
header: User Commands
footer: haskell-updater 1.5.1.0
date: December 2026
---

<!--
  Source for man/haskell-updater.1. Generate with: man/generate.bash
  Keep tables ASCII-only (yes/no, not check marks): they vanish under LANG=C.
-->

# NAME

haskell-updater - maintain Haskell packages on Gentoo through upgrades

# SYNOPSIS

**haskell-updater** [_options_] [**\-\-** [_package manager options_]]

# DESCRIPTION

**haskell-updater** is a command-line utility for keeping Haskell packages up-to-date on Gentoo Linux. It uses the **ghc-pkg**(1) utility (included with GHC) to detect _broken_ Haskell packages and sends these to the package manager (usually Portage) to be rebuilt.

By default (see CLASSIC MODE), it does this as a naive loop which simply sends the broken packages to e.g. **emerge**(1). If more Haskell packages break along the way, the loop repeats, until all broken packages are recompiled successfully. If it detects that the package manager cannot proceed, it aborts with exit code 1.

For many scenarios, the following will return the Haskell ecosystem to a usable state:

```
# haskell-updater
```

For a more robust mode that avoids certain pitfalls (see REINSTALL-ATOMS MODE), try:

```
# haskell-updater --world-full
```

# OPTIONS SUMMARY

Usage: **haskell-updater** [_options_] [**\-\-** [_package manager options_]]


`-P` _PM_, `--package-manager=`_PM_
:   Use package manager _PM_, where _PM_ can be one of: `portage` (default), `pkgcore`, `paludis`.

    If given more than once, the last valid value is used. The default can be changed with the `PACKAGE_MANAGER` environment variable.

`-C` _command_, `--custom-pm=`_command_
:   Use custom command as package manager. Ignores the `--pretend` and `--no-deep` flags.

`-p`, `--pretend`
:   Only pretend to build packages.

`--no-deep`
:   Don't pull deep dependencies (`--deep` with emerge).

`-V`, `--version`
:   Version information.

`--action=`_action_
:   Specify whether to run the PM command or just print it. Valid _action_ choices: `print-and-run` (default), `print`, `run`.

`--target=`_target_
:   Choose the type of packages for the PM to target. May be given multiple times in reinstall-atoms mode.

    `invalid` (default)
    :   Broken Haskell packages.

    `all`
    :   All installed Haskell packages.

    `world`
    :   The `@world` set (only valid with Portage and reinstall-atoms mode).

    `preserved-rebuild`
    :   Append the `@preserved-rebuild` set (only valid with Portage and basic mode).

`-c`, `--dep-check`
:   alias for `--target=invalid`

`-u`, `--upgrade`
:   alias for `--target=invalid`

`-a`, `--all`
:   alias for `--target=all`

`-W`, `--world`
:   alias for `--package-manager=portage --target=world --mode=reinstall-atoms`

`--world-full`
:   alias for `--world -- --newuse --with-bdeps=y`

`--preserved-rebuild`
:   alias for `--target=preserved-rebuild`

`-T` _target_, `--custom-target=`_target_
:   Use a custom target. May be given multiple times. Enables Portage and reinstall-atoms mode.

`--mode=`_mode_
:   Mode of operation for **haskell-updater**.

    `basic` (default)
    :   Classic **haskell-updater** behavior (see CLASSIC MODE).

    `list`
    :   Just print a list of packages for rebuild, one package per line.

    `reinstall-atoms`
    :   Pass broken packages to `--reinstall-atoms` (only valid with Portage; see REINSTALL-ATOMS MODE).

`-l`, `--list-only`
:   alias for `--mode=list`

`-R`, `--reinstall-atoms`
:   alias for `--mode=reinstall-atoms`

`-q`, `--quiet`
:   Print only fatal errors (to stderr).

`-v`, `--verbose`
:   Output diagnostic messages (to stderr).

`-h`, `-?`, `--help`
:   Print the help message.

# BASICS

**Broken packages**
: Each installed Haskell package has a unique identifier (the “installed package ID” such as `aeson-2.2.3.0-4E6Dnyz8Xm32v3vj3anzu5`) which distinguishes it from all other installed packages on the system. A package gets a new ID when it is upgraded, when its flags change, or when it is rebuilt against a dependency that has a new ID. Packages that were built against it are _broken_ when its ID changes and must be recompiled.

**PM targets**
: Gentoo package managers (e.g. Portage) must be given one or more _targets_ to resolve a dependency graph for. Examples of _targets_ include `@world` and `dev-haskell/lens`.

# CLASSIC MODE

This is the default behavior of **haskell-updater** as described in DESCRIPTION. It is important to note that it works with other Gentoo package managers, since it doesn't rely on any Portage-specific features.

## Rebuilding broken packages

The most obvious scenario that this mode is meant to address: You ran some
updates and now packages are being reported broken (either inside other package
builds or in your own Haskell projects).

By running with `--mode=basic` (the default), it rebuilds detected broken packages until you have a consistent state. It has a simple mechanism to detect errors: if the loop receives the same list of broken packages more than once in a run, it considers itself "stuck in a loop" and aborts with exit code 1.

The main pitfalls with this mode are:

1. It doesn't handle masked packages well. If a broken package is also masked, it naively sends it to the package manager anyway, which will refuse to continue.
2. It only fixes a broken state after it has already been broken, which means more user intervention.

## Rebuilding everything

Another common scenario that falls under "classic mode" is rebuilding all Haskell packages. This is mostly useful after upgrading GHC versions or when all other options fail. When using `--all` or `--target=all`, **haskell-updater** simply enumerates all the Haskell packages on the system and sends the entire list to the package manager as a target with no looping mechanism. It is mostly fool-proof, but in the worst-case scenario causes many unnecessary recompiles.

## Listing only

By passing `--list-only` or `--mode=list`, **haskell-updater** will simply print the list of Haskell targets. For `--target=invalid` (the default), it will print all broken packages in _cat_/_pkg_ format separated by a newline to STDOUT. For `--target=all`, it will print all installed Haskell packages.

(To have it print the first command of the loop and then exit, instead use `--action=print`.)

# REINSTALL-ATOMS MODE

This mode was added to **haskell-updater** in v1.4.0.0 and depends on a flag specific to **emerge**(1): `--reinstall-atoms`, which takes a list of atoms that portage will consider not-installed. This allows for splitting packages into two distinct lists: one that contains every broken Haskell package (passed to `--reinstall-atoms`) and one that tells Portage what to consider (i.e. the normal target(s) for emerge). This has several useful consequences:

1. Broken packages are treated as though they are not installed. If a broken package is now masked and isn't pulled in by the chosen targets, Portage silently ignores it (see Choosing targets).
2. Sets are now a valid target (most notably `@world`, but also any others that might be useful). This means that Portage can calculate the entire dependency graph of `@world` instead of focusing only on Haskell packages, which can help solve complex dependency graphs.
3. Passing `--update` to `emerge` is now viable: In "classic mode" this would cause broken packages that do not need an update to be skipped. With `--reinstall-atoms`, Portage considers broken packages as not-installed, so they are reinstalled whenever they appear in the dependency graph.

## Choosing targets

When using `--mode=reinstall-atoms`, the list of atoms passed to emerge's `--reinstall-atoms` flag is always the same: the list of broken Haskell packages on the system. However, there is a level of flexibility in terms of what emerge _targets_ can be used.

`--target=invalid` (default)
:   The default for `--mode=reinstall-atoms` is `--target=invalid` with no other targets specified. This simply passes the list of broken Haskell packages as targets to emerge. This mimics the behavior of "classic mode" in that it tells Portage to look at the entire list of broken Haskell packages without considering if any of them are masked or unavailable. On its own, its usefulness is limited.

`--target=all`
:   Similar to `--target=invalid`, however this passes ALL Haskell packages to the target list (the list passed to `--reinstall-atoms` stays the same).

`--world`
:   Where `--mode=reinstall-atoms` shines is allowing for _Portage sets_ to be passed as a target, most notably `@world`. By passing `--world` (equivalent to `--custom-target=@world`) to **haskell-updater**, it becomes notably more well-behaved:

    1. By targeting `@world`, Portage is considering all relevant packages on the system, including those normally outside the scope of **haskell-updater**.
    2. Similarly, Haskell packages that are no longer needed get silently ignored.
    3. The world update and **haskell-updater** steps are now unified and don't require as much user intervention.

    This is even more useful with the `--world-full` flag, which sets `--world` and passes `--newuse` and `--with-bdeps=y` to emerge. Thus, updating the system and fixing broken packages along the way simply becomes:

    ```
    haskell-updater --world-full
    ```

`--custom-target` and combining targets
:   The targets in `--mode=reinstall-atoms` are customizable and mix together to a certain extent.

    A custom target can be added with `--custom-target=...` and the option can be used multiple times. This can be combined with `--world` and with ONE of the following mutually exclusive options:

    - `--target=invalid`
    - `--target=all`

    By combining these, you effectively combine their behavior:

    - Adding `--target=invalid` also adds all broken Haskell packages to the emerge targets. When combined with `--world`, this pulls in broken packages regardless of whether they are part of the `@world` dependency graph.
    - Adding `--target=all` also adds ALL Haskell packages to the emerge targets. When combined with `--world`, this pulls in all installed Haskell packages regardless of whether they are part of the `@world` dependency graph.

    The more useful of the two is the latter, but keep in mind that both may pull in obsolete or masked packages that would otherwise be omitted.

## Looping

The looping mechanism is simple and can only check for errors by looking at exit codes from `emerge` and changes to the set of broken Haskell packages between each pass (reported by `ghc-pkg check`). There are three different strategies for detecting when to break the loop:

B
:   **Until nothing is broken**: Aborts as "stuck" if the broken set repeats even once across runs, returning an exit code of 1. If the broken set is empty, exits cleanly with 0.

C
:   **Until nothing changes**: Looks for identical sets back to back between runs. If `emerge` exits 0, it is considered a success and exits 0 (note that if broken packages still exist, it is still considered a success, though it will trigger a warning). If `emerge` exits non-zero, it is considered stuck and exits 1.

1
:   **Runs once**: Returns the package manager's exit code

With `--mode=reinstall-atoms` every valid target uses `C`. With `--pretend` every mode uses `1`. (`--list-only` never touches the looping mechanism.)

| Target | basic | reinstall-atoms |
|:--|:--|:--|
| `invalid` (default) | B | C |
| `all` | 1 | C |
| `preserved-rebuild` | C | n/a |
| `world` | n/a | C |
| custom (`-T`) | n/a | C |

# PRESERVED REBUILD

After running `haskell-updater --world` and `emerge --depclean`, you may find that some packages must be rebuilt with `emerge @preserved-rebuild`. On occasion, this will break more packages which then requires another `haskell-updater` run. `--preserved-rebuild` automates this by passing `@preserved-rebuild` and any broken packages to `emerge` and loops until no changes are detected. Thus, a full world update looks like:

```bash
haskell-updater --world-full && \
    emerge --depclean && \
    haskell-updater --preserved-rebuild
```

# COMBINING OPTIONS

## Modes and package managers

| Mode | portage | pkgcore | paludis | custom (-C) |
|:--|:--|:--|:--|:--|
| `basic` | yes | yes | yes | yes |
| `list` | yes | yes | yes | yes |
| `reinstall-atoms` | yes | no | no | no |

## Targets and modes

| Target | basic | list | reinstall-atoms |
|:--|:--|:--|:--|
| `invalid` (default) | yes | yes | yes |
| `all` | yes | yes | yes |
| `preserved-rebuild` | yes | no | no |
| `world` | no | no | yes |
| custom (`-T`) | no | no | yes |
| more than one target | last wins | last wins | combine |

# EXAMPLES

`haskell-updater`
:   Fix currently-broken Haskell packages.

`haskell-updater --all`
:   Recompile all Haskell packages installed on the system.

`haskell-updater --world-full -T dev-haskell/comonad`
:   Run a Haskell-aware world update and pull `comonad` into the dependency graph.

`haskell-updater --world-full --all`
:   Run a Haskell-aware world update and pull in all other installed Haskell packages that are not in `@world`.

`haskell-updater --world-full && emerge -c && haskell-updater --preserved-rebuild`
:   Routine maintenance: A full Haskell-aware world update, followed by cleaning unneeded packages, and finally a `@preserved-rebuild` run.

# ENVIRONMENT

**PACKAGE_MANAGER**
:   Default package manager, if **\-\-package-manager** is not given.

# BUGS

Report bugs at <https://github.com/gentoo-haskell/haskell-updater/issues>.

# SEE ALSO

**emerge**(1), **ghc-pkg**(1)
