# haskell-updater

Maintain Haskell packages on Gentoo through upgrades

## Description

**haskell-updater** is a command-line utility for keeping Haskell packages up-to-date on Gentoo Linux. It uses the `ghc-pkg` utility (included with GHC) to detect _broken_ Haskell packages and sends these to the package manager (usually Portage) to be rebuilt.

By default (see [Classic mode](USAGE.md#classic-mode)), it does this as a naive loop which simply sends the broken packages to e.g. `emerge`. If more Haskell packages break along the way, the loop repeats, until all broken packages are recompiled successfully. If it detects that the package manager cannot proceed, it aborts with exit code 1.

For many scenarios, the following will return the Haskell ecosystem to a usable state:

```
# haskell-updater
```

For a more robust mode that avoids certain pitfalls (see [`reinstall-atoms` mode](USAGE.md#reinstall-atoms-mode)), try:

```
# haskell-updater --world-full
```

## Installing

From Gentoo Linux run:

```bash
emerge --ask app-admin/haskell-updater
```

### Building with cabal-install

```bash
git clone https://github.com/gentoo-haskell/haskell-updater
cd haskell-updater
cabal build all
```

## Examples

- `haskell-updater`

  Fix currently-broken Haskell packages.

- `haskell-updater --all`

  Recompile all Haskell packages installed on the system.

- `haskell-updater --world-full -T dev-haskell/comonad`

  Run a Haskell-aware world update and pull `comonad` into the dependency graph.

- `haskell-updater --world-full --all`

  Run a Haskell-aware world update and pull in all other installed Haskell packages that are not in `@world`.

-
  ```bash
  haskell-updater --world-full && \
      emerge --depclean && \
      haskell-updater --preserved-rebuild
  ```

  Routine maintenance: A full Haskell-aware world update, followed by cleaning unneeded packages, and finally a `@preserved-rebuild` run.

## Bugs

Report bugs at <https://github.com/gentoo-haskell/haskell-updater/issues>.

