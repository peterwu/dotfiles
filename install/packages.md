# Package Baseline

`packages` installs the baseline package set for the current OS in a
single call: `brew install` on macOS, `dnf install --yes` on Linux.

The package list lives in `packages.ini` next to the script. It has one
section per OS; the section name must match the detected OS id: `macos`
on macOS, or the `ID=` from `/etc/os-release` on Linux (e.g. `fedora`).
Each section lists one bare package per line. An unknown OS or a
missing section is an error listing the available sections.

## Usage

Run from a clone of this repo: the script reads `packages.ini` from its
own directory, so keep both files together.

```bash
./install/packages       # install everything for this OS
./install/packages -n    # print the command without running it
./install/packages -h    # help
```

On Linux the install must run as root:

```bash
sudo ./install/packages
```

A dry run needs neither root nor a working package manager.

## Adding packages

Append one bare package name per line to the right section of
`packages.ini` and re-run the script.
