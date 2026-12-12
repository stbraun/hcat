# hcat

A small terminal pager written in Haskell. hcat shows a text file one screen at a
time, wraps long lines at word boundaries, and shows a status line with the file
name, permissions, size, modification time and the lines on the screen.

## Requirements

- [Stack](https://docs.haskellstack.org/) (the project uses the `lts-24.71` snapshot, GHC 9.10.3)
- macOS or Linux with `tput` available to detect the terminal size.
  On other systems hcat assumes a 25 × 80 terminal.

## Build and install

```sh
make build               # build
make test                # run the test suite
make install             # build and copy the hcat binary to ~/.local/bin
make help                # list all targets
```

Without `make`, `stack build`, `stack test` and `stack install` do the same.
`make install BINDIR=/some/dir` installs elsewhere.

The version is set in `package.yaml`, and `hcat --version` shows it. `make bump`
raises the patch number (0.1.0.0 → 0.1.0.1); `make bump PART=minor` (→ 0.1.1.0),
`PART=major` (→ 0.2.0.0) or `VERSION=1.2.3.4` choose the new version. Versions
follow the Haskell PVP, where the first two numbers form the major version.

## Usage

```sh
hcat [options] <filepath>
```

| Option            | Action                                            |
|-------------------|---------------------------------------------------|
| `-h`, `--help`    | show the help and exit                            |
| `-V`, `--version` | show the version and exit                         |
| `--`              | end of options, for file names starting with `-`  |

hcat views one file at a time. Invalid arguments exit with code 2, a file that
cannot be read with code 1. Files are read as UTF-8; bytes that are not valid
UTF-8 are shown as `�`.

### Keys

| Key            | Action                                 |
|----------------|----------------------------------------|
| `space` or `n` | next page                              |
| `p`            | previous page                          |
| `j`, `enter` or `↓` | next line                         |
| `k` or `↑`     | previous line                          |
| `h`            | show help                              |
| `q`            | close the current screen (help or file) |
| `Ctrl-D`       | quit hcat                              |

At the top or the end of the file, moving further beeps. The last screen is always full, so
the end of the file is at the bottom of the screen. hcat also quits when its input ends.

## License

BSD-3-Clause, see [LICENSE](LICENSE).
