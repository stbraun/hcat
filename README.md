# hcat

A small terminal pager written in Haskell. hcat shows a text file one screen at a
time, wraps long lines at word boundaries, and shows a status line with the file
name, permissions, size, modification time and current page.

## Requirements

- [Stack](https://docs.haskellstack.org/) (the project uses the `lts-24.71` snapshot, GHC 9.10.3)
- macOS or Linux with `tput` available to detect the terminal size.
  On other systems hcat assumes a 25 × 80 terminal.

## Build and install

```sh
stack build              # build
stack install            # copy the hcat binary to ~/.local/bin
stack test               # run the test suite
```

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
| `h`            | show help                              |
| `q`            | close the current screen (help or file) |
| `Ctrl-D`       | quit hcat                              |

On the first or last page, moving further beeps. hcat also quits when its input ends.

## License

BSD-3-Clause, see [LICENSE](LICENSE).
