# Racket Pretty Printer

A Haskell command-line formatter for Racket source files and a VS Code extension that runs it.

> **Deprecated.** This project is kept for historical reference. For current Racket formatting, see [`raco fmt`](https://docs.racket-lang.org/fmt/).

## Command line

Build the CLI from the repository root with [Stack](https://docs.haskellstack.org/). The project uses LTS 16.11 and GHC 8.8.3.

```sh
(cd core && stack install)
```

On macOS, the pinned compiler is available for x86-64. [GHC 8.8.3 downloads](https://www.haskell.org/ghc/download_ghc_8_8_3.html)

With `racket-pretty-printer` on your `PATH`, use `--help` for all options.

```sh
racket-pretty-printer --stdin < example.rkt
racket-pretty-printer --file example.rkt --width 100 --ribbon 0.6
racket-pretty-printer --file example.rkt --inplace
```

The CLI writes to stdout by default. `--inplace` writes the formatted output back to the input file. The parser supports a subset of Racket syntax. A parse error is reported on stderr with a nonzero exit status.

## VS Code

Install [Racket Pretty Printer from the Visual Studio Marketplace](https://marketplace.visualstudio.com/items?itemName=shuumatsu.racket-pretty-printer). See the [extension README](vscode/README.md) for setup and settings.

## References

- Philip Wadler, [*A prettier printer*](https://homepages.inf.ed.ac.uk/wadler/papers/prettier/prettier.pdf)
- [CLI license](core/LICENSE)
