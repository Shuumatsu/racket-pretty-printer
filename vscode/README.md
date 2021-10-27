# Racket Pretty Printer for VS Code

Formats `.rkt` files with the `racket-pretty-printer` command-line tool.

> **Deprecated.** This extension is kept for historical reference. For current Racket formatting, see [`raco fmt`](https://docs.racket-lang.org/fmt/).

## Setup

Install the CLI using the [project instructions](https://github.com/Shuumatsu/racket-pretty-printer#command-line) and make sure `racket-pretty-printer` is on the `PATH` available to VS Code.

Open a folder containing a `.rkt` file. With the file open, run **Racket Pretty** from the Command Palette or use **Format Document**. To format automatically, enable **Editor: Format On Save**. If several formatters are available, use **Format Document With...** to configure **Racket Pretty Printer** as the default.

## Settings

The `width` setting is the page width in columns. The `ribbon` setting is the fraction of that width available for text after indentation. These are the defaults for `settings.json`.

```json
{
  "racket-pretty-printer.width": 160,
  "racket-pretty-printer.ribbon": 0.5
}
```

## Example

Before formatting

```racket
#lang racket

(define    answer
  (+  40  2))
```

After formatting

```racket
#lang racket

(define answer (+ 40 2))
```

The formatter supports a subset of Racket syntax.
