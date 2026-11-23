# Forester ocaml plugin

This plugin allows to run OCaml code while a [forester](https://sr.ht/~jonsterling/forester/)
forest is evaluated. It requires forester 6 with plugin support.

## Installation

Install forester and this plugin in the same opam switch: the plugin is
installed in forester's `plugins` site, and is loaded by `forester` at startup.
The `forester_ocaml_plugin_server` executable must be in the `PATH`.

## Usage

```
\alloc\plugin/ocaml
\put\plugin/ocaml{\plugin{ocaml}}
\get\plugin/ocaml{}{let x = 1 + 1;;}
\get\plugin/ocaml{no-stdout}{Format.printf "hello"; x + 3;;}
```

`\plugin{ocaml}` starts a fresh toplevel, in its own process, which lives until
the tree is evaluated. Each call takes two arguments: a comma-separated list of
options (`no-stdout`, `no-echo`, `silent`), and the phrase to execute.

Bind the instance with `\put`/`\get` (or pass it as an argument to a function)
rather than with `\let`: `\let` defines a macro, so each use of a `\let`-bound
name would start a new toplevel.

The server's output is logged to `forester_ocaml_plugin.log` in the current
directory.
