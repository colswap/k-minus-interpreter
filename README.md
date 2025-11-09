# K-- Interpreter (Tiny Imperative Language)

A simple interpreter for K--, a tiny imperative programming language, built from scratch in OCaml.

## Project Context

* **Course:** 4190.310 Programming Languages (Spring 2025)
* **Institution:** Seoul National University
* **Tech Stack:** **OCaml**

---

## Key Features

This interpreter, implemented in `k.ml`, parses and executes programs written in the K-- language.

* **Core Implementation:** Implements the `run` function which recursively evaluates the Abstract Syntax Tree (AST) of a K-- program.
* **State Management:** Manages program state using separate concepts for `memory` (for stored values) and `env` (for variable-to-location bindings).
* **Imperative Features:** Supports essential imperative constructs:
    * Variable binding (`let ... in`)
    * Variable assignment (`:=`)
    * Sequencing (`;`)
* **Control Flow:** Implements `if-then-else` conditionals and `while` loops.
* **I/O Support:** Includes `read` for input and `write` for output.
* **Error Handling:** Throws an `Error` exception for runtime type mismatches.

## Build & Run

The project is built with Dune. You can run the interpreter against an example file:

```sh
dune exec --release k__ examples/test1.k--