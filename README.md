[![test](https://github.com/es-meta/esmeta/actions/workflows/ci.yml/badge.svg)](https://github.com/es-meta/esmeta/actions)
[![license](https://badgen.net/github/license/es-meta/esmeta)](https://github.com/es-meta/esmeta/blob/main/LICENSE.md)
[![release](https://badgen.net/github/release/es-meta/esmeta)](https://github.com/es-meta/esmeta/releases)

# ESMeta

**ESMeta** (**E**CMAScript **S**pecification **Meta**language) turns the
JavaScript language specification ([ECMA-262](https://tc39.es/ecma262/)) into
an executable one. It reads the prose of the specification and generates
language tools from it.

**[Documentation](https://es-meta.github.io/docs/)** ·
**[Playground](https://es-meta.github.io/playground/)** ·
**[Publications](https://es-meta.github.io/#publications)**

<picture>
  <source media="(prefers-color-scheme: dark)" srcset=".github/images/overview-dark.svg">
  <img alt="ESMeta extracts a mechanized specification from ECMA-262 and generates a parser, an interpreter, a double debugger, a type checker, a test synthesizer, and a polyfill generator from it" src=".github/images/overview-light.svg">
</picture>

- **Used by TC39.** ESMeta runs in the CI of
  [ECMA-262](https://github.com/tc39/ecma262/actions/workflows/esmeta-typecheck.yml)
  and [Test262](https://github.com/tc39/test262/actions/workflows/esmeta-test262.yml)
  on every pull request.
- **Automatic.** It parses 96.98% of the 22,893 algorithm steps of ES2026.
- **Finds real bugs.** [61+ fixes](https://github.com/es-meta/esmeta/wiki) are
  merged into ECMA-262, and 200+ bugs are fixed in JavaScript engines and
  transpilers.

## Quick Start

ESMeta requires [JDK 21+](https://www.oracle.com/java/technologies/downloads/)
and [sbt](https://www.scala-sbt.org/).

```bash
git clone https://github.com/es-meta/esmeta.git && cd esmeta
export ESMETA_HOME="$PWD" PATH="$PWD/bin:$PATH"
git submodule update --init && sbt assembly
```

Run a JavaScript program with the algorithms of ECMA-262:

```
$ cat example.js
var name = "ESMeta";
print(`Hello, ${name}!`);

$ esmeta eval example.js -silent
"Hello, ESMeta!"
```

See [Installation](https://es-meta.github.io/docs/install.html) for the details,
or try the [Playground](https://es-meta.github.io/playground/) without
installing anything.

## Tools

| Tool | Command | What it does |
| --- | --- | --- |
| [Parser](https://es-meta.github.io/docs/parser.html) | `parse` | parses JavaScript with the grammar of ECMA-262 |
| [Interpreter](https://es-meta.github.io/docs/interpreter.html) | `eval` | runs JavaScript with the algorithms of ECMA-262 |
| [Double Debugger](https://es-meta.github.io/docs/debugger.html) | `web` | steps through a program and the specification together |
| [Type Checker](https://es-meta.github.io/docs/typecheck.html) | `tycheck` | finds type errors in the specification |
| [Conformance Testing](https://es-meta.github.io/docs/testing.html) | `test262-test`, `fuzz` | runs Test262 and synthesizes new tests |
| [Polyfill Generator](https://es-meta.github.io/docs/polyfill.html) | `gen-poly` | generates polyfills of built-ins |

`esmeta help` lists all the commands and options.

<img alt="The Double Debugger stopped at the first step of ApplyStringOrNumericBinaryOperator while running a JavaScript program, with the call stack of the specification" src=".github/images/debugger.png">

The [Double Debugger](https://es-meta.github.io/playground/) shows how a
JavaScript program runs according to ECMA-262, step by step.

## Publications

ESMeta is the result of research published at ASE, ICSE, ESEC/FSE, PLDI,
CACM, and TOSEM.

- [ASE 2020] [JISET: JavaScript IR-based Semantics Extraction Toolchain](https://doi.org/10.1145/3324884.3416632)
- [PLDI 2023] [Feature-Sensitive Coverage for Conformance Testing of Programming Language Implementations](https://doi.org/10.1145/3591240)
- [CACM 2024] [JavaScript Language Design and Implementation in Tandem](https://doi.org/10.1145/3624723)

See the [full list](https://es-meta.github.io/#publications).

## License

ESMeta is released under the [BSD 3-Clause License](LICENSE.md).
