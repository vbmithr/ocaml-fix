# ocaml-fix

The [FIX](https://www.fixtrading.org/) (Financial Information eXchange)
protocol in OCaml, venue-neutral.

| package | |
|---|---|
| `fixtypes` | the standard field types: enumerations (side, order type, time in force, security type, ...) and value types (dates, times, ...), each with its wire encoding and its sexp and yojson conversions |
| `fixprotocol` | FIX fields and messages: create them from the standard tags, parse them with angstrom, serialize them with faraday |
| `fix-async` | a client session on an Async reader and writer |

These packages know no venue's session. A venue's session (logon, signatures,
custom tags) is built on them by the venue's own library.

The enumerations follow the FIX specification, with three marked extensions
that venue libraries rely on: `TimeInForce.PostOnly`, and
`SecurityType.FutureCombo` and `OptionCombo`.

## Build

```sh
opam install --deps-only --with-test .
dune build @install @runtest
```

## CI

`.github/workflows/ci.yml` builds and tests on a clean opam switch with OCaml 5.5.2.
Nothing is pinned: everything is a released opam package.

## License

ISC.
