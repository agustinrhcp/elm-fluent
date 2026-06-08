# elm-fluent

Generate typed Elm locale modules from [Fluent](https://projectfluent.org/)
(`.ftl`) translation files.

This repo ships two artifacts:

| Artifact | What it is | Where it goes |
| --- | --- | --- |
| `@agustinrhcp/elm-fluent` (npm) | The CLI/code generator | your dev dependencies |
| `agustinrhcp/elm-fluent` (Elm package) | Runtime helpers (`Fluent.andThen`, `Fluent.concat`) | your `elm.json` |

The generator reads `.ftl` files and emits, per locale, an Elm module plus a
shared interface module. Generated accessors have the shape `locale -> String`
(or `arg -> locale -> String` for messages with variables), so messages compose
without you ever naming the concrete `Locale` type.

## Install

```sh
npm install --save-dev @agustinrhcp/elm-fluent
elm install agustinrhcp/elm-fluent
```

The Elm package is only required if you use the runtime helpers (`andThen`,
`concat`); the generated modules themselves have no dependencies.

## Usage

Given `src/locales/english.ftl`:

```ftl
hello = Hello
hello-human = Hello { $human-name }
kitten = Kitten
```

Run the generator:

```sh
npx elm-fluent --src src/locales --out src --module Locale
```

This writes:

- `src/Locale.elm` — the `Locale` interface type and accessor functions
- `src/Locale/English.elm` — the English values (`locale`)

```elm
import Fluent
import Locale
import Locale.English as English


Locale.hello English.locale
--> "Hello"

Locale.helloHuman "Harry" English.locale
--> "Hello Harry"

Fluent.concat ' ' [ Locale.hello, Locale.kitten ] English.locale
--> "Hello Kitten"
```

### Options

| Flag | Default | Description |
| --- | --- | --- |
| `--src <dir>` | `src/locales` | Directory holding `.ftl` files |
| `--out <dir>` | `src` | Directory to write Elm modules to |
| `--module <name>` | `Locale` | Base module namespace |

`--module Messages` produces `Messages.elm` and `Messages/<Locale>.elm`.

## Runtime helpers

The `Fluent` module (from the `agustinrhcp/elm-fluent` Elm package) is polymorphic
over your generated `Locale` type:

```elm
andThen : (String -> locale -> String) -> (locale -> String) -> (locale -> String)
concat  : Char -> List (locale -> String) -> (locale -> String)
```

## Development

```sh
npm run build   # compile the generator to generator/dist/elm.js
npm test        # run the generator's Elm tests
```

Layout:

```
elm.json           # the Elm runtime package (exposes Fluent)
src/Fluent.elm     # runtime helpers
generator/         # the code generator (its own Elm application)
bin/elm-fluent.js  # the CLI
examples/          # a worked example: .ftl in, generated Elm + a Demo module
```
