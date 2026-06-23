# sml-vt

[![CI](https://github.com/sjqtentacles/sml-vt/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-vt/actions/workflows/ci.yml)

A minimal VT-style **terminal grid** for Standard ML: a fixed-size character
screen you can write text into (interpreting newlines and basic cursor
positioning) and render back to a string.

## API

```sml
type grid = { cols : int, rows : int, cells : char array }

Vt.empty (cols, rows)    (* a blank grid filled with spaces *)
Vt.render grid input     (* write `input` into the grid, returns the new grid *)
Vt.toString grid         (* the grid as rows joined by newlines *)
```

```sml
val g = Vt.empty (10, 3)
val g = Vt.render g "hi\nthere"
print (Vt.toString g)
```

`render` interprets printable characters, newlines, and cursor-position escape
sequences (parsed via `sml-ansi`).

## Scope and limitations

- A character grid only: no per-cell colors/attributes, scrollback, or line
  wrapping policy beyond writing into the fixed `cols × rows` buffer.
- Escape-sequence handling is limited to what `sml-ansi` exposes (text, SGR
  which is ignored for the monochrome grid, and cursor positioning). Full
  VT100/xterm control-sequence coverage is out of scope.
- Writing past the grid bounds is clamped/ignored rather than scrolling.

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-vt
smlpkg sync
```

Reference from your `.mlb`:

```
lib/github.com/sjqtentacles/sml-vt/vt.mlb
```

## Building and testing

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make clean
```

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-vt/
  vt.sig
  vt.sml       fixed-size character grid renderer
  vt.mlb
test/
  test.sml     write text, newline handling, toString
```

## License

MIT. See [LICENSE](LICENSE).
