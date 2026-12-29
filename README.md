# sml-vt

[![CI](https://github.com/sjqtentacles/sml-vt/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-vt/actions/workflows/ci.yml)

A VT-style **terminal grid** for Standard ML: a fixed-size screen of
attributed cells you can write text and ANSI escape sequences into (colors,
cursor positioning, movement, erase, scroll, line wrap) and render back to
either plain text or re-colored ANSI output.

## API

```sml
type cell = { ch : char, fg : Ansi.color, bg : Ansi.color,
              bold : bool, underline : bool, reverse : bool }
type grid

Vt.empty (cols, rows)    (* a blank grid filled with spaces; raises Vt.Dimensions
                            on a negative size or more than 2^31-1 cells *)
Vt.render grid input     (* write `input` (text + ANSI) into the grid *)
Vt.toString grid         (* plain text, rows joined by newlines *)
Vt.toAnsi grid           (* re-emit cells with SGR color runs *)
Vt.dims grid             (* (cols, rows) *)
Vt.cursor grid           (* (col, row), 0-based *)
Vt.cellAt grid (col,row) (* the attributed cell at a position *)
```

```sml
val g = Vt.empty (10, 3)
val g = Vt.render g "\027[1;31mhi\027[0m\nthere"
print (Vt.toString g)    (* "hi        \nthere     \n          " *)
print (Vt.toAnsi g)      (* same text, with the 'hi' re-colored bold red *)
```

`render` interprets:

- printable characters (writing them with the current pen);
- controls: `\n` (also VT and FF) starts a new line, `\r` returns to column 0,
  BS moves left, HT moves to the next multiple of 8; other control bytes are
  dropped;
- **SGR** (`ESC[...m`) — updates the active pen: bold/underline/reverse,
  standard/bright/256/truecolor fg & bg, and resets; malformed or out-of-range
  colors are ignored;
- **CUP** (`ESC[r;cH`, 1-based) and **cursor moves** (`ESC[nA`..`ESC[nG`),
  clamped to the grid; an omitted or zero parameter means 1;
- **erase** line (`ESC[nK`) and screen (`ESC[nJ`), modes 0, 1 and 2;
- **scroll up** (`ESC[nS`) and **down** (`ESC[nT`).

A sequence cut off at the end of one `render` call is completed by the next.

Writing past the last column **wraps** to the next line; writing past the last
row **scrolls** the screen up by one line (the top line is lost). The wrap is
deferred: after the last column is written the cursor stays on it until the next
printable character.

## Vendored dependency

This repo vendors a copy of [`sml-ansi`](https://github.com/sjqtentacles/sml-ansi)
under `lib/github.com/sjqtentacles/sml-ansi/` so it builds standalone. It is kept
in sync with the canonical library (the parser must emit `Cursor`/`CursorMove`/
`Erase`/`Scroll` fragments for `render` to interpret them).

## Scope and limitations

- A single screen buffer: no scrollback history, alternate screen, or settable tab
  stops.
- Escape-sequence coverage is what `sml-ansi` parses; OSC/DCS strings, short
  escapes such as `ESC(B`, and private modes are skipped. `ESC[s`/`ESC[u` (save/restore) are accepted but not
  yet acted upon.
- `toAnsi` resets attributes after every cell rather than emitting minimal SGR
  runs — correct, but not the most compact output.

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

## Example

`make example` builds and runs [`examples/demo.sml`](examples/demo.sml), which
writes text and ANSI/SGR escapes into a terminal grid via `Vt.render` and reads
it back as plain text, colored ANSI, cursor/dims, and individual cell attributes
(output is byte-identical under MLton and Poly/ML):

```
Blank 12x3 grid:
            
            
            

After writing bold-red "Hello" then green ", world":
Hello, world
            
            

dims=(12,3)  cursor=(11,0)
cell at (0,0): ch=H bold=true

Re-emitted as ANSI (SGR runs around each cell):
[1;31mH[0m[1;31me[0m[1;31ml[0m[1;31ml[0m[1;31mo[0m[32m,[0m[32m [0m[32mw[0m[32mo[0m[32mr[0m[32ml[0m[32md[0m
            
            

Cursor positioning (CUP) + erase-to-end-of-line, on a fresh grid:
abcde     
          

Line wrap onto a narrow grid:
abcde
fgh  
```

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-vt/
  vt.sig
  vt.sml       attributed terminal grid renderer (text + ANSI)
  vt.mlb
lib/github.com/sjqtentacles/sml-ansi/   (vendored dependency)
test/
  test.sml     text, wrap, scroll, cursor, erase, color tests
```

## License

MIT. See [LICENSE](LICENSE).
