# chip8

A [CHIP-8](https://en.wikipedia.org/wiki/CHIP-8) emulator written in OCaml, with a
purely functional emulator core and a small [raylib](https://www.raylib.com/) front end.

It implements the full CHIP-8 instruction set (35 opcodes), the 64×32 display,
the hex keypad, both timers and the buzzer, and runs the ROMs in [`roms/`](roms/).

![Pong running in the emulator](docs/pong.gif)

*Pong (`roms/pong.ch8`) running on the emulator core, with both paddles
following the ball automatically.*

The aim of this project is educational/experimental to help me learn OCaml better 
and to see what a (mostly) purely functional emulator might look like. This was mostly 
coded by hand with Claude only helping out on the graphics, sound, unit tests, and most of this README file. 

## Running

Requirements: OCaml 5.x, dune, and two opam packages:

```sh
opam install integers raylib
```

or, from a clone, everything including the test dependencies:

```sh
opam install . --deps-only --with-test
```

Build and run a ROM:

```sh
dune build
dune exec chip8 -- roms/ibm_logo.ch8
```

Run the tests (they use [Alcotest](https://github.com/mirage/alcotest)):

```sh
opam install alcotest
dune test
```

## Controls

The CHIP-8 hex keypad is mapped by position onto the left side of a QWERTY keyboard:

```
CHIP-8 keypad      Keyboard
1 2 3 C            1 2 3 4
4 5 6 D     ->     Q W E R
7 8 9 E            A S D F
A 0 B F            Z X C V
```

So when a game says "press 5", press **W**. Close the window (or press Esc) to quit.

## Design

The project is split into a **pure core** and an **impure shell**:

- `lib/` (library `Chip8`): the emulator itself. It depends only on `integers` and
  knows nothing about graphics, files or the keyboard. Every operation is a pure
  function `State.t -> State.t`: executing an instruction returns a new machine
  state rather than mutating the old one.
- `bin/`: the raylib front end. It loads the ROM, reads the keyboard into the
  state, runs the CPU, draws the display and plays the buzzer.

Each frame (60 per second) the shell runs:

```
read keys -> run 10 CPU steps -> tick timers -> update buzzer -> draw
```

which gives roughly 600 instructions per second.

### Layout

```
bin/   main.ml        window, input, ROM loading, frame loop
       beep.ml        buzzer: a square-wave tone generated in memory
lib/   cpu.ml         fetch, execute, one function per opcode, timers
       opcode.ml      the instruction type and decode : uint16 -> Opcode.t
       state.ml       the machine state record and the built-in font
       ram.ml         4 KB memory (addresses wrap at 12 bits)
       registers.ml   V0-VF
       stack.ml       a generic immutable stack (call stack)
       display.ml     64x32 monochrome screen
       keypad.ml      the 16 keys, as a bitmask
       timer.ml       delay and sound timers (count down to 0)
       uint.ml        U8 / U16: Unsigned.UInt8 / UInt16 plus mixed-width helpers
test/  test_chip8.ml  tests for the core, including a whole-ROM test
roms/  *.ch8          ROMs
```

Every module's main type is abstract (`Ram.t`, `Display.t`, ...) apart from
`State.t` and `Opcode.t`, whose fields and constructors the CPU needs to see.

### Behaviour choices

CHIP-8 interpreters disagree on a few details ("quirks"). This one uses the
common modern behaviour:

- `8XY6` / `8XYE` (shifts) shift `VX` in place and ignore `VY`.
- `8XY1` / `8XY2` / `8XY3` (OR, AND, XOR) leave `VF` unchanged.
- `FX55` / `FX65` (store/load registers) leave `I` unchanged.
- `FX1E` (`I += VX`) leaves `VF` unchanged.
- `DXYN` wraps the starting position around the screen and clips sprites at the edges.
- `FX0A` (wait for key) repeats until a key is held, then takes the lowest-numbered one.
- `0NNN` (machine-code call) is ignored.

A `00EE` (return) with an empty call stack, or an unknown opcode, stops the
emulator with an error message instead of continuing silently.

## Limitations

- `CXNN` (random) uses OCaml's global `Random`, so it is the one impure part of
  the core; a seed in `State` would make runs fully reproducible.
- The 16-entry call stack limit is not enforced.
- No SUPER-CHIP or XO-CHIP extensions.
- Memory and the display are persistent maps, which is plenty fast at CHIP-8
  speeds but would need revisiting for faster machines.

## Credits

Guides and references:

- [Tobias V. Langhoff, "Guide to making a CHIP-8 emulator"](https://tobiasvl.github.io/blog/write-a-chip-8-emulator/):
  the walkthrough this emulator follows.
- [CHIP-8 on Wikipedia](https://en.wikipedia.org/wiki/CHIP-8): background, the
  virtual machine description and the opcode table.
- [Cowgod's Chip-8 Technical Reference](http://devernay.free.fr/hacks/chip8/C8TECH10.HTM)

ROMs in [`roms/`](roms/):

- `ibm_logo.ch8`: the IBM Logo ROM from
  [loktar00/chip8](https://github.com/loktar00/chip8/blob/master/roms/IBM%20Logo.ch8).
- The games come from the [CHIP-8 Archive](https://johnearnest.github.io/chip8Archive/)
  by John Earnest; see the archive for each game's author and license.

## License

The code is released under the [MIT License](LICENSE). The ROMs in `roms/` belong
to their respective authors (see Credits).
