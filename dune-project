(lang dune 3.25)

(name chip8)

(generate_opam_files true)

(source
 (github m-combinator/chip8))

(authors "m-combinator")

(maintainers "m-combinator")

(license MIT)

(package
 (name chip8)
 (synopsis "A CHIP-8 emulator with a purely functional core")
 (description
  "A CHIP-8 emulator written in OCaml: a pure emulator core (every instruction is State.t -> State.t) and a small raylib front end for graphics, input and sound.")
 (depends
  (ocaml
   (>= 5.0))
  integers
  raylib
  (alcotest :with-test))
 (tags
  (chip8 emulator raylib)))
