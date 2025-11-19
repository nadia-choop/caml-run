
Quick start — copy/paste one of the following depending on your OS.

macOS (Homebrew; quick):

(*Note* -  Enter 1 if asked: "Do you want opam to configure zsh"
If needed Enter 'y' to procceed with installations.)

```sh
brew install opam sdl2 sdl2_image sdl2_ttf
opam init --bare
# Create a local opam switch for reproducibility (recommended)
opam switch create . 4.14.0
eval $(opam env)  # make your shell use the new switch for this session
opam install . --deps-only --yes
eval $(opam env)  # re-evaluate environment in case install added binaries
dune build
dune exec -- ./bin/main.exe
```

Windows (recommended: WSL/Ubuntu):

```sh
# In WSL / Ubuntu
sudo apt update
sudo apt install -y opam curl git build-essential pkg-config \
	libsdl2-dev libsdl2-image-dev libsdl2-ttf-dev
opam init --bare
# Create a local opam switch for reproducibility (recommended)
opam switch create . 4.14.0
eval $(opam env)  # make your shell use the new switch for this session
opam install . --deps-only --yes
eval $(opam env)
dune build
dune exec -- ./bin/main.exe
```

Note: if you already have an opam switch with a compatible OCaml version and the project dependencies installed, you can skip creating a new switch. Instead run:

```sh
eval $(opam env)                    # make your shell use the current switch
opam install . --deps-only --yes   # install deps into current switch
dune build
dune exec -- ./bin/main.exe
```

Quick verification

```sh
ocamlc -version            # shows the active OCaml compiler
opam switch list --short   # shows available/active switches
pkg-config --modversion sdl2 || echo "sdl2 not found by pkg-config"
```

1) Install project dependencies

	From the project root run:

	```sh
	opam install . --deps-only --yes
	eval $(opam env)
	```

	On macOS you may also need to install SDL2 system libraries with Homebrew:

	```sh
	brew install sdl2 sdl2_image sdl2_ttf
	```
	On Linux (Ubuntu/Debian), install system libs:

	```sh
	sudo apt install -y libsdl2-dev libsdl2-image-dev libsdl2-ttf-dev
	```

2) Build and run the project

	```sh
	dune build
	dune exec -- ./bin/main.exe
	```

3) Run tests

	```sh
	dune runtest
	```

