# Installing and Running Nikki

This directory contains all source files for Nikki and the Robots.

## Modern Linux (Qt6)

The graphical wrapper now uses Qt6 instead of the removed Qt4 APIs. On a
Debian-based system, install the native dependencies first:

```bash
sudo apt-get install \
  ca-certificates curl cmake g++ pkg-config \
  libzip-dev libopenal-dev libsndfile1-dev \
  qt6-base-dev libgl-dev
```

The project uses Stackage LTS 25.2 and GHC 9.12.5 with Stack 3.11.1 (which
includes the current Hackage Security root keys out of the box):

```bash
mkdir -p "$HOME/.local/bin"
curl -fL --retry 2 \
  https://github.com/commercialhaskell/stack/releases/download/v3.11.1/stack-3.11.1-linux-x86_64-bin \
  -o "$HOME/.local/bin/stack"
chmod +x "$HOME/.local/bin/stack"
export PATH="$HOME/.local/bin:$PATH"
```

Then build the C++ wrapper and the Haskell executables:

```bash
cd src
./build-qtwrapper.sh
stack build
stack test nikki
```

Run the game in place with:

```bash
./linuxRunInPlace.sh
```

`BUILD_JOBS` can be set to override the default parallelism of the C++ build,
for example `BUILD_JOBS=2 ./build-qtwrapper.sh`.

All dependencies outside Stackage LTS 25.2 are vendored under `vendor/`
(`binary-communicator`, `clocked`, `Hipmunk`, `LibZip`, `network-fancy`,
`sfml-audio`, `stickyKeysHotKey`). `clocked` uses `std::this_thread::sleep_for`
instead of QtCore, and `sfml-audio` uses Cabal 2.2 `cxx-sources`/`cxx-options`.
Exception handling uses `exceptions` / `ExceptT`, and legacy `Network` calls
have been migrated to `Network.Socket`.

## Feedback

If you have any questions or comments regarding compiling or installing, please
open issues here:

https://github.com/nikki-and-the-robots/nikki/issues

or send me a mail:

soenkehahn@gmail.com
