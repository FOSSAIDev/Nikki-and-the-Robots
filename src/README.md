# Installing and Running Nikki

This directory contains all source files for Nikki and the Robots.

## Modern Linux (Qt5)

The graphical wrapper now uses Qt5 instead of the removed Qt4 APIs. On a
Debian-based system, install the native dependencies first:

```bash
sudo apt-get install \
  ca-certificates curl cmake g++ pkg-config libtinfo5 \
  libzip-dev libopenal-dev libsndfile1-dev \
  qtbase5-dev libqt5opengl5-dev
```

The project currently uses Stackage LTS 7.0 and GHC 8.0.1 as an intermediate
modernization step. Install Stack 2.7.5 locally; newer Stack releases reject
the old Cabal version:

```bash
mkdir -p "$HOME/.local/bin"
curl -fL --retry 2 \
  https://github.com/commercialhaskell/stack/releases/download/v2.7.5/stack-2.7.5-linux-x86_64-bin \
  -o "$HOME/.local/bin/stack"
chmod +x "$HOME/.local/bin/stack"
export PATH="$HOME/.local/bin:$PATH"
```

Then build the C++ wrapper and the Haskell executable:

```bash
cd src
./build-qtwrapper.sh
stack build nikki
stack test nikki
```

Run the game in place with:

```bash
./linuxRunInPlace.sh
```

`BUILD_JOBS` can be set to override the default parallelism of the C++ build,
for example `BUILD_JOBS=2 ./build-qtwrapper.sh`.

Exception handling uses the `exceptions` package instead of the deprecated
`MonadCatchIO-transformers` package. HTTP 4000.4.1 and vector 0.11.0.0 replace
the original pinned versions. The vendored `clocked` 0.4.1.4 package updates its Linux pkg-config
dependency from Qt4's `QtCore` to Qt5's `Qt5Core`. Further dependency
modernization is still needed.

## Feedback

If you have any questions or comments regarding compiling or installing, please
open issues here:

https://github.com/nikki-and-the-robots/nikki/issues

or send me a mail:

soenkehahn@gmail.com
