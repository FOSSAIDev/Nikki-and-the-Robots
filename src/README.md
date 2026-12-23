# Installing and Running Nikki

This directory contains all source files for Nikki and the Robots.

## Modern Linux (Qt6)

The graphical wrapper now uses Qt6 instead of the removed Qt4 APIs. On a
Debian-based system, install the native dependencies first:

```bash
sudo apt-get install \
  ca-certificates curl cmake g++ pkg-config libtinfo5 \
  libzip-dev libopenal-dev libsndfile1-dev \
  qt6-base-dev libgl-dev
```

The project currently uses Stackage LTS 7.0 and GHC 8.0.1 as an intermediate
modernization step. Install Stack 2.15.7 locally (the last release supporting
Cabal 1.24 / GHC 8.0.1; Stack 3.x requires GHC 8.4+):

```bash
mkdir -p "$HOME/.local/bin"
curl -fL --retry 2 \
  https://github.com/commercialhaskell/stack/releases/download/v2.15.7/stack-2.15.7-linux-x86_64-bin \
  -o "$HOME/.local/bin/stack"
chmod +x "$HOME/.local/bin/stack"
export PATH="$HOME/.local/bin:$PATH"
```

Because Stack 2.15.7 predates the 2025-07-24 Hackage root key rotation, add the
current official Hackage Security root keys (from `haskell-infra/hackage-root-keys`)
to `$HOME/.stack/config.yaml`:

```yaml
package-index:
  download-prefix: https://hackage.haskell.org/
  hackage-security:
    keyids:
    - 0a5c7ea47cd1b15f01f5f51a33adda7e655bc0f0b0615baa8e271f4c3351e21d
    - 1ea9ba32c526d1cc91ab5e5bd364ec5e9e8cb67179a471872f6e26f0ae773d42
    - 51f0161b906011b52c6613376b1ae937670da69322113a246a09f807c62f6921
    - c7de58fc6a224b92b5b513f26fbb8b370f2d97c7cfe0075a951314a55734be93
    - d26e46f3b631aae1433b89379a6c68bd417eb5d1c408f0643dcc07757fece522
    - fe331502606802feac15e514d9b9ea83fee8b6ffef71335479a2e68d84adc6b0
    key-threshold: 3
    ignore-expiry: true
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
`MonadCatchIO-transformers` package. HTTP 4000.4.1 and vector 0.12.3.1 replace
the original pinned versions. The vendored `clocked` 0.4.1.4 package uses
`std::this_thread::sleep_for` instead of depending on QtCore (which also avoids
missing `Qt6Core.pc` on Qt 6.2 systems such as Ubuntu 22.04). Further
dependency modernization is still needed.

## Feedback

If you have any questions or comments regarding compiling or installing, please
open issues here:

https://github.com/nikki-and-the-robots/nikki/issues

or send me a mail:

soenkehahn@gmail.com
