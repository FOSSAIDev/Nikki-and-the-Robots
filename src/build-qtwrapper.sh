#!/bin/bash

set -o errexit

set -euo pipefail

cd "$(dirname "$0")"
cd cpp
cmake -S . -B dist -DCMAKE_BUILD_TYPE=Release
cmake --build dist --parallel "${BUILD_JOBS:-5}"
cd ../..
