#!/usr/bin/env bash

set -euo pipefail

# shellcheck source=scripts/include.sh
. "$(cd "$(dirname "${BASH_SOURCE[0]}")" &>/dev/null && pwd)"/include.sh

TOPDIR="$(get_topdir)"
MELPAZOID_REF="${MELPAZOID_REF:-154decb03995999d665d18fbb30e975fec1cec05}"
MELPAZOID_DIR="${MELPAZOID_DIR:-${TOPDIR}/tmp/melpazoid-src}"
TARGET_FILE="${1:-eglot-python-preset.el}"

for cmd in emacs git; do
    if ! command -v "${cmd}" >/dev/null 2>&1; then
        echo "Error: ${cmd} is required" >&2
        exit 1
    fi
done

if [[ ! -f "${MELPAZOID_DIR}/melpazoid/melpazoid.el" ]]; then
    mkdir -p "${MELPAZOID_DIR}"
    git -C "${MELPAZOID_DIR}" init -q
    git -C "${MELPAZOID_DIR}" fetch -q --depth=1 \
        https://github.com/riscy/melpazoid.git "${MELPAZOID_REF}"
    git -C "${MELPAZOID_DIR}" checkout -q FETCH_HEAD
fi

WORK_DIR="$(mktemp -d)"
trap 'rm -rf "${WORK_DIR}"' EXIT

cp "${TOPDIR}/${TARGET_FILE}" "${WORK_DIR}/"

PACKAGE_MAIN="${TARGET_FILE}" \
    emacs_script "${TOPDIR}/scripts/melpazoid-native.el" \
    "${TOPDIR}" \
    "${MELPAZOID_DIR}/melpazoid/melpazoid.el" \
    "${WORK_DIR}"
