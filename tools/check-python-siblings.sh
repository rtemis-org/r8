#!/bin/sh
# Checks that a wheel of rtemis-r8 stands beside the other distributions of the
# namespace `rtemis`: `rtemis-a3`, and `rtemis`, which holds no module and requires
# it. A distribution with an `rtemis/__init__.py` would hide the others. In an
# environment of its own for each order of the installs and each removal, both
# `rtemis.r8` and `rtemis.a3` import, and the one that stays imports after the other
# is removed. uv takes the siblings from PyPI.
#
#   sh tools/check-python-siblings.sh <wheel> [python]
set -eu

wheel=$(cd "$(dirname "$1")" && pwd)/$(basename "$1")
python=${2:-3.14}
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
# A directory without packages, so that no import reads a checkout.
cd "$work"

imports() {
    "$env/bin/python" -I - "$@" <<'PY'
import importlib
import sys

for name in sys.argv[1:]:
    importlib.import_module(name)
import rtemis

assert rtemis.__file__ is None, f"{rtemis.__file__} hides the other distributions"
PY
}

for order in "r8 siblings" "siblings r8"; do
    for removed in r8 siblings; do
        env=$work/env
        uv venv --quiet --clear --python "$python" "$env"
        for given in $order; do
            case $given in
                r8) uv pip install --quiet --python "$env/bin/python" "$wheel" ;;
                *) uv pip install --quiet --python "$env/bin/python" rtemis rtemis-a3 ;;
            esac
        done
        imports rtemis.r8 rtemis.a3
        case $removed in
            r8)
                uv pip uninstall --quiet --python "$env/bin/python" rtemis-r8
                imports rtemis.a3
                ;;
            *)
                uv pip uninstall --quiet --python "$env/bin/python" rtemis rtemis-a3
                imports rtemis.r8
                ;;
        esac
        echo "ok: installed in the order $order, then $removed removed"
    done
done
