#!/usr/bin/env -S mise x python@3.12 -- uv run --python python
# /// script
# dependencies = []
# ///

import sys

print(f"{sys.version_info.major}.{sys.version_info.minor} {sys.executable}")
