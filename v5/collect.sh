#!/bin/bash
set -euo pipefail
umask 077
export PYTHONPATH=$PWD/source/worksets
python3 -Bu v5/collect_two.py
