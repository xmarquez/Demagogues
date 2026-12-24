#!/bin/bash
# After the isolated transfer. Save only this study's private audit files in the bundle.
set -euo pipefail
umask 077
mkdir -p verified
cp state/added.tsv verified/
cp state/jobs verified/
python3 shared20/usage.py > verified/accounting.csv
cp complete/state/{tasks,fit,years}.tsv verified/
cp recovered/state/fit.tsv verified/recovered-fit.tsv
cp recovered/state/tasks.tsv verified/recovered-tasks.tsv
sha256sum shared20/* v6/* penalty/common.R > verified/code.sha256
tar -cf verified.tar verified/*
sha256sum verified.tar > verified.sha256
