#!/usr/bin/env bash

find "$1" -type f -printf "%T@\t%p\0" |
    sort -z -t $'\t' -k1,1nr |
    head -z -n 1 |
    cut -z -f2-
