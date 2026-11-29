#!/bin/bash
# Mark talks to himself
# usage: ./selfchat.sh [number of steps]
cd "$(dirname "$0")"
N="${1:-15}"
sbcl --script selfchat.lisp "$N"
