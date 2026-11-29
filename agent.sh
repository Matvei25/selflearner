#!/bin/bash
# run the Mark agent with a goal: ./agent.sh "show report"
cd "$(dirname "$0")"
GOAL="${1:-show report}"
sbcl --script /dev/stdin <<EOF
(load "core.lisp")
(load-memory)
(load-macros)
(load-codes)
(load-personas)
(load-agent-state)
(format t "~%=== mark-agent starting ===~%")
(agent-run "$GOAL")
(format t "~%=== action log: ===~%")
(agent-log-show)
EOF
