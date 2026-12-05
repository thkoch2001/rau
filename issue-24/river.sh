#!/usr/bin/env bash

river -log-level debug \
  -c ./rau-test-init.sh 2>&1 | while IFS= read -r l; do printf '%s %s\n' "$(date +%H:%M:%S.%3N)" "$l"; done > river.log
