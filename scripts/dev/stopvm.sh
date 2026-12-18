#!/usr/bin/env bash
# SPDX-License-Identifier: Apache-2.0
# Stop this checkout's ./uv exec and its QEMU (matched by command name, then path).
R=$(cd "$(dirname "$(readlink -f "$0")")/../.." && pwd)
for p in $(ps -eo pid=,comm= | awk '$2=="umbravox-vm"{print $1}'); do
  ps -p $p -o args= | grep -q "^$R/build/tools/umbravox-vm" && kill -INT $p; done
sleep 10
for p in $(ps -eo pid=,comm= | awk '$2 ~ /^qemu-system/{print $1}'); do
  ps -p $p -o args= | grep -q "$R/build/vm/tmp" && kill -TERM $p; done
sleep 5
ps -eo pid=,comm= | awk '$2 ~ /^qemu-system|^umbravox-vm/' | grep . && echo STILL-RUNNING || echo stopped
