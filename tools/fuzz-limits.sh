# tools/fuzz-limits.sh --- The limits every fuzzing run is held to: sourced by the scripts that run inside.
# Copyright (C) 2026 Michael A Jones.  GPL-3.0-or-later; see LICENSE.
#
# fuzz_limits  holds this shell and what it starts to 30 minutes of the
# processor, and has the address and undefined-behaviour sanitizers stop at
# the first fault they see, with 4 GB of memory as they count it, no leak
# report and an abort caught as a fault.
#
# fuzz_held  the words that put a command after them at a low priority, the
# editor and its tests going first, and end it after an hour in all:
# "${fuzz_held[@]}" COMMAND...

fuzz_limits() {
  ulimit -t 1800
  export ASAN_OPTIONS=hard_rss_limit_mb=4096:allocator_may_return_null=1:detect_leaks=0:handle_abort=1
  export UBSAN_OPTIONS=halt_on_error=1:print_stacktrace=1
}

fuzz_held=(nice -n 10 timeout 3600)
