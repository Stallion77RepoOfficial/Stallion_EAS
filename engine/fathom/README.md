Fathom (trimmed)
================

Syzygy tablebase probing code used by Stallion EAS. Only the parts the engine
calls are kept, as plain C++ for 64-bit little-endian targets:

* `src/tbprobe.h`: the API: `tb_init`, `tb_free`, `tb_probe_wdl` (thread safe,
  used during search), `tb_probe_root_dtz` and `tb_probe_root_wdl` (used once at
  the root).
* `src/tbprobe.cpp`: table lookup, decompression and the probing search.
* `src/tbchess.cpp`: the small board and move generator the probing needs;
  included by `tbprobe.cpp`.

Differences from upstream: no DTM tables, no `tb_probe_root`, no helper API, no
`tbconfig.h`, no C build, root moves carry only a move and a rank, a damaged table
ends the process, and `tb_free` followed by `tb_init` is safe.

Credits
-------

The Syzygy tablebases and the original probing code are by Ronald de Man
(https://github.com/syzygy1/Cfish). Fathom (https://github.com/basil00/Fathom)
was written by Basil Falcinelli and later maintained by Jon Dart, whose version
this copy is based on.

Released under the MIT License, see `LICENSE.txt`.
