# Bundled test stories

Story files kept in the repository so the integration tests have
something real to run.

- `cloak.z3` — "Cloak of Darkness" by Roger Firth, the standard freely
  distributable interactive-fiction demonstration game, in the ZIL
  conversion by Jesse McGrew, Jayson Smith, and Josh Lawrence, compiled
  to Z-machine version 3 with ZILF. Being ZILF output rather than an
  Infocom or Inform compile, it also exercises a different code
  generator than the commercial story files.
- `czech.z3`, `czech.z4`, `czech.z5` — CZECH, the "Comprehensive
  Z-machine Emulation CHecker" by Amir Karger, a conformance suite that
  runs several hundred opcode and table tests and reports how many
  passed. Compiled from `czech.inf` with Inform 6 at versions 3, 4, and
  5; the test suite asserts that each runs to completion with no
  failures. Distributed under the permissive licence reproduced in
  `czech-LICENSE.txt`.
