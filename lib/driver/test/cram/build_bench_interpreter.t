The interpreter benchmarks of bench/ build, and their expect tests pass.

  $ cp -RL ../../../../bench interpreter && chmod -R u+w interpreter && cd interpreter
  $ stag-build build
  $ stag-build test
