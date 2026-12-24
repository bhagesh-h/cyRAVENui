# Drawing engine

The WebGL2 point renderer behind the cell maps. The 61 files in `src/` were
copied from https://github.com/theislab/cellucid at commit
`f1ce13fae9f1118625cca58649b63882747dd3d5`, under the BSD 3-Clause licence in
`LICENSE`. Changes: the project name in strings, keys and events was replaced,
and a licence header was added to each file. Smoke, backdrops, projectiles and
trajectories were not copied.

`entry.js` is the only entry point. `docker/Dockerfile` builds it to one file,
`cell-engine.js`. Take a newer copy only for a reason, and note its commit here.
