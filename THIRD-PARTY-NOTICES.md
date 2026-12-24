# Third-party notices

cyRAVENui is licensed under GPL-3 (see `LICENSE`). It contains or uses the work
of others. Their licence texts stay in this repository and in the image.

## Copied into this repository

### Drawing engine of the cell maps (`engine/`)

From https://github.com/theislab/cellucid, commit
`f1ce13fae9f1118625cca58649b63882747dd3d5`, changed as described in
`engine/README.md`.

BSD 3-Clause License

Copyright (c) 2025, Kemal Inecik

Redistribution and use in source and binary forms, with or without
modification, are permitted provided that the following conditions are met:

1. Redistributions of source code must retain the above copyright notice, this
   list of conditions and the following disclaimer.

2. Redistributions in binary form must reproduce the above copyright notice,
   this list of conditions and the following disclaimer in the documentation
   and/or other materials provided with the distribution.

3. Neither the name of the copyright holder nor the names of its
   contributors may be used to endorse or promote products derived from
   this software without specific prior written permission.

THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"
AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE
IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE ARE
DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE
FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL
DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR
SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT LIABILITY,
OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN ANY WAY OUT OF THE USE
OF THIS SOFTWARE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGE.
## Compiled into the app

- glaze 0.0.89, https://github.com/crgimenes/glaze (MIT)
- purego, https://github.com/ebitengine/purego (Apache-2.0)

Their licence texts are written to `licenses/` next to each built app by
`scripts/build.sh app`.

## Installed in the image

cyRAVEN (GPL-3), R (GPL-2 or GPL-3) and R packages, among them shiny (GPL-3),
bslib (MIT), svglite (GPL-2 or later), commonmark (BSD-2-Clause), zip (MIT),
ggplot2 (MIT) and patchwork (MIT). Each package keeps its licence in the
`DESCRIPTION` and `LICENSE` files of its folder in
`/usr/local/lib/R/site-library`.
