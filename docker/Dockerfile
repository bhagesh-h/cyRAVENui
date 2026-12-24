# The image that cyRAVENui runs in: cyRAVEN as released, plus the packages the
# screens need. cyRAVEN itself is not changed.
ARG CYRAVEN=bhagesh/cyraven:0.99.0
FROM node:22-slim AS engine
WORKDIR /engine
COPY engine/package.json ./
RUN npm install --no-audit --no-fund --silent
COPY engine/ ./
RUN npx esbuild entry.js --bundle --format=iife --global-name=CellMap --minify \
      --legal-comments=none --log-level=error --outfile=/out/cell-engine.js

FROM ${CYRAVEN}
# A dated snapshot, so a rebuild gives the same versions. ggplot2 is not touched:
# 4.0 broke many Bioconductor packages.
ARG SNAPSHOT=2026-03-02
COPY docker/install.R /tmp/install.R
RUN Rscript /tmp/install.R "https://p3m.dev/cran/__linux__/noble/${SNAPSHOT}" && rm /tmp/install.R
COPY . /src/cyravenui
COPY --from=engine /out/cell-engine.js /src/cyravenui/inst/www/cell-engine.js
RUN R CMD INSTALL --no-docs --no-test-load /src/cyravenui \
 && Rscript -e 'cyRAVENui:::write_run_options(file.path(system.file(package = "cyRAVENui"), "run-options.json"))' \
 && mkdir -p /usr/share/licenses/cyravenui \
 && cp /src/cyravenui/LICENSE /src/cyravenui/THIRD-PARTY-NOTICES.md /usr/share/licenses/cyravenui/ \
 && rm -rf /src/cyravenui
ENV HOME=/tmp
EXPOSE 7411
ENTRYPOINT ["Rscript", "-e", "cyRAVENui::run_app()"]
CMD []
