# Builds the small app that opens the window, for all five targets.
FROM golang:1.27-bookworm
WORKDIR /app
ENV CGO_ENABLED=0 GOFLAGS=-mod=mod
COPY app/go.mod app/go.su[m] ./
RUN go mod download
COPY app/ ./
CMD ["sh", "/app/build.sh"]
