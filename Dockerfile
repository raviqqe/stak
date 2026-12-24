FROM rust:1.100.1-alpine@sha256:1906bb6dd3d6de828a5b0707f06fb35c1f1de4e79c3bceb0193df54e7caa6d32 AS build

RUN apk update && apk add build-base
RUN cargo install --locked stak-run

ARG BINARY=stak
ARG FEATURES=float,libc
ARG PACKAGE=stak-run

ADD . /src
WORKDIR /src
RUN cargo build --locked --release -p $PACKAGE --no-default-features --features $FEATURES --target $(uname -m)-unknown-linux-musl
RUN cp target/*-unknown-linux-musl/release/$BINARY /app

FROM scratch

ENV PATH=
COPY --from=build /app /app
USER 65532:65532
ENTRYPOINT ["/app"]
