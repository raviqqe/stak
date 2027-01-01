FROM rust:1.101.0-alpine@sha256:8d4d01b8a90fa378730b35ca7a07c6dae02c95a3b4ca5e4905807206f26ae997 AS build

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
