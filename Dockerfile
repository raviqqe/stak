FROM rust:1.100.1-alpine@sha256:18f976945a72e7862f00f6aa3b3c96e4abb0db4316dbb098498b0eb1b936c915 AS build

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
