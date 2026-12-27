# Dockerfile.builder - build stage that depends on milang-base
FROM milang-base AS builder

# 5. Copy project sources (the whole repository: the build embeds docs/)
WORKDIR /milang
COPY . .
WORKDIR /milang/core

# 6. Build the final executable (force static linking at linker level;
# the base image ran cabal update and built the dependencies)
RUN cabal build --disable-shared --enable-executable-static --enable-static \
    --ghc-options="-static -optl-static -optl-pthread"

# 7. Extract the binary to a predictable location for extraction
RUN mkdir -p /build && cp $(cabal list-bin exe:milang-core) /build/milang-bin

# Final minimal image
FROM scratch AS release
COPY --from=builder /build/milang-bin /milang
ENTRYPOINT ["/milang"]
