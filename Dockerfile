# 素因数分解エンジン（CLI + Web UI 付き HTTP サーバ）
# 実行:  docker run --rm -p 8080:8080 ghcr.io/<owner>/primefactorization
FROM haskell:9.6.6 AS build

WORKDIR /build

# 依存だけ先に固めてレイヤキャッシュを効かせる
COPY prime-factorization.cabal cabal.project ./
RUN mkdir -p src app server test web && touch web/index.html \
 && cabal update \
 && cabal build --only-dependencies --disable-tests

COPY . .
RUN cabal build --disable-tests -O2 \
 && mkdir -p /out \
 && cp "$(cabal list-bin pf)" /out/pf \
 && cp "$(cabal list-bin pf-server)" /out/pf-server \
 && (strip /out/pf /out/pf-server || true)

FROM debian:bookworm-slim

RUN apt-get update \
 && apt-get install -y --no-install-recommends libgmp10 libffi8 libnuma1 ca-certificates \
 && rm -rf /var/lib/apt/lists/*

COPY --from=build /out/pf /usr/local/bin/pf
COPY --from=build /out/pf-server /usr/local/bin/pf-server

# Web UI はバイナリに埋め込み済みなので追加ファイルは不要
EXPOSE 8080
ENV PORT=8080
ENTRYPOINT ["/usr/local/bin/pf-server"]
CMD ["--host", "0.0.0.0"]
