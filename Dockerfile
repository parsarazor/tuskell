FROM haskell:9.10-slim-bookworm

ENV LANG=C.UTF-8 LC_ALL=C.UTF-8

RUN apt-get update \
    && apt-get install -y --no-install-recommends graphviz \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app
COPY src ./src
COPY app ./app
COPY examples ./examples

# Zero external Hackage dependencies: compiles cleanly with GHC 9.10 boot libraries only
RUN ghc --make -O2 -Wall -Wno-unused-imports -Werror -isrc app/Main.hs -o /usr/local/bin/tuskell

ENTRYPOINT ["tuskell"]
CMD ["examples/sipser_full_tour.tsk", "--out", "/out"]
