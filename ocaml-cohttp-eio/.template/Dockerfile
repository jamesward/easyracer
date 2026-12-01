# opam 2.6 and an OCaml 5.1 switch with dune, in the agent's opam root, with the opam repository pinned to one
# commit. The agent installs the libraries itself with `opam install`. libev and GMP are the system libraries behind
# opam's conf-libev (Lwt's libev engine) and conf-gmp (needed by cohttp-lwt-unix through conduit and ca-certs).
ARG BASE
FROM ${BASE}
USER root
RUN apt-get update \
 && apt-get install -y --no-install-recommends libev-dev libgmp-dev \
 && rm -rf /var/lib/apt/lists/*
ARG OPAM_VERSION=2.6.1
RUN curl -fsSL -o /usr/local/bin/opam "https://github.com/ocaml/opam/releases/download/${OPAM_VERSION}/opam-${OPAM_VERSION}-x86_64-linux" \
 && chmod 755 /usr/local/bin/opam
USER agent
ARG OPAM_REPOSITORY_COMMIT=cf278fd2403a3eb2aa0e4240295fadbabd5c6327
ARG OCAML_VERSION=5.1.1
ARG DUNE_VERSION=3.25.0
# No bubblewrap sandbox inside the container.
RUN opam init -y --bare --disable-sandboxing --no-setup \
      default "git+https://github.com/ocaml/opam-repository.git#${OPAM_REPOSITORY_COMMIT}" \
 && opam switch create -y "${OCAML_VERSION}" "ocaml-base-compiler.${OCAML_VERSION}" \
 && opam install -y "dune.${DUNE_VERSION}" \
 && opam clean -a -c -s --logs
# What `eval $(opam env)` would set, so ocaml, dune and installed tools are on the PATH in every shell.
ENV OPAMSWITCH=${OCAML_VERSION} \
    OPAM_SWITCH_PREFIX=/home/agent/.opam/${OCAML_VERSION} \
    CAML_LD_LIBRARY_PATH=/home/agent/.opam/${OCAML_VERSION}/lib/stublibs:/home/agent/.opam/${OCAML_VERSION}/lib/ocaml/stublibs:/home/agent/.opam/${OCAML_VERSION}/lib/ocaml \
    OCAML_TOPLEVEL_PATH=/home/agent/.opam/${OCAML_VERSION}/lib/toplevel \
    PATH=/home/agent/.opam/${OCAML_VERSION}/bin:$PATH
RUN opam --version && ocaml -version && dune --version
