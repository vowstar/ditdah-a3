#!/usr/bin/env bash
# SPDX-FileCopyrightText: 2026 Huang Rui <vowstar@gmail.com>
# SPDX-License-Identifier: MIT
# Resolve local Nix store tools when running outside `nix develop`.

_a3_root="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"

if ! command -v configure-ditdah-a3 >/dev/null 2>&1; then
  _a3_pick_with_file() {
    local rel="$1"; shift
    local d
    for d in $(ls -dt "$@" 2>/dev/null | grep -v '\.drv$' | grep -v '\.lock$'); do
      if [ -e "$d/$rel" ]; then
        printf '%s\n' "$d"
        return 0
      fi
    done
    return 0
  }

  _a3_zaozi="$(_a3_pick_with_file "share/java/elaborator.jar" /nix/store/*-zaozi-syntheke)"
  _a3_circt="$(_a3_pick_with_file "bin/firld" /nix/store/*-circt-install)"
  _a3_mlir=""
  if [ -n "${_a3_circt}" ] && [ -x "${_a3_circt}/bin/firld" ]; then
    _a3_mlir_so="$(ldd "${_a3_circt}/bin/firld" 2>/dev/null | awk '/libMLIRIR\.so/{print $3; exit}')"
    _a3_mlir_real="$(readlink -f "${_a3_mlir_so}" 2>/dev/null || true)"
    for _m in $(ls -dt /nix/store/*-mlir-install 2>/dev/null | grep -v '\.drv$' | grep -v '\.lock$'); do
      if [ -e "$_m/lib/libMLIRIR.so" ] && [ "$(readlink -f "$_m/lib/libMLIRIR.so")" = "${_a3_mlir_real}" ]; then
        _a3_mlir="$_m"
        break
      fi
    done
  fi
  if [ -z "${_a3_mlir}" ]; then
    _a3_mlir="$(_a3_pick_with_file "lib/libMLIRIR.so" /nix/store/*-mlir-install)"
  fi
  _a3_scala="$(_a3_pick_with_file "bin/scala-cli" /nix/store/*-scala-cli-1.15.* /nix/store/*-scala-cli-1.*)"
  _a3_jdk="$(_a3_pick_with_file "bin/java" /nix/store/*-openjdk-25*)"
  _a3_verilator="$(_a3_pick_with_file "bin/verilator" /nix/store/*-verilator-*)"
  _a3_sby="$(_a3_pick_with_file "bin/sby" /nix/store/*-sby-*)"
  _a3_bitwuzla="$(_a3_pick_with_file "bin/bitwuzla" /nix/store/*-bitwuzla-*)"
  _a3_reuse="$(_a3_pick_with_file "bin/reuse" /nix/store/*-reuse-6.*)"
  _a3_spike="$(_a3_pick_with_file "bin/spike" /nix/store/*-spike-*)"
  _a3_maven="$(_a3_pick_with_file "org/scala-lang/scala3-compiler_3/3.8.4/scala3-compiler_3-3.8.4.pom" /nix/store/*-mtf-maven-repository)"

  _a3_slang=""
  _a3_yosys=""
  for _s in $(ls -dt /nix/store/*-yosys-slang-* 2>/dev/null | grep -v '\.drv$' | grep -v '\.lock$'); do
    [ -f "$_s/share/yosys/plugins/slang.so" ] || continue
    for _y in $(ls -dt /nix/store/*-yosys-0.* 2>/dev/null | grep -v '\.drv$' | grep -v slang); do
      if [ -x "$_y/bin/yosys" ] && "$_y/bin/yosys" -m "$_s/share/yosys/plugins/slang.so" -p "help read_slang" >/dev/null 2>&1; then
        _a3_slang="$_s"
        _a3_yosys="$_y"
        break 2
      fi
    done
  done

  export ZAOZI_JAR="${_a3_zaozi}/share/java/elaborator.jar"
  export ZAOZI_STDLIB_JAR="${_a3_zaozi}/share/java/stdlib.jar"
  export CIRCT_INSTALL_PATH="${_a3_circt}"
  export MLIR_INSTALL_PATH="${_a3_mlir}"
  export DITDAH_JAVA="${_a3_jdk}/bin/java"
  export DITDAH_JDK_HOME="${_a3_jdk}"
  export DITDAH_SCALA_CLI="${_a3_scala}/bin/scala-cli"
  export YOSYS_SLANG_PLUGIN="${_a3_slang}/share/yosys/plugins/slang.so"
  export JAVA_TOOL_OPTIONS="--enable-preview -Djextract.decls.per.header=65535"
  if [ -n "${_a3_maven}" ]; then
    export COURSIER_REPOSITORIES="file://${_a3_maven}"
    export DITDAH_SCALA_OFFLINE="1"
  fi
  export PATH="${_a3_root}/scripts/bin:${_a3_circt}/bin:${_a3_verilator}/bin:${_a3_sby}/bin:${_a3_bitwuzla}/bin:${_a3_yosys}/bin:${_a3_scala}/bin:${_a3_reuse}/bin:${_a3_spike:+${_a3_spike}/bin:}${PATH}"
fi
