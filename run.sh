#!/usr/bin/env bash
# Сборка и запуск lab1.Main без sbt. Пути в аргументах — относительно текущего
# каталога, откуда вы вызываете скрипт.
#   ./run.sh roundtrip src/main/scala/lab1/click_stream.csv [workdir]
#   ./run.sh encode in.csv out.bin
#   ./run.sh decode out.bin back.csv
#   ./run.sh verify in.csv back.csv
set -euo pipefail
DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

M2="$HOME/.cache/coursier/v1/https/repo1.maven.org/maven2"
SCALA_VER=3.9.0
LIB="$M2/org/scala-lang/scala-library/$SCALA_VER/scala-library-$SCALA_VER.jar"
if [ ! -f "$LIB" ]; then
  echo "scala-library $SCALA_VER не найдена в кеше coursier: $LIB" >&2
  exit 1
fi

SRC=("$DIR"/src/main/scala/lab1/*.scala)
if [ ! -f "$DIR/out/lab1/Main.class" ] || [ -n "$(find "${SRC[@]}" -newer "$DIR/out/lab1/Main.class" 2>/dev/null)" ]; then
  echo "compiling..." >&2
  COMPILER="$M2/org/scala-lang/scala3-compiler_3/$SCALA_VER/scala3-compiler_3-$SCALA_VER.jar"
  IFACE="$M2/org/scala-lang/scala3-interfaces/$SCALA_VER/scala3-interfaces-$SCALA_VER.jar"
  TASTY="$M2/org/scala-lang/tasty-core_3/$SCALA_VER/tasty-core_3-$SCALA_VER.jar"
  ASM="$(ls "$M2"/org/scala-lang/modules/scala-asm/*/scala-asm-*.jar 2>/dev/null | grep -v sources | tail -1)"
  CI="$(ls "$M2"/org/scala-sbt/compiler-interface/*/compiler-interface-*.jar 2>/dev/null | grep -v sources | tail -1)"
  UI="$(ls "$M2"/org/scala-sbt/util-interface/*/util-interface-*.jar 2>/dev/null | grep -v sources | tail -1)"
  CPC="$COMPILER:$LIB:$IFACE:$TASTY:$ASM:$CI:$UI"
  mkdir -p "$DIR/out"
  java -cp "$CPC" dotty.tools.dotc.Main -classpath "$CPC" -d "$DIR/out" "${SRC[@]}"
fi

exec java -Xmx3g -cp "$DIR/out:$LIB" lab1.Main "$@"
