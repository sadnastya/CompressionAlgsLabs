#!/usr/bin/env bash
# Build and run Lab 4 without sbt.
#   ./run4.sh [input.csv] [rowLimit] [workDirectory]
#   ./run4.sh test
set -euo pipefail
DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"

M2="$HOME/.cache/coursier/v1/https/repo1.maven.org/maven2"
SCALA_VER=3.9.0
LIB="$M2/org/scala-lang/scala-library/$SCALA_VER/scala-library-$SCALA_VER.jar"
if [ ! -f "$LIB" ]; then
  echo "scala-library $SCALA_VER not found in coursier cache: $LIB" >&2
  exit 1
fi

COMPILER="$M2/org/scala-lang/scala3-compiler_3/$SCALA_VER/scala3-compiler_3-$SCALA_VER.jar"
IFACE="$M2/org/scala-lang/scala3-interfaces/$SCALA_VER/scala3-interfaces-$SCALA_VER.jar"
TASTY="$M2/org/scala-lang/tasty-core_3/$SCALA_VER/tasty-core_3-$SCALA_VER.jar"
ASM="$(ls "$M2"/org/scala-lang/modules/scala-asm/*/scala-asm-*.jar 2>/dev/null | grep -v sources | tail -1)"
CI="$(ls "$M2"/org/scala-sbt/compiler-interface/*/compiler-interface-*.jar 2>/dev/null | grep -v sources | tail -1)"
UI="$(ls "$M2"/org/scala-sbt/util-interface/*/util-interface-*.jar 2>/dev/null | grep -v sources | tail -1)"
CPC="$COMPILER:$LIB:$IFACE:$TASTY:$ASM:$CI:$UI"
CLASSES="$DIR/out/lab4/classes"
mkdir -p "$CLASSES"

compile() {
  local marker="$1"
  shift
  if [ ! -f "$marker" ] || [ -n "$(find "$@" -newer "$marker" 2>/dev/null)" ]; then
    echo "compiling..." >&2
    java -cp "$CPC" dotty.tools.dotc.Main -classpath "$CPC" -d "$CLASSES" "$@"
  fi
}

if [ "${1:-}" = "test" ]; then
  compile "$CLASSES/lab4/CorrectnessTests.class" "$DIR"/src/main/scala/lab4/*.scala "$DIR"/src/test/scala/lab4/*.scala
  exec java -cp "$CLASSES:$LIB" lab4.CorrectnessTests
fi

compile "$CLASSES/lab4/Main.class" "$DIR"/src/main/scala/lab4/*.scala
exec java -cp "$CLASSES:$LIB" lab4.Main "$@"
