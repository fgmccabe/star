#!/bin/bash
set -euo pipefail

# Helper for the 4-stage compiler bootstrap in CMakeLists.txt.
cmd="${1:-}"
shift || true

case "$cmd" in
  optimize)
    STAR="$1"
    OPT_REPO="$2"
    TARGET_REPO="$3"
    shift 3

    PKGS=()
    re='^(.+)\.[0-9]+\.[0-9]+\.[0-9]+\.term$'
    shopt -s nullglob
    for f in "$TARGET_REPO"/*.term; do
      base="${f##*/}"
      if [[ "$base" =~ $re ]]; then
        PKGS+=("${BASH_REMATCH[1]}")
      else
        echo "bootstrap.sh optimize: unexpected .term filename: $base" >&2
        exit 1
      fi
    done
    shopt -u nullglob

    if [[ ${#PKGS[@]} -eq 0 ]]; then
      echo "bootstrap.sh optimize: no .term bundles found in $TARGET_REPO" >&2
      exit 1
    fi

    exec "$STAR" "$@" -r "$OPT_REPO/" star.opt \
      -I "$TARGET_REPO/" -R "$TARGET_REPO/" -O inline "${PKGS[@]}"
    ;;

  verify)
    STAR="$1"
    COMPILER_SRC="$2"
    STAGE3_REPO="$3"
    STAGE4_REPO="$4"
    shift 4

    # Load and bytecode-verify all compiler and optimizer packages in Stage 4.
    "$STAR" "$@" -r "$STAGE4_REPO/" star.compiler -W "$COMPILER_SRC/"
    "$STAR" "$@" -r "$STAGE4_REPO/" star.opt

    # Verify byte-for-byte fixed point between Stage 3 and Stage 4.
    shopt -s nullglob
    diffs=0
    for ext in co term; do
      s3_files=("$STAGE3_REPO"/*."$ext")
      s4_files=("$STAGE4_REPO"/*."$ext")
      if [[ ${#s3_files[@]} -eq 0 ]]; then
        echo "bootstrap.sh verify: no .$ext files in $STAGE3_REPO" >&2
        exit 1
      fi
      if [[ ${#s3_files[@]} -ne ${#s4_files[@]} ]]; then
        echo "bootstrap.sh verify: .$ext count mismatch (${#s3_files[@]} vs ${#s4_files[@]})" >&2
        diffs=$((diffs + 1))
      fi
      for f3 in "${s3_files[@]}"; do
        name="${f3##*/}"
        f4="$STAGE4_REPO/$name"
        if [[ ! -f "$f4" ]]; then
          echo "bootstrap.sh verify: missing in stage4: $name" >&2
          diffs=$((diffs + 1))
        elif ! cmp -s "$f3" "$f4"; then
          echo "bootstrap.sh verify: fixed-point mismatch: $name" >&2
          diffs=$((diffs + 1))
        fi
      done
    done
    shopt -u nullglob

    if [[ $diffs -ne 0 ]]; then
      echo "bootstrap.sh verify: $diffs fixed-point difference(s) found" >&2
      exit 1
    fi
    echo "Bootstrap verified: Stage 3 and Stage 4 match byte-for-byte (${#s4_files[@]} packages)."
    ;;

  *)
    echo "Usage: $0 {optimize|verify} ..." >&2
    exit 2
    ;;
esac
