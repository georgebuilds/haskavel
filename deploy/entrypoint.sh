#!/bin/sh
set -eu

role="${1:-web}"
if [ "$#" -gt 0 ]; then
  shift
fi

case "${role}" in
  web)
    exec /app/bin/application "$@"
    ;;
  worker)
    exec /app/bin/starter-cli queue:work "$@"
    ;;
  scheduler)
    exec /app/bin/starter-cli schedule:work "$@"
    ;;
  migrate)
    exec /app/bin/starter-cli migrate "$@"
    ;;
  cli)
    exec /app/bin/starter-cli "$@"
    ;;
  *)
    printf 'Unknown container role: %s (expected: web | worker | scheduler | migrate | cli)\n' "${role}" >&2
    exit 2
    ;;
esac
