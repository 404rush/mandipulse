#!/bin/sh
# Start the dashboard ("app", the default) or the API ("api").
# PORT overrides the default port, as many hosting platforms expect.
set -e

case "${1:-app}" in
  app)
    exec R -q -e "mandipulse::mp_run_app(host = '0.0.0.0', port = as.integer(Sys.getenv('PORT', '3838')), launch.browser = FALSE)"
    ;;
  api)
    exec R -q -e "plumber::pr_run(mandipulse::mp_api(), host = '0.0.0.0', port = as.integer(Sys.getenv('PORT', '8000')))"
    ;;
  *)
    exec "$@"
    ;;
esac
