# Changelog for servant-tracing

## Unreleased changes
- Round span `timestamp` and `duration` values to integral microseconds before
  publishing to Zipkin/Jaeger, which reject fractional values (see #5).
