# report_from_json rejects an unsupported schema_version

    Code
      report_from_json(bumped)
    Condition
      Error:
      ! Cannot read this report: unsupported `schema_version`.
      x Got 99.
      i This reader supports versions 1 to 1.

# report_to_json rejects a non-report input

    Code
      report_to_json(list(id = "nope"))
    Condition
      Error:
      ! `report` must be a <report> object.
      x You supplied a list.

