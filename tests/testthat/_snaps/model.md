# data_item rejects an invalid role_type

    Code
      data_item(name = "AGE", role_type = "continuous")
    Condition
      Error in `class_validate()`:
      ! Invalid `role_type` on a <data_item>.
      x Got "continuous".
      i Use one of "measure", "category", or "date".

# role rejects a non-data_item item

    Code
      role(slot = "summarize", items = list(data_item(name = "AGE"), "not-an-item"))
    Condition
      Error in `class_validate()`:
      ! Every element of `items` must be a <data_item>.
      x Elements 2 are not.

# page rejects a non-object in objects

    Code
      page(id = "p1", objects = list("not-an-object"))
    Condition
      Error in `class_validate()`:
      ! Every element of `objects` must be a <object>.
      x Element 1 is not.

# data_item@levels validates its entry shape

    Code
      data_item(name = "SEX", levels = list(list(display = "x")))
    Condition
      Error in `class_validate()`:
      ! Invalid `levels` entry on a <data_item>.
      x Every entry must be a list carrying a non-empty value string.
      i Shape: list(value =, display =, include =, expected =).

