# a render-time band token aborts: the deterministic-emit guard

    Code
      arpillar:::.band_opt(obj, "pagefoot")
    Condition
      Error:
      ! Non-deterministic token in `pagefoot`.
      x "{datetime}" resolves at render time and would break the byte-deterministic emit.
      i Stamp the literal value into the band text before rendering; only the page and npages tokens are backend-resolved and allowed.

