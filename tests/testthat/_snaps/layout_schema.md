# layout_schema snapshot pins the full registry

    Code
      ls <- layout_schema()
      data.frame(key = ls$key, label = ls$label, kind = ls$kind)
    Output
                 key                  label   kind
      1       titles Additional title lines  lines
      2     header_n      Header N template   text
      3        total           Total column   flag
      4  orientation            Orientation choice
      5        paper                  Paper choice
      6      margins           Margins (in) numvec
      7  font_family                   Font choice
      8    font_size              Font size    int
      9   width_mode             Width mode choice
      10    pagehead         Running header   band
      11    pagefoot         Running footer   band
      12       spans        Spanning header  spans
      13     page_by                Page by   text
      14      page_n             Per-page N choice
      15 page_banner           Banner label   text
      16      panels Panels (column groups)    int

