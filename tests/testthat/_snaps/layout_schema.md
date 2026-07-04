# layout_schema snapshot pins the full registry

    Code
      ls <- layout_schema()
      data.frame(key = ls$key, label = ls$label, kind = ls$kind)
    Output
                 key                    label   kind
      1       titles   Additional title lines  lines
      2     header_n        Header N template   text
      3        total             Total column   flag
      4  orientation              Orientation choice
      5        paper                    Paper choice
      6      margins             Margins (in) numvec
      7  font_family                     Font choice
      8    font_size                Font size    int
      9   width_mode               Width mode choice
      10    pagehead           Running header   band
      11    pagefoot           Running footer   band
      12       spans          Spanning header  spans
      13  group_skip Blank row between blocks   flag
      14  stub_label       Stub column header   text
      15     page_by                  Page by   text
      16      page_n               Per-page N choice
      17 page_banner             Banner label   text
      18      panels   Panels (column groups)    int

