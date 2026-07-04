# layout_schema snapshot pins the full registry

    Code
      ls <- layout_schema()
      data.frame(key = ls$key, label = ls$label, kind = ls$kind)
    Output
                 key                  label   kind
      1       titles Additional title lines  lines
      2     header_n      Header N template   text
      3  orientation            Orientation choice
      4        paper                  Paper choice
      5      margins           Margins (in) numvec
      6  font_family                   Font choice
      7    font_size              Font size    int
      8   width_mode             Width mode choice
      9     pagehead         Running header   band
      10    pagefoot         Running footer   band

