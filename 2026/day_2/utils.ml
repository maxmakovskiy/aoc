let read_file (filename : string) : string option =
    In_channel.with_open_text
      filename
      In_channel.input_line


