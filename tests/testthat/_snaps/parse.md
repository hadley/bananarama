# parse_image errors on invalid aspect-ratio

    Code
      parse_image(img, defaults)
    Condition
      Error in `check_aspect_ratio()`:
      ! Image "test" has invalid aspect-ratio "5:3".
      i Must be one of "1:1", "2:3", "3:2", "3:4", "4:3", "4:5", "5:4", "9:16", "16:9", or "21:9".

# parse_image errors on invalid resolution

    Code
      parse_image(img, defaults)
    Condition
      Error in `check_resolution()`:
      ! Image "test" has invalid resolution "3K".
      i Must be one of "1K", "2K", "4K", or "8K".

# parse_image only allows 8K with gemini-nano-banana-3

    Code
      parse_image(img, defaults)
    Condition
      Error in `check_resolution()`:
      ! Image "test" uses 8K resolution, which only "gemini-nano-banana-3" supports.
      i Use 4K or lower with "gemini-3.1-flash-image-preview".

