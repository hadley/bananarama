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

# parse_image validates svg format

    Code
      parse_image(img, defaults)
    Condition
      Error in `check_format()`:
      ! Image "test" has invalid format "jpg".
      i Must be one of "png" or "svg".

---

    Code
      parse_image(img, defaults)
    Condition
      Error in `check_format()`:
      ! Image "test" uses format "svg", which "gemini-3.1-flash-image-preview" does not support.
      i Use model "gemini-nano-banana-3".

---

    Code
      parse_image(img, nb3)
    Condition
      Error in `check_format()`:
      ! Image "test" uses format "svg" with resolution "4K".
      i SVG output supports "1K" or "2K".

---

    Code
      parse_image(img, nb3)
    Condition
      Error in `FUN()`:
      ! Step "seq-a" sets format.
      i format can only be set at the top level of an image.

