# Fonts of the app

The app page is set in two typefaces. Both come with the package, so the page
loads on a machine even if it is disconnected from the internet.

| Family | Used for | Licence text |
|---|---|---|
| Montserrat | body text | `OFL-Montserrat.txt` |
| Libre Baskerville | headings, page title | `OFL-LibreBaskerville.txt` |

Both are licensed under the SIL Open Font License, Version 1.1. The licence
texts are the `OFL.txt` files from the Google Fonts repository (`ofl/montserrat`
and `ofl/librebaskerville` at https://github.com/google/fonts).

## Where the files come from

The `.woff2` files are the exact files Google Fonts serves for these two
families (fonts.gstatic.com), copied without any change. That matters for Libre
Baskerville: its licence reserves that name for unmodified fonts. Each file is a
variable font, so one file covers every weight of its style: Montserrat 100 to
900, Libre Baskerville 400 to 700. Files are named
`<family>-<style>-<subset>.woff2`.

`fonts.css` holds the `@font-face` rules. `app_ui()` adds it to the page when
the brand.yml package is installed (otherwise the app uses the browser's fonts),
and each rule names its file and a `unicode-range`, so a browser downloads a
file only when the page contains characters from that range.

## What is kept

- Montserrat, upright and italic: latin, latin-ext, vietnamese, cyrillic and
  cyrillic-ext. Dataset titles and names of submitters can contain accented,
  Vietnamese and Cyrillic characters.
- Libre Baskerville, upright and italic: latin and latin-ext (Google offers no
  other subsets for it).

To change a font, replace the files here and update the file names in
`fonts.css` to match. Then raise the package version number: the app serves this
folder at a web address that contains the version, so a new number makes
browsers load the new files instead of the copies they have stored.
