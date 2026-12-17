# fortdoc

The common document model of the lazy-fortran office stack. Readers of Word
([fortooxml](https://github.com/lazy-fortran/fortooxml)) and, next,
OpenDocument, TeX and Typst fill it; layouts, views and writers read it, so
every format shares one layout engine and one set of fixes.

- `fortdoc_props`: run, paragraph and cell properties with "unset" for every
  field, merged in order by `merge_r`, `merge_p`, `merge_tc` (defaults,
  styles, numbering, direct formatting). Lengths in twips, font sizes in
  half points, colours as 0xRRGGBB.
- `fortdoc_model`: `document_t`, a tree of blocks (paragraphs of runs,
  tables of rows and cells) with sections (page geometry, columns, headers
  and footers), notes, comments, list labels and the list each paragraph
  counts in, theme fonts and colours, the font table, and equations as
  [fortmath](https://github.com/lazy-fortran/fortmath) math lists. Runs and
  paragraphs keep the part and node they came from, the anchors of a
  reader's edits. A reader's document extends `document_t` and gives its
  pictures through `image`.

```fortran
use fortdoc
type(rprops_t) :: style, direct, effective
effective = merge_r(style, direct)   ! direct formatting over the style
```

## Tests

```sh
fpm test
```
