# The UI library (`nodecode/ui/`)

A small terminal UI library in pure Janet. The full-screen TUI
(`nodecode/tui/`) draws with it, and so can anything else: it depends on
nothing but `nodecode/term/` (display widths and the screen buffer). Each
module is small and stands alone; its header comment lists its API.

| Module | What it is |
|---|---|
| `ui/text` | Display width, cuts with an ellipsis (head, tail, path), padding and alignment, word wrap, styled segments (clip, wrap) |
| `ui/style` | Colours (rgb, `#hex`, 256-colour index, names), style structs, merging, SGR escapes under a colour profile, the profile the environment says |
| `ui/canvas` | A grid of cells: fill, clipped text, borders, clips, rows out, blit onto a `term/screen` buffer, washes over a screen buffer |
| `ui/layout` | An element tree (row, column, stack, leaf) with fixed, fit and grow sizes, bounds, priorities, padding, gaps, borders, alignment; measured, arranged, painted onto a canvas or as row strings through a pen |
| `ui/bar` | A one-row bar: a left lane cut to fit, the first right lane of several that fits, flush or following; centring |
| `ui/panel` | A panel on a ground, a scroll rail, a scrolled viewport, an overlay |
| `ui/list` | A selectable list: wrapping selection past headings, the scrolled window, scrollbar, scroll marks, a fuzzy query's ranking, painting |
| `ui/field` | One-line input: the append-only search field, and a field with a caret |
| `ui/hints` | A key-hint bar: caps and words, shed whole when narrow, a flash flush right |
| `ui/hit` | Hit regions: record what is clickable as you paint, look it up on a click or a hover |
| `ui/toast` | Toasts: a queue that keeps a few, expiry, the stack in a corner, a card |
| `ui/progress` | A bar that fills by eighths of a cell; a ━/─ gauge with a ┃ threshold tick; spinner frames |
| `ui/table` | Columns sized fixed, to fit or to grow; header, rule, rows, selection |

Text is UTF-8; offsets are byte offsets on codepoint boundaries. Columns
are measured as `term/screen` paints them: a CJK glyph or an emoji is two
columns, a combining mark none, a control character is shown as its
Control Picture in one column.

## Text

```janet
(import /nodecode/ui/text)

(text/display-width "日本 🙂")        # => 7
(text/clip "a long sentence" 8)        # => "a long …"
(text/clip-tail "~/src/project" 8)     # => "…project"
(text/pad "42" 6 :right)               # => "    42"
(text/wrap "the quick brown fox" 10)   # => @["the quick" "brown fox"]
```

A segment is a table with a `:text` and any style keys of your own;
`clip-segs` and `wrap-segs` cut and wrap a run of them keeping each one's
keys:

```janet
(text/wrap-segs [{:text "error: " :tone :danger} {:text "the file is gone"}] 12)
# => @[@[{:text "error: " ...} {:text "the"}] @[{:text "file is gone"}]]
```

## Style

A style is a struct: `:fg` and `:bg` rgbs, and `:bold :dim :italic
:underline :strike :reverse`. `styled` paints text in one under a colour
profile (`:truecolor`, `:ansi256`, `:ansi` or `:none`):

```janet
(import /nodecode/ui/style)

(def warn (style/vstyle :fg "#fdba74" :bold true))
(style/styled "careful" warn :ansi256)   # => "\e[1;38;5;216mcareful\e[0m"
(style/inherit warn {:fg [255 0 0]})     # red, still bold
(style/color-profile)                    # what $TERM, $COLORTERM, $NO_COLOR say
```

## Canvas

```janet
(import /nodecode/ui/canvas)

(def c (canvas/make 20 3))
(canvas/box c 0 0 20 3 :kind :rounded :title "Note" :ink warn)
(canvas/write c 2 1 "hello, 世界" nil)
(canvas/rows c :profile :truecolor)    # three styled row strings
(canvas/blit c screen-buffer 10 5)     # onto a term/screen buffer
```

`with-clip` keeps every draw inside a rectangle. `wash` recolours a
screen buffer's cells after it is painted (the TUI dims the frame behind a
sheet and tints a selection this way); `spans-outside` names the cells
outside a rectangle.

## Layout

An element is a table; `row`, `column` and `stack` hold children, a `leaf`
paints. Sizes are a number, `:fit` (the content's, the default) or `:grow`
(`[:grow 2]` for two shares). What does not fit is cut, the last child
first, and a leaf's paint is clipped to its rectangle.

```janet
(import /nodecode/ui/layout)

(def ui
  (layout/column {:border :rounded :title "Files" :pad [0 1] :gap 1}
    (layout/row {:gap 2}
      (layout/line "name")
      (layout/leaf {:width :grow :height 1
                    :paint (fn [c [x y w h] _] (canvas/write c x y (string/repeat "." w) nil))})
      (layout/line "size"))
    (layout/leaf {:height :grow :paint paint-the-list})))

(def c (layout/render ui 40 12))       # arranged, painted onto a fresh canvas
((layout/find ui :some-id) :rect)      # where an element landed: [x y w h]
```

## Widgets

```janet
(import /nodecode/ui/list)
(import /nodecode/ui/field)
(import /nodecode/ui/hints)
(import /nodecode/ui/hit)

# A list: the selection wraps, the window follows it, marks say there is more.
(def hits (hit/regions))
(put model :offset
     (list/paint c x y w h (length items) sel (model :offset)
                 (fn [i row chosen] (canvas/write c x row (items i) (if chosen chosen-ink ink)))
                 :marks-ink muted :hits hits :on-click (fn [i] (put model :sel i))))
(list/rank items "gc" |[($ :label)])   # what a query keeps, best first

# A field with a caret.
(def f (field/make "hello"))
(field/key f :left)  (field/key f "w" :ctrl true)  (field/insert f "hi ")
(field/paint c x y 20 f field-ink :placeholder "Type to search")   # => the caret's [x y]

# Key hints, each recorded as a click target.
(hints/paint c row 1 (dec w) [["esc" "close"] ["enter" "open"]]
             :cap-ink cap :word-ink muted
             :on-key (fn [key from to] (hit/add hits row from to key)))
(hit/at hits x y)                      # what a click at X, Y runs
```

`ui/toast`, `ui/progress` and `ui/table` follow the same shape: state in
plain tables, a `paint` onto a canvas; `table/node` is the table as an
element (header and rows as row strings through a pen, the last cell open
so the pen's pad closes each row).

## Components: how screens are built

Every screen piece is a **component**: a function of its props (and the
state it reads) that answers a `ui/layout` element.  Leaves size
themselves (`:size`, or `:width`/`:height`) and paint both ways -- `:paint`
onto a canvas and `:rows` as row strings -- so one tree serves a canvas
(sheets, the gallery) and a screen composed as rows (the TUI's frame).
Containers only arrange.  A component never adds up columns or rows by
hand: the layout places it, and whoever needs to know where something
landed asks `layout/find` for its `:rect` after `arrange`, `render` or
`strings`.

The shared blocks:

| Block | Use it for |
|---|---|
| `layout/column`, `layout/row` | the arrangement; `:gap`, `:pad`, `:justify`, `:align` |
| `layout/space` | rows or columns of nothing (blank rows between parts) |
| `layout/block` | rows painted already (a child that paints itself, given its rectangle) |
| `bar/node` | any one-row line of segments: headers, footers, key rows, status lines, a centred title |
| `panel/panel` | a surface: its rows over a ground, padded, an optional heading row, an optional border |
| `panel/rail`, `panel/scroll` | a scroll rail; a viewport of rows with its rail |
| `panel/overlay`, `layout/stack` | layers: a sheet or a card over what is under it |
| `table/node`, `table/row-segs` | columns of cells: a table as an element, or one row placed in its columns as segments |

Layout props that make this work without arithmetic:

- `:min-width :max-width :min-height :max-height` bound any size;
- `:priority` on a child: when its row's least sizes overflow, the child of
  the lowest priority goes whole (a key row's keys before the text);
- `:keep :end` on a row or column: when the children overflow they keep
  their sizes and the start is cut off (the frame loses its top, never
  its composer or footer).

### Row strings and pens

`(layout/strings el w h :pen pen)` lays EL in W x H and answers H row
strings: each leaf's `:rows` (fn [el [x y w h] pen] -> strings, each W
columns, nil for a row it leaves empty) set at its place, the gaps
between them blank.  A **pen** says how things paint:

| Key | Paints |
|---|---|
| `:seg` | a segment (a table with `:text` and the pen's style keys) |
| `:blank` | N empty columns inside a row (pads, gaps, a bar's lead) |
| `:pad` | the N columns closing a row a leaf did not fill |
| `:empty` | a row nothing paints, W columns |
| `:on` | the pen over a ground (`:ground` on an element switches to it) |

`layout/pen` is one over `ui/style` (segments carry `:fg :bg :bold ...`);
`layout/plain-pen` paints the text alone, so the same tree gives a row's
plain twin.  The TUI's pen (`tui/transcript/layout`'s `pen`) paints
segments with `seg-render` and blanks as canvas cells; its `:lines` form
paints as a transcript line does.

```janet
(import /nodecode/ui/bar)
(import /nodecode/ui/panel)

(defn status-bar "A footer: the model left, the place right, shed as it narrows." [model-name places]
  (bar/node {:id :footer :left [{:text model-name :link :models}] :right places :lead 1 :trail 1 :min-gap 2}))

(def screen
  (layout/column {:keep :end}
    (layout/space :height 1)
    (layout/block transcript-rows :id :band)        # painted elsewhere, given its rectangle
    (panel/panel {:ground [40 44 52] :pad [0 1]}
      (layout/row {}
        (bar/node {:left draft-segs :min-width 10})
        (bar/node {:left key-segs :width 12 :priority 0})))   # the keys go first
    (status-bar "m1" [[{:text "~/src/x · gateway"}] [{:text "~/src/x"}]])))

(def rows (layout/strings screen 80 24 :pen (layout/pen :profile :truecolor)))
((layout/find screen :footer) :rect)                  # where it landed
(bar/spans ((layout/find screen :footer) :bar) :link) # its click targets
```

A bar is `LEAD | left lane | spacer | right lane | pad`: the left lane is
cut with an … to the room after LEAD; of the RIGHT alternatives the first
that fits with MIN-GAP before it and TRAIL after stands; a `:flush` right
lane ends TRAIL from the edge, else it follows the left lane; without a
right lane `:align :center` (with `:span`, as though that wide) centres
the left.  Spacers are segments, so a row's bytes are what the pen makes
of its segments.  `:fill` (a function of the spacer's width) puts
segments in the spacer instead -- the TUI's footer draws its context gauge
there, `progress/gauge` runs carrying a `:link` to /context:

```janet
(bar/node {:left left :right places :min-gap 2
           :fill (fn [n] (map (fn [[t part]] {:text t :link :context})
                              (progress/gauge 0.42 n :tick 0.85)))})
```

## The gallery

`examples/ui-gallery.janet` puts it all on one screen through
`term/program` in the alternate screen: panels, a list filtered by a
search field, progress bars and a spinner, a table, toasts and a key-hint
bar, with the mouse. Run it from `janet/`:

    janet examples/ui-gallery.janet                 # interactive; q quits
    janet examples/ui-gallery.janet --dump 100x30   # one frame, ANSI, to stdout

## In the TUI

The frame is built from these blocks: `tui/frame`'s `compose-frame` is a
column (`:keep :end`) of spaces, the header bar, the band (a row: the
transcript's rows, a blank column, a rail), the composer (a panel of bars
on its surface beside the steer rail; its key row a bar dropped by
priority), the suggestion dropdown (a panel and a rail), the status-rows
bar and the footer bar.  The landing screen is a column of centred bars,
the fact block centred as one span; the live turn bar is a bar whose stop
key follows the words while it fits.  Positions the pointer needs (the
composer's origin, the footer's row and links, a panel's top) are read off
the arranged elements.

Sheets and docked dialogs are built the same way.  A sheet (`tui/sheet`)
is a tree rendered onto a canvas: `sheet-box` centres it with a stack,
`sheet-lane`s of its grounds (a filled column, half-block edges) hold its
parts -- the title, the search field, the list, the chosen item laid open,
the key row (`ui/hints`) -- each a leaf painting into the rectangle it is
given and recording its click targets (`ui/hit`) as it paints.  A docked
dialog (`tui/dialog`) is a column of panel lines: a blank, the header
(the title or tab strip, the summary or search row), the body (the picture
and the list, laid out in the rows the body is given) and the footer's key
row; a short panel cuts the footer, then the header.  The caret's cell,
the list rows the pointer hovers and wheels, and the tab chips and key
caps a click lands on are read off that column's arranged lines.

The transcript is built from the same blocks.  A transcript line (an
lline: its text, spans, gutter role, hang, ground, aside) is an element,
`line-node`: a leaf as tall as its wrapped rows, each row a bar -- the
gutter (a role's lead and mark, or the hang and its marks under them) and
the words in the left lane, a message's clock in the right lane, flush
with the right padding past it.  The line stands on a ground of its own
(its fill and shadow), which the TUI's pen turns into the pen it paints
with; a heading's band, a code slab's ground and the table header's band
are laid under the bar's segments (they fade into the canvas, and an
inline chip keeps its own ground), not a panel's ground, which would
force one colour under every segment.  A row's display block is its
lines' own rows one under another: each line keeps its rows, painted and
plain, so an arriving reply lays out only its new lines.  A run's card is a
panel whose heading is its title line; its rows come out of
`layout/strings` through the transcript's pen, their plain twin through
`layout/plain-pen`, and where a listed call's rows stand is read off the
arranged lines.  A Markdown
table's rows are placed by `table/row-segs` in `table/widths` columns.
A message clock's tooltip is a panel of bars.

The TUI keeps its own names for what moved here (`theme/text-display-width`
is `text/display-width`, `paint/clip-text-to-width` is `text/clip`,
`dialog/wrap-selection` is `list/wrap-selection`, `keys/search-score` is
`list/match-score` ...), so its paints are byte for byte what they were.
The library rides the TUI's pack in the built executable (`lazy.janet`):
it is unpacked with the TUI, never by a process that does not open one.
