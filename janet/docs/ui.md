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
| `ui/layout` | An element tree (row, column, stack, leaf) with fixed, fit and grow sizes, padding, gaps, borders, alignment; measured, arranged, painted |
| `ui/list` | A selectable list: wrapping selection past headings, the scrolled window, scrollbar, scroll marks, a fuzzy query's ranking, painting |
| `ui/field` | One-line input: the append-only search field, and a field with a caret |
| `ui/hints` | A key-hint bar: caps and words, shed whole when narrow, a flash flush right |
| `ui/hit` | Hit regions: record what is clickable as you paint, look it up on a click or a hover |
| `ui/toast` | Toasts: a queue that keeps a few, expiry, the stack in a corner, a card |
| `ui/progress` | A bar that fills by eighths of a cell; spinner frames |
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
plain tables, a `paint` onto a canvas.

## The gallery

`examples/ui-gallery.janet` puts it all on one screen through
`term/program` in the alternate screen: panels, a list filtered by a
search field, progress bars and a spinner, a table, toasts and a key-hint
bar, with the mouse. Run it from `janet/`:

    janet examples/ui-gallery.janet                 # interactive; q quits
    janet examples/ui-gallery.janet --dump 100x30   # one frame, ANSI, to stdout

## In the TUI

The TUI keeps its own names for what moved here (`theme/text-display-width`
is `text/display-width`, `sheet/canvas-put` is `canvas/write`,
`dialog/wrap-selection` is `list/wrap-selection`, `keys/search-score` is
`list/match-score` ...), so its paints are byte for byte what they were.
The library rides the TUI's pack in the built executable (`lazy.janet`):
it is unpacked with the TUI, never by a process that does not open one.
