# SubRip subtitles

```scheme
(import :clan/subtitles)
```

A subtitle entry is a list `[id start end . lines]`. Offsets are integer
milliseconds and each line of subtitle text is a string.

## Time offsets

```scheme
(srt-time-offset<-string (s : :string)) => :integer
(string<-srt-time-offset (offset : :integer)) => :string
(display-srt-time-offset offset (port (current-output-port)))
(ll1-srt-time-offset reader) => :integer
```

Parse or print `HH:MM:SS,mmm`. The parser rejects minutes and seconds above 59.
The printer expects a nonnegative offset with fewer than 99 hours.

```scheme
(string<-srt-time-offset 125) ;; => "00:00:00,125"
```

## Input and output

```scheme
(ll1-srt-entry reader) => :list
(parse-srt-port port) => :list
(parse-srt-file file . options) => :list
(display-srt srt (port (current-output-port)))
(display-crlf port)
```

Read a single entry or a whole stream. Stream parsing accepts a leading BOM and
trailing blank lines. Output separates entries with a blank line and uses CRLF
line endings.

## Editing

```scheme
(renumber-srt (srt : :list)) => :list
(srt-time-shift-entry offset entry) => :list
(srt-time-shifter offset (id-start #f) (id-end #f)) => :procedure
(map-srt-file (fun : :procedure) file . options)
```

Renumber entries from one, or add a signed offset to both times. The shifter
selects IDs in the half-open interval from `id-start` to `id-end`, with false for
either unbounded endpoint. File mapping renumbers before applying `fun` to each
entry.
