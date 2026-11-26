# Timestamps and periodic work

```scheme
(import :clan/timestamp)
```

A timestamp counts nanoseconds. Names containing `unix-time` or `tai-time` without
“stamp” denote seconds. TAI and Unix timestamps follow different clock scales.

## Clocks and conversions

```scheme
(current-tai-timestamp) => :integer
(current-unix-timestamp) => :integer
(tai-timestamp<-unix-time seconds) => :integer
(unix-time<-tai-timestamp timestamp) => :integer
(date<-unix-timestamp timestamp (tz-offset 0)) => date
(unix-timestamp<-date date) => :integer
```

Convert through the SRFI-19 clock and date representations when switching time
scales. Zone offsets are in seconds. Duration constants range from
`one-nanosecond` through `one-week`.

## Calendar periods

```scheme
(period-start periodicity unix-timestamp (additional-periods 0)) => :integer
(period-next periodicity unix-timestamp) => :integer
(period-difference periodicity start1 start2) => :integer
```

For a positive integer period, align to a multiple of the period in nanoseconds.
Calendar periods include `week`, `month` and `year`. Weeks begin on Monday.

```scheme
(period-start one-second (+ one-second 5)) ;; => 1000000000
```

## Sleeping and scheduling

```scheme
(sleep nanoseconds)
(sleep-until target sleep: (sleep_ sleep) current-timestamp: (clock current-tai-timestamp))
(periodically period thunk sleep: (sleep_ sleep) current-timestamp: (clock current-tai-timestamp)
              on-beat-skip: (on-beat-skip void))
```

The scheduler calls the thunk repeatedly, targeting absolute beats. When work
overruns, it calls the skip hook and realigns the target. Substitute the clock and
sleep procedures for deterministic tests.
