year := `date +%Y`

run day:
    runghc {{ year }}/{{ day }}.hs

alias d := run
