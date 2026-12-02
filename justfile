currentYear := `date +%Y`

run day year=currentYear:
    runghc {{ year }}/{{ day }}.hs

alias d := run
