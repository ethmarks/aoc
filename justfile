currentYear := `date +%Y`
currentDay := `date +%-e`

run day=currentDay year=currentYear:
    runghc {{ year }}/{{ day }}.hs

alias d := run
