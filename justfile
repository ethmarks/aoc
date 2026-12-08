currentYear := `date +%Y`
currentDay := `date +%-e`

run day=currentDay year=currentYear:
    runghc {{ year }}/{{ day }}.hs < {{ year }}/{{ day }}.txt

compile day=currentDay year=currentYear:
    ghc -O2 -no-keep-hi-files -no-keep-o-files {{ year }}/{{ day }}.hs

execute day=currentDay year=currentYear:
    ./{{ year }}/{{ day }} < {{ year }}/{{ day }}.txt

bench day=currentDay year=currentYear:
    hyperfine -S './{{ year }}/{{ day }} < {{ year }}/{{ day }}.txt'

purge:
    find . -type f \( -name "*.o" -o -name "*.hi" -o -regex ".*/20[0-9][0-9]/[0-9][0-9]?" \) -delete

alias d := run
alias r := run
alias c := compile
alias e := execute
alias b := bench
alias p := purge
