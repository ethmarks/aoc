currentYear := `date +%Y`
currentDay := `date +%-e`

run day=currentDay year=currentYear:
    cat {{ year }}/{{ day }}.txt | runghc {{ year }}/{{ day }}.hs

compile day=currentDay year=currentYear:
    ghc -O2 -no-keep-hi-files -no-keep-o-files {{ year }}/{{ day }}.hs

bench day=currentDay year=currentYear:
    hyperfine -S './{{ year }}/{{ day }} < {{ year }}/{{ day }}.txt'

purge:
    find . -type f \( -name "*.o" -o -name "*.hi" -o -regex ".*/20[0-9][0-9]/[0-9][0-9]?" \) -delete

alias d := run
alias c := compile
alias b := bench
alias p := purge
