currentYear := `date +%Y`
currentDay := `date +%-e`

run day=currentDay year=currentYear:
    cat {{ year }}/{{ day }}.txt | runghc {{ year }}/{{ day }}.hs

compile day=currentDay year=currentYear:
    ghc -O2 -no-keep-hi-files -no-keep-o-files {{ year }}/{{ day }}.hs

bench day=currentDay year=currentYear:
    hyperfine -S 'cat {{ year }}/{{ day }}.txt | ./{{ year }}/{{ day }}'

alias d := run
alias c := compile
alias b := bench
