set dotenv-load

default:
    @just --list

init day:
    ./init-day.sh {{day}}

run day:
    cd day{{day}} && ../_build/default/day{{day}}/main.exe

watch:
    dune build --watch

release:
    dune build --profile release

bench day: release
    cd day{{day}} && hyperfine -N --warmup 1000 ../_build/default/day{{day}}/main.exe
