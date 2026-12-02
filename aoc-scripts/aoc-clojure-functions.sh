#!/usr/bin/env bash

function lang_usage {
    echo "Clojure Language Extension"
    echo ""
    echo "Configuration is normal copy of template"
    echo "Run functions as normal"
    echo "Tests are extracted from the part1 and part2 files respectively"
}

function configure_template {
    echo "Configuring Clojure directory in $1 using template at $2"

    cp -r $2/* $1
}

function run_solutions {
    echo "Running Clojure solution for $1 part $2"

    pushd $1 >&2

    case $2 in
        partA)
            lein run -m partA/main
            ;;
        partB)
            lein run -m partB/main
            ;;
        *)
            lein run -m partA/main
            lein run -m partB/main
            ;;
    esac

    popd >&2
}

function test_solution {
    echo "Testing Clojure solution for $1 part $2"

    pushd $1 >&2

    case $2 in
        partA)
            lein test :partA
            ;;
        partB)
            lein test :partB
            ;;
        *)
            lein test :all
            ;;
    esac

    popd >&2
}