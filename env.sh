#!/bin/bash

if [ -d _opam ]; then
  eval "$(opam env --switch=. --set-switch)"
fi
