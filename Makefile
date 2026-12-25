SHELL := bash
.ONESHELL:
.SHELLFLAGS := -eu -o pipefail -O globstar -c
.DELETE_ON_ERROR:
MAKEFLAGS += --warn-undefined-variables
MAKEFLAGS += --no-builtin-rules

.PHONY: docs clean

docs:
	git checkout main -- docs
	git add docs
	mv docs/* .
	rmdir docs

clean:
	rm -f *.html *.css
	rm -rf specs
