# The site served at / (relative to app/)
SITE ?= ../deploy/site/public

all:
	# The site at /, the app (and the repository: bundles/, build/) at /beta/
	python3 server.py beta=. beta=.. $(SITE)

.PHONY: all
