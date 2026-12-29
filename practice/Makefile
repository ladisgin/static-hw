SBT ?= sbt

.PHONY: build test run prepare

build: prepare
	$(SBT) compile

test: prepare
	$(SBT) test

run: prepare
	$(SBT) "run $(ARGS)"

prepare:
	@test -f tip/build.sbt || { echo "Run git submodule update --init"; exit 1; }
