.PHONY: enterprise repl test

container_system:=$(shell command -v docker || command -v podman)

SHA:=$(shell git rev-parse --short HEAD)
CACHE_VOLUME:=enterprise_enterprise_cache
QUICKLISP_VOLUME:=enterprise_enterprise_quicklisp
SLIME_VOLUME:=enterprise_enterprise_slime

# target: all - create the Enterprise container
all: dependencies.lisp
	$(container_system) build -t enterprise/enterprise:latest -t enterprise/enterprise:${SHA} \
				 --build-arg UNAME=${USER} \
				 --build-arg UID=$(shell id -u) \
				 --build-arg GID=$(shell id -g) \
				 .

# target: build/kirk - see kirk
build/kirk: all
	$(container_system) build -t enterprise/kirk:latest -t enterprise/kirk:${SHA} \
		-v $(shell pwd):/common-lisp/enterprise:Z \
		-f kirk.Dockerfile

# target: build/kirk - compile the kirk CLI and export it to build/kirk
kirk: build/kirk

# target: demo - run with `make -j3 demo` so that all 3 agents spin up simultaneously
demo: demo/agent0 demo/agent1 demo/agent2

demo/agent0:
	./build/kirk run scripts/massively-ma-kirk/agent0.rmpl --verbose --name agent0 -o agent0.txt \
		-O scripts/massively-ma-kirk/agent0-observations.yaml \
		--port 8000 -m http://127.0.0.1:8000 -a http://127.0.0.1:8001 -a http://127.0.0.1:8002

demo/agent1:
	./build/kirk run scripts/massively-ma-kirk/agent1.rmpl --verbose --name agent1 -o agent1.txt \
		-O scripts/massively-ma-kirk/agent1-observations.yaml \
		--port 8001 -m http://127.0.0.1:8001 -a http://127.0.0.1:8000 -a http://127.0.0.1:8002

demo/agent2:
	./build/kirk run scripts/massively-ma-kirk/agent2.rmpl --verbose --name agent2 -o agent2.txt \
		--port 8002 -m http://127.0.0.1:8002 -a http://127.0.0.1:8000 -a http://127.0.0.1:8001

# target: repl - enter an sbcl REPL in the container
repl: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z \
							enterprise:latest \
							sbcl

# target: shell - enter a bash shell in the container
shell: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z \
							enterprise:latest \
							bash

# target: test - run all the tests in Enterprise
test: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z \
							enterprise:latest \
							sh -c "sbcl --quit --load scripts/ci-test.lisp"

# target: help - display callable targets
help:
	@egrep "^# target:" Makefile
