.PHONY: enterprise repl test

container_system:=$(shell command -v docker || command -v podman)

SHA:=$(shell git rev-parse --short HEAD)
CACHE_VOLUME:=enterprise_enterprise_cache
QUICKLISP_VOLUME:=enterprise_enterprise_quicklisp
SLIME_VOLUME:=enterprise_enterprise_slime

# target: all - create the Enterprise container
all: cache
	$(container_system) build -t enterprise:latest -t enterprise:${SHA} \
				 --build-arg UNAME=${USER} \
				 --build-arg UID=$(shell id -u) \
				 --build-arg GID=$(shell id -g) \
				 .

# target: build/kirk - compile the `kirk` CLI
build/kirk: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z \
							--mount type=volume,source=${CACHE_VOLUME},target=/root/.cache \
							--mount type=volume,source=${QUICKLISP_VOLUME},target=/root/quicklisp \
							--mount type=volume,source=${SLIME_VOLUME},target=/root/.slime \
							enterprise:latest \
							sh -c "sbcl --non-interactive --eval '(push :deploy-console *features*)' --eval '(asdf:make :kirk-v2)'"

# target: cache - create volumes to save cache directories used by sbcl and quicklisp
cache:
	$(container_system) volume create ${CACHE_VOLUME} --ignore
	$(container_system) volume create ${QUICKLISP_VOLUME} --ignore
	$(container_system) volume create ${SLIME_VOLUME} --ignore

# target: clean - erase the container's cache, any build files
clean:
	$(container_system) volume rm ${CACHE_VOLUME}
	$(container_system) volume rm ${QUICKLISP_VOLUME}
	$(container_system) volume rm ${SLIME_VOLUME}
	rm -rf build

# target: kirk - compile the `kirk` CLI
kirk: build/kirk

# target: repl - enter an sbcl REPL in the container
repl: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z \
							--mount type=volume,source=${CACHE_VOLUME},target=/root/.cache \
							--mount type=volume,source=${QUICKLISP_VOLUME},target=/root/quicklisp \
							--mount type=volume,source=${SLIME_VOLUME},target=/root/.slime \
							enterprise:latest \
							sbcl

# target: shell - enter a bash shell in the container
shell: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z \
							--mount type=volume,source=${CACHE_VOLUME},target=/root/.cache \
							--mount type=volume,source=${QUICKLISP_VOLUME},target=/root/quicklisp \
							--mount type=volume,source=${SLIME_VOLUME},target=/root/.slime \
							enterprise:latest \
							bash

# target: test - run all the tests in Enterprise
test: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z \
							--mount type=volume,source=${CACHE_VOLUME},target=/root/.cache \
							--mount type=volume,source=${QUICKLISP_VOLUME},target=/root/quicklisp \
							--mount type=volume,source=${SLIME_VOLUME},target=/root/.slime \
							enterprise:latest \
							sh -c "sbcl --quit --load scripts/ci-test.lisp"

# target: help - display callable targets
help:
	@egrep "^# target:" Makefile
