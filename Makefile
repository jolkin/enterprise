.PHONY: all enterprise

container_system:=$(shell command -v docker || command -v podman)

all:
	$(container_system) build -t enterprise:latest \
				 --build-arg UNAME=${USER} \
				 --build-arg UID=$(shell id -u) \
				 --build-arg GID=$(shell id -g) \
				 .

enterprise: all
	$(container_system) run -it -v $(shell pwd):/common-lisp/enterprise:Z enterprise:latest
