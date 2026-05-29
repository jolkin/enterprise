.DELETE_ON_ERROR:

BIN_DIR := ./bin
BUILD_DIR := ./build
SRC_DIR := ./src
SCHEMA_DIR := $(SRC_DIR)/schema

export PATH := $(BIN_DIR):./node_modules/.bin/:$(PATH)

SRC_SCHEMA := $(shell find $(SCHEMA_DIR) -maxdepth 2 -name *.js) $(shell find $(SCHEMA_DIR)/models -maxdepth 2 -name *.js)
BUILD_SCHEMA := $(patsubst $(SCHEMA_DIR)%.js,$(BUILD_DIR)%.json,$(SRC_SCHEMA))
ALL_JS := $(shell find $(SRC_DIR) -type f -name '*.js') $(shell ls $(BIN_DIR)/*)

.PHONY: all
all: $(BUILD_SCHEMA)

node_modules/.install: package.json
	@yarn install
	@touch $@

# Build all schema
$(BUILD_SCHEMA): $(ALL_JS) node_modules/.install
	@mkdir -p $(dir $@)
	@format.js $(patsubst $(BUILD_DIR)/%.json,%,./$@) > $@

.PHONY: test
test: $(BUILD_SCHEMA) lint node_modules/.install
	@node test/test.js

.PHONY: lint
lint: $(ALL_JS) node_modules/.install
	@eslint $(ALL_JS);

.PHONY: clean
clean:
	@rm -rf $(BUILD_DIR)
