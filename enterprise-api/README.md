# Enterprise APIs

This repo collects the documentation and schemas for the Enterprise executive API. For motivation and high-level design of the API, please read the [overview document](docs/overview.org).

**Note**: This repository has changed significantly. See the [CHANGELOG](CHANGELOG.md) for the details of the refactor.

## CLI

Design of the CLI draws heavily from [scouts-cli](https://git.mers.csail.mit.edu/mars-toolkit/scouts-cli)

`make bin`

## JSON Schemas

The Enterprise API uses JSON as the interchange format for all data structures and communication between components. Originally, the JSON schemas were separated into their [own repository](https://git.mers.csail.mit.edu/mars-toolkit/enterprise-json-schemas) for cleanliness and ease, as the API repository served a variety of changing purposes. Now, the Entperise API repository serves as a centralized place for high-level prose documentation, which is best served alongside the schemas.

## API Implementations

Specific implementations of the API are kept in separate repositories. These repos have implementation-specific documentation and are dependant on this repository.

Current implementations:
* [HTTP with Python Stub](https://git.mers.csail.mit.edu/mars-toolkit/enterprise-api-http)

A case could be made for pulling all implementation into this repository, keeping development centralized until separation is deemed absolutely necessary.
