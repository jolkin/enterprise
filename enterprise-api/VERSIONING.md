# Versioning Convention

An Enterprise system consists of multiple components communicating over
multiple standards. To help us compose working systems amidst evolving code,
we have established the following versioning convention. Versioning allows
components to concisely reference the forms of messages they accept and
generate.

Generally, components are implemented as code libraries, providing services
such as planning or execution. These services are exposed over HTTP APIs,
which the components use to talk to each other. The data payload of these
HTTP messages may consist of JSON-formatted state plans or models. These
formats are defined by JSON schemas.

Anything falling under these three categories (component libraries, HTTP
APIs, and JSON schemas) gets versioned. We generally follow the principles of
[semantic versioning](https://semver.org/). The format of a version string is
`[major].[minor].[patch]-[pre-release]`. All four fields are integers, except
`pre-release` may be a string like `alpha` if desired. Version strings may be
truncated from the end, such as omitting the `pre-release` field once released.

Currently, everything is on `major` version 0. Together, `[major].[minor]`
represents a complete functionality, with `[major].[minor].0` being its first
release. Any work leading up to it is specified as
`[major].[minor].0-[pre-release]`. After the release, any updates
inconsequential to the functionality get released by incrementing the `patch`
number, as in `[major].[minor].[patch+1]`. Any updates that begin to modify
the intended behavior should switch to `[major].[minor+1].0-0`, or
`[major+1].0.0-0` if there are backwards-incompatible changes.

Judgment may be applied when determining the `pre-release` number. Generally,
they can represent integration points. For example, each spiral ideally works
towards a new pre-release, and a final deployment of Enterprise can freeze
everything at a full release (i.e., `patch` stays at 0, `pre-release` gets
dropped).

Below are specific details for each category of things to be versioned.

## Component Libraries

Each library version is tied to the following:

+ A range of versions for each HTTP API that it makes requests on.
+ A range of versions for each HTTP API that it responds to.
+ A range of versions for each JSON schema format that it can read and write.

Therefore, libraries do not depend on other libraries directly, but rather on
the interchange formats.

Libraries are responsible for specifying their current version along with the
associated version ranges in a README or some other reasonable place. They
are also responsible for rejecting incoming HTTP requests and JSON data whose
versions fall outside those ranges. Rejection should be indicated via a `501
Not Implemented` response.

## HTTP APIs

Current APIs include the following:

+ Planning
+ Execution
+ Scheduling

For the Santorini deployment:

+ The final versions of these APIs will be frozen at `0.2.0`.
+ The State Estimation API has been descoped.

The APIs are specified in Markdown files, mostly in this folder. Their
specifications should be accompanied by a version string. The `major` and
`minor` version numbers must be present in the URL endpoints that the API
exposes:

```
/api/[api-name]/v[major].[minor]/...
```

For example, a planning request would `POST /api/planning/v0.2/plan`, and a
request to stop the planning process would `DELETE
/api/planning/v0.2/sessions/[id]`.

The URL does not specify the `patch` or `pre-release` numbers. This means the
full API version being used in a request cannot be extracted from the URL
alone. Instead, each request may include a `Version:` header with the full
version string.

Note that the HTTP APIs don't care which schema versions of whatever JSON
data they transmit. Therefore, the versioning for the APIs and the schemas
can evolve independently.

## JSON Schemas

These schemas define serialization formats for the following objects:

+ state plans
+ vehicle/agent models
+ environment/obstacle models

For the Santorini deployment:

+ The final versions of these schemas will be frozen at `0.3.0`.

These schemas are specified in the mars-toolkit/enterprise-json-schemas>
repository. Top-level schemas should require a `"version"` key, so that JSON
objects being sent via HTTP can have version strings attached to them.
