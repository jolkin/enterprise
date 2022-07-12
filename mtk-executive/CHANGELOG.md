# mtk-executive changelog #

## v0.0.4 - April 1, 2022

+ Added a mixin, `simple-executive-prometheus-planner-mixin`, for automatically integrating executives with Prometheus metrics
+ Added (some) tests against executive lifecycle logic and the Prometheus mixin

## v0.0.3 - Unreleased

+ Continued fleshing out manual.
+ Dispatchers must now dispatch state plans instead of single events or
  activities.
+ Added `echo-executive`, aimed for ease of testing.
+ Added a new base class for messages that come from execution:
  `execution-message`.
+ Added new messages that come from execution:
  + `execution-started-message`
+ Added a new base class for messages that come from planning:
  `planning-message`.
+ Added new messages that come from planning:
  + `malformed-plan-request-message`
  + `planning-time-exceeded-message`
  + `planning-error-message`
  + `plans-exhausted-message`
+ Added a new base class for messages that are errors: `error-message`.
+ Renamed dispatch interface to dispatch driver
+ Split out serialization from printing to stream for the print-to-stream
  dispatch-driver.
+ Callback must now accept two arguments: the context that produces the message
  and the message itself.
+ Added `join-context` to wait until a context is finished (a
  `context-finished-message` is produced).
+ Most class properties have been renamed so that the class is not
  prefixed. Instead, `-of` is added as a suffix. This makes things less verbose
  (but still understandable), more generic, and prevents the slot names from
  being accidentally exported.
+ Added mtk-executive+mcclim system. Prototype CLIM interface to executives.
+ Removed `clock-wall-time` and `clock-stamp`. Replaced with `clock-timestamp`.

## v0.0.2 - May 21, 2021

First release.
