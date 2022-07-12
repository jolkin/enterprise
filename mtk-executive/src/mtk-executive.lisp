(in-package #:mtk-executive)

(defsection @mtk-executive (:title "MTK Executives")
  "An executive accepts a goal as input and outputs elaborated goals to be
executed by another executive or the agent being controlled. This system
provides many helpers that can be used to build and/or use executives. That
includes:

- A uniform API for interacting with executives.

- Helpers for executive implementors that make it easier to write new
  executives.

- Wrappers for executives that either transform their inputs or make it
  transparent to use them across process boundaries.

The API for interacting with executives is described in the @MTK-EXECUTIVE-API
section.

The clock API and various clock implementations are described in the
`@MTK-EXECUTIVE-CLOCK` section. Executive implementors are highly encouraged to
use the clock API.

This project provides implementations of several goals. These are described in
the @MTK-EXECUTIVE-GOALS section.

The @MTK-EXECUTIVE-SIMPLE-EXECUTIVE section describes a helper for executive
implementors.

The @MTK-EXECUTIVE-ECHO-EXECUTIVE section describes a simple executive
implementation useful for testing.

The @MTK-EXECUTIVE-WRAPPERS section describes a series of wrappers around
executives to easily modify their behavior."
  (@mtk-executive-api section)
  (@mtk-executive-clock section)
  (@mtk-executive-goals section)
  (@mtk-executive-simple-executive section)
  (@mtk-executive-echo-executive section)
  (@mtk-executive-wrappers section)
  (@mtk-executive-registry section))
