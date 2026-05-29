# Magellan Executive

A simple wrapper around Magellan executive that implement the executive API.

## Assumptions
* Magellan is implemented in Python and can be launched as a (development) server. `execute-plan!` function implements a `:endpoint` keyword argument for specifying the url of the Magellan server.
* The state plan should given as a string (JSON string or pathname) or an Odo state plan object.
* The exogenous plan should be a string (JSON string or pathname)
* The model should be a path string to a YAML file.

# Example Usage
```
(defun example-execution (goal exo-plan model)
  (let* ((magellan (make-instance 'magellan-executive))
         (context (make-execution-context magellan model goal exo-plan nil))
         (dispatcher (simple-executive-make-dispatcher magellan context)))
    (execute-plan! dispatcher nil)))
```

