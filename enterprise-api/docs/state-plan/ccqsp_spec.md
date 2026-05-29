# CCQSP Specification

```javascript
{
  "type": "ccqsp",
  "version": "0.2.0",
  "name": // Any string, e.g., "ccqsp242".
  "id": // A unique integer ID.
  "annotations": // Any JSON object or null.

  "objective": // One of "minTime", "minActuation", or a symbolic expression.
  "events": // A list of events, as defined below.
  "episodes": // A list of episodes, as defined below.
  "chanceConstraints": // A list of chance constraints, as defined below.
  "require": // A list of strings denoting features that are necessary to
             // properly interpret the CCQSP. The "core" string is a flag that
             // represents the following features: "conjunction", "goTo",
             // "dynamics", and "avoidObstacles".

  "stateSpace": {
    "eventAssignments": [
      {
        "event": // An event ID.
        "lowerBound": // A real number for the earliest time an event could occur.
        "upperBound": // A real number for the latest time an event could occur.
      },
      ...
    ],
    "agentAssignments": [
      {
        "agent": // A vehicle ID.
        "stateAssignment": {
          "type": "piecewiseLinear",
          "assignment": [
            [time0, state0],
            [time1, state1],
            ...
          ]
        },
        "controlAssignment": {
          "type": "piecewiseConstant",
          "assignment": [
            [time0, control0],
            [time1, control1],
            ...
          ]
        }
      },
      ...
    ]
  }
}
```

## Event

```javascript
{
  "name": // Any string, e.g., "event121".
  "id": // A unique integer ID.
  "annotations": // Any JSON object or null.
}
```

## Episode

A null lower bound in an episode is equivalent to a lower bound of minus
infinity. A null upper bound is equivalent to an upper bound of plus
infinity. To assert strict ordering, a lower bound of 0 is required.

```javascript
{
  "name": // Any string, e.g., "episode4704".
  "id": // A unique integer ID.
  "annotations": // Any JSON object or null.

  "fromEvent": // The id of an event in the events list.
  "toEvent": // The id of an event in the events list.
  "duration": // A duration object, as defined below.

  "predicate": // A predicate object, as defined below.
  "predicateDuration": // One of "atStart", "atEnd", or "overAll".
}
```

## Duration

```javascript
{
  "type": // One of "simple", "simpleContingent", or "probabilistic".

  // If "type" is "simple" or "simpleContingent", the following fields
  // and no others must be present.
  "lowerBound": // A number (seconds) or null if no lower bound exists.
  "upperBound": // A number (seconds) or null if no upper bound exists.

  // If "type" is "probabilistic", the distribution type and its parameters
  // must be specified. No other fields may be present.
  "distribution": // Currently, only "normal" is allowed.
  "mean": // The mean of a normal distribution [units are seconds].
  "stdev": // The standard deviation of a normal [units are seconds].
}
```

## Predicate

```javascript
{
  "type": // One of the allowed strings specified in the list of
          // supported predicates below.
  "annotations": // Any JSON object or null.

  // TYPE-SPECIFIC FIELDS
  ...
}
```

## Chance Constraint

```javascript
{
  "name": // Any string, e.g., "cc472".
  "id": // A unique integer ID.
  "annotations": // Any JSON object or null.
  "constraints": // A list of episode IDs, as defined above.
  "failureProbability": // A number in [0 1] giving the allowed probability of failure.
}
```

## Supported Predicates

### Agent Separation

```javascript
{
  "type": "agentSeparation",
  "annotations": // Any JSON object or null.
  "agents": // An array of vehicle names. At least two vehicles are required.
            // If more are specified the separation bounds apply to all pairs.
  "min": // A number giving the allowed minimum separation in meters, or null.
  "max": // A number giving the allowed maximum separation in meters, or null.
}
```

### Avoid Obstacles

```javascript
{
  "type": "avoidObstacles",
  "annotations": // Any JSON object or null.
  "agents": // An array of vehicle names. If multiple vehicles are supplied,
            // all must use the provided environment.
  "environment": // The name of an environment.
}
```

### Dynamics

```javascript
{
  "type": "dynamics",
  "annotations": // Any JSON object or null.
  "agents": // An array of vehicle names. We would typically expect the array to contain
            // a single element. If multiple are defined, they must all have the
            // specified dynamics mode and must follow it.
  "dynamicsMode": // A string that is "default" or the name of a dynamics mode
                  // in the vehicle.

  // OPTIONAL FIELDS
  "initialState": // An N element array, where N is the dimensionality of the dynamics.
                  // Position elements are in longitude, latitude, depth. Position elements
                  // are in m/s. No initial state means the solver can choose, or is
                  // specified by another constraint.
  "initialCovariance": // A NxN matrix, where N is the dimensionality of the dynamics.
                       // Position elements are in m^s, and velocity elements are in
                       // m^2/s^2.
  "disturbance": // [Awaiting specification of symbolic expressions.]
}
```

### Explore

```javascript
{
  "type": "explore",
  "annotations": // Any JSON object or null.
  "agents": // An array of vehicle names.
}
```

### Go To

A "goTo" predicate that holds over the duration of an episode may be
interpreted as a "remainIn".

```javascript
{
  "type": "goTo",
  "annotations": // Any JSON object or null.
  "agents": // An array of vehicle names. All vehicles in the array must
            // satisfy the goTo predicate.
  "boundaries": // A GeoJSON feature, either a Point or a Polygon. A polygon
                // indicates a region that the vehicle can go anywhere within.
}
```
