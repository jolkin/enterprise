## Vehicle Representation

```
{
  // ALL FIELDS REQUIRED

  // Vehicle name or ID.
  "name": "rc-glider",
  // Vehicle state variables. Used to validate size of subsequent
  // dynamics arrays and check which positions in the array should
  // be used for collision checking, etc.
  "stateVariables": ["x1", "x2", ... , "xn"],
  // Default dynamics model (dynamics object expanded below).
  "defaultDynamics": "glider-dynamics-thruster-slow",
  // List of different dynamics modes for the vehicle. Each dynamics
  // mode is represented by a dynamics object as specified below.
  "dynamicModes": [{"name": "glider-dynamics-yo-mode", ...},
                   {"name": "glider-dynamics-thruster-fast", ...},
                   {"name": "glider-dynamics-thruster-slow", ...}],
  // Initial state encoded in CCQSP
  "scriptCompiler": "slocum-glider"
}
```

## Dynamics Representation

For now, we only support linear dynamics. However, more schemas could be
created for other general dynamic models (i.e. quadrotors, Dubins car).
Future versions of this schema will allow functional representations to
capture arbitrary, nonlinear dynamics. We will investigate ways to
represent symbolic math in JSON.

State variables are specified in the vehicle representation and must not
change in the dynamics representation. Dynamics follow the canonical unit
system specified below:

- Distance: meters [m]
- Velocity/speed: meters/second [m/s]
- Acceleration:  meters/second^2 [m/s^2]
- Angles: radians [rad]
- Angular velocity : radians/second [rad/s]
- Angular acceleration: radians/second^2 [rad/s^2]

### Linear Dynamics Representation

The dynamics are assumed to be continuous, linear, and time-invariant.

$`\mathbf{ \dot{x} = Ax + Bu }`$

$`\mathbf{ y = Cx + Du }`$

- The state variables $`\mathbf{x}`$ form a column vector of length $`n`$.
- The control variables $`\mathbf{u}`$ form a column vector of length $`r`$.
- The observables, or output variables $`\mathbf{y}`$ form a column
  vector of length $`m`$.
- $`\mathbf{A}`$ is an $`n \times n`$ square matrix of constant
  coefficients $`a_{ij}`$.
- $`\mathbf{B}`$ is an $`n \times r`$ matrix of coefficients $`b_{ij}`$
  that weight the inputs.
- $`\mathbf{C}`$ is an $`m \times n`$ matrix of coefficients $`c_{ij}`$
  that weight the state variables.
- $`\mathbf{D}`$ is an $`m \times r`$ matrix of coefficients $`d_{ij}`$
  that weight the inputs. For many physical systems, $`\mathbf{D}`$ is
  the null matrix, so the output equation reduces to a simple weighted
  combination of the state variables.

When specifying bounds on $`\mathbf{x}`$ or $`\mathbf{u}`$, adhere to
the variable ordering detailed in the `stateVariables` and
`controlVariables`. Note that axis/directional conventions should be
specified by the environment file.

When the dynamics are stochastic, we add zero-mean Guassian noise to the
model. The state transition noise $`\mathbf{w}`$ has covariance
$`\mathbf{Q}`$ ($`n \times n`$), and the observation noise
$`\mathbf{v}`$ has covariance $`\mathbf{R}`$ ($`m \times m`$). These
covariances are specified *per unit time.*

Uncertainty in traversal durations is modeled as zero-mean Gaussian
noise on top of the nominal duration supplied by a path planner. Given
a path, an activity planner will compute the standard deviation of that
noise as a function of the path's total distance. Currently, that
function is a linear scaling, so the model must specify the scaling
factor.

```
{
  // ALL FIELDS REQUIRED, EXCEPT STOCHASTIC PARAMETERS
  // WHEN MODEL IS DETERMINISTIC

  // Name or unique ID.
  "name": "glider-dynamics-yo-mode",
  // Describe the dynamics model.
  "description": "Glider dynamics in yo mode.",
  // Mathematical classification of the dynamics model.
  "dynamicsType": "linear",
  // Control vector.
  "controlVariables": ["u1", "u2", ... , "ur"],
  // Units of the state vector.
  "stateUnits": ["x1_units", "x2_units", ... , "xn_units"],
  // Units of the control vector.
  "controlUnits": ["u1_units", "u2_units", ... , "ur_units"],
  // LTI system description. A and B are required fields while C and
  // D are optional. If C and D are not provided, it is assumed that
  // y = x.
  "ltiSystem": {
    "A": <nxn array>,
    "B": <nxr array>,
    "C": <mxn array>,
    "D": <mxr array>
  },
  // State bounds implied by the dynamics (not the environment).
  "stateBounds": {
    "stateUpperBounds": [x1_ub, x2_ub, ..., xn_ub],
    "stateLowerBounds": [x1_lb, x2_lb, ..., xn_lb]
  },
  // Control bounds.
  "controlBounds": {
    "controlUpperBounds": [u1_ub, u2_ub, ... , ur_ub],
    "controlLowerBounds": [u1_lb, u2_lb, ... , ur_lb],
    // Optional magnitude bounds.
    "controlMagUpperBound": 5.5,
    "controlMagLowerBound": 2
  },

  // Whether the model is deterministic or stochastic.
  "stochastic": <boolean>,
  // A covariance Q matrix should be specified if and only if
  // stochastic is true. When Q is specified, so should R if
  // there are output variables y.
  "wCovariance": {
    "qMatrix": <nxn array>,
    "rMatrix": <mxm array>
  },

  // Whether traversal durations should be considered uncertain.
  "stochasticDurations": <boolean>,
  // If stochasticDurations is true, then the following duration
  // uncertainty parameter(s) must be specified.
  "durationSigmaScaleFactor": <positive real number, in units of sec/meter>
}
```
