module.exports = ({ annotations, id }) => ({
  title: "Linear Dynamics Mode",
  description: "Describes a system with dynamics described by LTI system.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "dynamics"
    },
    $annotations: annotations,

    dynamicsType: {
      description: "Type of dynamics system (i.e. linear, nonlinear, etc.).",
      type: {
        const: "linear"
      }
    },
    controlVariables: {
      // length R array
      type: "array",
      items: {
        type: ["string", "null"]
      }
    },
    controlUnits: {
      // length R array
      type: "array",
      items: {
        type: ["string", "null"]
      }
    },
    observables: {
      // length M array
      type: "array",
      items: {
        type: ["string", "null"]
      }
    },
    observableUnits: {
      // length M array
      type: "array",
      items: {
        type: ["string", "null"]
      }
    },
    ltiSystem: {
      type: "object",
      description: "Linear time-invariant system matrices.",
      required: ["A", "B"],
      properties: {
        A: {
          // size N x N array
          type: "array",
          items: {
            type: "array",
            items: "number"
          }
        },
        B: {
          // size N x R array
          type: "array",
          items: {
            type: "array",
            items: "number"
          }
        },
        C: {
          // size M x N array
          type: "array",
          items: {
            type: "array",
            items: "number"
          }
        },
        D: {
          // size M x R array
          type: "array",
          items: {
            type: "array",
            items: "number"
          }
        },
      }
    },
    state_bounds: {
      description: "State vector bounds",
      type: "object",
      required: ["stateLowerBounds", "stateUpperBounds"],
      properties: {
        stateLowerBounds: {
          type: "array",
          items: { type: ["number", "null"] }
        },
        stateUpperBounds: {
          type: "array",
          items: { type: ["number", "null"] }
        }
      }
    },
    control_bounds: {
      description: "Control vector bounds.",
      type: "object",
      required: ["controlUpperBounds", "controlLowerBounds"],
      properties: {
        controlUpperBounds: {
          type: "array",
          items: { type: ["number", "null"] }
        },
        controlLowerBounds: {
          type: "array",
          items: { type: ["number", "null"] }
        },
        controlMagUpperBound: { type: "number" },
        controlMagLowerBound: { type: "number" }
      }
    },
    stochastic: {
      type: "boolean"
    },
    w_covariance: {
      type: "object",
      description: "covariance of state and observables per unit time",
      required: ["qMatrix"],
      properties: {
        qMatrix: {
          type: "array",
          items: { type: ["array", "null"] }
        },
        rMatrix: {
          type: "array",
          items: { type: ["array", "null"] }
        }
      }
    },
    stochasticDurations: {
      type: "boolean"
    },
    durationSigmaScaleFactor: {
      description: "Positive real number, units of sec/meter.",
      type: "number",
      minimum: 0
    }
  },
  required: ["$id", "dynamicsType", "controlVariables", "stateUnits", "controlUnits", "stateBounds", "controlBounds", "stochastic", "stochasticDurations"],
  allOf: [
    {
      if: {
        properties: {
          stochastic: { enum: [true] }
        }
      },
      then: {
        required: ["wCovariance"]
      }
    },
    {
      if: {
        properties: {
          stochasticDurations: { enum: [true] }
        }
      },
      then: {
        required: ["durationSigmaScaleFactor"]
      }
    }
  ]
})
