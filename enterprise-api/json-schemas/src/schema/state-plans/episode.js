module.exports = ({ annotations, constraint, id, episodeConstraintArray, stateSpaceRef }) => ({
  title: "Episode",
  description: "An episode relates two events as well as constraints that must hold between the events.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "episode"
    },
    $annotations: annotations,

    startEvent: id,
    endEvent: id,
    // A constraint that includes the start and end events in its scope. This
    // constraint is applied in addition to the implicit constraint is that
    // endEvent does not occur before startEvent.
    temporalConstraint: constraint,
    startConstraints: episodeConstraintArray,
    endConstraints: episodeConstraintArray,
    overAllConstraints: episodeConstraintArray,
    onceConstraints: episodeConstraintArray,
    activityName: {
      "type": "string"
    },
    activityArgs: {
      description: "A list of named arguments for the activity. Each entry identifies the parameter name from the activity's declaration and the bound value (which may be a primitive literal such as a string, a number, a boolean, or a reference to a state variable).",
      type: "array",
      items: {
        type: "object",
        properties: {
          name: { type: "string" },
          value: {
            oneOf: [
              { type: "boolean" },
              { type: "number" },
              { type: "string" },
              stateSpaceRef
            ]
          }
        },
        required: ["name", "value"]
      }
    },
    conditional: {
      description: "If true, this episode is conditional. Its activation can be controlled using the episodeActiveP expression.",
      type: "boolean",
      default: false
    }
  },
  required: ["startEvent", "endEvent"]
})
