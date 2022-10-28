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
      type: "array",
      items: {
        oneOf: [
          { type: "boolean" },
          { type: "number" },
          { type: "string" },
          stateSpaceRef
        ]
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
