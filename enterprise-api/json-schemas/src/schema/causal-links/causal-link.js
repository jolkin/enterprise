module.exports = ({
  annotations, id, episodeConstraintArray
}) => ({
  title: "Causal Link",
  description: "A causal link represents a condition that must hold over a bounded period of time. The start of the link is the event where the condition is first established, typically by some primitive action. The end of the link is the event where the condition is consumed, again typically by some primitive action. Causal links are monitored at runtime by the executive to detect possible plan failures early.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "causalLink"
    },
    $annotations: annotations,

    startEvent: id,
    endEvent: id,
    // Note, this allows both state and transition constraints. We currently
    // only know how to monitor state constraints, but transition constraints
    // would theoretically be useful as well (imagine an event starts a process)
    overAllConstraints: episodeConstraintArray
    // TODO: We may need to make causal links conditional. But I'm not sure, so
    // let's hold that off for a future version.
  },
  required: ["startEvent", "endEvent", "overAllConstraints"]
})
