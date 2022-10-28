module.exports = ({ id }) => ({
  title: "Event observation",
  description: "Describes the observation of an event's execution time (observedEvent) at an event.",

  type: "object",

  properties: {
    $type: {
      const: "eventObservation"
    },

    event: id,
    observedEvent: id
  },
  required: ["event", "observedEvent"]
})
