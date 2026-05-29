module.exports = ({ ref }) => ({
  title: "State Space Reference",
  description: "Represents a reference that must refer to an object in a state space.",

  allOf: [
    ref,
    {
      namespace: {
        const: "stateSpace"
      }
    }
  ]
})
