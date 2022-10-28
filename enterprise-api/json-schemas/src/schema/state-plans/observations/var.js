module.exports = ({ id }) => ({
  title: "Variable observation",
  description: "Describes the observation of a variable var's value at an event.",

  type: "object",

  properties: {
    $type: {
      const: "variableObservation"
    },

    event: id,
    var: id
  },
  required: ["event", "var"]
})
