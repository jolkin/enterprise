const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("agentSeparation", {
    agent1Position: {
      description: "First agent.",
      type: "array",
      items: expression
    },
    agent2Position: {
      description: "Second agent.",
      type: "array",
      items: expression
    },
    minSeparation: {
      type: "number",
      minimum: 0
    },
    maxSeparation: {
      type: "number"
    }
  }),
  required: ["agent1Position", "agent2Position"],
  anyOf: [
    { required: ["minSeparation"] },
    { required: ["maxSeparation"] }
  ]
})
