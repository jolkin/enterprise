const def = require("./defs.js")

module.exports = ({ environments_environment, expression }) => ({
  ...def("obstacleAvoidance", {
    agentPosition: {
      type: "array",
      items: expression
    },
    map: environments_environment
  }),
  required: ["map"]
})
