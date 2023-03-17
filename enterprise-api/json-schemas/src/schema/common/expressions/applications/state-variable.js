const def = require("./defs.js")

module.exports = ({ id }) => ({
  ...def("stateVar", {
    stateVar: id,
    currentTime: {
      description: "If true, the state variable is evaluated at the \"current\" time, this is used by state and transition constraints.",
      type: "boolean"
    }
  }),
  required: ["stateVar", "currentTime"]
})
