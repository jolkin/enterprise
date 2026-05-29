const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("cumulative", {
    starts: {
      type: "array",
      items: expression
    },
    durations: {
      type: "array",
      items: expression
    },
    resources: {
      type: "array",
      items: expression
    },
    capacity: expression
  }),
  required: ["starts", "durations", "resources", "capacity"]
})
