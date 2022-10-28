const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("allDiff", {
    values: {
      type: "array",
      items: expression
    }
  }),

  required: ["values"]
})
