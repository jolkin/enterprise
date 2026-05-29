const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("or", {
    values: {
      type: "array",
      items: expression
    }
  }),
  required: ["values"]
})
