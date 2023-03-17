const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("and", {
    values: {
      type: "array",
      items: expression
    }
  }),
  required: ["values"]
})
