const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("le", {
    numbers: {
      type: "array",
      items: expression
    }
  }),
  required: ["numbers"]
})
