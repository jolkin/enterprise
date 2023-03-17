const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("lt", {
    numbers: {
      type: "array",
      items: expression
    }
  }),
  required: ["numbers"]
})
