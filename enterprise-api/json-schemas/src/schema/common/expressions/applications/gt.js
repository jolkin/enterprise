const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("gt", {
    numbers: {
      type: "array",
      items: expression
    }
  }),
  required: ["numbers"]
})
