const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("ge", {
    numbers: {
      type: "array",
      items: expression
    }
  }),
  required: ["numbers"]
})
