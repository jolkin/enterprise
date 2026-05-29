const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("<->", {
    left: expression,
    right: expression
  }),
  required: ["left", "right"]
})
