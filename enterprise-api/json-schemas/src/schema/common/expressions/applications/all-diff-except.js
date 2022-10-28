const def = require("./defs.js")

module.exports = ({ expression }) => ({
  ...def("allDiffExcept", {
    except: expression,
    values: {
      type: "array",
      items: expression
    }
  }),

  required: ["values", "except"]
})
