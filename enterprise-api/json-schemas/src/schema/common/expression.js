module.exports = ({ expressions_application, stateSpaceRef }) => ({
  title: "Expression",
  description: "Represents an expression.",

  oneOf: [
    {
      type: "boolean"
    },
    {
      type: "number"
    },
    {
      type: "string"
    },
    expressions_application,
    stateSpaceRef
  ]
})
