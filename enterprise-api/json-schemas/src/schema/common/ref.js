module.exports = ({ id }) => ({
  title: "Reference",
  description: "Represents a namespaced reference to an object.",

  type: "object",

  properties: {
    namespace: {
      description: "The namespace containing the object being reference.\n\"stateSpace\" refers to an object in the relevant state space, such as an event, variable, or state variable.",
      enum: [
        "stateSpace"
      ],
      default: "stateSpace"
    },
    ref: id,
  },
  required: ["ref"]
})
