module.exports = ({ annotations, event, id, stateVariable, variable }) => ({
  title: "State Space",
  description: "A state space describes a set of possible values to a set of variables.",

  type: "object",

  properties: {
    $id: id,
    $annotations: annotations,

    events: {
      type: "array",
      items: event
    },
    stateVariables: {
      type: "array",
      items: stateVariable
    },
    variables: {
      type: "array",
      items: variable
    }
  }
})
