module.exports = ({ stateConstraint, transitionConstraint }) => ({
  title: "Episode constraint array",

  type: "array",

  items: {
    oneOf: [
      stateConstraint,
      transitionConstraint
    ]
  }
})
