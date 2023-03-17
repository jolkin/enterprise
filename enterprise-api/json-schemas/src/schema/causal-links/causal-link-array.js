module.exports = ({ causalLink }) => ({
  title: "Causal link array",

  type: "array",

  items: {
    oneOf: [
      causalLink
    ]
  }
})
