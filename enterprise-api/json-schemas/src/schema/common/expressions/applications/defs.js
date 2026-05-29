module.exports = function (name, properties) {
  return {
    title: `${name} Application`,
    description: `Describes a ${name} application expression.`,
    type: "object",

    properties: {
      $type: {
        const: `${name}Application`
      },
      ...properties
    }
  }
}
