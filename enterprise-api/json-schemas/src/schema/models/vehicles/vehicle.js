module.exports = ({ annotations, id, vehicles_linearDynamics }) => ({
  title: "Vehicle",
  description: "Describes a vehicle agent.",

  type: "object",

  properties: {
    $id: id,
    $type: {
      const: "vehicle"
    },
    $annotations: annotations,

    stateVariables: {
      // length N array
      type: "array",
      items: {
        type: ["string", "null"]
      }
    },
    stateUnits: {
      // length N array
      type: "array",
      items: {
        type: ["string", "null"]
      }
    },
    defaultDynamics: {
      type: id
    },
    dynamicsModes: {
      type: "array",
      items: {
        anyOf: [vehicles_linearDynamics]
      }
    },
    scriptCompiler: {
      enum: ["glider-compiler", "human-compiler"]
    }
  },
  required: ["$id", "stateVariables", "defaultDynamics", "dynamicModes"]
})
