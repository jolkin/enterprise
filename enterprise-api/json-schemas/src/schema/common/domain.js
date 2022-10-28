module.exports = ({ domains_boolean, domains_enumerated, domains_integer, domains_real }) => ({
  title: "Domain",
  description: "Describes a domain.",

  type: "object",

  oneOf: [
    domains_boolean,
    domains_enumerated,
    domains_integer,
    domains_real
  ]
})
