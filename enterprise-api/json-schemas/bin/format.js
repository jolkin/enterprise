#!/usr/bin/env node
"use strict"

const path = require("path")

const baseURL = "https://autonomyforeveryone.org/schemas/json/v0.4.0/"
const version = "0.4-0"
const command = path.basename(process.argv[1])
const usage = `${command} <input>
Provided the path to a schema module (e.g. src/schema/annotations.js), ${command}
will write the formatted JSON schema to stdout.
`
const _ = require("lodash")

function fail(message) {
  process.stderr.write(message)
  process.exit(1)
}

const allSchemas = require("../src/schema.js")

function pathToName(p) {
  return p.split("/").slice(1).map(_.camelCase).join("_")
}

function getSchema(name) {
  let out = allSchemas[name]
  if (out === undefined) {
    fail(`Requested non-existant schema ${name}.`)
  }

  return out
}


function getFuncArgs(f) {
  var args = f.toString().match(/(function)?\s*\({([^)]*)}\)/)[2]
  return args.split(",").map(s => s.trim())
}

function determineDirectReqs(f) {
  if (!(f instanceof Function)) {
    return []
  }
  return getFuncArgs(f)
}

function resolveAllReqs(current, reqsSoFar) {
  let directReqs = determineDirectReqs(current)
  directReqs.forEach(r => {
    if (!reqsSoFar.includes(r)) {
      reqsSoFar.push(r)
      resolveAllReqs(allSchemas[r], reqsSoFar)
    }
  })

  return reqsSoFar
}

function reqToRef(r, topName) {
  if (r === topName) {
    return { $ref: "#" }
  } else {
    return { $ref: `#/definitions/${r.split("_").join("/")}` }
  }
}

function assembleContext(reqs, topName) {
  var out = {}
  reqs.forEach((req) => {
    if (allSchemas[req] === undefined) {
      fail(`Requested non-existant schema ${req}.`)
    }
    out[req] = reqToRef(req, topName)
  })
  return out
}

function compileSubSchema(sFun, context) {
  if (sFun instanceof Function) {
    return sFun(context)
  } else {
    return sFun
  }
}

function setObjectPath(obj, pathList, value) {
  pathList.slice(0,-1).forEach(p => {
    let thisObj = obj[p]
    if (thisObj === undefined) {
      thisObj = {}
      obj[p] = thisObj
    }
    obj = thisObj
  })
  obj[pathList[pathList.length-1]] = value
}

function compileSchema(schemaPath) {
  let name = pathToName(schemaPath)
  let sFun = getSchema(name)
  let allReqs = resolveAllReqs(sFun, [])

  let context = assembleContext(allReqs, _.camelCase(name))
  let schema

  if (sFun instanceof Function) {
    schema = sFun(context)
  } else {
    schema = sFun
  }

  if (allReqs.length > 0) {
    let defs = {}
    allReqs.forEach(r => {
      if (r !== _.camelCase(name)) {
        setObjectPath(defs, r.split("_"), compileSubSchema(allSchemas[r], context))
      }
    })
    schema.definitions = defs
  }

  schema = {
    $schema: "http://json-schema.org/draft-07/schema#",
    $id: `${baseURL}${schemaPath}.json`,
    ...schema
  }

  if (schema.type === "object") {
    if (schema.properties === undefined) {
      schema.properties = {}
    }
    schema.properties.$version = { const: version }
  }
  return schema
}

if (require.main === module) {
  if (!process.argv[2]) {
    fail(usage)
  }

  const input = process.argv[2]
  let schema = compileSchema(input)
  process.stdout.write(JSON.stringify(schema, null, 2) + "\n")
}
