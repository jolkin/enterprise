const glob = require("glob")
const path = require("path")

const _ = require("lodash")

const fileSet = new Set()

glob.sync("./schema/**/*.js", { cwd: __dirname }).forEach((file) => {
  let tryPath = file.slice(9,-3).split("/").slice(1).map((s) => _.camelCase(s)).join("_")
  if (fileSet.has(tryPath)) {
    process.stderr.write(`Duplicate schema name detected: ${tryPath}\n`)
    process.exit(1)
  } else {
    fileSet.add(tryPath)
  }
})

glob.sync("./schema/**/*.js", { cwd: __dirname }).forEach((file) => {
  let exportPath = file.slice(9,-3).split("/").slice(1).map((s) => _.camelCase(s)).join("_")
  exports[exportPath] = require(path.resolve(__dirname, file))
})
