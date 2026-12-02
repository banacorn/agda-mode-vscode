// The oldest Agda this extension supports; for an ALS, the Agda it embeds
let minimumAgdaVersion = "2.7.0"

let isSupportedAgdaVersion = version => Util.Version.gte(version, minimumAgdaVersion)
