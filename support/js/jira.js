
const https = require('https')
const { Buffer } = require('buffer')

const jira_config = (username, token, hostname) => {
  const cfg = new Object()
  cfg.hostname = hostname
  cfg.username = username
  cfg.token = token
  return cfg
}

const jira_hostname = (config) => config.hostname

const jira_get_project = (config, projectIdOrKey, onSuccess, onFailure) =>
  idris__jira_request(
      config
    , `/rest/api/3/project/${projectIdOrKey}`
    , 'GET'
    , {}
    , r => onSuccess(r)()
    , e => onFailure(e)()
  )

const jira_list_issue_refs = (config, jql, onSuccess, onFailure) =>
  idris__jira_request(
      config
    , '/rest/api/3/search/jql'
    , 'POST'
    , { jql
      , fields: ['id','key', 'summary']
      }
    , r => onSuccess(JSON.stringify(JSON.parse(r)["issues"]))()
    , e => onFailure(e)()
  )

const jira_get_issue = (config, issueIdOrKey, onSuccess, onFailure) =>
  idris__jira_request(
      config
    , `/rest/api/3/issue/${issueIdOrKey}`
    , 'GET'
    , {}
    , r => onSuccess(r)()
    , e => onFailure(e)()
  )

const jira_get_me = (config, onSuccess, onFailure) =>
  idris__jira_request(
      config
    , '/rest/api/3/myself'
    , 'GET'
    , {}
    , r => onSuccess(r)()
    , e => onFailure(e)()
  )

//const jira_create_issue = (config, onSuccess, onFailure) =>
//  idris__jira_request(
//      config
//    , '/rest/api/3/issue'
//    , 'POST'
//    , { /* todo: body */ }
//    , r => onSuccess(JSON.stringify(JSON.parse(r)["issues"]))()
//    , e => onFailure(e)()
//  )

const idris__jira_request = (config, path, method, bodyObj, onSuccess, onFailure) => {
  const bodyData = JSON.stringify(bodyObj)

  const {
    hostname,
    username,
    token
  } = config

  const auth = `${username}:${token}`

  const headers = {
    'Accept': 'application/json',
  }

  if (method == 'POST') {
    headers['Content-Length'] = Buffer.byteLength(bodyData)
    headers['Content-Type'] = 'application/json'
  }

  const options = {
    hostname,
    path,
    method,
    headers,
    auth,
    agent: false,
  }

  const req = https.request(options, (res) => {
    res.setEncoding('utf8')

    var respContent = ''
    res.on('data', (chunk) => {
      respContent += chunk.toString()
    })
    res.on('end', () => {
      if (res.statusCode == 404) {
        onFailure(JSON.parse(respContent)['errorMessages'][0])
      } else {
        onSuccess(respContent)
      }
    })
  })

  req.on('error', (e) => {
    onFailure(JSON.stringify(e))
  })

  if (method == 'POST') {
    req.write(bodyData)
  }
  req.end()
}
