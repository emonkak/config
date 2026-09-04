function! google_translate#translate(source_language, target_language, text) abort
  let url = 'https://translate.googleapis.com/translate_a/single'
  let params = {
  \   'client': 'gtx',
  \   'dt': 't',
  \   'q': a:text,
  \   'sl': a:source_language,
  \   'tl': a:target_language,
  \ }
  if executable('node')
    " Use Node.js to avoid Google TLS/HTTP2 fingerprint blocking with curl.
    let response = json_decode(system([
    \   'node',
    \   '-e',
    \   'const response = await fetch(process.argv[1]); console.log(JSON.stringify({ status: response.status, message: response.statusText, content: await response.text() }))',
    \   url . '?' . webapi#http#encodeURI(params),
    \ ]))
  else
    let response = webapi#http#get(url, params)
  endif

  if response.status != 200
    echoerr printf("%d %s: %s", response.status, response.message, url)
    return ''
  endif

  let content = json_decode(response.content)

  return type(content[0]) == v:t_list
  \ ? join(map(content[0], 'v:val[0]'), '')
  \ : ''
endfunction
