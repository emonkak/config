function! google_translate#translate(source_language, target_language, text) abort
  let url = 'https://translate.googleapis.com/translate_a/single'
  let query = {
  \   'client': 'gtx',
  \   'dt': 't',
  \   'q': a:text,
  \   'sl': a:source_language,
  \   'tl': a:target_language,
  \ }
  let response = webapi#http#get(url, query)

  if response.status != 200
    echoerr printf("%d %s: %s", response.status, response.message, url)
    return ''
  endif

  let body = webapi#json#decode(response.content)

  return type(body[0]) == v:t_list
  \ ? join(map(body[0], 'v:val[0]'), '')
  \ : ''
endfunction
