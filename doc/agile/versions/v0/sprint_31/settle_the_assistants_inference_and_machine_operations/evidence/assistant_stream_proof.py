import json, sys, time, urllib.request, http.cookiejar
sys.path.insert(0, 'projects/ores.compass/src')
import compass_open_as as oa
B = 'http://localhost:20401'
jar = http.cookiejar.CookieJar()
op = urllib.request.build_opener(urllib.request.HTTPCookieProcessor(jar))
def req(method, path, body=None):
    return urllib.request.Request(B + path, method=method,
        data=None if body is None else json.dumps(body).encode(),
        headers={'content-type': 'application/json', 'x-ores-request': '1', 'origin': B})
def call(method, path, body=None):
    try:
        r = op.open(req(method, path, body)); return r.status, r.read().decode()
    except urllib.error.HTTPError as e:
        return e.code, e.read().decode()
s, b = call('POST', '/api/session', {'username': sys.argv[1], 'password': oa.PASSWORD}); d = json.loads(b)
print('sign in', s)
call('POST', '/api/session/party', {'partyId': d['availableParties'][0]['id']})
print('status', *call('GET', '/api/assistant'))
print('empty question', *call('POST', '/api/assistant/answer', {'question': ' '}))
for q in sys.argv[2:]:
    print('\n== ' + q)
    t = time.time(); r = op.open(req('POST', '/api/assistant/answer', {'question': q}))
    print('http', r.status, r.headers.get('Content-Type'), r.headers.get('Cache-Control'))
    name, answer, thoughts = None, '', 0
    for raw in r:
        line = raw.decode().rstrip('\n')
        if line.startswith('event: '): name = line[7:]
        elif line.startswith('data: '):
            data = json.loads(line[6:])
            if name == 'token': answer += data['text']
            elif name == 'thought': thoughts += len(data['text'])
            elif name == 'passages':
                print('queries', data['queries']); print('passages', [(p['number'], p['tool']) for p in data['passages']])
            else: print(name, data)
        elif line.startswith(':'): print('comment', line)
    print('thought chars', thoughts); print('answer:', answer); print('seconds', round(time.time() - t, 1))
