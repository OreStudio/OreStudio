"""A prototype of one answer from two retrievals: ORE's operations and compass's documents.

Run from the repository root, with the gateway, a compass service and the model server up:
  python3 <this file> <compass base> <compass environment> <question>...

For each question the script takes the operations the assistant of ORE found, from the
passages event of the gateway, and the sections compass's agent picked, numbers both in
one list, and asks the model server for an answer that cites them. It is a throwaway:
it shows that the join works and what it needs, and is not the design.
"""
import http.cookiejar
import json
import re
import sys
import time
import urllib.error
import urllib.parse
import urllib.request

sys.path.insert(0, 'projects/ores.compass/src')
import compass_open_as as oa

GATEWAY = 'http://localhost:20401'
MODEL = 'http://127.0.0.1:8081'
ROOT = '/api/assistant/conversations'
# What a view of compass would admit for a person who uses ORE and does not develop it.
READER_TYPES = {'knowledge', 'manual', 'recipe', 'user_journey', 'feature'}
SECTION_BYTES = 2000

RULES = """You answer questions about ORE Studio for a person who uses it.
Answer only from the numbered passages. A passage is a section of a document or an
operation the person may call. Cite each claim with the number of its passage, as [n].
Explain from documents and name operations for what the person can do. If the passages
do not answer the question, say so in one sentence and cite nothing."""


class Person:
    """A person signed in to the gateway on a session cookie."""

    def __init__(self, principal):
        self.opener = urllib.request.build_opener(
            urllib.request.HTTPCookieProcessor(http.cookiejar.CookieJar()))
        status, body = self.call('POST', '/api/session',
                                 {'username': principal, 'password': oa.PASSWORD})
        assert status == 200, (principal, status)
        parties = [p['id'] for p in json.loads(body).get('availableParties', [])]
        if parties:
            status, _ = self.call('POST', '/api/session/party', {'partyId': parties[0]})
            assert status == 200, status

    def request(self, method, path, body=None):
        return urllib.request.Request(
            GATEWAY + path, method=method,
            data=None if body is None else json.dumps(body).encode(),
            headers={'content-type': 'application/json', 'x-ores-request': '1',
                     'origin': GATEWAY})

    def call(self, method, path, body=None):
        try:
            reply = self.opener.open(self.request(method, path, body))
            return reply.status, reply.read().decode()
        except urllib.error.HTTPError as refused:
            return refused.code, refused.read().decode()


def get_json(url):
    with urllib.request.urlopen(url, timeout=30) as reply:
        return json.loads(reply.read().decode())


def operations_for(person, question):
    """The operations the assistant found: the passages event of a question, then leave."""
    status, body = person.call('POST', ROOT)
    assert status == 201, (status, body)
    conversation = json.loads(body)['id']
    found = {'queries': [], 'passages': []}
    try:
        reply = person.opener.open(
            person.request('POST', f'{ROOT}/{conversation}/answer', {'question': question}))
        name = None
        for raw in reply:
            line = raw.decode().rstrip('\n')
            if line.startswith('event: '):
                name = line[7:]
            elif line.startswith('data: ') and name == 'passages':
                found = json.loads(line[6:])
                break
        reply.close()
    finally:
        # The gateway learns that the client left when it next writes to the stream,
        # and settles the exchange then; the delete waits for that.
        time.sleep(1)
        person.call('DELETE', f'{ROOT}/{conversation}')
    return found


def section_of(body, heading_path):
    """The text under the last heading of the path, or the page's opening text.

    The heading is found by its words, so two headings that share them can give the
    wrong one. compass finds a section by its anchor, which is one reason the pick
    of passages is compass's and not this script's.
    """
    lines = body.split('\n')
    if not heading_path:
        kept = []
        for line in lines:
            if line.startswith('*'):
                break
            if not re.match(r'^(:|#\+)', line):
                kept.append(line)
        return '\n'.join(kept).strip()
    wanted = heading_path[-1].strip()
    for at, line in enumerate(lines):
        match = re.match(r'^(\*+) +(.*)$', line)
        if match and wanted in match.group(2):
            depth, kept = len(match.group(1)), []
            for later in lines[at + 1:]:
                again = re.match(r'^(\*+) ', later)
                if again and len(again.group(1)) <= depth:
                    break
                kept.append(later)
            return '\n'.join(kept).strip()
    return ''


def documents_for(base, environment, question):
    """The sections compass's own agent picks: its passages event, then leave.

    compass offers its passages only as the first event of an answer, and without their
    text, so the script leaves the stream there and reads each section from its page.
    """
    started = time.time()
    url = f'{base}/v1/{environment}/agent?' + urllib.parse.urlencode({'q': question})
    reply = urllib.request.urlopen(url, timeout=120)
    name, found = None, {'queries': [], 'passages': []}
    for raw in reply:
        line = raw.decode().rstrip('\n')
        if line.startswith('event: '):
            name = line[7:]
        elif line.startswith('data: ') and name == 'passages':
            found = json.loads(line[6:])
            break
    reply.close()
    sections, refused = [], []
    for hit in found['passages']:
        if hit['type'] not in READER_TYPES:
            refused.append(hit['path'])
            continue
        body = get_json(f"{base}/v1/{environment}/documents/{hit['org_id']}")['body']
        text = section_of(body, hit['heading_path'])
        if text:
            sections.append({'title': hit['title'], 'heading': ' > '.join(hit['heading_path']),
                             'path': hit['path'], 'type': hit['type'],
                             'text': text[:SECTION_BYTES]})
    if refused:
        print('  not for a reader:', refused)
    return ' | '.join(found['queries']), sections, round((time.time() - started) * 1000)


def ask_model(passages, question):
    numbered = []
    for number, passage in enumerate(passages, 1):
        if passage['kind'] == 'document':
            head = f"[{number}] document: {passage['title']}"
            if passage['heading']:
                head += f" > {passage['heading']}"
            numbered.append(f"{head} ({passage['path']})\n{passage['text']}")
        else:
            numbered.append(f"[{number}] operation: {passage['tool']}\n{passage['summary']}")
    body = {'model': 'qwen4-35b-a3b', 'temperature': 0.2, 'max_tokens': 2500,
            'messages': [{'role': 'system', 'content': RULES},
                         {'role': 'user',
                          'content': 'Passages:\n\n' + '\n\n'.join(numbered) +
                                     f'\n\nQuestion: {question}'}]}
    started = time.time()
    request = urllib.request.Request(MODEL + '/v1/chat/completions',
                                     data=json.dumps(body).encode(),
                                     headers={'content-type': 'application/json'})
    with urllib.request.urlopen(request, timeout=600) as reply:
        answer = json.loads(reply.read().decode())
    return (answer['choices'][0]['message']['content'].strip(), answer['usage'],
            round(time.time() - started, 1))


def main():
    base, environment, questions = sys.argv[1], sys.argv[2], sys.argv[3:]
    person = Person(f'tenant_admin@{oa.TENANT_HOSTNAME}')
    for question in questions:
        print(f'\n== {question}')
        found = operations_for(person, question)
        query, sections, search_ms = documents_for(base, environment, question)
        passages = [dict(s, kind='document') for s in sections]
        passages += [dict(p, kind='operation') for p in found['passages'][:6]]
        print('  operation queries', found['queries'])
        print('  document query', repr(query), f'({search_ms} ms with the page reads)')
        for number, passage in enumerate(passages, 1):
            if passage['kind'] == 'document':
                print(f"  [{number}] document  {passage['path']} > {passage['heading']}"
                      f" ({len(passage['text'])} bytes)")
            else:
                print(f"  [{number}] operation {passage['tool']}")
        answer, usage, seconds = ask_model(passages, question)
        cited = sorted({int(n) for group in re.findall(r'\[([0-9, ]+)\]', answer)
                        for n in group.split(',') if n.strip()})
        print('  answer:', answer)
        print('  cited', [(n, passages[n - 1]['kind']) for n in cited if 0 < n <= len(passages)])
        print('  prompt tokens', usage['prompt_tokens'], 'generated', usage['completion_tokens'],
              'seconds', seconds)


if __name__ == '__main__':
    main()
