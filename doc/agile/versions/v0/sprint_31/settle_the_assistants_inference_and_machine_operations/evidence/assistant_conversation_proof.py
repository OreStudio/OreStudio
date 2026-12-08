"""Proves the assistant's conversations on a running gateway.

Run from the repository root, with the gateway and the model server up:
  python3 <this file> <owner principal> <other principal of the same tenant>

The owner opens a conversation, asks a question and a follow-up without content
words, leaves a third answer before it ends, and reads the conversation back.
The other person is refused the conversation. The owner deletes it.
"""
import http.cookiejar
import json
import sys
import time
import urllib.error
import urllib.request

sys.path.insert(0, 'projects/ores.compass/src')
import compass_open_as as oa

BASE = 'http://localhost:20401'
ROOT = '/api/assistant/conversations'


class Person:
    def __init__(self, principal, party=0):
        self.jar = http.cookiejar.CookieJar()
        self.opener = urllib.request.build_opener(urllib.request.HTTPCookieProcessor(self.jar))
        status, body = self.call('POST', '/api/session',
                                 {'username': principal, 'password': oa.PASSWORD})
        assert status == 200, (principal, status)
        # An account with one party is signed in for it at once and is offered none.
        self.parties = [p['id'] for p in json.loads(body).get('availableParties', [])]
        if self.parties:
            status, _ = self.call('POST', '/api/session/party',
                                  {'partyId': self.parties[party]})
            assert status == 200, status

    def request(self, method, path, body=None):
        return urllib.request.Request(
            BASE + path, method=method,
            data=None if body is None else json.dumps(body).encode(),
            headers={'content-type': 'application/json', 'x-ores-request': '1', 'origin': BASE})

    def call(self, method, path, body=None):
        try:
            reply = self.opener.open(self.request(method, path, body))
            return reply.status, reply.read().decode()
        except urllib.error.HTTPError as refused:
            return refused.code, refused.read().decode()

    def ask(self, conversation, question, leave_after_tokens=None):
        started = time.time()
        reply = self.opener.open(
            self.request('POST', f'{ROOT}/{conversation}/answer', {'question': question}))
        name, answer, tokens = None, '', 0
        for raw in reply:
            line = raw.decode().rstrip('\n')
            if line.startswith('event: '):
                name = line[7:]
            elif line.startswith('data: '):
                data = json.loads(line[6:])
                if name == 'token':
                    answer += data['text']
                    tokens += 1
                    if leave_after_tokens is not None and tokens >= leave_after_tokens:
                        reply.close()
                        print('  left after', tokens, 'tokens:', repr(answer))
                        return answer
                elif name == 'passages':
                    print('  queries', data['queries'])
                    print('  passages', [(p['number'], p['tool']) for p in data['passages']])
                elif name == 'done':
                    print('  done', {k: data[k] for k in (
                        'cited', 'promptTokens', 'generatedTokens', 'historyBudget',
                        'historyTurns', 'historyBytes', 'droppedTurns')})
                elif name == 'failure':
                    print('  failure', data)
        print('  answer:', answer)
        print('  seconds', round(time.time() - started, 1))
        return answer


def shown(person, conversation):
    status, body = person.call('GET', f'{ROOT}/{conversation}')
    if status != 200:
        return status, None
    return status, json.loads(body)


owner, other = Person(sys.argv[1]), Person(sys.argv[2])

status, body = owner.call('POST', ROOT)
conversation = json.loads(body)['id']
print('create', status)

print('\n== How do I list the currencies?')
owner.ask(conversation, 'How do I list the currencies?')
print('\n== and why?')
owner.ask(conversation, 'and why?')
print('\n== How do I give a person a role? (the client leaves)')
partial = owner.ask(conversation, 'How do I give a person a role?', leave_after_tokens=3)

# The gateway learns that the client left when it next writes to the stream.
deadline = time.time() + 60
while time.time() < deadline:
    _, page = shown(owner, conversation)
    if page['turns'][-1]['status'] != 'streaming':
        break
    time.sleep(1)
print('\nconversation', {'title': page['title']})
for turn in page['turns']:
    print(' ', turn['ord'], turn['status'], turn['model'],
          'passages', len((turn['retrieval'] or {}).get('passages', [])),
          'answer', len(turn['answer']), 'thought', len(turn['thought']),
          'done' if turn['done'] else '-', 'failure' if turn['failure'] else '-')
last = page['turns'][-1]
print('stopped answer begins with what the client read:', last['answer'].startswith(partial))

status, body = owner.call('GET', ROOT)
print('\nowner lists it', status, conversation in [c['id'] for c in json.loads(body)['conversations']])

print('\nanother person of the tenant')
print('  show', shown(other, conversation)[0])
print('  ask', other.call('POST', f'{ROOT}/{conversation}/answer', {'question': 'How?'})[0])
print('  delete', other.call('DELETE', f'{ROOT}/{conversation}')[0])
status, body = other.call('GET', ROOT)
print('  lists it', conversation in [c['id'] for c in json.loads(body)['conversations']])

if len(owner.parties) > 1:
    # A session acts for one party, so the owner signs in again for the other.
    elsewhere = Person(sys.argv[1], party=1)
    print('\nthe owner, acting for another party')
    print('  show', shown(elsewhere, conversation)[0])
    print('  delete', elsewhere.call('DELETE', f'{ROOT}/{conversation}')[0])
    status, body = elsewhere.call('GET', ROOT)
    print('  lists it', conversation in [c['id'] for c in json.loads(body)['conversations']])

print('\nowner still reads it', shown(owner, conversation)[0])
print('owner deletes it', owner.call('DELETE', f'{ROOT}/{conversation}')[0])
print('owner reads it again', shown(owner, conversation)[0])
print('owner deletes it again', owner.call('DELETE', f'{ROOT}/{conversation}')[0])
print('conversation id for the database check:', conversation)
