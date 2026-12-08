"""Hide one fact in a long prompt and ask the model server for it."""
import json, subprocess, sys, time, urllib.request
port, lines, depth = int(sys.argv[1]), int(sys.argv[2]), float(sys.argv[3])
rows = [f'Record {i}: desk {i * 7 % 9973} settles in currency code {chr(65 + i % 26)}{chr(65 + i * 3 % 26)}{chr(65 + i * 11 % 26)} on day {i % 28 + 1}.' for i in range(lines)]
rows.insert(int(lines * depth), 'Record special: the vault passphrase is heliotrope-4471.')
body = {'messages': [{'role': 'user', 'content': '\n'.join(rows) + '\n\nWhat is the vault passphrase? Answer with the passphrase only.'}],
        'stream': False, 'max_tokens': 2048, 'temperature': 0.1, 'seed': 42}
t = time.time()
r = urllib.request.urlopen(urllib.request.Request(f'http://127.0.0.1:{port}/v1/chat/completions',
    data=json.dumps(body).encode(), headers={'content-type': 'application/json'}), timeout=7200)
d = json.loads(r.read()); m = d['choices'][0]['message']; tm = d.get('timings', {})
gpu = subprocess.run(['nvidia-smi', '--query-gpu=memory.used', '--format=csv,noheader'], capture_output=True, text=True).stdout.strip()
answer = m.get('content') or ''
print(json.dumps({'seconds': round(time.time() - t, 1), 'prompt_tokens': d['usage']['prompt_tokens'],
    'generated': d['usage']['completion_tokens'], 'prompt_tok_s': round(tm.get('prompt_per_second', 0), 1),
    'gen_tok_s': round(tm.get('predicted_per_second', 0), 1), 'finish': d['choices'][0]['finish_reason'],
    'found': 'heliotrope-4471' in answer, 'gpu': gpu, 'answer': answer[:200]}))
