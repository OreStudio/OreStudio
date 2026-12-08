"""Ask the model server one question and print its timings and the GPU memory in use."""
import json, subprocess, sys, time, urllib.request
port, fill = int(sys.argv[1]), int(sys.argv[2]) if len(sys.argv) > 2 else 0
filler = ('The currency list holds the codes a trade may settle in. ' * (fill // 12)) if fill else ''
body = {'messages': [{'role': 'system', 'content': 'Answer in two sentences.'},
                     {'role': 'user', 'content': filler + 'How does a hash table resolve a collision?'}],
        'stream': False, 'max_tokens': 1024, 'temperature': 0.1, 'seed': 42}
t = time.time()
r = urllib.request.urlopen(urllib.request.Request(f'http://127.0.0.1:{port}/v1/chat/completions',
    data=json.dumps(body).encode(), headers={'content-type': 'application/json'}), timeout=3600)
d = json.loads(r.read()); m = d['choices'][0]['message']; tm = d.get('timings', {})
gpu = subprocess.run(['nvidia-smi', '--query-gpu=memory.used', '--format=csv,noheader'], capture_output=True, text=True).stdout.strip()
print(json.dumps({'seconds': round(time.time() - t, 1), 'prompt_tokens': d['usage']['prompt_tokens'],
    'generated': d['usage']['completion_tokens'], 'prompt_tok_s': round(tm.get('prompt_per_second', 0), 1),
    'gen_tok_s': round(tm.get('predicted_per_second', 0), 1), 'finish': d['choices'][0]['finish_reason'],
    'reasoning_chars': len(m.get('reasoning_content') or ''), 'gpu': gpu, 'answer': (m.get('content') or '')[:300]}))
