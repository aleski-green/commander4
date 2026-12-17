#!/usr/bin/env python3
import sys, os, json
from pathlib import Path
args=sys.argv[1:]
root=Path(os.environ['SIMPLE_TEST_DIR']); root.mkdir(exist_ok=True)
mode=os.environ.get('SIMPLE_MODE','normal')
if mode=='large-transport':
    print('progress ' * 40000, flush=True)
    print('diagnostic ' * 40000, file=sys.stderr, flush=True)
prompt=sys.stdin.read()
if mode=='process-failure':
    print(json.dumps({'type':'error','message':'transport event'}))
    print('transport stderr', file=sys.stderr)
    sys.exit(7)
state=root/'state.json'
previous=json.loads(state.read_text()) if state.exists() else {'counter':0}
if 'resume' in args:
    sid=args[args.index('resume')+1]
    assert sid in previous.get('sessions',[]), ('unknown session',sid)
else:
    previous['counter']+=1
    sid='00000000-0000-0000-0000-'+str(previous['counter']).zfill(12)
    previous.setdefault('sessions',[]).append(sid)
state.write_text(json.dumps(previous))
rows=[{'criteria':'Safety','question':'Does it protect data?','importance':'crucial'}, {'criteria':'Speed','question':'Does it respond quickly?','importance':'med'}]
if mode=='answer-true': value={'answer':True}
elif mode=='answer-false': value={'answer':False}
elif mode=='answer-maybe': value={'answer':None}
elif mode=='bad-answer': value={'answer':'yes'}
elif mode=='rubric': value={'criteria':rows}
elif mode=='bad-rubric': value={'criteria':rows[:1]}
elif mode=='judge': value={'criteria':[dict(rows[0],answer=True,confidence='high'),dict(rows[1],answer=None,confidence='low')]}
elif mode=='bad-judge': value={'criteria':[dict(rows[1],answer=True,confidence='high'),dict(rows[0],answer=None,confidence='low')]}
elif mode=='json': value={'name':'Reading Tracker','active':True}
elif mode=='selection': value={'excerpts':[{'start':{'row':2,'word':1},'end':{'row':2,'word':2},'text':'Finish  books'}]}
elif mode=='bad-selection': value={'excerpts':[{'start':{'row':2,'word':1},'end':{'row':2,'word':2},'text':'invented words'}]}
elif mode=='bad-coordinates': value={'excerpts':[{'start':{'row':99,'word':1},'end':{'row':99,'word':2},'text':'Finish books'}]}
elif mode=='act': value={'status':'done','summary':'Listed files.','changes':[],'checks':[{'name':'listing','outcome':'passed','evidence':'Commander4.hs'}],'blockers':[]}
elif mode=='make': value={'status':'partial','summary':'Prepared a program.','artifacts':[{'path':'Hello.hs','language':'haskell'}],'run':['runghc Hello.hs'],'checks':[{'name':'run','outcome':'not_run','evidence':''}],'blockers':['Test runtime unavailable.']}
elif mode=='bad-report': value={'status':'imagined','summary':'Done','changes':[],'checks':[],'blockers':[]}
elif mode=='trim': value='Keep complete sentences.' if 'resume' in args else 'This complete sentence is much too long and needs a careful rewrite.'
else: value='A complete reply.'
answer=json.dumps(value,ensure_ascii=False) if isinstance(value,dict) else value
if mode=='schema': answer=os.environ['SCHEMA_RESPONSE']
if mode=='schema-trim': answer='{}' if 'resume' in args else '{"name": "This response needs a shorter wording"}'
if mode=='typed-trim': answer='{"title":"Demo","enabled":true}' if 'resume' in args else '{"title":"This call to action description is much too long","enabled":true}'
if mode=='invalid-json': answer='{"answer":true,"answer":false}'
if '--output-schema' in args: json.loads(Path(args[args.index('--output-schema')+1]).read_text())
with (root/'calls.jsonl').open('a') as f:f.write(json.dumps({'args':args,'prompt':prompt,'sid':sid})+'\n')
Path(args[args.index('--output-last-message')+1]).write_text('' if mode=='missing-final' else answer)
print(json.dumps({'type':'thread.started','thread_id':sid}))
print('hidden progress',file=sys.stderr)

if mode=='conflicting-session': print(json.dumps({'type':'thread.started','thread_id':'different-session'}))
