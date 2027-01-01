"""Makes a throwaway Adk4s checkout load without project/lib/sbt-stainless.jar. Never commit the result.
It removes the `verified` project (Stainless proofs) and the test-only links to it, and changes nothing else."""
import re,sys
p=sys.argv[1]; t=open(p,encoding='utf-8').read()
cut='// Task: merge ScalaZ3 classes'; assert t.count(cut)==1
t,tail=t.split(cut); assert 'lazy val' not in re.sub(r'lazy val (mergeScalaZ3Plugin|`verified`)','',tail), 'another project after verified'
t,n=re.subn(r'^ *`verified` % Test,?\n','',t,flags=re.M); assert n==4,n
open(p,'w',encoding='utf-8').write(t); print('removed the verified project and',n,'test links')
