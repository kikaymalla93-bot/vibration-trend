import json,os
from math import log10
from bisect import*
def M(a):
 a=sorted(a);n=len(a);return a[n//2]if n%2 else(a[n//2-1]+a[n//2])/2
def f(t,v):
 n=len(t);s=sorted(v);g=-1;r=1.
 for i in range(min(int(.95*n),n-1)):
  if s[i]>0:
   q=s[i+1]/s[i]
   if q>r:r,g=q,i
 w=[0]*n
 if r>=3 and(g+1<.5*n or r>=3.5):
  Y=(s[g]*s[g+1])**.5;w=[x<=Y for x in v]
 A=[1]*n;H=[not x for x in w];U=[0]*n;D=[0]*n
 for i in range(n):U[i]=U[i-1]+1 if w[i]and i else 1 if w[i]else 0
 for i in range(n-1,-1,-1):D[i]=D[i+1]+1 if w[i]and i<n-1 else 1 if w[i]else 0
 L=[-1]*n;R=[-1]*n;z=-1
 for i in range(n):
  L[i]=z
  if H[i]:z=i
 z=-1
 for i in range(n-1,-1,-1):
  R[i]=z
  if H[i]:z=i
 for i in range(n):
  if w[i]:
   if U[i]+D[i]-1>=2:A[i]=0;continue
   if(L[i]>=0 and t[i]-t[L[i]]<=7)or(R[i]>=0 and t[R[i]]-t[i]<=7):A[i]=0
 a=[t[i]for i in range(n)if A[i]];c=[v[i]for i in range(n)if A[i]];m=len(a)
 if m<15 or a[-1]-a[0]<14:return'insufficient_data',None
 K=[1]*m
 for i in range(m):
  b=[c[j]for j in(i-2,i-1,i+1,i+2)if 0<=j<m]
  if b and all(c[i]>3*x or c[i]<x/3 for x in b):K[i]=0
 d=[a[i]for i in range(m)if K[i]];e=[c[i]for i in range(m)if K[i]];N=len(d)
 y=[log10(x)for x in e]
 s1=[M(y[max(0,i-3):min(N,i+4)])for i in range(N)]
 s2=[M(y[max(0,i-1):min(N,i+2)])for i in range(N)]
 def C():
  for k in range(2,6):
   if m<k+9:continue
   p=M(c[:-k]);u=c[-k:]
   if M(u)>p*1.3:
    q=.5*(a[-k-1]+a[-k])
    if a[-1]-q<7:
     if M(c[-k-3:-k])>p*1.2:continue
     if sum(1 for x in u if x>p*1.15)>=k-1:return 1
  return 0
 p1=[0.]*(N+1);p2=[0.]*(N+1);p3=[0.]*(N+1);p4=[0.]*(N+1);p5=[0.]*(N+1)
 for i in range(N):
  p1[i+1]=p1[i]+y[i];p2[i+1]=p2[i]+y[i]*y[i];p3[i+1]=p3[i]+d[i];p4[i+1]=p4[i]+d[i]*d[i];p5[i+1]=p5[i]+d[i]*y[i]
 def F(A,B):
  k=B-A
  if k<=1:return 0.,(p1[B]-p1[A])/max(k,1),0.
  u=p3[B]-p3[A];w=p4[B]-p4[A];x=p1[B]-p1[A];z=p5[B]-p5[A];Y=p2[B]-p2[A];E=k*w-u*u
  if E<=0:return Y-x*x/k,x/k,0.
  s=(k*z-u*x)/E;h=(x-s*u)/k;return Y-h*x-s*z,h,s
 B=(1e18,None)
 for k in range(6,N-6):
  if d[k]-d[0]<10:continue
  if d[N-1]-d[k-1]<14:continue
  q=F(0,k)[0]+F(k,N)[0]
  if q<B[0]:B=(q,k)
 k=B[1]
 if k is not None:
  P=sorted(e[:k])[3*k//4];L=M(e[N-10:])
  if log10(L/P)>=.079:
   p=M(e[:k]);h=log10(p)+log10(1.12);j=bisect_left(d,d[k]-12);q=bisect_right(d,d[k]+12);o=None
   for i in range(max(1,j),min(N,q)):
    if s1[i]>h and M(s1[i:min(N,i+5)])>h:o=i;break
   if o is None:o=k
   i=o;u=.5*(d[i-1]+d[i]);b=[x for x in a if x<u];x=[x for x in a if x>=u]
   if len(b)>=6 and len(x)>=7 and(len(b)<2 or b[-1]-b[0]>=10)and(len(x)<2 or x[-1]-x[0]>=14):
    for S in(s1,s2):
     K2=max(S)
     if K2>M(S[N-10:])+log10(1.3)and K2>log10(p)+log10(1.3):
      J=S.index(K2);A2=J
      while A2>0 and S[A2-1]>log10(p)+log10(1.3):A2-=1
      B2=J
      while B2<N-1 and S[B2+1]>log10(p)+log10(1.3):B2+=1
      if B2-A2+1>=3 and d[B2]-d[A2]>=2 and B2<N-1 and(A2==0 or d[A2]-d[A2-1]<5)and A2>=6 and d[A2-1]-d[0]>=10 and N-A2>=7 and d[N-1]-d[A2]>=14:return'spike_recovery',.5*(d[A2-1]+d[A2])
    _,_,s=F(k,N)
    if s*(d[N-1]-d[k])>.15:return'sustained_rise',.5*(d[i-1]+d[i])
    return'step_stable',.5*(d[i-1]+d[i])
 G=M(e[:15])
 for S in(s1,s2):
  P=max(S);J=S.index(P)
  if P>log10(G)+log10(1.5):
   h=log10(G)+log10(1.3);A2=J
   while A2>0 and S[A2-1]>h:A2-=1
   B2=J
   while B2<N-1 and S[B2+1]>h:B2+=1
   L=M(S[B2+1:])if B2+1<N else log10(G);r=(P-L)/(P-log10(G))if P>log10(G)else 0
   if B2-A2+1>=3 and d[B2]-d[A2]>=2 and r>.6 and B2<N-1 and(A2==0 or d[A2]-d[A2-1]<5)and A2>=6 and d[A2-1]-d[0]>=10 and N-A2>=7 and d[N-1]-d[A2]>=14:return'spike_recovery',.5*(d[A2-1]+d[A2])
 if C():return'insufficient_data',None
 return'no_change',None
def g():
 a=os.environ.get('MAKEFUN_INPUT_DIR','/input');b=os.environ.get('MAKEFUN_OUTPUT_DIR','/output');os.makedirs(b,exist_ok=True)
 for n in sorted(os.listdir(a)):
  if n.endswith('.in'):
   d=json.load(open(os.path.join(a,n)));l,o=f(d['timestamps'],d['values'])
   open(os.path.join(b,n[:-3]+'.out'),'w').write(json.dumps({'label':l,'onset_time':o}))
if __name__=='__main__':g()
