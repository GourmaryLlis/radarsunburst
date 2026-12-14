"""Run Rscript tools/aligned-figures.R first, then run this file with ReportLab on Windows."""
from reportlab.pdfgen import canvas
from reportlab.lib.pagesizes import A4
from reportlab.lib.colors import HexColor
from reportlab.pdfbase import pdfmetrics as fm
from reportlab.pdfbase.ttfonts import TTFont
import csv, re
from pathlib import Path
src=Path('tmp/pdfs/aligned')
out=Path('output/pdf/aligned')
out.mkdir(parents=True,exist_ok=True)
lesson=Path('docs/lesson')
raw=(lesson/'aligned-example.R').read_text('utf-8-sig')
blocks=dict(re.findall(r'# ---- (\w+)\n(.*?)(?=\n# ---- |\Z)',raw,re.S))
data=list(csv.reader((lesson/'items.csv').open(encoding='utf-8-sig')))
for name,f in zip(('C','B','M','MB'),('msyh.ttc','msyhbd.ttc','consola.ttf','consolab.ttf')):
 fm.registerFont(TTFont(name,'C:/Windows/Fonts/'+f))
W,H=A4
L=38; R=W-L; D=R-L
ink='#172F47'; teal='#096E68'; blue='#155AC0'; soft='#E9F6F2'; pale='#F1F5F8'; mute='#466074'; line='#CBD9DF'; white='#FFFFFF'; red='#B83D12'; sand='#FFF2E5'; purp='#9A3382'
doc=canvas.Canvas(str(out/'radarsunburst-guide-zh.pdf'),pagesize=A4,pageCompression=1)
doc.setTitle('radarsunburst 0.2.0 | 从考核项目到雷达旭日图')
doc.setAuthor('Codex')
doc.setSubject('绘图入门、全部参数与异常排查')
doc.setCreator('ReportLab')
doc.showOutline()
size=fm.stringWidth
def rect(x,y,w,h,fill,r=0):
 doc.setFillColor(HexColor(fill));doc.roundRect(x,H-y-h,w,h,r,fill=1,stroke=0)
def rule(x,y,w,col=line,ht=.6):rect(x,y,w,ht,col)
def txt(x,y,s,fs=11,f='C',col=ink,align='l',limit=None):
 s=str(s)
 a=size(s,f,fs)
 if align=='c': x-=a/2
 elif align=='r':x-=a
 if x<0 or x+a>W or (limit and a>limit+0.5): print('OVER',n,round(a,2),limit,s)
 doc.setFont(f,fs);doc.setFillColor(HexColor(col));doc.drawString(x,H-y-fs,s)
def lines(s,w,fs,f):
 ret=[]
 for ss in s.split('\n'):
  t=''
  for word in re.findall(r'[a-zA-Z0-9_$.%-]+|.',ss):
   if t and size(t+word,f,fs)>w:
    if word in '，。！？、）”》；：」…％' or t[-1] in '（“《「':
     ret.append(t[:-1]);t=t[-1]
    else:ret.append(t);t=''
   if t or word!=' ': t+=word
  ret.append(t)
 return ret
def para(y,s,x=L,w=D,fs=11,lead=18,f='C',col=ink):
 for t in lines(s,w,fs,f):
  txt(x,y,t,fs,f,col,limit=w);y+=lead
 return y
def head(y,s):
 rect(L,y+3,3,14,teal)
 txt(L+10,y,s,13,'B',ink);return y+25
def hint(y,t,s,w=D,x=L,warn=False):
 bg,fg=(sand,red) if warn else (soft,teal)
 h=39+len(lines(s,w-24,10.6,'C'))*16.5
 rect(x,y,w,h,bg,6);txt(x+12,y+7,t,11.3,'B',fg)
 para(y+26,s,x+12,w-24,10.6,16.5);return y+h
def code(y,s,fs=10.4,lead=14.1,x=L,w=D):
 ss=s.strip('\n').splitlines()
 rect(x,y,w,len(ss)*lead+17,'#112D43',6)
 y+=7
 for ln in ss:
  xx=x+12
  obj=doc.beginText(xx,H-y-fs)
  for a in re.findall(r'"[^"]*"|#.*$|[\x20-\x21\x23-\x7e]+|[^\x00-\x7F]+',ln):
   if a.startswith('"'):
    chunks=re.findall(r'[\x00-\x7F]+|[^\x00-\x7F]+',a);col='#93E4CE'
   else:chunks=[a];col='#B9D2E5' if a.startswith('#') else '#F5F9FF'
   for u in chunks:
    font='M' if u.isascii() else 'C'
    obj.setFont(font,fs);obj.setFillColor(HexColor(col));obj.textOut(u);xx+=size(u,font,fs)
  doc.drawText(obj)
  if xx>x+w-7: print('CODE WIDTH',n,xx,ln)
  y+=lead
 return y+10
def table(y,heads,rows,widths,fs=10.4,pad=6,mono=(),accent=(),marks=(),center=(),lead=None):
 widths=widths+[D-sum(widths)]
 lead=lead or fs*1.48
 for i,row in enumerate([heads]+rows):
  if len(row)!=len(widths):raise Exception(row)
  fonts=[('B' if not i else 'MB' if j in mono and str(row[j]).isascii() else 'B' if j in accent or j in mono else 'C') for j in range(len(row))]
  chunks=[lines(str(s),widths[j]-14,fs,fonts[j]) for j,s in enumerate(row)]
  hh=pad*2+max(map(len,chunks))*lead
  bg=ink if not i else sand if i in marks else pale if i%2 else white
  rect(L,y,D,hh,bg)
  x=L
  for j,cell in enumerate(chunks):
   fg=white if not i else teal if j in mono or j in accent else ink
   pos=x+widths[j]/2 if j in center else x+7
   for k,a in enumerate(cell):txt(pos,y+pad+k*lead,a,fs,fonts[j],fg,'c' if j in center else 'l',widths[j]-12)
   x+=widths[j]
  y+=hh
 rule(L,y,D)
 return y
def fig(name,x,y,w,h=None):
 doc.drawImage(str(src/(name+'.png')),x,H-y-(h or w),width=w,height=h or w,mask='auto')
def pair(a,b,c,d):
 for i,(name,cap) in enumerate([(a,c),(b,d)]):
  x=L+i*265
  txt(x+127,118,cap,11.7,'B',teal,'c');fig(name,x,137,254)
def dots(x,y,items):
 for s,col in items:
  rect(x,y+5,9,9,col,4.5);txt(x+14,y,s,10.2,'B',col);x+=size(s,'B',10.2)+27
n=0
def page(tag,title,sub):
 global n
 n+=1
 doc.bookmarkPage('page'+str(n));doc.addOutlineEntry('%02d   '%n+title,'page'+str(n))
 rect(L,26,10,10,teal,5);rect(L+3,29,4,4,white,2)
 txt(L+16,22,'radarsunburst   /   0.2.0',10.5,'MB',teal)
 txt(R,21,tag,10,'B',mute,'r')
 rule(L,45,D)
 txt(L,55,title,23,'B',ink,limit=D)
 txt(L,90,sub,10.8,'C',mute,limit=D)
 rule(L,802,D)
 txt(L,811,'R  绘图讲义     /     10 个考核项目 · 2 个组 · 4 个科目',9,'C',mute)
 txt(R,809,f'{n:02d}   /   16',10.5,'MB',teal,'r')
 return 122
def end(y):
 print('page',n,round(y), 'OVERFLOW' if y>792 else '')
 doc.showPage()
def link(num,x,y,w,h):
 doc.linkRect('', 'page'+str(num), (x,H-y-h,x+w,H-y),relative=0,thickness=0)
page('读图  /  从一个问题开始','美术考得多，甲组就考得好吗？','想同时看考核结构和成绩，就让同一科目的扇区与雷达轴对齐。从轴上读分数，沿着轴向外找分项。')
fig('hero',(W-423)/2,105,423)
dots(137,531,[('甲组  A',red),('乙组  B',blue),('扇区颜色区分科目',teal)])
y=table(559,['先问什么','看哪里','这张图的答案'],[
['考了多少项？','第一圈的扇区角度','美术占 4/10，体育占 3/10。n 是项目数。'],
['具体考什么？','从内往外读','美术分绘画、手工。体育分田径、球类。'],
['谁得分更高？','同一根轴上的点','美术甲 70、乙 55。体育甲 55、乙 90。']
],[112,122],fs=10.6,pad=5.1,accent=(1,))
y=hint(y+12,'先分清“考得多”和“分数高”','四个美术项目让扇区变宽。甲组的四个分数取平均，才决定橙色点离中心多远。沿美术轴向外读，始终是同一科。左侧科学外圈缺一块的原因见第 9 页。')
for j,(num,t) in enumerate([(2,'建表'),(4,'读轴'),(6,'选统计量'),(10,'全参数'),(13,'排查'),(16,'自测')]):
 x=L+4+j*87;txt(x,y+13,'%02d  '%num+t,9.7,'B',teal);link(num,x,y+11,80,22)
end(y+36)
y=page('准备  /  一行代表什么','先把一行定义成一个考核项目','想让美术占 40%，表里就要有 4 个美术项目和 6 个其他项目。这里用虚构的百分制分数。')
rows=[[str(i)]+[v or 'NA' for v in row] for i,row in enumerate(data[1:],1)]
y=table(y,['行号','subject 科目','topic 分项','item 项目','A 甲组','B 乙组'],rows,[50,109,108,96,77],fs=10.4,pad=2.6,marks=(4,),center=range(6))
y=para(y+8,'第 4 行表示同一个陶艺项目，甲组 30 分、乙组 50 分。若把甲乙分成两行，旭日图就会把陶艺数两次。左右两列用相同的量表，才能直接比较。行号只是阅读辅助。',fs=10.5,lead=16.5)
y=head(y+8,'在项目根目录运行，先建 d')
y=code(y,'library(ggplot2)\npkgload::load_all(".")\n'+blocks['data'],fs=10.35,lead=14.1)
y=para(y+9,'安装了 radarsunburst 0.2.0 时，可把第 2 行换成 library(radarsunburst)。rep 依次重复四个科目 4、3、2、1 次。科学只知道是实验，缺末级名称，仍有真实分数。',fs=10.5,lead=16.5)
y=hint(y+9,'想一次跑完全部示范？','在项目根目录执行下行，脚本直接生成 d。末尾会打印五个故意构造的错误示例，然后继续执行。输入 print(p) 查看第 1 页成图。CSV 是同一份数据，日常试改可以从它开始。')
y=code(y+8,'source("docs/lesson/aligned-example.R", encoding = "UTF-8")')
end(y)
y=page('起步  /  aes()','让 aes() 说清楚每一列的用途','把数据角色和外观分开。换考核表时改映射，做报告时调颜色和字号，检查计算时只换统计规则。')
y=head(y,'整张图共用一套定义，就放在 ggplot 里')
y=code(y,blocks['quick']+'\nprint(p0)',fs=11.2,lead=16)
y=table(y+12,['写在 aes() 里面','要解决的问题','这里怎样读'],[
['hierarchy','每根轴代表什么？','第一列 subject 决定轴和第一圈。topic、item 再向外细分。'],
['metrics','要比较哪几条线？','A、B 各是一组分数。每列产生一条闭合线、同色点和同色填充。'],
['stat','同一科有好几个分，点画在哪？','每一科内，分别对 A、B 做同一种计算。这里取平均值。']
],[116,152],mono=(0,),fs=10.55,pad=6)
y=para(y+9,'aes() 中的列名可以不加引号。stat = "mean" 是这个组件读取的统计规则。颜色和半径放在 geom_radsun() 里，因为它们只改变画法。这里主动指定 0 到 100 分和总表占比，方便核对。',fs=10.6,lead=17)
y=head(y+12,'只想在这一层使用，就把 aes() 原样移进来')
y=code(y,blocks['layer']+'\nprint(p1)',fs=10.7,lead=14.6)
y=para(y+10,'两段代码得到相同的计算结果。图层自己的设置优先于全局设置。同一图层若同时在 aes() 里和外面指定同一个键，会报错。父图的 x、y 不会替代程序算出的雷达位置。',fs=10.6,lead=17)
y=hint(y+10,'这里为什么没有 group？','甲和乙已经分在 A、B 两列。直接读列名就能分线。沿用旧代码里的 group = "team" 会切换到旧版布局，含义会变，详见第 12 页。')
end(y)
y=page('原理  /  hierarchy','体育轴为什么指向 126°？','扇区大小取决于项目数。轴应当指向自己扇区的正中间，这样从分数点往外找，才能读到正确的科目。')
fig('mean',L-5,118,262)
txt(306,138,'从正上方开始，顺时针量角',12.1,'B',teal)
para(169,'10 个项目分一整圈，每项 36°。美术有 4 项，弧宽 144°，中点定在 0°，左右各 72°。',306,247,10.8,17.5)
para(236,'体育从 72° 开始。它有 3 项，占 108°，所以终点是 180°。从起点再走一半就到体育轴。',306,247,10.8,17.5)
rect(305,309,246,39,soft,5)
txt(428,318,'72° + 108° / 2 = 126°',14.3,'MB',teal,'c')
y=table(389,['第一层','项目数','弧宽','顺时针起止角','轴的角度'],[
['美术','4','144°','-72° 到 72°','0°'],['体育','3','108°','72° 到 180°','126°'],
['音乐','2','72°','180° 到 252°','216°'],['科学','1','36°','252° 到 288°','270°']
],[83,75,83,166],fs=10.6,pad=4.8,center=range(5),accent=(4,))
y=para(y+10,'-72° 与 288° 是同一方向。音乐轴是 216°。如果机械地每隔 90° 画一根轴，音乐轴就落在 180°，恰好压住体育与音乐的分界。如果四科各有两项，取弧中点就会得到 0°、90°、180°、270°。',fs=10.7,lead=17)
y=code(y+10,'''s <- attr(p0, "radar_sunburst_summary")
round(s$angles * 180 / pi, 2)''')
y=hint(y+10,'为什么要保留 angles？','它保存了实际绘图角度，单位是弧度。乘 180 / pi 变成度数。网格、轴、点、线、填充共用这组角度。改变 root_order 会重新排列扇区，也会把对应的轴和分数一起移过去。')
end(y)
y=page('原理  /  metrics','一列为什么能画成一条线？','每个科目都给同一个组一个分数，跨科目连起来，就能看出这个组在哪些科目得分较高。')
y=head(y,'先沿着 A 列，逐科把多行变成一个点')
y=table(y,['科目','参与的行','A 列的计算','甲组 A','乙组 B'],[
['美术','1 到 4','(90 + 90 + 70 + 30) / 4','70','55'],
['体育','5 到 7','(50 + 60 + 55) / 3','55','90'],
['音乐','8 到 9','(85 + 95) / 2','90','65'],
['科学','10','只有一项，取原值','65','85']
],[75,86,190,84],fs=10.7,pad=6,center=(0,1,3,4),accent=(0,))
y=para(y+10,'甲组依次连接 70、55、90、65，再连回 70。乙组用同样四根轴，连接 55、90、65、85。图上每根轴有两个点。哪个点离中心更远，哪组在这科的分数就更高。')
y=head(y+12,'先看数值，再看成图')
y=code(y,blocks['summary'])
y=para(y+10,'s$radar 的行是系列 A、B，列是四个科目。s$nodes 每行对应一个扇区。最后一行按层汇总项目数。输出应为 10、10、9。',fs=10.6,lead=17)
y=hint(y+10,'只看甲组时，不用删乙组的数据','把映射改成 metrics = A 即可。外圈仍有 10 项。若改成只保留美术的 4 行，就只剩一个科目，凑不出雷达多边形。至少要 3 个第一层类别，数值列则只要 1 列。')
y=head(y+14,'一列一条线，也能直接用列名字符串')
y=code(y,'''p_A <- radar_sunburst(d, metrics = "A", hierarchy = h,
                      stat = "mean", radar_limits = c(0, 100))''')
y=para(y+10,'这个简写函数自带主题。适合把列名存到变量中反复使用。m 和 h 都是字符向量，用 c() 写。只有后面给不同父节点指定子项顺序时，才需要 list()。',fs=10.6,lead=17)
end(y)
page('决策  /  stat','同一组美术成绩，应该写 70 还是 80？','如果每项同权计入最终成绩，使用均值。若想知道典型表现，又担心一次异常低分的影响，可看中位数。')
pair('mean','median','均值  /  甲组美术 70','中位数  /  甲组美术 80')
dots(183,397,[('甲组 A',red),('乙组 B',blue),('两图都用 0 到 100 分',mute)])
y=head(430,'先盯住正上方的橙色点')
y=para(y,'甲组美术四项是 90、90、70、30。均值计入陶艺的 30 分，得到 70。排序后是 30、70、90、90，中间两数取平均就是中位数 80。右图橙点更靠外，美术仍占 4 项。')
y=para(y+8,'右图体育的蓝点也变了。乙组体育是 80、95、95，均值 90，中位数 95。一个 stat 会作用于每个科目和每条线。两图为了便于对照，都只画科目这一圈。',fs=10.6,lead=17)
y=code(y+11,'''score <- function(method) {
  radar_sunburst_data(d, m, hierarchy = h, stat = method)$radar
}
score("mean")
score("median")''')
y=hint(y+12,'改统计量，不改项目数','若陶艺确实是必考项目，改成中位数可能淡化短板。需要同时说明平均表现和最低表现时，可以各画一张，写明统计量，并把范围固定为 0 到 100。')
y=para(y+9,'还想看最常出现的分数？90 出现两次，众数就是 90。它既不反映所有项目的平均水平，也不说明最低分。',fs=10.4,lead=16.5,col=mute)
end(y)
y=page('决策  /  选择统计规则','先想清楚要用这个点回答什么','同一套数据能产生不同的正确答案。下面都用甲组美术的 90、90、70、30，按录入顺序计算。')
y=table(y,['你想知道什么','stat 写法','结果','为什么选它，什么时候小心'],[
['平均水平','"mean"','70','默认。各行同权，极端分也会影响结果。'],
['典型水平','"median"','80','先排序取中间位置，适合关注中间水平。'],
['最常得多少分','"mode"','90','数出现次数。并列时取输入中先出现的值。全部不同也会取第一个。'],
['哪项最弱','"min"','30','给最低分。要找出具体项目还要回查原表。'],
['最好时能得几分','"max"','90','给最高分，不能据此推断普遍表现。'],
['第一条记录','"first"','90','按原表行序。要看最早一次，先按时间排序。'],
['最后一条记录','"last"','30','取本科目最后出现的那行，和最大值无关。'],
['已有正式评分','"manual"','78','本例用第 8 页评分表。保留原始项目数。'],
['波动有多大','自定义函数','60','例如最高分减最低分，结果单位是分差。']
],[122,92,55],mono=(1,),fs=10.5,pad=6,center=(2,))
y=head(y+14,'想比较稳定程度，就把“分数”改成“分差”')
y=code(y,'''score(function(x) diff(range(x)))
score("mode")["B", "美术"]
d$item[d$subject == "美术" & d$A == score("min")["A", "美术"]]''')
y=para(y+10,'第一行对每个科目、每个系列分别计算最大值减最小值。甲组美术是 60，科学只有一项，所以分差是 0。单次测量无法判断是否稳定。第二行返回 60，因为乙组的 60 和 50 各两次，60 先出现。第三行返回“陶艺”。',fs=10.6,lead=17)
y=hint(y+10,'自定义函数能做什么？','传入一个科目的一列数，必须返回一个有限数。直接用 range 会返回两个数，程序会拒绝。众数请写 stat = "mode"，避免把 R 中查看对象存储模式的函数当作统计众数。')
y=head(y+14,'甲乙两组想用不同的规则，怎么办？')
y=para(y,'一次调用的 stat 对所有列生效。如果正式规则要求甲用均值、乙用中位数，可以先分别计算，拼成第 8 页那样的手动表。报告中要把两套规则写清楚，否则读者会以为两组按同一规则评分。',fs=10.6,lead=17)
end(y)
y=page('决策  /  manual','已有审核后的分数，怎样保留原来的扇区？','成绩表每科只有一行。直接拿它画图会让四科都占 25%。需要把计数用的明细和画点用的成绩分开。')
y=head(y,'分类仍然用 10 行明细，另给 4 行正式分数')
y=code(y,blocks['manual']+'\nprint(p_manual)',fs=10.9,lead=15)
y=para(y+10,'故意把美术放在最后一行，把 B 写在 A 前面。程序会按科目名找“美术”，再按列名找 A。所以甲组美术点取 78，乙组取 58。第一圈依然按 d 的顺序从美术开始。')
y=table(y+12,['核对对象','均值图','手动图','为什么'],[
['甲组美术','70','78','手动表直接给出 78，不再对 4 项求均值。'],
['乙组体育','90','88','用体育行的 B 列。'],
['美术扇区','4 项，144°','4 项，144°','计数仍来自 d。'],
['科学末层','空 1 项','空 1 项','手动分数不补全分类信息。']
],[109,96,96],fs=10.4,pad=5.8,accent=(0,))
y=code(y+11,'''sm <- attr(p_manual, "radar_sunburst_summary")
sm$radar
identical(s$nodes, sm$nodes)  # TRUE''')
y=hint(y+12,'为什么要按名字对齐？','按位置匹配时，把表重新排序就会串分。manual 必须是数据框，含同名根列 subject 和 A、B。每个实际科目恰好一行，漏写、多写、重复、非数值或非有限分数都会报错。')
y=para(y+8,'手动模式只读 rubric 的分数，d 甚至可以只留层级列。普通模式传 manual 会报错。只有部分科目想手动调整时，先生成完整表，再修改对应单元格。',fs=10.4,lead=16.5)
end(y)
y=page('读图  /  计数与分母','一个短跑项目，为什么会有三种占比？','如果在讨论田径训练内容，就用田径作分母。如果在比较整场考核的覆盖率，就用全部 10 项。')
y=head(y,'沿着体育这一支，找出分母')
for j,(cap,st,col) in enumerate([('全部','10 项',ink),('体育','3 项','#445483'),('田径','2 项','#445483'),('短跑','1 项',red)]):
 x=L+134*j;rect(x,y,116,54,col,5)
 txt(x+58,y+6,cap,11,'B',white,'c');txt(x+58,y+24,st,13,'B',white,'c')
 if j<3:txt(x+125,y+16,'→',12,'B',mute,'c')
y=table(y+68,['percent','要回答的问题','短跑显示','体育本身'],[
['"parent"','占直接上级多少？','1 / 2 = 50%','3 / 10 = 30%'],
['"root"','占本科多少？默认值','1 / 3 ≈ 33.33%','3 / 3 = 100%'],
['"global"','占全表多少？本例用它','1 / 10 = 10%','3 / 10 = 30%'],
['"none"','只关心有几项','短跑  n=1','体育  n=3']
],[92,165,134],fs=10.3,mono=(0,),pad=5.6)
y=para(y+10,'切换 percent 只改标签和悬停说明，短跑始终占 36°。默认根标签显示 100%，含义是这个科目占自身的 100%。比较项目数要看弧宽，越靠外的扇区即使项目数相同，面积也会更大。')
y=head(y+13,'科学的白色缺口去了哪里？')
y=para(y,'最后一行是“科学 → 实验 → 空”。前两层各计 1 项，第三层在父扇区起始处留出空位。它仍贡献甲 65 和乙 85。若确实要给它画出类别，可以填“未分类”，这会产生一个真实扇区。')
y=head(y+13,'只想把手工排到绘画前，改哪个顺序？')
y=code(y,'''art_id <- z$id[z$level == 1 & z$label == "美术"]
rev_art <- setNames(list(c("手工", "绘画")), art_id)
p_order <- ggplot(d) +
  geom_radsun(metrics = m, hierarchy = h, branch_order = rev_art) +
  theme_radar_sunburst()''')
y=hint(y+11,'三种顺序分别管哪件事','hierarchy 调换整层，第一列决定雷达轴。root_order 调科目顺序。branch_order 用父节点 id 指定某一支的孩子顺序。id 来自完整路径，能区分不同父节点下的同名分项。')
y=para(y+11,'想让体育排在最上方，就设 root_order = c("体育", "美术", "音乐", "科学")。这会重排各轴，但每个点仍随自己的科目移动。仅切换系列先后则用 group_order。',fs=10.5,lead=17)
end(y)
y=page('复现  /  完整调用','把第 1 页的图完整画出来','沿用第 2 页的 d。这里把默认省略的设置也展开，方便逐项试改。颜色、半径和字号是示例选择。')
y=code(y,'''m <- c("A", "B")
h <- c("subject", "topic", "item")
s <- radar_sunburst_data(d, m, hierarchy = h)
z <- s$nodes
'''+blocks['order']+'\n\n'+blocks['full']+'\nprint(p)',fs=10.8,lead=15)
y=para(y+10,'ord 在这里按绘画、手工排列。stopifnot 确认只找到一个美术节点。图例默认在右侧，讲义把图例移到图下。font 选择 Windows 微软雅黑，其余平台用设备默认字体。',fs=10.5,lead=16.7)
y=hint(y+10,'换自己的表时，先让最短写法跑通','从第 3 页开始，先核对项目数、轴数和系列数。再加回本页的命名颜色、排序、半径。互斥参数分别示范，手动评分见第 8 页，独立指标环和旧版配色见第 12 页。')
end(y)
y=page('参数  /  数据、顺序和刻度','改哪些参数会改变图的含义？','先看默认值，再根据要回答的问题选择设置。NULL 一般表示交给程序决定，具体行为见右栏。')
y=table(y,['参数','默认值','为什么改，改后发生什么'],[
['data','NULL','图层默认取 ggplot 的表。显式给图层的表优先。简写与计算函数必须传 data。'],
['mapping','NULL','承接 aes()。也能把 metrics、hierarchy、stat 直接写作图层参数。'],
['hierarchy','NULL','必须从映射或参数获得。至少 1 列，列名不重复。第一列至少有 3 个实际类别。'],
['metrics','NULL','必须从映射或参数获得。选 1 个或多个不重复的数值列名，不能和层级列重叠。'],
['stat','NULL','先读映射，没给时用 mean。简写和计算函数默认用 "mean"。'],
['manual','NULL','正式评分另有来源时，与 stat = "manual" 配套。'],
['group','NULL','默认按根类别定轴。显式传列名会进入旧布局。'],
['group_order','NULL','按 metrics 顺序画系列。要让乙组先画，可写 c("B", "A")。也会影响图例。'],
['root_order','NULL','默认按在表里第一次出现的顺序排科目。第一科居上。'],
['branch_order','list()','某个父节点下想单独排序时用。未指定的分支按首次出现顺序。示例见第 9 页。'],
['percent','"root"','看整表用 "global"，看上一级用 "parent"，不要百分比用 "none"。'],
['radar_limits','NULL','默认取绘出的数值范围，两侧各扩跨度的 5%。这里从 55 到 90，自动范围 53.25 到 91.75。'],
['ticks','NULL','自动选取并避开太近的刻度。手填范围内互异的有限数字，会排序并补下限。'],
['radar_radius','1','雷达最大半径，须为正。决定相对外圈的大小。'],
['sunburst_radii','NULL','默认每圈厚 0.55。三层需 4 个严格递增的正边界。第一个必须等于 radar_radius。']
],[120,78],mono=(0,),fs=10.05,pad=4.4)
y=hint(y+10,'为什么要固定范围？','中心代表下限。0 到 100 分时，70 分位于半径的 70%。默认范围下，70 分只在约 43.5% 处。比较两图时，保持范围一致。所有值等于 v 时，两端各扩 max(1, abs(v) × 0.05)。')
y=para(y+10,'手动上下限必须是两个有限递增数，跨度有限，且覆盖全部绘出的值。负数也能画。若某点超出范围，程序指出科目和系列。旧版分组模式还要求覆盖原始分数。',fs=10.4,lead=16.5)
end(y)
y=page('参数  /  外观与旧版','如何让读者一眼分清系列和类别？','让甲组在每张图中都用橙色、乙组都用蓝色。科目另选一套颜色。填充保持透明，便于看清交叉区域。')
y=table(y,['参数','默认值','该怎么用'],[
['metric_colors','NULL','系列线、点、填充同色。默认 Dark 2。命名时按 A、B 匹配，未命名时按系列顺序。'],
['root_colors','NULL','每科一种颜色，后代沿用根色。默认 Dark 3。'],
['metric_labels','NULL','默认显示列名。按 metrics 顺序给每列 1 个唯一非空显示名，作用于图例和悬停。'],
['group_colors','NULL','新布局可替代 metric_colors，两者不能同时传。旧布局用它给各组配色。'],
['line_width','0.65','线宽，非负。粗线更醒目，也更容易挡住相邻点。'],
['point_size','2','点的大小，须大于 0。'],
['fill_alpha','0.04','填充不透明度。0 不填充，1 完全不透明。'],
['border_width','0.55','白色扇区边线宽度，非负。'],
['label_size','4','扇区文字起始大小，正数，单位 mm。'],
['min_label_size','1.5','低于这个正数下限就隐藏文字，保留扇区。'],
['label_colour','"white"','所有层级文字颜色。'],
['metric_label_colour','"#283142"','雷达刻度颜色，也控制旧版指标环文字。'],
['label_family','""','图内文字与刻度字体。空串使用设备默认。'],
['label_angle','0','扇区文字旋转角度，-90 到 90。交互图建议用 0。']
],[146,86],mono=(0,),fs=10.1,pad=4.05)
y=head(y+12,'为什么旧代码仍然有独立的指标环？')
y=para(y,'为保留原图，显式 group 继续按该列分组求均值，至少 3 个数值列各作一条等角轴。新布局第一圈已是轴标签，不需要下面三个旧参数。下面的旧例也可单独试跑。',fs=10.4,lead=16.5)
y=code(y+8,blocks['legacy'].split('\n',1)[1],fs=9.95,lead=13.1)
y=para(y+8,'旧版 metric_ring 默认 NULL，show_metric_labels 默认 FALSE，metric_label_size 默认 3 mm。启用标签须先提供环。旧版 metric_colors 控制环底色。',fs=10.1,lead=16)
end(y)
y=page('排查  /  输入和层级','为什么换了顺序，图仍然能画？','程序只知道哪一列排在前面，无法判断业务关系。能出图时，最先核对第一圈的名称、数量和排序。')
y=head(y,'沿着第 10 行“科学 → 实验 → 空”试一次')
y=table(y,['hierarchy 的列顺序','会怎样','原因'],[
['subject, topic, item','4 根轴','按科目比较，科学停在实验。'],
['topic, subject, item','7 根轴','按分项比较。绘画、手工变成两根独立的轴，含义已改变。'],
['subject, item, topic','报错','科学 → 空 → 实验。中间断了，程序报告第 10 行跳层。'],
['item, topic, subject','报错','根不能为空。不会自动把缺失的列移回末尾。']
],[166,70],mono=(0,),fs=10.45,pad=6)
y=para(y+10,'方向写反时不会自动纠正。给同一科目的中间层和末层都留空，则路径直接停在科目层，整行仍然计入分数。传 list("subject", "topic") 会报错，层级列要用 c()。')
y=head(y+12,'没画出来时，按这个顺序排查')
y=table(y,['先查哪里','常见原因与处理'],[
['表本身','直接传普通列表、矩阵、路径或零行表会失败。ggplot 可能先尝试转换，但混合矩阵会把分数也变成字符。尽量从源表读入。'],
['列名','整表列名不能为空、缺失或重复。列名大小写要相符。metrics 和 hierarchy 各自不能有重复或缺失项。'],
['根的种类数','只留前 7 行时剩下美术和体育两科，画不成多边形。增加真实类别，或改用点图。'],
['排序和颜色','排序须写全实际名称且各一次。每个指定父节点下也要列全非空子项。配色名称和个数须匹配。'],
['放错参数','局部 aes() 只认 metrics、hierarchy、stat。颜色、manual 表和半径写在 geom_radsun() 外层参数里。']
],[119],accent=(0,),fs=10.35,pad=5.1)
y=code(y+12,'''str(d)
setdiff(c(m, h), names(d))
table(trimws(as.character(d$subject)), useNA = "always")
s$root_order''')
y=para(y+11,'这四行依次看列类型、找缺列、检查根的计数，再核对实际顺序。没有缺列时，第二行应返回 character(0)。有同名分项时，查 z$path 就能看到每项的完整路径。',fs=10.6,lead=17)
end(y)
y=page('排查  /  缺失与字符串','为什么不自动忽略 NA？','如果甲组陶艺缺考，直接跳过就会让甲均分基于 3 项、乙均分基于 4 项。程序停下来，让你选择处理规则。')
y=code(y,'''bad <- d
bad$A[4] <- NA
try(radar_sunburst_data(bad, m, hierarchy = h))
bad <- d
bad$A[4] <- "30"
try(radar_sunburst_data(bad, m, hierarchy = h))''')
y=table(y+12,['提示或情况','含义与处理'],[
['missing or non-finite … rows: 4','数值列遇到 NA、NaN、Inf 或 -Inf。报错指出问题列，最多列出前 8 个问题行号。'],
['must be a numeric vector','"30" 可能使整列变为字符。因子、逻辑列、复数、列表列、矩阵列也不合格。整列设 NA 可能先报类型错。'],
['自动统计中自定义 na.rm','包会在调用统计函数之前检查数据。即使函数内部忽略 NA，也不能绕过检查。'],
['缺的是最末级分类','第 10 行仍可计数并打分。直接 na.omit(d) 会删除整科科学，改变轴数和各科占比。']
],[201],fs=10.2,pad=5.5,accent=(0,))
y=head(y+12,'先尝试转换，再决定能否替换原列')
y=code(y,blocks['fix'].split('stopifnot')[0])
y=para(y+10,'本例转换后没有异常，能恢复为数字。若第 4 行写成 "30分" 或 "缺考"，会列出原值，暂时保留原列。先查原始记录和单位。因子必须先转文字，直接 as.numeric 可能得到内部编号。',fs=10.5,lead=16.5)
y=hint(y+10,'还有几种不会自动修正的输入','分类可用字符、因子、逻辑或数值列。程序转为文字并去首尾常见空白。字符串 "NA" 可能成为真实名称，数值标识的 NaN 也可能变成 "NaN"。重复行仍各算一次。额外 weight 列不会自动加权。',warn=True)
y=para(y+10,'若每个项目满分不同，先换成同一尺度。若 A、B 是不同人数算出的组均分，当前 mean 给每个项目同等权重。需要按人数加权时，可按规则在外部算好，再用 manual。',fs=10.4,lead=16.5)
end(y)
y=page('核对与导出  /  五个函数','如何确认导出的图就是你算的那张？','先独立核对计算结果，再把同一个 p 用于图片和互动展示，避免两个版本的参数不一致。')
y=head(y,'核对计算结果，再决定要不要自定义主题')
y=code(y,blocks['other']+'\nstopifnot(identical(s_full, attr(p, "radar_sunburst_summary")))',fs=10.2,lead=14.1)
y=para(y+10,'radar_sunburst_data() 只计算。最后一行核对它和第 10 页成图附带的结果，成功时没有输出。radar_sunburst() 是简写，默认加主题。geom_radsun() 自己不加主题，适合保留现有 ggplot 设置。',fs=10.6,lead=17)
y=para(y+6,'theme_radar_sunburst() 默认 base_size = 11 点、base_family = ""，控制标题和图例。图内字体用 label_family。图层叠加时使用固定等比坐标，避免把圆拉成椭圆。每张图支持一个组合组件。',fs=10.6,lead=17)
y=head(y+12,'打印用静态图，查细节用交互图')
y=code(y,'''ggsave("subjects.png", plot = p, width = 12, height = 10, dpi = 300)
w <- radar_sunburstly(p, width = 960, height = 800,
                      dynamicTicks = FALSE)
htmlwidgets::saveWidget(w, "subjects.html", selfcontained = FALSE)''',fs=10.2,lead=14.5)
y=para(y+10,'ggsave 的宽高默认按英寸。交互转换需 plotly 和 htmlwidgets。p 是成图，width、height 默认 NULL，指定时用有限正数，单位像素。其他 ... 参数传给 ggplotly()，如 dynamicTicks。tooltip 已由包设置，重复指定会报错。HTML 和旁边的依赖目录需一起保留。',fs=10.6,lead=17)
y=hint(y+11,'为什么看不见某个标签，悬停却有值？','程序按约 180 mm 绘图区估计文字，放不下时每次缩至 90%，低于字号下限就隐藏。节点仍在。可缩短名称、加厚该层、减少层数或悬停看路径。雷达点的悬停信息包含系列、科目、统计量和数值。')
y=para(y+10,'点击系列图例可以一起切换线、点、填充。类别图例只作说明，不能点击下钻。调色可在组件后加 scale_colour_manual() 改系列，或 scale_fill_manual() 改科目。',fs=10.4,lead=16.5)
end(y)
y=page('自测  /  做决定之前','最后试一次，只改一个条件','先遮住下半页，猜猜哪些变化会移动雷达轴，哪些只会移动分数点。判断对了，换表就有把握了。')
y=head(y,'沿用第 2 页的 10 行明细')
questions=[
'把 metrics 改成 B，一共剩几根轴、几条线？',
'把甲组陶艺从 30 改为 90，美术轴会旋转吗？均值点移到哪里？',
'把“绘画”和“手工”对调，只改 branch_order，甲组美术的 first 会变吗？',
'复制第 1 行加在表尾，美术扇区和体育轴会怎样？',
'把 percent 从 global 改成 parent，短跑的百分比和角度分别会怎样？',
'有一张审核后的 4 行成绩表，怎样保证美术仍占 40%？']
for i,q in enumerate(questions):
 txt(L+2,y,f'{i+1:02d}',11.3,'MB',teal);y=para(y,q,x=L+34,w=D-34,fs=10.8,lead=17)+9
y=code(y+4,'''d2 <- rbind(d, d[1, ])
s2 <- radar_sunburst_data(d2, m, hierarchy = h)
round(s2$angles * 180 / pi, 2)
s2$radar''')
y=head(y+16,'核对答案')
answers=[
'仍有 4 根科目轴，只有乙组 1 条线。扇区和项目数不变。',
'轴不动。美术仍是 4 项，均值变为 (90 + 90 + 70 + 90) / 4 = 85。',
'不变。first 取的是原表行序下的第一项 90。改子扇区顺序不会重排数据行。',
'美术占 5/11，弧宽约 163.64°。体育轴在 (5 + 3) × 180° / 11 ≈ 130.91°。重复行也参加均值计算。',
'短跑从占全表 10% 变为占田径 50%，对应弧宽仍为 36°。',
'用原表 d 提供分类，设 stat = "manual"，把 4 行评分表传给 manual。']
for i,a in enumerate(answers):
 txt(L+2,y,f'{i+1:02d}',11.3,'MB',teal);y=para(y,a,x=L+34,w=D-34,fs=10.6,lead=16.8)+7
y=hint(y+9,'读图时最后问自己三件事','第一圈按什么计数？每条线对应哪列？每个点由哪些行、用什么统计量算出？即使分数没变，项目比例变化也会改变图形面积。比较不同考核时，优先比较同一科目的数值。')
y=para(y+13,'依据  /  radarsunburst 0.2.0，绘图实现 f32cd1c。数据均为虚构示例。\n源码见 R/data.R、R/axis-summary.R、R/mapping.R、R/geom-radsun.R、R/plot.R 与 R/interactive.R。\n配套文件在 docs/lesson/ 下。aligned-example.R 包含计算和反例，items.csv 保存 10 条明细。',fs=9.15,lead=14.5,col=mute)
end(y)
doc.save()
