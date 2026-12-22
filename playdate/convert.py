from pathlib import Path
import struct
def spe(file):
 d=Path('../data/'+file+'.spe').read_bytes()
 i=10
 for _ in range(int.from_bytes(d[8:10],'little')):
  t,n=d[i:i+2];name=d[i+2:i+1+n].decode('latin1');i+=3+n
  size,off=struct.unpack_from('<II',d,i);i+=8
  yield name,t,d[off:off+size]

from PIL import Image, ImageFilter
out=Path('source')
palette=next(b[2:] for n,t,b in spe('art/back/backgrnd') if n=='palette')
def bitmap(b,actor=False):
 w,h=struct.unpack_from('<HH',b)
 raw=b[4:4+w*h]
 im=Image.frombytes('P',(w,h),raw)
 im.putpalette(palette)
 gray=im.convert('L')
 if actor:
  mask=Image.frombytes('L',(w,h),raw).point(lambda p:255 if p else 0)
  result=Image.new('RGBA',(w+2,h+2))
  result.paste('white',(1,1,w+1,h+1),mask)
  result.paste('white',(0,0,w+2,h+2),result.getchannel('A').filter(ImageFilter.MaxFilter(3)))
  result.paste(gray.point(lambda p:255 if p>65 else 0),(1,1),mask)
  return result,b[5+w*h]+1
 return gray

tiles={int(n.split()[0]):b for f in Path('../data/art/fore').glob('*.spe') for n,t,b in spe(str(f)[8:-4]) if t==5 and n.split()[0].isdigit()}
level=next(b for n,t,b in spe('levels/level01') if n=='fgmap')
width,height=struct.unpack_from('<II',level)
left,top,cols,rows=14,85,67,30
assert left+cols<=width and top+rows<=height
scene=Image.new('L',(cols*30,rows*15))
walls=[]
for y in range(rows):
 row=''
 for x,num in enumerate(struct.unpack_from(f'<{cols}H',level,8+2*((top+y)*width+left))):
  tile=tiles[num&16383]
  row+='#' if tile[457] else '.'
  scene.paste(bitmap(tile),(30*x,15*y))
 walls.append(row)
for y in range(scene.height):
 for x in range(scene.width):
  v=scene.getpixel((x,y))
  edge=y%15==0 and walls[y//15][x//30]=='#' and walls[y//15-1][x//30]=='.'
  scene.putpixel((x,y),255 if edge or v>[32,135,170,80][x%2+2*(y%2)] else 0)
scene.convert('1').save(out/'sector.png')
sheet=Image.new('RGBA',(64*8,48*6))
for name,base,count,start in [('cop','4wlk',10,0),('cop','stopped',1,10),('cop','jump_up',1,11),('coptop','4gma',24,12),('ant','awlk',10,36)]:
 archive={n:b for n,t,b in spe('art/'+name)}
 for i in range(count):
  im,cx=bitmap(archive[base if base=='jump_up' else f'{base}{i+1:04}.pcx'],True)
  k=start+i
  sheet.paste(im,(k%8*64+32-cx,k//8*48+47-im.height))
sheet.save(out/'actors-table-64-48.png')
(out/'map.lua').write_text('walls = {\n'+''.join('  "'+r+'",\n' for r in walls)+'}\n')

# Relay hall. The raised decks are two tiles high, within a running jump.
def floor_row(x):
 return 10 if 16<=x<22 or 34<=x<40 or 51<=x<56 else 12

hall=Image.new('L',(1860,240))
relay=[]
for y in range(16):
 row=''
 for x in range(62):
  floor=floor_row(x)
  if x in (0,61) or y<3 or y>floor:
   num=28
  elif y==floor:
   num=26 if x%2 else 47
  elif y==3:
   num=211
  elif x%8 in (0,1):
   num=318 if x%8==0 else 352
  else:
   num=105 if y<8 else 127
  row+='#' if tiles[num][457] else '.'
  hall.paste(bitmap(tiles[num]),(30*x,15*y))
 relay.append(row)
for y in range(240):
 for x in range(1860):
  v=hall.getpixel((x,y))
  edge=y==floor_row(x//30)*15
  hall.putpixel((x,y),255 if edge or v>[45,145,180,90][x%2+2*(y%2)] else 0)
hall.convert('1').save(out/'relay.png')
with (out/'map.lua').open('a') as f:
 f.write('relay = {\n'+''.join('  "'+r+'",\n' for r in relay)+'}\n')
flies=Image.new('RGBA',(48*5,40*2))
for i,(_,_,b) in enumerate(list(spe('art/flyer'))[:10]):
 im,cx=bitmap(b,True)
 flies.paste(im,(i%5*48+(48-im.width)//2,i//5*40+39-im.height))
flies.save(out/'flies-table-48-40.png')

# Locked arena, with one floor and a fixed camera.
arena=Image.new('L',(420,240))
for y in range(16):
 for x in range(14):
  num=28
  if y==11: num=26 if x%2 else 47
  elif 3<=y<=10 and 0<x<13:
   num=211 if y==3 else (318 if x%3==1 else 352 if x%3==2 else 105)
  arena.paste(bitmap(tiles[num]),(x*30,y*15))
arena=arena.crop((10,0,410,240))
for y in range(240):
 for x in range(400):
  v=arena.getpixel((x,y))
  arena.putpixel((x,y),255 if y==165 or v>[60,155,190,105][x%2+2*(y%2)] else 0)
arena.convert('1').save(out/'vault.png')
boss=Image.new('RGBA',(5*144,88))
for i,(_,_,b) in enumerate((entry for entry in spe('art/boss') if entry[1]==21 and entry[0]!='hidden')):
 im,_=bitmap(b,True)
 im=im.resize((im.width*2,im.height*2),Image.NEAREST)
 boss.paste(im,(144*i+(144-im.width)//2,86-im.height))
boss.save(out/'warden-table-144-88.png')
