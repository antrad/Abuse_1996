from lupa import LuaRuntime
from pathlib import Path
lua=LuaRuntime()
lua.execute("""
local noop=function() end
local image={draw=noop,getImage=function(self,id) assert(id>=1 and id<=46) return self end}
local g={image={new=function() return image end},imagetable={new=function() return image end},
 drawRect=noop,fillRect=noop,setColor=noop,drawText=noop,setImageDrawMode=noop,setDrawOffset=noop}
playdate={graphics=g,display={setRefreshRate=noop},sound={synth={new=function() return {setVolume=noop,playNote=noop} end}},
 getSystemMenu=function() return {addMenuItem=noop} end,
 kButtonRight='r',kButtonLeft='l',kButtonA='a',kButtonB='b',kButtonUp='u',kButtonDown='d',
 buttonIsPressed=function(k) return keys[k] end,buttonJustPressed=function(k) return keys[k] end,
 isCrankDocked=function() return crank==nil end,getCrankPosition=function() return crank or 0 end}
""")
lua.execute(Path('source/map.lua').read_text())
lua.execute(Path('source/main.lua').read_text().replace('import "map"','')+"""
keys={}
for i=0,359 do crank=i playdate.update() end
assert(p.hp==5)
crank=nil
keys.r=true
for i=1,20 do playdate.update() end
keys.r=false
for i=1,300 do playdate.update() end
assert(state=='SIGNAL LOST')
keys.b=true
playdate.update()
assert(p.hp==5 and state=='play')
keys={r=true,a=true}
for i=1,340 do
 keys.b=p.ground and p.x>704 and p.x<750
 playdate.update()
end
assert(p.x<gate and p.x>shaft and solid(gate,160))
keys={l=true}
for i=1,20 do if p.x<=shaft then break end playdate.update() end
keys={d=true}
playdate.update()
keys={}
for i=1,40 do playdate.update() end
assert(p.y==lower and not station.dest)
keys={r=true,a=true}
for i=1,160 do playdate.update() end
assert(math.abs(p.x-switch)<23 and station.med)
keys={d=true}
playdate.update()
assert(station.enabled)
damage()
damage()
assert(p.hp==4)
keys={l=true}
for i=1,160 do playdate.update() end
assert(not station.med and p.hp==5 and station.door==105 and not solid(gate,160))
keys={u=true}
playdate.update()
keys={}
for i=1,40 do playdate.update() end
assert(p.y==upper and not station.dest)
keys={r=true,a=true}
for i=1,200 do
 keys.b=p.ground and p.x>1574 and p.x<1620
 playdate.update()
 if state=='SECTOR CLEAR' then break end
end
print(state,p.x,p.y,#enemies,p.hp)
assert(state=='SECTOR CLEAR')
keys={b=true}
playdate.update()
assert(sector==2 and rail and #enemies==14)
keys={r=true}
for i=1,40 do playdate.update() end
keys={}
for i=1,400 do playdate.update() end
assert(state=="SIGNAL LOST")
keys={b=true}
playdate.update()
assert(sector==2 and p.hp==5 and #enemies==14)
crank=90
keys={u=true}
playdate.update()
assert(not rail)
playdate.update()
assert(rail)
crank=nil
keys={r=true,a=true}
for i=1,1800 do
 local nearest,dist=nil,195
 for _,a in ipairs(enemies) do
  local range=math.abs(a.x-p.x)
  if range<dist then nearest,dist=a,range end
 end
 keys.r=true
 crank=90
 if nearest then
  crank=90+math.deg(math.atan(nearest.y-12-(p.y-19),nearest.x-p.x))
  keys.r=dist>115 or i%100>65
 end
 keys.b=p.ground and ((p.x>434 and p.x<480) or (p.x>974 and p.x<1020) or (p.x>1484 and p.x<1530))
 playdate.update()
 if state~='play' then break end
end
print(state,p.x,p.y,#enemies,p.hp)
for _,a in ipairs(enemies) do print(a.x,a.y,a.flying) end
assert(state=='SECTOR CLEAR')
keys={b=true}
crank=nil
playdate.update()
assert(sector==3 and boss.hp==60 and rail)
keys={a=true}
for i=1,30 do playdate.update() end
assert(boss.hp==60)
keys={}
for i=1,900 do playdate.update() end
assert(state=='SIGNAL LOST')
keys={b=true}
playdate.update()
assert(sector==3 and p.hp==5 and boss.hp==60)
keys={a=true}
for i=1,1200 do
 local bolt=boss.bolts[1]
 keys.b=bolt and bolt.y==154 and bolt.x-p.x<52 and bolt.x>p.x and p.ground
 playdate.update()
 if state~='play' then break end
end
print(state,boss.hp,p.hp,tick)
assert(state=='MISSION CLEAR' and p.hp==5)
keys={b=true}
playdate.update()
assert(sector==1 and not rail and #enemies==9 and station.med and not station.enabled)
""")
