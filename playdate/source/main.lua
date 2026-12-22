import "map"
local pd,g=playdate,playdate.graphics
pd.display.setRefreshRate(30)
local scenes={assert(g.image.new("sector")),assert(g.image.new("relay")),assert(g.image.new("vault"))}
local flies=assert(g.imagetable.new("flies"))
local warden=assert(g.imagetable.new("warden"))
local boss,station
local shaft,upper,lower=1275,180,375
local gate,switch,kit=1320,1910,1540
local sector,rail=1,false
local frames=assert(g.imagetable.new("actors"))
local tone=pd.sound.synth.new(pd.sound.kWaveSquare)
tone:setVolume(0.12)
local function beep(hz) tone:playNote(hz,0.5,0.065) end
local p,enemies,shots,tick,state
local function reset()
    p={x=110,y=180,vy=0,hp=5,face=1,immune=0,cool=0,ground=true}
    enemies={}
    shots,tick,state={},0,"play"
    boss=nil
    station=sector==1 and {door=0,med=true,notice=0} or nil
    if sector==3 then
        p.x,p.y=68,165
        boss={hp=60,clock=0,low=true,bolts={},flash=0,open=false}
        return
    end
    local wave=sector==1 and {370,620,890,1120,1380,1550,1760}
        or {360,410,570,810,920,1100,1320,1370,1580,1750}
    for _,x in ipairs(wave) do
        local y=180
        if sector==1 and x>1620 then y=165 end
        if sector==2 and (x==570 or x==1100 or x==1580) then y=150 end
        enemies[#enemies+1]={x=x,y=y,hp=3,face=-1}
    end
    if station then
        for _,x in ipairs({1630,1810}) do
            enemies[#enemies+1]={x=x,y=lower,hp=3,face=-1}
        end
    end
    if sector==2 then
        for _,x in ipairs({450,980,1470,1780}) do
            enemies[#enemies+1]={x=x,y=83,hp=2,face=-1,flying=true}
        end
    end
end
reset()
local menu=pd.getSystemMenu()
menu:addMenuItem("Restart sector",reset)
menu:addMenuItem("New run",function() sector=1 rail=false reset() end)
local function swap()
    rail=not rail
    beep(rail and 520 or 240)
end
menu:addMenuItem("Swap weapon",swap)

local function solid(x,y)
    if boss then return x<20 or x>=380 or y<45 or y>=165 end
    if station then
        -- A retractable cover keeps walkers from falling down the lift shaft.
        if x>=1260 and x<1290 and y>=upper and y<upper+6 then return true end
        if x>=gate and x<gate+12 and y>=75 and y<upper-station.door then return true end
    end
    local row=(sector==1 and walls or relay)[1+math.floor(y/15)]
    local i=1+math.floor(x/30)
    return not row or row:sub(i,i)~="."
end
local function blocked(x,y)
    for dx=-6,6,12 do
        if solid(x+dx,y-1) or solid(x+dx,y-14) or solid(x+dx,y-28) then return true end
    end
    return false
end
local function move(a,dx)
    if not blocked(a.x+dx,a.y) then a.x=a.x+dx end
end
local function vertical(a)
    a.vy=math.min(9,a.vy+1)
    local step=a.vy<0 and -1 or 1
    a.ground=false
    for i=1,math.abs(a.vy) do
        if blocked(a.x,a.y+step) then
            a.ground=step==1
            a.vy=0
            break
        end
        a.y=a.y+step
    end
end
local function held(key) return pd.buttonIsPressed(key) and 1 or 0 end
local function damage()
    if p.immune>0 then return end
    p.hp=p.hp-1
    p.immune=32
    beep(52)
    if p.hp==0 then state="SIGNAL LOST" end
end

local function attack()
    boss.clock=boss.clock+1
    boss.flash=math.max(0,boss.flash-1)
    if boss.clock==36 then
        local speed=boss.hp<=30 and 6 or 5
        table.insert(boss.bolts,{x=260,y=boss.low and 154 or 115,speed=speed})
        beep(88)
        boss.open=true
    elseif boss.clock>=84 then
        boss.clock=0
        boss.low=not boss.low
        boss.open=false
    end
    for i=#boss.bolts,1,-1 do
        local b=boss.bolts[i]
        b.x=b.x-b.speed
        if math.abs(b.x-p.x)<12 and b.y>p.y-32 and b.y<p.y+4 then
            damage()
            table.remove(boss.bolts,i)
        elseif b.x<20 then table.remove(boss.bolts,i) end
    end
end

local function landing()
    return station and p.ground and math.abs(p.x-shaft)<=20 and
        (p.y==upper or p.y==lower)
end

local function stationUpdate()
    local s=station
    s.notice=math.max(0,s.notice-1)
    if s.enabled then s.door=math.min(105,s.door+5) end
    if landing() then
        local down=p.y==upper
        if pd.buttonJustPressed(down and pd.kButtonDown or pd.kButtonUp) then
            s.dest=down and lower or upper
            p.x,p.ground,p.vy=shaft,false,0
            beep(220)
        end
    end
    if s.dest then
        p.y=p.y+(s.dest>p.y and 5 or -5)
        if p.y==s.dest then
            p.ground=true
            s.dest=nil
            beep(440)
        end
        return true
    end
    if p.y==lower then
        if math.abs(p.x-kit)<17 and s.med and p.hp<5 then
            p.hp=math.min(5,p.hp+2)
            s.med=false
            s.notice=45
            beep(740)
        end
        if math.abs(p.x-switch)<23 and not s.enabled and pd.buttonJustPressed(pd.kButtonDown) then
            s.enabled=true
            beep(940)
        end
    end
    return false
end

local function update()
    tick=tick+1
    p.immune=math.max(0,p.immune-1)
    p.cool=p.cool-1
    local riding=station and stationUpdate()
    local dx=held(pd.kButtonRight)-held(pd.kButtonLeft)
    p.walk=not riding and dx~=0
    if not riding then
        if p.walk then p.face=dx end
        move(p,dx*4)
        if boss then p.x=math.min(p.x,215) end
        if pd.buttonJustPressed(pd.kButtonB) and p.ground then p.vy=-10 beep(310) end
        vertical(p)
    end
    if not riding and not landing() and not pd.isCrankDocked() and pd.buttonJustPressed(pd.kButtonUp) then swap() end
    local angle=(90-pd.getCrankPosition())%360
    if pd.isCrankDocked() then
        angle=(p.face==1 and 0 or 180)+p.face*45*(held(pd.kButtonUp)-held(pd.kButtonDown))
    end
    p.frame=13+math.floor(angle/15+0.5)%24
    p.ax,p.ay=math.cos(math.rad(angle)),-math.sin(math.rad(angle))
    if held(pd.kButtonA)==1 and p.cool<=0 then
        shots[#shots+1]={x=p.x,y=p.y-19,dx=p.ax*4,dy=p.ay*4,rail=rail}
        p.cool=rail and 15 or 4
        beep(rail and 680 or 125)
    end
    if boss then
        attack()
        if state~="play" then return end
    end
    for i=#shots,1,-1 do
        local b=shots[i]
        for step=1,(b.rail and 8 or 4) do
            b.x,b.y=b.x+b.dx,b.y+b.dy
            if solid(b.x,b.y) or math.abs(b.x-p.x)>360 then b.hit=true break end
            if boss and b.x>=263 and b.y>=101 then
                b.hit=true
                if boss.open then
                    boss.hp=math.max(0,boss.hp-(b.rail and 4 or 1))
                    boss.flash=2
                    if boss.hp==0 then
                        state="MISSION CLEAR"
                        beep(880)
                        return
                    end
                end
                break
            end
            for j=#enemies,1,-1 do
                local a=enemies[j]
                if math.abs(b.x-a.x)<17 and b.y<a.y and b.y>a.y-26 then
                    a.hp=a.hp-(b.rail and 3 or 1)
                    a.flash=3
                    if a.hp<=0 then table.remove(enemies,j) beep(65) end
                    if not b.rail then b.hit=true break end
                end
            end
            if b.hit then break end
        end
        if b.hit then table.remove(shots,i) end
    end
    for _,a in ipairs(enemies) do
        local d=p.x-a.x
        a.face=d>0 and 1 or -1
        a.flash=math.max(0,(a.flash or 0)-1)
        if math.abs(d)<255 and (not station or math.abs(a.y-p.y)<70) then
            if a.flying then
                -- Approach above the decks, then dive into the firing lane.
                if a.y<=144 then a.climbing=false end
                local target=(a.climbing or math.abs(d)>115) and 85 or p.y-6
                local dy=math.max(-3,math.min(3,target-a.y))
                if not blocked(a.x,a.y+dy) then a.y=a.y+dy end
                if math.abs(d)>9 then
                    local before=a.x
                    move(a,a.face*3)
                    if before==a.x then a.climbing=true end
                end
            else
                if math.abs(d)>12 then move(a,a.face*2) end
                a.vy=a.vy or 0
                vertical(a)
            end
            if math.abs(d)<22 and math.abs(a.y-p.y)<24 and p.immune==0 then
                damage()
            end
        end
    end
    if p.x>=1770 and #enemies==0 and (not station or p.y<=upper and station.enabled) then
        state="SECTOR CLEAR"
        beep(880)
    end
end
local function actor(id,a)
    frames:getImage(id):draw(a.x-32,a.y-46,a.face==-1 and g.kImageFlippedX or g.kImageUnflipped)
end
local function label(s,x,y)
    g.setImageDrawMode(g.kDrawModeFillWhite)
    g.drawText(s,x,y)
    g.setImageDrawMode(g.kDrawModeCopy)
end
local function drawBoss()
    if boss.hp==0 then label("VAULT SECURED",220,100) return end
    local pose=1
    if boss.clock>=20 and boss.clock<44 then pose=2+math.floor((boss.clock-20)/6) end
    warden:getImage(pose):draw(243,81,g.kImageFlippedX)
    if boss.flash>0 then g.drawRect(255,90,120,74) end
    g.drawRect(224,55,154,10)
    g.fillRect(226,57,math.ceil(150*boss.hp/60),6)
    if not boss.open then
        g.fillRect(261,98,2,66)
        local y=boss.low and 154 or 115
        for x=26,254,12 do g.fillRect(x,y,4,1) end
    end
    for _,b in ipairs(boss.bolts) do
        g.drawRect(b.x-6,b.y-6,13,13)
        g.fillRect(b.x-3,b.y-3,7,7)
    end
end

local function drawStation()
    local s=station
    for y=upper,lower-10,10 do g.drawRect(shaft-8,y,16,2) end
    g.fillRect(shaft-15,s.dest and p.y or upper,30,3)
    if s.door<105 then
        local h=105-s.door
        g.fillRect(gate,75,12,h)
        g.setColor(g.kColorBlack)
        for y=77,75+h-6,8 do g.fillRect(gate+2,y,8,4) end
        g.setColor(g.kColorWhite)
    end
    label("LIFT",shaft-18,upper-55)
    label("LIFT",shaft+20,lower-45)
    if s.med then
        g.drawRect(kit-10,lower-22,21,21)
        g.fillRect(kit-6,lower-13,13,4)
        g.fillRect(kit-2,lower-18,4,14)
    end
    g.drawRect(switch-10,lower-32,20,32)
    g.fillRect(switch-7,lower-(s.enabled and 13 or 28),14,9)
    label(s.enabled and "ON" or "POWER",switch-30,lower-55)
end

local function stationHint()
    local s=station
    if s.dest then return "Service lift" end
    if landing() then return p.y==upper and "Down  /  Descend" or "Up  /  Return to corridor" end
    if s.notice>0 then return "Health restored" end
    if p.y>upper+80 then
        if s.enabled then return "<<  Return to the lift" end
        if math.abs(p.x-switch)<23 then return "Down  /  Restore power" end
        return "Find the power switch  >>"
    end
    if p.x>1070 and not s.enabled then return "Gate locked   /   Take the lift down" end
    if p.x>1150 and p.x<1320 and s.enabled then return "Gate open  >>" end
end

function pd.update()
    if state=="play" then update()
    elseif pd.buttonJustPressed(pd.kButtonB) then
        if state=="SECTOR CLEAR" then sector=sector+1 rail=true
        elseif state=="MISSION CLEAR" then sector=1 rail=false end
        reset()
        p.frame,p.ax,p.ay=13,1,0
        for _,a in ipairs(enemies) do a.flash=0 end
    end
    local camera=boss and 0 or math.max(0,math.min(1460,p.x-158))
    local scroll=station and math.min(210,math.max(0,p.y-180)) or 0
    if scroll>0 then camera=math.min(1610,math.max(0,p.x-158)) end
    g.setDrawOffset(-camera,-scroll)
    scenes[sector]:draw(0,0)
    g.setColor(g.kColorWhite)
    for _,a in ipairs(enemies) do
        if a.flash==0 and math.abs(a.x-camera-200)<235 then
            if a.flying then
                flies:getImage(1+math.floor(tick/2)%10):draw(a.x-24,a.y-39,
                    a.face==-1 and g.kImageFlippedX or g.kImageUnflipped)
            else
                actor(37+math.floor(tick/2)%10,a)
            end
        end
    end
    if p.immune%4<2 then
        actor(not p.ground and 12 or p.walk and 1+math.floor(tick/2)%10 or 11,p)
        frames:getImage(p.frame):draw(p.x-32,p.y-46)
    end
    for _,b in ipairs(shots) do
        g.fillRect(b.x-2,b.y-1,5,3)
        if b.rail then
            for t=1,5 do g.fillRect(b.x-t*b.dx,b.y-t*b.dy,3,2) end
        end
    end
    g.drawRect(p.x+p.ax*40-3,p.y-22+p.ay*40,6,6)
    if station then drawStation() end
    if boss then drawBoss() else label("EXIT",1770,124) end
    g.setDrawOffset(0,0)
    g.setColor(g.kColorBlack)
    g.fillRect(0,0,400,27)
    g.fillRect(0,210,400,30)
    label("0"..sector.."  /  "..(rail and "RAIL" or "AUTO"),9,4)
    label(boss and "WARDEN" or "HOSTILES  "..#enemies,278,4)
    g.setColor(g.kColorWhite)
    for i=1,5 do
        local draw=i<=p.hp and g.fillRect or g.drawRect
        draw(148+i*16,8,12,10)
    end
    if state=="play" then
        local hint=pd.isCrankDocked() and "Menu: Swap weapon" or "Up: Swap weapon"
        if tick<100 and sector==2 then hint="Checkpoint   /   Relay hall" end
        if boss then
            hint=boss.open and "Shield down   /   Fire!" or
                (boss.low and "Low shot   /   Jump over it" or "High shot   /   Stay grounded")
        elseif #enemies==0 then hint="Sector secure. Reach the exit  >>"
        elseif tick<100 and sector==1 then hint="A  Fire      B  Jump      Crank  Aim"
        elseif p.x>=1770 then hint="Clear remaining hostiles  <<" end
        label(station and stationHint() or hint,12,215)
    else
        local action=state=="SECTOR CLEAR" and (sector==1 and "Enter relay hall" or "Enter vault") or
            state=="MISSION CLEAR" and "New run" or "Retry sector"
        label(state.."    B  "..action,12,215)
    end
end
