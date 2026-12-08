
Option Explicit
Randomize
dim b2son:b2son=0 'set to 1 to turn On b2s
DIM DESKTOPON: DESKTOPON=0 ' 1to turn on desktop message boxes
Const FreePlay = 1 ' 1 = free play (no credits needed), 0 = coin play


'///////////////////////////////////////////////
'Forrest Gump by Jagandy82 - Based on Terminator 1 TBA Edition by Ivantba & Lodger
'Version 3.1.0 - added rolling ball sounds, callouts (embedded), SSF positional sound,
'                Fleep mechanical sounds and nFozzy flipper/rubber physics
Const TableScriptVersion = "3.1.0"


'****** PuP Variables ******

Dim usePUP: Dim cPuPPack: Dim PuPlayer: Dim PUPStatus: PUPStatus=false ' dont edit this line!!!

'*************************** PuP Settings for this table ********************************

usePUP   = true               ' enable Pinup Player functions for this table
cPuPPack = "Forrest"

Sub PuPStart(cPuPPack)
    If PUPStatus=true then Exit Sub
    If usePUP=true then
        Set PuPlayer = CreateObject("PinUpPlayer.PinDisplay")
        If PuPlayer is Nothing Then
            usePUP=false
            PUPStatus=false
        Else
            PuPlayer.B2SInit "",cPuPPack 'start the Pup-Pack
            PUPStatus=true
        End If
    End If
End Sub

Sub pupevent(EventNum)
    FGCallout EventNum
    if (usePUP=false or PUPStatus=false) then Exit Sub
    PuPlayer.B2SData "E"&EventNum,1 
End Sub

'************ PuP-Pack Startup **************

PuPStart(cPuPPack)

dim dmdon:dmdon=1 'NOT USED
dim controller

dim rolloverwait
DIM BALLSINPLAY:BALLSINPLAY=0
dim ball
dim balls
	balls=2 'adjust to change # of balls (2 is 3, 4 is 5)
dim player
dim players
dim score(4)
dim bonus(4)
dim credits
dim gameinprogress
dim tilt
dim tiltcount
DIM POINTS

dim awarda
dim awardb
dim awardc
dim AwardD
dim bonuscounter
dim a, b, c, d, e, f, g 
dim bonuspoints
dim bonuscounterb



dim bonusvaluecounter

 
dim gamevars(4, 99)
dim switches(4, 99)

dim giset
giset=array()

sub gion()
for a=0 to 25 
'GIset(a).state=1
Next
end Sub

sub gioff()
for a=0 to 25 
'GIset(a).state=0
Next

end sub

'PlaySound "Intro 1",-0
'PlaySound "Intro 2",-0

sub table1_init()
lightseq1.Play SeqCircleInOn,50,999999
insertlightsoff
post1.isdropped=1
post2.isdropped=1
playsound "solenoidon"
gioff
DESKTOPBOXES
launchb2sserver
ball=0
credits=0
a=0
	for a=1 to 4
		score(a)=0 'sets all player scores and bonuses to 0
		bonus(a)=0
	next

gameinprogress=false 'tells the game is not underway
tilt=false
tiltcount=0
gamespecificinit 'launches game specific init (non template)
leftstripoff
rightstripoff
end sub
dim ultradmd


SUB DESKTOPBOXES()
IF DESKTOPON=0 THEN
balltextbox1.VISIBLE=0
BALLVAR.VISIBLE=0
ofbox.VISIBLE=0
of3.VISIBLE=0
ofbox2.VISIBLE=0
playersvarbox.VISIBLE=0
ballvar1.VISIBLE=0
Currentplayer.VISIBLE=0
tiltbox.VISIBLE=0
playertextbox.VISIBLE=0
playervartextbox.VISIBLE=0
STATUSBOX.VISIBLE=0
score1.VISIBLE=0
score2.VISIBLE=0
score3.VISIBLE=0
score4.VISIBLE=0
END IF
END SUB


Sub LoadUltraDMD
if dmdon=1 then
    Set UltraDMD = CreateObject("UltraDMD.DMDObject")
    If UltraDMD is Nothing Then
        MsgBox "No UltraDMD found.  This table MAY run without it."
        Exit Sub
    End If

    UltraDMD.Init
    If Not UltraDMD.GetMajorVersion = 1 Then
        MsgBox "Incompatible Version of UltraDMD found."
        Exit Sub
    End If

    If UltraDMD.GetMinorVersion < 1 Then
        MsgBox "Incompatible Version of UltraDMD found. Please update to version 1.1 or newer."
        Exit Sub
    End If

    Dim fso
    Set fso = CreateObject("Scripting.FileSystemObject")
    Dim curDir
    curDir = fso.GetAbsolutePathName(".")
    UltraDMD.SetProjectFolder curDir & "Forrest Gump.UltraDMD"
end if
End Sub



sub gamespecificinit()

'PlayTableMusic 1
if dmdon=1 Then
loadultradmd
'resetdroptargets

end if
post1.isdropped=1
post2.isdropped=1
playsound "solenoidon"
for a=1 to 4 
	for b=0 to 99
		gamevars(a,b)=0
		switches(a,b)=0
	Next
gamevars(a,4)=1
gamevars(player,67)=2
gamevars(player,68)=3
gamevars(player,69)=4
next
lightseq1.Play SeqCircleInOn,50,999999
end sub



sub addcredit()
credits=credits+1
if credits >=20 then
credits=20
end if
updatedisplays
updateb2s
'playsound "knock"
end sub


sub launchb2sserver()
if b2son=1 then
 Set Controller = CreateObject("B2S.Server")
 Controller.B2SName = "Forrest Gump"  ' *****!!!!This must match the name of your directb2s file!!!!
 Controller.Run()
end if
end sub

sub updatedisplays()
TEXTBOX3.TEXT=BALLSINPLAY
ballvar.text= ball+1
Currentplayer.text=player
playervartextbox.text=player
playersvarbox.text=players

if gameinprogress=false then
statusbox.text="Terminated"
elseif gameinprogress=true then
statusbox.text="The Terminator"
end if
of3.text=balls+1
if tilt=true then
tiltbox.text="tilt"
else
tiltbox.text=""
end if
score1.text=score(1)
score2.text=score(2)
score3.text=score(3)
score4.text=score(4)

updateb2s
end sub

sub updateb2s()
dmdscore
'if b2son=1 then
'Controller.B2SSetScore 1, Score(1)
'controller.B2SSetScore 2, Score(2)
'Controller.B2SSetScore 3, Score(3)
'Controller.B2SSetScore 4, Score(4)
'Controller.B2SSetScore 5, player 
'Controller.B2SSetScore 6, players
'Controller.B2SSetScore 7, (ball+1)
'Controller.B2SSetScore 8, credits  
'if tilt=true then
''Controller.B2SSettilt 33,1'else
''Controller.B2SSettilt 33,0
'end if
'if gameinprogress=true then
'Controller.B2SSetgameover 35,0'
'else
'Controller.B2SSetgameover 35,1

'end if
 
'END IF
end sub

sub newgame()
gion
if gameinprogress=false and (credits >0 or FreePlay=1) then
if b2son=1 Then
'Controller.B2SSetgameover 35,0
end if
gameinprogress=true
awarda=true
awardb=true
awardc=true
AwardD=true
bonuspoints=0
tilt=false
tiltcount=0
	if FreePlay=0 then credits=credits-1
	player=1
	players=1
	ball=0
	a=0
	for a=1 to 4
		score(a)=0 'sets all player scores and bonuses to 0
		bonus(a)=0
		next
gamespecific_gamestart

troughrelease
shootagaintimertrig	

elseif gameinprogress=true and players <4 and ball=0 and (credits >0 or FreePlay=1) then
	if FreePlay=0 then credits=credits-1
	players=players+1
end if
updatedisplays

end sub

sub gamespecific_gamestart()
playintro
pupevent 800
dmdmessages 99
lightseq1.stopPlay
PlayTableMusic 2
for a=1 to 4 
	for b=0 to 99
		gamevars(a,b)=0
		switches(a,b)=0
		
		
	Next
gamevars(player,4)=1
next
updateinsertlights
lightswitch=0
updatellight
Kicker3.enabled=0
Kicker1.enabled=0

kickbacklight.state=0
kickbacklight1.state=0

toggleramp 0
for c=1 to 4
gamevars(c,51)=21
gamevars(c,52)=22
gamevars(c,53)=23
gamevars(c,67)=2
gamevars(c,68)=3
gamevars(c,69)=4
next
end sub





sub troughrelease()'sub creates and kicks ball into plunger lane
playmechsound 8
ballrelease.createball
BALLSINPLAY=BALLSINPLAY+1
troughtimer.enabled=1
end sub

sub troughtimer_timer()
ballrelease.kick -90,20
troughtimer.enabled=0
end sub




Sub Table1_KeyDown(ByVal keycode)
If PostItHighScoreCheck(keycode) then Exit Sub
if keycode=51 then 'comma

end if
if keycode= 31 then 'S
'toggleramp 0
'TARGET1_HIT
advancertargets
end if
if keycode= 32 then'D
toggleramp 1
'TARGET2_HIT
SWITCHES(PLAYER,55)=1
end if
if keycode= 33 then 'F
'rt1_Hit
'flashertrig1
Trigger1_HIT
end if
if keycode= 34 then 'G
'rt2_Hit
flashertrig2
end if
if keycode= 35 then 'H
'rt3_Hit
rt1_Hit
end if
if keycode= 36 then 'J
'flashertrig4
rt2_Hit
end if
if keycode= 37 then 'K
rt3_Hit
end if
if keycode= 38 then 'L
posttoggle
end if


if keycode= 18 then'e
SWITCHES(PLAYER,1)=1
SWITCHES(PLAYER,2)=1
SWITCHES(PLAYER,3)=1
SWITCHES(PLAYER,4)=1
SWITCHES(PLAYER,5)=1
updatespeciallights

'trigtimer1
'advancebonus
'flashertrig1
end if
if keycode= 19 then'r
'Target6_Hit
flashertrig2
end if

if keycode= 20 then't
'Target7_Hit
flashertrig3
end if
if keycode= 21 then'y
flashertrig4
end if
if keycode= 22 then'u
test1

end if
if keycode= 23 then'i
'arrowhitf
'target6_hit
end if
if keycode=24 then'o
'saucer
end if

	If keycode = PlungerKey Then
		Plunger.PullBack
		SoundPlungerPull

	End If
 If  Keycode = AddCreditKey Then 
addcredit
SoundCoinIn
waitforcoin.enabled=1

end if

If keycode = RightMagnaSave Then 
		:pupevent 816
End If
If keycode = LeftMagnaSave Then 
		:pupevent 816
End If

  If Keycode = StartGameKey Then 
		SoundStartButton
		newgame
		pupevent 800
 End If   

	If keycode = LeftFlipperKey and tilt=false and gameinprogress=true Then
		FlipperActivate LeftFlipper, LFPress
		LF.Fire
		If LeftFlipper.currentangle < LeftFlipper.endangle + ReflipAngle Then
			RandomSoundReflipUpLeft
		Else
			SoundFlipperUpAttackLeft
			RandomSoundFlipperUpLeft
		End If
		'lowertriggerdec
incurvalue
	End If
    
	If keycode = RightFlipperKey and tilt=false and gameinprogress=true Then
		FlipperActivate RightFlipper, RFPress
		RF.Fire
		If RightFlipper.currentangle > RightFlipper.endangle - ReflipAngle Then
			RandomSoundReflipUpRight
		Else
			SoundFlipperUpAttackRight
			RandomSoundFlipperUpRight
		End If
		'lowertriggerinc
decurvalue
	End If
    
 If  Keycode = LeftTiltKey Then      'Left shake.
     SoundNudgeLeft
	 Nudge 90, 2                     'Degree of shake and strength.
     Bump                            'Call the Bump sub.
 End If    
 If  Keycode = RightTiltKey Then     'Right shake.
     SoundNudgeRight
	 Nudge 270, 2                    'Degree of shake and strength.
     Bump                            'Call the Bump sub.
 End If    
 If  Keycode = CenterTiltKey Then    'Center shake.
     SoundNudgeCenter
	 Nudge 0, 2                      'Degree of shake and strength.
     Bump                            'Call the Bump sub.
 End If



end sub

Sub Table1_KeyUp(ByVal keycode)

	If keycode = PlungerKey Then
		Plunger.Fire
		SoundPlungerRelease
	End If
    
	If keycode = LeftFlipperKey Then
		FlipperDeactivate LeftFlipper, LFPress
		LeftFlipper.RotateToStart
		If LeftFlipper.currentangle < LeftFlipper.startAngle - 5 Then RandomSoundFlipperDownLeft
		FlipperLeftHitParm = FlipperUpSoundLevel
	End If
    
	If keycode = RightFlipperKey Then
		FlipperDeactivate RightFlipper, RFPress
		RightFlipper.RotateToStart
		If RightFlipper.currentangle > RightFlipper.startAngle + 5 Then RandomSoundFlipperDownRight
		FlipperRightHitParm = FlipperUpSoundLevel
	End If

End Sub




Sub Drain_Hit()
if shootagaincounter>0 Then 
shootagaincounter=0
shootagaintimer.enabled=0
:pupevent 810  
updateextraball
	DRAIN.DESTROYBALL
	BALLSINPLAY=BALLSINPLAY-1
	RandomSoundDrain
	Kicker5.ENABLED=1
	troughrelease
dmdmessages 8
flashertrig1
flashertrig2
flashertrig3
flashertrig4
flashertrig5
Else

IF BALLSINPLAY>1 Then
DRAIN.DESTROYBALL
BALLSINPLAY=BALLSINPLAY-1
RandomSoundDrain

ELSE :pupevent 801
RandomSoundDrain
PLAYFX 13
RESETCOMBOTRIG
downwardstrobetrig
if gameinprogress=false then
Drain.DestroyBall
BALLSINPLAY=BALLSINPLAY-1
'elseif shootagain.state=1 and tilt=false then
'	shootagain.state=0
'	Drain.DestroyBall
'	troughrelease
'	updatedisplays

else 
'drainprocessing=true
	bonuscheck
'PlayTableMusic 1
'	if shootagain.state=1 and tilt=true then
'		shootagain.state=0
'	end if
end if
END IF
end If
end sub

sub bonuscheck()
if tilt=false then
	runbonus
'nextball
else
	nextball
end if
end sub

sub runbonus()
awardbonus ' includes link to nextball after the award is processed and sees that drainprocessing is occurring

end sub
dim countercomplete

sub awardbonus()
if tilt=false and gamevars(player, 4)>0 Then
countercomplete=0
gamevars(player,26)=gamevars(player,4) '26 becomes a copy of the bonus
countdown.enabled=1
Else
nextball
end If
end sub


sub countdown_timer()

if countercomplete=0 then 
		
			if gamevars(player,4)>0 Then 'if the bonus i
				gamevars(player,4)=gamevars(player,4)-1
				addscore 1000

								updatebonuslights
			end if

			if gamevars(player,4)=0 Then
					if gamevars(player,1)>0 then
						gamevars(player,1)=gamevars(player,1)-1
						
						gamevars(player,4)=gamevars(player,26)
						updatebonuslights
					end if

					if gamevars(player,1)=0 and gamevars(player, 4)=0 Then
						countercomplete=1
						
					end if
			end if 
playfx 19

else 
updatebonuslights
countdown.enabled=0
countercomplete=1
nextball
end if
end Sub

sub timersoff()
rightinlanetimer.enabled=0
leftinlanetimer.enabled=0
Light16.state=0
Light28.state=0
leftinlanecounter=0
end Sub



sub nextball()
'PlayTableMusic 2
tilt=false


OUTOFSERVICETIMER.ENABLED=0
if switches(player,10)=0 then
	
	player=player+1
		if player>players then
			player=1
			ball=ball+1
		end if

		if ball>balls then
			gameover
		else
			Drain.DestroyBall
			BALLSINPLAY=BALLSINPLAY-1
			troughrelease
			end if
elseif switches (player,10)=1 then 'if extraballis on
	'playsound "knock"
dmdmessages 4
'	switches(player, 10)=0
			Drain.DestroyBall
			BALLSINPLAY=BALLSINPLAY-1
	troughrelease

end if
post1.isdropped=1
post2.isdropped=1
playsound "solenoidon"

resetnextball
	for b=0 to 50
		gamevars(player,b)=0
		switches(player,b)=0
		

	Next
gamevars(player,4)=1
gamevars(player,67)=2
gamevars(player,68)=3
gamevars(player,69)=4
timersoff
Kicker3.enabled=0
Kicker1.enabled=0
kickbacklight.state=0
kickbacklight1.state=0
shootagaintimertrig
updatedisplays
updateinsertlights

end sub

sub resetnextball()
lightseq1.stopPlay
	for a= 0 to 49
gamevars(player,a)=0
switches(player,a)=0


		next
gamevars(player,67)=2
gamevars(player,68)=3
gamevars(player,69)=4

gamevars(player,4)=1
toggleramp 0
updateinsertlights
end sub






sub gameover()
:pupevent 803
PlayTableMusic 3
gosound
dmdmessages 2
	Drain.DestroyBall
BALLSINPLAY=BALLSINPLAY-1
post1.isdropped=1
post2.isdropped=1
playsound "solenoidon"
rightinlanetimer.enabled=0
light28.state=0

toggleramp 0
gioff
gameinprogress=false
playsound "bdrain"
ball=0
player=1
players=1
updatedisplays
GAMEOVERWAIT.ENABLED=1

'CheckNewHighScorePostIt1Player Score(1) '1 player table
CheckNewHighScorePostIt4Player Score(1), Score(2), Score(3), Score(4) '4 player table
end sub

SUB GAMEOVERWAIT_TIMER()
GAMEOVERWAIT.ENABLED=0
lightseq1.Play SeqCircleInOn,50,999999
END SUB
Sub AddScore(Points) 'adapted from itchigo's template
 IF TILT=FALSE THEN 
Select Case Player
 Case 1: Score(1)=Score(1) + Points*(1)
	     
     
         
 Case 2: Score(2)=Score(2) + Points*(1)
	    
       
 Case 3: Score(3)=Score(3) + Points*(1)
	    

 Case 4: Score(4)=Score(4) + Points*(1)
	     
updateb2s     
 
End Select
end if

 If  SCORE(1)=> 950000 And AwardA=True Then 'Set this number for your replay.     
Addcredit                       'Call the sub.
     AwardA=False                    'Turn off the "Trigger".
KnockerSolenoid
     'Controller.B2SSetscore 6,Credits
 End If 
 If  SCORE(2)=> 950000 And AwardB=True Then 'Set this number for your replay.
     Addcredit                       'Call the sub.
     AwardB=False                    'Turn off the "Trigger".
		KnockerSolenoid
     'Controller.B2SSetscore 6,Credits
 End If 
 If  SCORE(3)=> 950000 And AwardC=True Then 'Set this number for your replay.
     Addcredit                       'Call the sub.
     AwardC=False                    'Turn off the "Trigger".
KnockerSolenoid
     'Controller.B2SSetscore 6,Credits
 End If 
 If  SCORE(4)=> 950000 And AwardD=True Then 'Set this number for your replay.
     Addcredit                       'Call the sub.
     AwardD=False
KnockerSolenoid
                    'Turn off the "Trigger".
     'Controller.B2SSetscore 6,Credits
 End If 
'OnScoreboardChanged for dbs
updatedisplays
 End Sub
'dim bonuslightarray

'bonuslightarray=array(b1l,b2l,b3l,b4,b5,b6,b7,b8,b9)

'sub bonuslightsoff()
'for c=0 to 8
'bonuslightarray(c).state=0
'Next 
'b10.state=0
'b20.state=0
'b30.state=0

'end Sub


sub addbonus(bonuspoints)
bonuscounterb=Bonuscounterb+bonuspoints
if bonuscounterb>29 then
bonuscounterb=29
else
'playsound "blip
playfx 19

end if
if bonuscounterb=29 then
l4.state=1
end if

updatebonusdisplay
end sub
















Sub Bump()
 If  gameInProgress = True And Tiltcount < 3 Then'If the game is In Progress and not tilted then each time you "shake" the game
     Tiltcount = Tiltcount + 1               'add 1 to the tiltcount while starting the timer.
     TiltTimer.Enabled=True
 End If
 If  Tiltcount > 2 Then              'If the tiltcount (times you've shaken the game) reaches 3 then the game tilts.
if tilt=false then
playsound "bdrainlow"  
end if
   
Tilt = True                      '(Before the timer has reset).
 End If    
 If  Tilt= True Then                 'If you've tilted the game do this.     
     LeftFlipper.RotateToStart       'If the game is tilted then reset the flippers.
     RandomSoundFlipperDownLeft         'Play the sound.
     RightFlipper.RotateToStart      'If the game is tilted then reset the flippers.
     RandomSoundFlipperDownRight         'Play the sound.
     BonusCounter=0                  'If the game is tilted then reset the bonus to 0.
updatedisplays
'OUTOFSERVICE
' For Each Obj in TiltedLights:Obj.State = 0:Next'If the game is tilted turn off all lights in this collection.
 'For Each Obj in TiltedObjects:Obj.disabled = True: Next'If the game is tilted disable all these objects in this collection.          
     'Controller.B2SSetTilt 33,1
 End If 
 End Sub
   
 Sub TiltTimer_Timer
     TiltTimer.Enabled = False       'Turn off/reset the timer.
 If  Tiltcount=3 Then                'If the tilt count reches 3 then the game is tilted,
     Tilt = True                     'We have tilted the game.
		gioff
 Else                             
     Tiltcount = 0                   'Else tilt count is 0 and reset the tilt timer.
 End If
 End Sub
 





















Const cGameName = "romName"

On Error Resume Next
ExecuteGlobal GetTextFile("controller.vbs")
If Err Then MsgBox "Can't open controller.vbs"
On Error Goto 0

'************************************************
'************************************************
'************************************************
'************************************************
'************************************************


'************************************************
'************************************************
'************************************************
'************************************************
'************************************************


'**********Sling Shot Animations
' Rstep and Lstep  are the variables that increment the animation
'****************


' *********************************************************************
'                      Supporting Ball & Sound Functions
' *********************************************************************

Function Vol(ball) ' Calculates the Volume of the sound based on the ball speed
    Vol = Csng(BallVel(ball) ^2 / 2000)
End Function

Function Pan(ball) ' Calculates the pan for a ball based on the X position on the table. "table1" is the name of the table
    Dim tmp
    tmp = ball.x * 2 / table1.width-1
    If tmp > 0 Then
        Pan = Csng(tmp ^10)
    Else
        Pan = Csng(-((- tmp) ^10) )
    End If
End Function

Function Pitch(ball) ' Calculates the pitch of the sound based on the ball speed
    Pitch = BallVel(ball) * 20
End Function

Function BallVel(ball) 'Calculates the ball speed
    BallVel = INT(SQR((ball.VelX ^2) + (ball.VelY ^2) ) )
End Function

'**********************
' Ball Collision Sound
'**********************

Sub OnBallBallCollision(ball1, ball2, velocity)
    PlaySound FleepPick(SndBallCollide), 0, Csng(velocity) ^2 / 200 * BallWithBallCollisionSoundFactor * VolumeDial, AudioPan(ball1), 0, Pitch(ball1), 0, 0, AudioFade(ball1)
End Sub
' *********************************************************************
'  ROLLING BALL SOUNDS (added)
'  Uses the existing RollingTimer (10 ms) and Fleep's roll and drop
'  sounds (GUMP_BallRoll_0..4, GUMP_Ball_Bounce_Playfield_*).
' *********************************************************************

Const tnob = 5            ' max balls with their own rolling sound (GUMP_BallRoll_0..4)
Const RollingVolume = 1   ' 0..1 overall rolling volume
Dim rolling(5), DropCount(5)

Sub InitRolling
    Dim i
    For i = 0 To tnob
        rolling(i) = False
        DropCount(i) = 0
    Next
End Sub
InitRolling

Function AudioFade(ball) ' front/back fade for 4-channel / SSF setups
    Dim tmp
    tmp = ball.y * 2 / table1.height - 1
    If tmp > 0 Then
        AudioFade = Csng(tmp ^10)
    Else
        AudioFade = Csng(-((- tmp) ^10))
    End If
End Function

' *********************************************************************
'  SSF / POSITIONAL SOUND HELPERS (added)
'  Pan = left/right, AudioFade = front/rear. With VPX sound output set
'  to 4-channel / SSF, sounds come from where they happen on the table.
' *********************************************************************

Function AudioPan(obj) ' left/right position of any table object or ball
    Dim tmp
    tmp = obj.x * 2 / table1.width - 1
    If tmp > 0 Then
        AudioPan = Csng(tmp ^10)
    Else
        AudioPan = Csng(-((- tmp) ^10))
    End If
End Function

Sub PlaySoundAt(snd, obj)
    PlaySound snd, 0, 1, AudioPan(obj), 0, 0, 0, 1, AudioFade(obj)
End Sub

Sub PlaySoundAtVol(snd, obj, vol)
    PlaySound snd, 0, vol, AudioPan(obj), 0, 0, 0, 1, AudioFade(obj)
End Sub

Sub PlaySoundAtBallVol(snd, vol)
    PlaySound snd, 0, vol, AudioPan(ActiveBall), 0, 0, 0, 1, AudioFade(ActiveBall)
End Sub

' For sounds that may fire with or without a ball event (timers):
' positions on the active ball when there is one, otherwise plays centred.
Sub PlaySoundAtBallSafe(snd)
    Dim p, f
    On Error Resume Next
    p = AudioPan(ActiveBall)
    f = AudioFade(ActiveBall)
    If Err.Number <> 0 Then
        Err.Clear
        On Error Goto 0
        PlaySound snd
        Exit Sub
    End If
    On Error Goto 0
    PlaySound snd, 0, 1, p, 0, 0, 0, 1, f
End Sub

' *********************************************************************
'  FLEEP MECHANICAL SOUNDS + NFOZZY PHYSICS (added, 3.0.0)
'  Sounds recorded by Fleep (from Theatre of Magic 2.x by Fleep,
'  Rothbauerw, 3rdaxis and Skitso). Flipper and rubber physics by nFozzy.
'  Positional playback uses AudioPan/AudioFade above, so it works with SSF.
' *********************************************************************

'///////////////////////  SOUND LEVELS  ///////////////////////
Dim VolumeDial : VolumeDial = 0.8                 ' overall mechanical sound volume, 0..1
Dim RollingSoundFactor : RollingSoundFactor = 1.1
Dim FlipperUpAttackMinimumSoundLevel : FlipperUpAttackMinimumSoundLevel = 0.010
Dim FlipperUpAttackMaximumSoundLevel : FlipperUpAttackMaximumSoundLevel = 0.635
Dim FlipperUpSoundLevel : FlipperUpSoundLevel = 1.0
Dim FlipperDownSoundLevel : FlipperDownSoundLevel = 0.45
Dim FlipperLeftHitParm : FlipperLeftHitParm = FlipperUpSoundLevel
Dim FlipperRightHitParm : FlipperRightHitParm = FlipperUpSoundLevel
Dim SlingshotSoundLevel : SlingshotSoundLevel = 0.95
Dim BumperSoundFactor : BumperSoundFactor = 4.25
Dim KnockerSoundLevel : KnockerSoundLevel = 1
Dim BallWithBallCollisionSoundFactor : BallWithBallCollisionSoundFactor = 3.2
Dim BallBouncePlayfieldSoftFactor : BallBouncePlayfieldSoftFactor = 0.025
Dim BallBouncePlayfieldHardFactor : BallBouncePlayfieldHardFactor = 0.025
Dim GateSoundLevel : GateSoundLevel = 0.5
Dim TargetSoundFactor : TargetSoundFactor = 0.0025
Dim SpinnerSoundLevel : SpinnerSoundLevel = 0.002
Dim RolloverSoundLevel : RolloverSoundLevel = 0.25
Dim RubberStrongSoundFactor : RubberStrongSoundFactor = 0.055
Dim RubberWeakSoundFactor : RubberWeakSoundFactor = 0.075
Dim RubberFlipperSoundFactor : RubberFlipperSoundFactor = 0.075
Dim MetalImpactSoundFactor : MetalImpactSoundFactor = 0.075
Dim DrainSoundLevel : DrainSoundLevel = 0.8
Dim BallReleaseSoundLevel : BallReleaseSoundLevel = 1
Dim KickoutSoundLevel : KickoutSoundLevel = 0.8
Dim PlungerReleaseSoundLevel : PlungerReleaseSoundLevel = 1
Dim PlungerPullSoundLevel : PlungerPullSoundLevel = 1
Dim CoinSoundLevel : CoinSoundLevel = 1
Dim NudgeSoundLevel : NudgeSoundLevel = 1
Dim StartButtonSoundLevel : StartButtonSoundLevel = 0.1

'///////////////////////  POSITIONAL PLAYBACK  ///////////////////////
Sub PlaySoundAtLevelStatic(snd, aVol, tableobj)
    PlaySound snd, 0, aVol * VolumeDial, AudioPan(tableobj), 0, 0, 0, 0, AudioFade(tableobj)
End Sub

Sub PlaySoundAtLevelActiveBall(snd, aVol)
    PlaySound snd, 0, aVol * VolumeDial, AudioPan(ActiveBall), 0, 0, 0, 0, AudioFade(ActiveBall)
End Sub

Sub PlaySoundAtLevelExistingActiveBall(snd, aVol)
    PlaySound snd, 0, aVol * VolumeDial, AudioPan(ActiveBall), 0, 0, 1, 0, AudioFade(ActiveBall)
End Sub

Sub PlaySoundAtLevelBall(snd, aVol, aBall)
    PlaySound snd, 0, aVol * VolumeDial, AudioPan(aBall), 0, 0, 0, 0, AudioFade(aBall)
End Sub

' positions on the active ball when there is one (hit events), otherwise centred
Sub PlaySoundAtLevelBallSafe(snd, aVol)
    Dim p, f
    On Error Resume Next
    p = AudioPan(ActiveBall)
    f = AudioFade(ActiveBall)
    If Err.Number <> 0 Then
        Err.Clear
        On Error Goto 0
        PlaySound snd, 0, aVol * VolumeDial
        Exit Sub
    End If
    On Error Goto 0
    PlaySound snd, 0, aVol * VolumeDial, p, 0, 0, 0, 0, f
End Sub

Function FleepPick(arr)
    FleepPick = arr(Int(Rnd * (UBound(arr) + 1)))
End Function

Function FleepVol(ball) ' Fleep's volume curve (ball speed squared)
    FleepVol = Csng(BallVel(ball) ^2)
End Function

Function FleepVolZ(ball) ' volume from the ball's drop speed
    FleepVolZ = Csng(ball.VelZ ^2)
End Function

Function VolPlayfieldRoll(ball)
    VolPlayfieldRoll = RollingSoundFactor * 0.0005 * Csng(BallVel(ball) ^3)
End Function

Function PitchPlayfieldRoll(ball)
    PitchPlayfieldRoll = BallVel(ball) ^2 * 15
End Function

Function RndNum(min, max)
    RndNum = Rnd() * (max - min) + min
End Function

'///////////////////////  SOUND SETS  ///////////////////////
Dim SndFlipUpL : SndFlipUpL = Array("GUMP_Calle_Flipper_L01","GUMP_Calle_Flipper_L02","GUMP_Calle_Flipper_L07","GUMP_Calle_Flipper_L08","GUMP_Calle_Flipper_L09","GUMP_Calle_Flipper_L10","GUMP_Calle_Flipper_L12","GUMP_Calle_Flipper_L14","GUMP_Calle_Flipper_L18","GUMP_Calle_Flipper_L20","GUMP_Calle_Flipper_L26")
Dim SndFlipUpR : SndFlipUpR = Array("GUMP_Calle_Flipper_R01","GUMP_Calle_Flipper_R02","GUMP_Calle_Flipper_R03","GUMP_Calle_Flipper_R04","GUMP_Calle_Flipper_R05","GUMP_Calle_Flipper_R06","GUMP_Calle_Flipper_R07","GUMP_Calle_Flipper_R08","GUMP_Calle_Flipper_R09","GUMP_Calle_Flipper_R10","GUMP_Calle_Flipper_R11")
Dim SndReflipL : SndReflipL = Array("GUMP_Calle_ReFlip_L01","GUMP_Calle_ReFlip_L02","GUMP_Calle_ReFlip_L03")
Dim SndReflipR : SndReflipR = Array("GUMP_Calle_ReFlip_R01","GUMP_Calle_ReFlip_R02","GUMP_Calle_ReFlip_R03")
Dim SndFlipDownL : SndFlipDownL = Array("WD_GUMP_Flipper_Left_Down_1_Bass","WD_GUMP_Flipper_Left_Down_2_Bass","WD_GUMP_Flipper_Left_Down_3_Bass","WD_GUMP_Flipper_Left_Down_4_Bass","WD_GUMP_Flipper_Left_Down_5_Bass","WD_GUMP_Flipper_Left_Down_6_Bass","WD_GUMP_Flipper_Left_Down_7_Bass")
Dim SndFlipDownR : SndFlipDownR = Array("WD_GUMP_Flipper_Right_Down_1_Bass","WD_GUMP_Flipper_Right_Down_2_Bass","WD_GUMP_Flipper_Right_Down_3_Bass","WD_GUMP_Flipper_Right_Down_4_Bass","WD_GUMP_Flipper_Right_Down_5_Bass","WD_GUMP_Flipper_Right_Down_6_Bass","WD_GUMP_Flipper_Right_Down_7_Bass","WD_GUMP_Flipper_Right_Down_8_Bass")
Dim SndRubberFlipper : SndRubberFlipper = Array("GUMP_Rubber_Flipper_Normal_1","GUMP_Rubber_Flipper_Normal_2","GUMP_Rubber_Flipper_Normal_3","GUMP_Rubber_Flipper_Normal_4","GUMP_Rubber_Flipper_Normal_5","GUMP_Rubber_Flipper_Normal_6","GUMP_Rubber_Flipper_Normal_7")
Dim SndSlingL : SndSlingL = Array("GUMP_Calle_Sling_Rework_L1_Strong_Layered","GUMP_Calle_Sling_Rework_L2_Strong_Layered","GUMP_Calle_Sling_Rework_L3_Strong_Layered","GUMP_Calle_Sling_Rework_L4_Strong_Layered","GUMP_Calle_Sling_Rework_L5_Strong_Layered","GUMP_Calle_Sling_Rework_L6_Strong_Layered","GUMP_Calle_Sling_Rework_L7_Strong_Layered","GUMP_Calle_Sling_Rework_L8_Strong_Layered","GUMP_Calle_Sling_Rework_L9_Strong_Layered","GUMP_Calle_Sling_Rework_L10_Strong_Layered")
Dim SndSlingR : SndSlingR = Array("GUMP_Calle_Sling_Rework_R1_Strong_Layered","GUMP_Calle_Sling_Rework_R2_Strong_Layered","GUMP_Calle_Sling_Rework_R3_Strong_Layered","GUMP_Calle_Sling_Rework_R4_Strong_Layered","GUMP_Calle_Sling_Rework_R5_Strong_Layered","GUMP_Calle_Sling_Rework_R6_Strong_Layered","GUMP_Calle_Sling_Rework_R7_Strong_Layered","GUMP_Calle_Sling_Rework_R9_Strong_Layered")
Dim SndBumperTop : SndBumperTop = Array("GUMP_Bumpers_Reworked_v2_Top_1","GUMP_Bumpers_Reworked_v2_Top_2","GUMP_Bumpers_Reworked_v2_Top_3","GUMP_Bumpers_Reworked_v2_Top_4","GUMP_Bumpers_Reworked_v2_Top_5")
Dim SndBumperMid : SndBumperMid = Array("GUMP_Bumpers_Reworked_v2_Middle_1","GUMP_Bumpers_Reworked_v2_Middle_2","GUMP_Bumpers_Reworked_v2_Middle_3","GUMP_Bumpers_Reworked_v2_Middle_4","GUMP_Bumpers_Reworked_v2_Middle_5")
Dim SndBumperBot : SndBumperBot = Array("GUMP_Bumpers_Reworked_v2_Bottom_1","GUMP_Bumpers_Reworked_v2_Bottom_2","GUMP_Bumpers_Reworked_v2_Bottom_3","GUMP_Bumpers_Reworked_v2_Bottom_4","GUMP_Bumpers_Reworked_v2_Bottom_5")
Dim SndRubberStrong : SndRubberStrong = Array("GUMP_Rubber_Flipper_Slingshot_Strong_1","GUMP_Rubber_Flipper_Slingshot_Strong_2","GUMP_Rubber_Flipper_Slingshot_Strong_3","GUMP_Rubber_Flipper_Slingshot_Strong_4","GUMP_Rubber_Flipper_Slingshot_Strong_5","GUMP_Rubber_Flipper_Slingshot_Strong_6","GUMP_Rubber_Flipper_Slingshot_Strong_7","GUMP_Rubber_Flipper_Slingshot_Strong_8","GUMP_Rubber_Flipper_Slingshot_Strong_9")
Dim SndRubberWeak : SndRubberWeak = Array("GUMP_Rubber_1","GUMP_Rubber_2","GUMP_Rubber_3","GUMP_Rubber_5","GUMP_Rubber_6","GUMP_Rubber_7","GUMP_Rubber_8","GUMP_Rubber_9")
Dim SndMetal : SndMetal = Array("GUMP_Metal_Touch_1","GUMP_Metal_Touch_2","GUMP_Metal_Touch_3","GUMP_Metal_Touch_4","GUMP_Metal_Touch_5","GUMP_Metal_Touch_6","GUMP_Metal_Touch_7","GUMP_Metal_Touch_8","GUMP_Metal_Touch_9","GUMP_Metal_Touch_10","GUMP_Metal_Touch_11","GUMP_Metal_Touch_12","GUMP_Metal_Touch_13")
Dim SndTargetStrong : SndTargetStrong = Array("GUMP_Target_Hit_5","GUMP_Target_Hit_6","GUMP_Target_Hit_7","GUMP_Target_Hit_8")
Dim SndTargetWeak : SndTargetWeak = Array("GUMP_Target_Hit_1","GUMP_Target_Hit_2","GUMP_Target_Hit_3","GUMP_Target_Hit_4")
Dim SndGate : SndGate = Array("GUMP_Gate_FastTrigger_1","GUMP_Gate2_5","GUMP_Gate3_3","GUMP_Gate_FastTrigger_4")
Dim SndRollover : SndRollover = Array("GUMP_Rollover_1","GUMP_Rollover_2","GUMP_Rollover_3","GUMP_Rollover_4")
Dim SndDrain : SndDrain = Array("GUMP_Drain_1","GUMP_Drain_2","GUMP_Drain_3","GUMP_Drain_4","GUMP_Drain_5","GUMP_Drain_6","GUMP_Drain_7","GUMP_Drain_8","GUMP_Drain_9","GUMP_Drain_10")
Dim SndBallRelease : SndBallRelease = Array("GUMP_Trough_To_Shooter_Solenoid_1","GUMP_Trough_To_Shooter_Solenoid_2","GUMP_Trough_To_Shooter_Solenoid_3","GUMP_Trough_To_Shooter_Solenoid_4","GUMP_Trough_To_Shooter_Solenoid_5","GUMP_Trough_To_Shooter_Solenoid_6","GUMP_Trough_To_Shooter_Solenoid_7")
Dim SndKickout : SndKickout = Array("GUMP_Calle_Trapdoor_Eject_1","GUMP_Calle_Trapdoor_Eject_2","GUMP_Calle_Trapdoor_Eject_3","GUMP_Calle_Trapdoor_Eject_4","GUMP_Calle_Trapdoor_Eject_5","GUMP_Calle_Trapdoor_Eject_6","GUMP_Calle_Trapdoor_Eject_7","GUMP_Calle_Trapdoor_Eject_8")
Dim SndBallCollide : SndBallCollide = Array("GUMP_WD_Ball_Collide_1","GUMP_WD_Ball_Collide_2","GUMP_WD_Ball_Collide_3","GUMP_WD_Ball_Collide_4","GUMP_WD_Ball_Collide_5","GUMP_WD_Ball_Collide_6","GUMP_WD_Ball_Collide_7")
Dim SndBounceSoft : SndBounceSoft = Array("GUMP_Ball_Bounce_Playfield_Soft_1","GUMP_Ball_Bounce_Playfield_Soft_2","GUMP_Ball_Bounce_Playfield_Soft_3","GUMP_Ball_Bounce_Playfield_Soft_4","GUMP_Ball_Bounce_Playfield_Soft_5")
Dim SndBounceHard : SndBounceHard = Array("GUMP_Ball_Bounce_Playfield_Hard_1","GUMP_Ball_Bounce_Playfield_Hard_2","GUMP_Ball_Bounce_Playfield_Hard_3","GUMP_Ball_Bounce_Playfield_Hard_4","GUMP_Ball_Bounce_Playfield_Hard_5","GUMP_Ball_Bounce_Playfield_Hard_6","GUMP_Ball_Bounce_Playfield_Hard_7")
Dim SndCoin : SndCoin = Array("Coin_In_1","Coin_In_2","Coin_In_3")
Dim SndNudge : SndNudge = Array("Nudge_1","Nudge_2","Nudge_3")

'///////////////////////  FLIPPERS  ///////////////////////
Sub SoundFlipperUpAttackLeft()
    PlaySoundAtLevelStatic "GUMP_Calle_Flipper_Attack-L01", RndNum(FlipperUpAttackMinimumSoundLevel, FlipperUpAttackMaximumSoundLevel), LeftFlipper
End Sub
Sub SoundFlipperUpAttackRight()
    PlaySoundAtLevelStatic "GUMP_Calle_Flipper_Attack-R01", RndNum(FlipperUpAttackMinimumSoundLevel, FlipperUpAttackMaximumSoundLevel), RightFlipper
End Sub
Sub RandomSoundFlipperUpLeft()  : PlaySoundAtLevelStatic FleepPick(SndFlipUpL), FlipperLeftHitParm, LeftFlipper : End Sub
Sub RandomSoundFlipperUpRight() : PlaySoundAtLevelStatic FleepPick(SndFlipUpR), FlipperRightHitParm, RightFlipper : End Sub
Sub RandomSoundReflipUpLeft()   : PlaySoundAtLevelStatic FleepPick(SndReflipL), RndNum(0.8, 1) * FlipperUpSoundLevel, LeftFlipper : End Sub
Sub RandomSoundReflipUpRight()  : PlaySoundAtLevelStatic FleepPick(SndReflipR), RndNum(0.8, 1) * FlipperUpSoundLevel, RightFlipper : End Sub
Sub RandomSoundFlipperDownLeft()  : PlaySoundAtLevelStatic FleepPick(SndFlipDownL), FlipperDownSoundLevel, LeftFlipper : End Sub
Sub RandomSoundFlipperDownRight() : PlaySoundAtLevelStatic FleepPick(SndFlipDownR), FlipperDownSoundLevel, RightFlipper : End Sub

Sub LeftFlipperCollide(parm)
    FlipperLeftHitParm = parm / 10
    If FlipperLeftHitParm > 1 Then FlipperLeftHitParm = 1
    FlipperLeftHitParm = FlipperUpSoundLevel * FlipperLeftHitParm
    RandomSoundRubberFlipper parm
End Sub
Sub RightFlipperCollide(parm)
    FlipperRightHitParm = parm / 10
    If FlipperRightHitParm > 1 Then FlipperRightHitParm = 1
    FlipperRightHitParm = FlipperUpSoundLevel * FlipperRightHitParm
    RandomSoundRubberFlipper parm
End Sub
Sub RandomSoundRubberFlipper(parm)
    PlaySoundAtLevelActiveBall FleepPick(SndRubberFlipper), parm / 10 * RubberFlipperSoundFactor
End Sub

'///////////////////////  SLINGS AND BUMPERS  ///////////////////////
Sub RandomSoundSlingshotLeft()  : PlaySoundAtLevelStatic FleepPick(SndSlingL), SlingshotSoundLevel, SLING2 : End Sub
Sub RandomSoundSlingshotRight() : PlaySoundAtLevelStatic FleepPick(SndSlingR), SlingshotSoundLevel, SLING1 : End Sub

Sub RandomSoundBumper(which)
    Select Case which
        Case 1 : PlaySoundAtLevelStatic FleepPick(SndBumperTop), FleepVol(ActiveBall) * BumperSoundFactor, Bumper1
        Case 2 : PlaySoundAtLevelStatic FleepPick(SndBumperMid), FleepVol(ActiveBall) * BumperSoundFactor, Bumper2
        Case 3 : PlaySoundAtLevelStatic FleepPick(SndBumperBot), FleepVol(ActiveBall) * BumperSoundFactor, Bumper3
    End Select
End Sub

'///////////////////////  RUBBERS, METALS, TARGETS, GATES  ///////////////////////
Sub RandomSoundRubberStrong()
    If Int(Rnd * 10) = 0 Then
        PlaySoundAtLevelActiveBall "GUMP_Rubber_1_Hard", FleepVol(ActiveBall) * RubberStrongSoundFactor * 0.6
    Else
        PlaySoundAtLevelActiveBall FleepPick(SndRubberStrong), FleepVol(ActiveBall) * RubberStrongSoundFactor
    End If
End Sub
Sub RandomSoundRubberWeak()
    PlaySoundAtLevelActiveBall FleepPick(SndRubberWeak), FleepVol(ActiveBall) * RubberWeakSoundFactor
End Sub
Sub FleepRubberHit()
    If BallVel(ActiveBall) > 5 Then
        RandomSoundRubberStrong
    Else
        RandomSoundRubberWeak
    End If
End Sub
Sub RandomSoundMetal()
    PlaySoundAtLevelActiveBall FleepPick(SndMetal), FleepVol(ActiveBall) * MetalImpactSoundFactor
End Sub
Sub RandomSoundTargetHit()
    If BallVel(ActiveBall) > 10 Then
        PlaySoundAtLevelActiveBall FleepPick(SndTargetStrong), FleepVol(ActiveBall) * 0.45 * TargetSoundFactor
    Else
        PlaySoundAtLevelActiveBall FleepPick(SndTargetWeak), FleepVol(ActiveBall) * TargetSoundFactor
    End If
End Sub
Sub RandomSoundGate()     : PlaySoundAtLevelActiveBall FleepPick(SndGate), GateSoundLevel : End Sub
Sub SoundSpinner()        : PlaySoundAtLevelStatic "GUMP_NK_Spinner_12", SpinnerSoundLevel, Spinner1 : End Sub
Sub RandomSoundRollover() : PlaySoundAtLevelActiveBall FleepPick(SndRollover), RolloverSoundLevel : End Sub

'///////////////////////  DRAIN, TROUGH, KICKERS, PLUNGER  ///////////////////////
Sub RandomSoundDrain()      : PlaySoundAtLevelStatic FleepPick(SndDrain), DrainSoundLevel, Drain : End Sub
Sub RandomSoundBallRelease(): PlaySoundAtLevelStatic FleepPick(SndBallRelease), BallReleaseSoundLevel, BallRelease : End Sub
Sub RandomSoundKickout()    : PlaySoundAtLevelBallSafe FleepPick(SndKickout), KickoutSoundLevel : End Sub
Sub SoundPlungerPull()      : PlaySoundAtLevelStatic "WD_Plunger_Pull_1", PlungerPullSoundLevel, Plunger : End Sub
Sub SoundPlungerRelease()
    Dim BOT, b, hasBall
    hasBall = False
    BOT = GetBalls
    For b = 0 To UBound(BOT)
        If Distance(BOT(b).x, BOT(b).y, 900.3, 1790.4) < 120 Then hasBall = True
    Next
    If hasBall Then
        PlaySoundAtLevelStatic "WD_Plunger_Release_Ball", PlungerReleaseSoundLevel, Plunger
    Else
        PlaySoundAtLevelStatic "WD_Plunger_Release_No_Ball", PlungerReleaseSoundLevel, Plunger
    End If
End Sub

'///////////////////////  CABINET  ///////////////////////
Sub SoundCoinIn()       : PlaySound FleepPick(SndCoin), 0, CoinSoundLevel * VolumeDial : End Sub
Sub SoundStartButton()  : PlaySoundAtLevelStatic "WD_Start_Button", StartButtonSoundLevel, Drain : End Sub
Sub SoundNudgeLeft()    : PlaySound FleepPick(SndNudge), 0, NudgeSoundLevel * VolumeDial, -0.1, 0.25 : End Sub
Sub SoundNudgeRight()   : PlaySound FleepPick(SndNudge), 0, NudgeSoundLevel * VolumeDial, 0.1, 0.25 : End Sub
Sub SoundNudgeCenter()  : PlaySoundAtLevelStatic FleepPick(SndNudge), NudgeSoundLevel, Drain : End Sub
Sub KnockerSolenoid()   : PlaySound "GUMP_Knocker_5", 0, KnockerSoundLevel * VolumeDial : End Sub

'///////////////////////  BALL DROPS  ///////////////////////
Sub RandomSoundBallBouncePlayfieldSoft(aBall)
    PlaySoundAtLevelBall FleepPick(SndBounceSoft), FleepVolZ(aBall) * BallBouncePlayfieldSoftFactor, aBall
End Sub
Sub RandomSoundBallBouncePlayfieldHard(aBall)
    PlaySoundAtLevelBall FleepPick(SndBounceHard), FleepVolZ(aBall) * BallBouncePlayfieldHardFactor, aBall
End Sub


' *********************************************************************
'  NFOZZY FLIPPERS
' *********************************************************************

Const ReflipAngle = 20
Dim LFPress, RFPress, LFCount, RFCount
Dim LFState, RFState
Dim EOST, EOSA, Frampup, FElasticity, FReturn
Dim RFEndAngle, LFEndAngle

' nFozzy-recommended flipper settings (set here so the editor values don't matter)
Dim fl : For Each fl In Array(LeftFlipper, RightFlipper)
    fl.Strength = 3000
    fl.Elasticity = 0.88
    fl.ElasticityFalloff = 0.15
    fl.Friction = 0.9
    fl.Return = 0.055
    fl.RampUp = 2.5
    fl.EOSTorque = 0.275
    fl.EOSTorqueAngle = 6
Next
EOST = LeftFlipper.eostorque
EOSA = LeftFlipper.eostorqueangle
Frampup = LeftFlipper.rampup
FElasticity = LeftFlipper.elasticity
FReturn = LeftFlipper.return
Const EOSTnew = 0.8
Const EOSAnew = 1
Const EOSRampup = 0
Dim SOSRampup : SOSRampup = 2.5
Const LiveCatch = 8
Const LiveElasticity = 0.45
Const SOSEM = 0.815
Const EOSReturn = 0.025
LFEndAngle = LeftFlipper.endangle
RFEndAngle = RightFlipper.endangle

RightFlipper.TimerInterval = 1
RightFlipper.TimerEnabled = True

Sub RightFlipper_Timer()
    FlipperTricks LeftFlipper, LFPress, LFCount, LFEndAngle, LFState
    FlipperTricks RightFlipper, RFPress, RFCount, RFEndAngle, RFState
    PolarityZoneUpdate
End Sub

Sub FlipperActivate(Flipper, FlipperPress)
    FlipperPress = 1
    Flipper.Elasticity = FElasticity
    Flipper.eostorque = EOST
    Flipper.eostorqueangle = EOSA
End Sub

Sub FlipperDeactivate(Flipper, FlipperPress)
    FlipperPress = 0
    Flipper.eostorqueangle = EOSA
    Flipper.eostorque = EOST * EOSReturn / FReturn
    If Abs(Flipper.currentangle) <= Abs(Flipper.endangle) + 0.1 Then
        Dim BOT, b
        BOT = GetBalls
        For b = 0 To UBound(BOT)
            If Distance(BOT(b).x, BOT(b).y, Flipper.x, Flipper.y) < 55 Then 'check for cradle
                If BOT(b).vely >= -0.4 Then BOT(b).vely = -0.4
            End If
        Next
    End If
End Sub

Sub FlipperTricks(Flipper, FlipperPress, FCount, FEndAngle, FState)
    Dim Dir
    Dir = Flipper.startangle / Abs(Flipper.startangle) '-1 for Right Flipper
    If Abs(Flipper.currentangle) > Abs(Flipper.startangle) - 0.05 Then
        If FState <> 1 Then
            Flipper.rampup = SOSRampup
            Flipper.endangle = FEndAngle - 3 * Dir
            Flipper.Elasticity = FElasticity * SOSEM
            FCount = 0
            FState = 1
        End If
    ElseIf Abs(Flipper.currentangle) <= Abs(Flipper.endangle) And FlipperPress = 1 Then
        If FCount = 0 Then FCount = GameTime
        If FState <> 2 Then
            Flipper.eostorqueangle = EOSAnew
            Flipper.eostorque = EOSTnew
            Flipper.rampup = EOSRampup
            Flipper.endangle = FEndAngle
            FState = 2
        End If
    ElseIf Abs(Flipper.currentangle) > Abs(Flipper.endangle) + 0.01 And FlipperPress = 1 Then
        If FState <> 3 Then
            Flipper.eostorque = EOST
            Flipper.eostorqueangle = EOSA
            Flipper.rampup = Frampup
            Flipper.Elasticity = FElasticity
            FState = 3
        End If
    End If
End Sub

Const LiveDistanceMin = 30   ' min distance from flipper base for live catch dampening
Const LiveDistanceMax = 114  ' max distance from flipper base for live catch dampening

Sub CheckLiveCatch(ball, Flipper, FCount, parm)
    Dim Dir
    Dir = Flipper.startangle / Abs(Flipper.startangle)
    If GameTime - FCount < LiveCatch And parm > 6 And Abs(Flipper.x - ball.x) > LiveDistanceMin And Abs(Flipper.x - ball.x) < LiveDistanceMax Then
        If ball.velx * Dir > 0 Then ball.velx = 0
        ball.vely = 0
        ball.angmomx = 0
        ball.angmomy = 0
        ball.angmomz = 0
    End If
End Sub

Dim angdamp, veldamp
angdamp = 0.2
veldamp = 0.8
Sub CheckDampen(ball, Flipper, parm)
    Dim Dir
    Dir = Flipper.startangle / Abs(Flipper.startangle)
    If parm > 4 And Abs(Flipper.x - ball.x) < LiveDistanceMin And Flipper.currentangle = Flipper.endangle Then
        ball.angmomx = ball.angmomx * angdamp
        ball.angmomy = ball.angmomy * angdamp
        ball.angmomz = ball.angmomz * angdamp
        If ball.velx * Dir > 0 Then ball.velx = ball.velx * veldamp
    End If
End Sub


' *********************************************************************
'  FLIPPER POLARITY / VELOCITY CORRECTION (nFozzy)
'  The table has no TriggerLF/TriggerRF objects, so the script tracks
'  balls entering and leaving a zone around each flipper instead.
' *********************************************************************

Class FGPoint
    Public x, y
End Class

Dim EndPointLp : Set EndPointLp = New FGPoint
Dim EndPointRp : Set EndPointRp = New FGPoint
EndPointLp.x = 362.8 : EndPointLp.y = 1679.6
EndPointRp.x = 495.0 : EndPointRp.y = 1680.0

Dim LF : Set LF = New FlipperPolarity
Dim RF : Set RF = New FlipperPolarity
InitPolarity

Sub InitPolarity()
    Dim x, a : a = Array(LF, RF)
    For Each x In a
        x.AddPoint "Ycoef", 0, RightFlipper.Y - 65, 1
        x.AddPoint "Ycoef", 1, RightFlipper.Y - 11, 1
        x.enabled = True
        x.TimeDelay = 60
    Next
    AddPt "Velocity", 0, 0, 1
    AddPt "Velocity", 1, 0.1, 1.07
    AddPt "Velocity", 2, 0.2, 1.15
    AddPt "Velocity", 3, 0.3, 1.25
    AddPt "Velocity", 4, 0.41, 1.05
    AddPt "Velocity", 5, 0.65, 1.0
    AddPt "Velocity", 6, 0.702, 0.968
    AddPt "Velocity", 7, 0.95, 0.968
    AddPt "Velocity", 8, 1.03, 0.945
    AddPt "Polarity", 0, 0, 0
    AddPt "Polarity", 1, 0.05, -5.5
    AddPt "Polarity", 2, 0.4, -5.5
    AddPt "Polarity", 3, 0.8, -5.5
    AddPt "Polarity", 4, 0.85, -5.25
    AddPt "Polarity", 5, 0.9, -4.25
    AddPt "Polarity", 6, 0.95, -3.75
    AddPt "Polarity", 7, 1, -3.25
    AddPt "Polarity", 8, 1.05, -2.25
    AddPt "Polarity", 9, 1.1, -1.5
    AddPt "Polarity", 10, 1.15, -1
    AddPt "Polarity", 11, 1.2, -0.5
    AddPt "Polarity", 12, 1.25, 0
    AddPt "Polarity", 13, 1.3, 0
    LF.Object = LeftFlipper
    LF.EndPoint = EndPointLp
    RF.Object = RightFlipper
    RF.EndPoint = EndPointRp
End Sub

Sub AddPt(aStr, idx, aX, aY)
    Dim a : a = Array(LF, RF)
    Dim x : For Each x In a
        x.addpoint aStr, idx, aX, aY
    Next
End Sub

' Zone tracking: the same as TriggerLF/RF Hit (AddBall) and UnHit (PolarityCorrect)
Dim PolZoneL : Set PolZoneL = CreateObject("Scripting.Dictionary")
Dim PolZoneR : Set PolZoneR = CreateObject("Scripting.Dictionary")

Function InZone(ball, x1, y1, x2, y2)
    InZone = (ball.x > x1 And ball.x < x2 And ball.y > y1 And ball.y < y2 And ball.z < 60)
End Function

Sub PolarityZoneUpdate()
    Dim BOT, b, id
    BOT = GetBalls
    For b = 0 To UBound(BOT)
        id = BOT(b).ID
        If InZone(BOT(b), 218.1, 1509.9, 413.4, 1699.6) Then
            If Not PolZoneL.Exists(id) Then PolZoneL.Add id, True : LF.AddBall BOT(b)
        ElseIf PolZoneL.Exists(id) Then
            PolZoneL.Remove id : LF.PolarityCorrect BOT(b)
        End If
        If InZone(BOT(b), 444.4, 1510.3, 639.7, 1700.0) Then
            If Not PolZoneR.Exists(id) Then PolZoneR.Add id, True : RF.AddBall BOT(b)
        ElseIf PolZoneR.Exists(id) Then
            PolZoneR.Remove id : RF.PolarityCorrect BOT(b)
        End If
    Next
End Sub

' forget balls that were destroyed while inside a zone (called from RollingTimer)
Sub PolarityZoneCleanup()
    Dim BOT, b, k, alive
    If PolZoneL.Count = 0 And PolZoneR.Count = 0 Then Exit Sub
    BOT = GetBalls
    For Each k In PolZoneL.Keys
        alive = False
        For b = 0 To UBound(BOT)
            If BOT(b).ID = k Then alive = True
        Next
        If Not alive Then PolZoneL.Remove k : LF.ForgetBall k
    Next
    For Each k In PolZoneR.Keys
        alive = False
        For b = 0 To UBound(BOT)
            If BOT(b).ID = k Then alive = True
        Next
        If Not alive Then PolZoneR.Remove k : RF.ForgetBall k
    Next
End Sub

Class FlipperPolarity
    Public DebugOn, Enabled
    Private FlipAt
    Public TimeDelay
    Private Flipper, FlipperStart, FlipperEnd, FlipperEndY, LR, PartialFlipCoef
    Private Balls(20), balldata(20)
    Dim PolarityIn, PolarityOut
    Dim VelocityIn, VelocityOut
    Dim YcoefIn, YcoefOut
    Public Sub Class_Initialize
        ReDim PolarityIn(0) : ReDim PolarityOut(0) : ReDim VelocityIn(0) : ReDim VelocityOut(0) : ReDim YcoefIn(0) : ReDim YcoefOut(0)
        Enabled = True : TimeDelay = 50 : LR = 1 : Dim x : For x = 0 To UBound(balls) : balls(x) = Empty : Set Balldata(x) = New SpoofBall : Next
    End Sub
    Public Property Let Object(aInput) : Set Flipper = aInput : StartPoint = Flipper.x : End Property
    Public Property Let StartPoint(aInput) : If IsObject(aInput) Then FlipperStart = aInput.x Else FlipperStart = aInput : End If : End Property
    Public Property Get StartPoint : StartPoint = FlipperStart : End Property
    Public Property Let EndPoint(aInput) : FlipperEnd = aInput.x : FlipperEndY = aInput.y : End Property
    Public Property Get EndPoint : EndPoint = FlipperEnd : End Property
    Public Property Get EndPointY : EndPointY = FlipperEndY : End Property
    Public Sub AddPoint(aChooseArray, aIDX, aX, aY)
        Select Case aChooseArray
            Case "Polarity" : ShuffleArrays PolarityIn, PolarityOut, 1 : PolarityIn(aIDX) = aX : PolarityOut(aIDX) = aY : ShuffleArrays PolarityIn, PolarityOut, 0
            Case "Velocity" : ShuffleArrays VelocityIn, VelocityOut, 1 : VelocityIn(aIDX) = aX : VelocityOut(aIDX) = aY : ShuffleArrays VelocityIn, VelocityOut, 0
            Case "Ycoef" : ShuffleArrays YcoefIn, YcoefOut, 1 : YcoefIn(aIDX) = aX : YcoefOut(aIDX) = aY : ShuffleArrays YcoefIn, YcoefOut, 0
        End Select
    End Sub
    Public Sub AddBall(aBall) : Dim x : For x = 0 To UBound(balls) : If IsEmpty(balls(x)) Then Set balls(x) = aBall : Exit Sub : End If : Next : End Sub
    Private Sub RemoveBall(aBall)
        Dim x : For x = 0 To UBound(balls)
            If TypeName(balls(x)) = "IBall" Then
                If aBall.ID = Balls(x).ID Then
                    balls(x) = Empty
                    Balldata(x).Reset
                End If
            End If
        Next
    End Sub
    Public Sub ForgetBall(aID) ' drop a ball that was destroyed while in the zone
        Dim x, bid
        For x = 0 To UBound(balls)
            If Not IsEmpty(balls(x)) Then
                bid = -1
                On Error Resume Next
                bid = balls(x).ID
                If Err.Number <> 0 Then Err.Clear : bid = aID
                On Error Goto 0
                If bid = aID Then
                    balls(x) = Empty
                    Balldata(x).Reset
                End If
            End If
        Next
    End Sub
    Public Sub Fire()
        Flipper.RotateToEnd
        processballs
    End Sub
    Public Sub ProcessBalls()
        FlipAt = GameTime
        Dim x : For x = 0 To UBound(balls)
            If Not IsEmpty(balls(x)) Then
                balldata(x).Data = balls(x)
            End If
        Next
        PartialFlipCoef = ((Flipper.StartAngle - Flipper.CurrentAngle) / (Flipper.StartAngle - Flipper.EndAngle))
        PartialFlipCoef = Abs(PartialFlipCoef - 1)
    End Sub
    Private Function FlipperOn() : If GameTime < FlipAt + TimeDelay Then FlipperOn = True : End If : End Function
    Public Sub PolarityCorrect(aBall)
        If FlipperOn() Then
            Dim tmp, BallPos, x, IDX, Ycoef : Ycoef = 1
            If aBall.VelY > -8 Then 'ball going down
                RemoveBall aBall
                Exit Sub
            End If
            For x = 0 To UBound(Balls)
                If aBall.id = BallData(x).id And Not IsEmpty(BallData(x).id) Then
                    idx = x
                    BallPos = PSlope(BallData(x).x, FlipperStart, 0, FlipperEnd, 1)
                    If ballpos > 0.65 Then Ycoef = LinearEnvelope(BallData(x).Y, YcoefIn, YcoefOut)
                End If
            Next
            If BallPos = 0 Then
                BallPos = PSlope(aBall.x, FlipperStart, 0, FlipperEnd, 1)
                If ballpos > 0.65 Then Ycoef = LinearEnvelope(aBall.Y, YcoefIn, YcoefOut)
            End If
            If Not IsEmpty(VelocityIn(0)) Then
                Dim VelCoef
                VelCoef = LinearEnvelope(BallPos, VelocityIn, VelocityOut)
                If partialflipcoef < 1 Then VelCoef = PSlope(partialflipcoef, 0, 1, 1, VelCoef)
                If Enabled Then aBall.Velx = aBall.Velx * VelCoef
                If Enabled Then aBall.Vely = aBall.Vely * VelCoef
            End If
            If Not IsEmpty(PolarityIn(0)) Then
                If StartPoint > EndPoint Then LR = -1
                Dim AddX : AddX = LinearEnvelope(BallPos, PolarityIn, PolarityOut) * LR
                If Enabled Then aBall.VelX = aBall.VelX + 1 * (AddX * ycoef * PartialFlipcoef)
            End If
        End If
        RemoveBall aBall
    End Sub
End Class

Sub ShuffleArray(ByRef aArray, ByVal offset)
    Dim x, aCount : aCount = 0
    ReDim a(UBound(aArray))
    For x = 0 To UBound(aArray)
        If Not IsEmpty(aArray(x)) Then
            If IsObject(aArray(x)) Then
                Set a(aCount) = aArray(x)
            Else
                a(aCount) = aArray(x)
            End If
            aCount = aCount + 1
        End If
    Next
    If offset < 0 Then offset = 0
    ReDim aArray(aCount - 1 + offset)
    For x = 0 To aCount - 1
        If IsObject(a(x)) Then
            Set aArray(x) = a(x)
        Else
            aArray(x) = a(x)
        End If
    Next
End Sub

Sub ShuffleArrays(aArray1, aArray2, offset)
    ShuffleArray aArray1, offset
    ShuffleArray aArray2, offset
End Sub

Function BallSpeed(ball)
    BallSpeed = SQR(ball.VelX ^2 + ball.VelY ^2 + ball.VelZ ^2)
End Function

Function PSlope(Input, X1, Y1, X2, Y2)
    Dim x, y, b, m : x = input : m = (Y2 - Y1) / (X2 - X1) : b = Y2 - m * X2
    Y = M * x + b
    PSlope = Y
End Function

Class spoofball
    Public X, Y, Z, VelX, VelY, VelZ, ID, Mass, Radius
    Public Property Let Data(aBall)
        With aBall
            x = .x : y = .y : z = .z : velx = .velx : vely = .vely : velz = .velz
            id = .ID : mass = .mass : radius = .radius
        End With
    End Property
    Public Sub Reset()
        x = Empty : y = Empty : z = Empty : velx = Empty : vely = Empty : velz = Empty
        id = Empty : mass = Empty : radius = Empty
    End Sub
End Class

Function Distance(ax, ay, bx, by)
    Distance = SQR((ax - bx) ^2 + (ay - by) ^2)
End Function

Function LinearEnvelope(xInput, xKeyFrame, yLvl)
    Dim y, L, ii
    For ii = 1 To UBound(xKeyFrame)
        If xInput <= xKeyFrame(ii) Then L = ii : Exit For : End If
    Next
    If xInput > xKeyFrame(UBound(xKeyFrame)) Then L = UBound(xKeyFrame)
    Y = pSlope(xInput, xKeyFrame(L - 1), yLvl(L - 1), xKeyFrame(L), yLvl(L))
    If xInput <= xKeyFrame(LBound(xKeyFrame)) Then Y = yLvl(LBound(xKeyFrame))
    If xInput >= xKeyFrame(UBound(xKeyFrame)) Then Y = yLvl(UBound(xKeyFrame))
    LinearEnvelope = Y
End Function


' *********************************************************************
'  RUBBER DAMPENERS (nFozzy) - real-machine bounce curves for rubbers
' *********************************************************************

Dim RubbersD : Set RubbersD = New Dampener
RubbersD.name = "Rubbers"
RubbersD.addpoint 0, 0, 0.935
RubbersD.addpoint 1, 3.77, 0.935
RubbersD.addpoint 2, 5.76, 0.942
RubbersD.addpoint 3, 15.84, 0.874
RubbersD.addpoint 4, 56, 0.64

Class Dampener
    Public name, Threshold
    Public ModIn, ModOut
    Private Sub Class_Initialize : ReDim ModIn(0) : ReDim Modout(0) : End Sub
    Public Sub AddPoint(aIdx, aX, aY)
        ShuffleArrays ModIn, ModOut, 1 : ModIn(aIDX) = aX : ModOut(aIDX) = aY : ShuffleArrays ModIn, ModOut, 0
    End Sub
    Public Sub Dampen(aBall)
        If Threshold Then If BallSpeed(aBall) < Threshold Then Exit Sub End If End If
        Dim RealCOR, DesiredCOR, coef, inVel
        If aBall.id > UBound(cor.ballvel) Then Exit Sub
        inVel = cor.ballvel(aBall.id)
        If inVel <= 0 Then Exit Sub
        DesiredCor = LinearEnvelope(inVel, ModIn, ModOut)
        RealCOR = BallSpeed(aBall) / inVel
        If RealCOR <= 0 Then Exit Sub
        coef = desiredcor / realcor
        aBall.velx = aBall.velx * coef : aBall.vely = aBall.vely * coef
    End Sub
End Class

Dim cor : Set cor = New CoRTracker

Class CoRTracker
    Public ballvel
    Private Sub Class_Initialize : ReDim ballvel(0) : End Sub
    Public Sub Update()
        Dim b, AllBalls, highestID : allBalls = getballs
        highestID = 0
        For Each b In allballs
            If b.id >= HighestID Then highestID = b.id
        Next
        If UBound(ballvel) < highestID Then ReDim Preserve ballvel(highestID)
        For Each b In allballs
            ballvel(b.id) = BallSpeed(b)
        Next
    End Sub
End Class

' outlane rollovers (no other code on these switches)
Sub Trigger6_Hit() : RandomSoundRollover : End Sub
Sub Trigger7_Hit() : RandomSoundRollover : End Sub

Sub RollingTimer_Timer()
    Dim BOT, b
    BOT = GetBalls
    cor.Update
    PolarityZoneCleanup

    ' stop the sound of balls that no longer exist
    For b = UBound(BOT) + 1 To tnob - 1
        If rolling(b) Then
            StopSound("GUMP_BallRoll_" & b)
            rolling(b) = False
        End If
    Next

    If UBound(BOT) = -1 Then Exit Sub

    For b = 0 To UBound(BOT)
        If b > tnob - 1 Then Exit For

        ' Fleep rolling on the playfield
        If BallVel(BOT(b)) > 1 And BOT(b).z < 30 Then
            rolling(b) = True
            PlaySound ("GUMP_BallRoll_" & b), -1, VolPlayfieldRoll(BOT(b)) * 1.1 * VolumeDial * RollingVolume, AudioPan(BOT(b)), 0, PitchPlayfieldRoll(BOT(b)), 1, 0, AudioFade(BOT(b))
        Else
            If rolling(b) Then
                StopSound("GUMP_BallRoll_" & b)
                rolling(b) = False
            End If
        End If

        ' ball dropping back onto the playfield (ramp exits, kicker ejects)
        If BOT(b).VelZ < -1 And BOT(b).z < 55 And BOT(b).z > 27 Then
            If DropCount(b) >= 5 Then
                DropCount(b) = 0
                If BOT(b).VelZ > -7 Then
                    RandomSoundBallBouncePlayfieldSoft BOT(b)
                Else
                    RandomSoundBallBouncePlayfieldHard BOT(b)
                End If
            End If
        End If
        If DropCount(b) < 5 Then DropCount(b) = DropCount(b) + 1
    Next
End Sub
' *********************************************************************
'  CALLOUTS (embedded in the table)
'  Clips live in the table's Sound Manager. Add a clip there, then add
'  its name to the list below (no .mp3). One is picked at random.
' *********************************************************************
Const CalloutMode = 1            ' 0 = off, 1 = always, 2 = only when the PuP pack is NOT running
Const CalloutVolume = 1          ' 0..1
Const CalloutCooldown = 4000     ' ms before a low-priority callout may play again
Dim CalloutLast: CalloutLast = -100000
Dim CalloutLastEvent: CalloutLastEvent = -1
Dim CalloutPlaying: CalloutPlaying = ""
Dim Callouts: Set Callouts = CreateObject("Scripting.Dictionary")
' Callouts.Add <event>, Array(<priority>, "sound1", "sound2", ...)
'   priority 1 = always plays (cuts off the current clip)
'   priority 0 = skipped if another callout played within CalloutCooldown
Callouts.Add 800, Array(1, "gamestart_1", "gamestart_2", "gamestart_3") ' game start
Callouts.Add 803, Array(1, "gameover_1", "gameover_2", "gameover_3")    ' game over
' Ready for more clips - import them, then remove the ' in front:
'Callouts.Add 801, Array(1, "balllost_1", "balllost_2")       ' ball drained
'Callouts.Add 802, Array(1, "extraball_1")                    ' extra ball awarded
'Callouts.Add 808, Array(0, "saucer_1", "saucer_2")           ' Kicker4 hole
'Callouts.Add 810, Array(1, "shootagain_1")                   ' ball saved / shoot again
'Callouts.Add 811, Array(0, "orbit_1", "orbit_2", "orbit_3")  ' Trigger1 / Trigger2 lanes
'Callouts.Add 812, Array(1, "bonus2x")                        ' bonus multiplier advance 1
'Callouts.Add 813, Array(1, "bonus3x")                        ' bonus multiplier advance 2
'Callouts.Add 814, Array(1, "bonus4x")                        ' bonus multiplier advance 3
'Callouts.Add 815, Array(1, "bonus5x")                        ' bonus multiplier max
'Callouts.Add 817, Array(0, "ramplit_1")                      ' ramp diverter raised
'Callouts.Add 818, Array(1, "multiball_1", "multiball_2")     ' multiball
Sub FGCallout(EventNum)
    Dim entry, pick
    If CalloutMode = 0 Then Exit Sub
    If CalloutMode = 2 And PUPStatus = True Then Exit Sub
    If Not Callouts.Exists(EventNum) Then Exit Sub
    ' game start fires event 800 twice (Start key + game setup): play it once
    If EventNum = CalloutLastEvent And (GameTime - CalloutLast) < 1500 Then Exit Sub
    entry = Callouts(EventNum)
    If UBound(entry) < 1 Then Exit Sub
    If entry(0) = 0 And (GameTime - CalloutLast) < CalloutCooldown Then Exit Sub
    pick = entry(1 + Int(Rnd * UBound(entry)))
    CalloutLast = GameTime
    CalloutLastEvent = EventNum
    If CalloutPlaying <> "" Then StopSound CalloutPlaying
    PlaySound pick, 0, CalloutVolume
    CalloutPlaying = pick
End Sub



'************************************
' What you need to add to your table
'************************************

' a timer called RollingTimer. With a fast interval, like 10
' one collision sound, in this script is called fx_collide
' as many sound files as max number of balls, with names ending with 0, 1, 2, 3, etc
' for ex. as used in this script: fx_ballrolling0, fx_ballrolling1, fx_ballrolling2, fx_ballrolling3, etc


'******************************************
' Explanation of the rolling sound routine
'******************************************

' sounds are played based on the ball speed and position

' the routine checks first for deleted balls and stops the rolling sound.

' The For loop goes through all the balls on the table and checks for the ball speed and 
' if the ball is on the table (height lower than 30) then then it plays the sound
' otherwise the sound is stopped, like when the ball has stopped or is on a ramp or flying.

' The sound is played using the VOL, PAN and PITCH functions, so the volume and pitch of the sound
' will change according to the ball speed, and the PAN function will change the stereo position according
' to the position of the ball on the table.


'**************************************
' Explanation of the collision routine
'**************************************

' The collision is built in VP.
' You only need to add a Sub OnBallBallCollision(ball1, ball2, velocity) and when two balls collide they 
' will call this routine. What you add in the sub is up to you. As an example is a simple Playsound with volume and paning
' depending of the speed of the collision.

Sub a_Pins_Hit (idx)
	FleepRubberHit
End Sub
Sub a_Targets_Hit (idx)
	RandomSoundTargetHit
End Sub
Sub a_Metals_Thin_Hit (idx)
	RandomSoundMetal
End Sub
Sub a_Metals_Medium_Hit (idx)
	RandomSoundMetal
End Sub
Sub a_Metals2_Hit (idx)
	RandomSoundMetal
End Sub
Sub a_Gates_Hit (idx)
	RandomSoundGate
End Sub
Sub a_Spinner_Spin
	SoundSpinner
End Sub
Sub a_Rubbers_Hit(idx)
	RubbersD.Dampen ActiveBall
	FleepRubberHit
End Sub
Sub RubberWheel_hit
	RubbersD.Dampen ActiveBall
	FleepRubberHit
End Sub
Sub a_Posts_Hit(idx)
	RubbersD.Dampen ActiveBall
	FleepRubberHit
End Sub
Sub RandomSoundRubber()
	Select Case Int(Rnd*3)+1
		Case 1 : PlaySound "rubber_hit_1", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0, AudioFade(ActiveBall)
		Case 2 : PlaySound "rubber_hit_2", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0, AudioFade(ActiveBall)
		Case 3 : PlaySound "rubber_hit_3", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0, AudioFade(ActiveBall)
	End Select
End Sub

Sub LeftFlipper_Collide(parm)
    CheckDampen ActiveBall, LeftFlipper, parm
    CheckLiveCatch ActiveBall, LeftFlipper, LFCount, parm
    LeftFlipperCollide parm
End Sub
Sub RightFlipper_Collide(parm)
    CheckDampen ActiveBall, RightFlipper, parm
    CheckLiveCatch ActiveBall, RightFlipper, RFCount, parm
    RightFlipperCollide parm
End Sub
Sub RandomSoundFlipper()
	Select Case Int(Rnd*3)+1
		Case 1 : PlaySound "flip_hit_1", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0, AudioFade(ActiveBall)
		Case 2 : PlaySound "flip_hit_2", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0, AudioFade(ActiveBall)
		Case 3 : PlaySound "flip_hit_3", 0, Vol(ActiveBall), Pan(ActiveBall), 0, Pitch(ActiveBall), 1, 0, AudioFade(ActiveBall)
	End Select
End Sub





dim mechsound
sub playmechsound(mechsound)
select case mechsound
case 1
PlaySoundAtBallSafe "fx_bumper4"
case 2
SoundSpinner
case 3
PlaySoundAtBallSafe "holein"
case 4
RandomSoundKickout
case 5
PlaySoundAtBallSafe "target"
case 6
PlaySoundAtBallSafe "Gate"
case 7
PlaySoundAtBallSafe "switch"
case 8
RandomSoundBallRelease
CASE 9
PlaySoundAtBallSafe "DROPTARGETHIT"
case 10
PlaySoundAtBallSafe "resetdrop"
end Select
end sub






Sub Bumper1_Hit() :pupevent 805
	RandomSoundBumper 1
bumpertimertrig1
bumpertrig1
End Sub
Sub Bumper2_Hit() :pupevent 805
	RandomSoundBumper 2
bumpertimertrig2
bumpertrig2
End Sub
Sub Bumper3_Hit() :pupevent 805
	RandomSoundBumper 3
bumpertimertrig3
bumpertrig3
End Sub


sub bumpertrig1()
if gameinprogress=true and tilt=false Then
trigbumpertrim1
llighttoggle
PLAYFX 12
BUMPERVOX
SELECT CASE gamevars(PLAYER,72)
CASE 0
ADDSCORE 50
CASE 1
ADDSCORE 100
CASE 2
ADDSCORE 500
CASE 3
ADDSCORE 1000
END SELECT

end If

end Sub

sub bumpertrig2()
if gameinprogress=true and tilt=false Then
trigbumpertrim2
llighttoggle
PLAYFX 12
BUMPERVOX
SELECT CASE gamevars(PLAYER,72)
CASE 0
ADDSCORE 50
CASE 1
ADDSCORE 100
CASE 2
ADDSCORE 500
CASE 3
ADDSCORE 1000
END SELECT
end If

end Sub
sub bumpertrig3()
if gameinprogress=true and tilt=false Then
trigbumpertrim3
llighttoggle
PLAYFX 12
BUMPERVOX
SELECT CASE gamevars(PLAYER,72)
CASE 0
ADDSCORE 50
CASE 1
ADDSCORE 100
CASE 2
ADDSCORE 500
CASE 3
ADDSCORE 1000
END SELECT
end If

end Sub



Sub Kicker2_Hit()
	playmechsound 3
leftstripon
rightstripon
gamevars(player,26)=gamevars(player,4) '26 becomes a copy of the bonus
	saucertimer.enabled=1
End Sub

sub saucertimer_timer()
if ballsinplay>1 Then
collectbonus
else
IF SWITCHES(PLAYER,55)=0 THEN

SWITCHES(PLAYER,55)=1
ELSEIF switches(PLAYER, 55)=1 Then
LAUNCHMULTIBALL
END If
saucertimer.enabled=0
kicker2.kick -90,20
playmechsound 4
leftstripoff
rightstripoff
if switches(player,18)=0 Then
toggleramp 0
End if

switches(player,13)=0
switches(player,14)=0
switches(player,15)=0
switches(player,16)=0
switches(player,17)=0
updatemtarglight

end if
end Sub

sub collectbonus()
saucerbonuscollect.enabled=1
end Sub

sub saucerbonuscollect_timer()

if countercomplete=0 then 
		
			if gamevars(player,4)>0 Then 'if the bonus i
				gamevars(player,4)=gamevars(player,4)-1
				addscore 1000

								updatebonuslights
			end if

			if gamevars(player,4)=0 Then
					if gamevars(player,1)>0 then
						gamevars(player,1)=gamevars(player,1)-1
						
						gamevars(player,4)=gamevars(player,26)
						updatebonuslights
					end if

					if gamevars(player,1)=0 and gamevars(player, 4)=0 Then
						countercomplete=1
						
					end if
			end if 
else 
updatebonuslights
countdown.enabled=0
countercomplete=1
saucertimer.enabled=0
kicker2.kick -90,20
playmechsound 4
leftstripoff
rightstripoff

if switches(player,18)=0 and ballsinplay>1 Then
toggleramp 0
End if

end if

end sub


Sub Kicker3_Hit()
kicker3.kick 0,30
PLAYFX 14
	playmechsound 4
KICKER3.ENABLED=0
KICKER1.ENABLED=0

flashertrig1
flashertrig2
flashertrig3
flashertrig4
flashertrig5

kickbacklight.state=0
kickbacklight1.state=0
switches(player,1)=0
switches(player,61)=0
switches(player,62)=0
switches(player,63)=0
switches(player,64)=0
updatekickbacklights
End Sub


Sub Kicker1_Hit()
kicker1.kick 0,30
	playmechsound 4
KICKER3.ENABLED=0
KICKER1.ENABLED=0
PLAYFX 14
flashertrig1
flashertrig2
flashertrig3
flashertrig4
flashertrig5

kickbacklight.state=0
kickbacklight1.state=0
switches(player,1)=0
switches(player,61)=0
switches(player,62)=0
switches(player,63)=0
switches(player,64)=0
updatekickbacklights
End Sub





dim uppergatetoggle
uppergatetoggle=1
Sub Trigger12_Hit()
uppergatetoggle=0	
uppergatetoggler
if gameinprogress=true and tilt=false Then

if urcomboswitch=0 Then
combotrig
urcombotrigger
end If

addbonus 1
addscore 110
if switches(player,71)=1 and switches(player,72)=1 Then
switches(player,18)=1
switches(player,71)=0
switches(player,72)=0
'updatelogolights
end if
end If

End Sub

sub uppergatetoggler()

select case uppergatetoggle
case 0
ug1.visible=0
ug1.collidable=0
ug2.visible=1
ug2.collidable=1
case 1
ug1.visible=1
ug1.collidable=1
ug2.visible=0
ug2.collidable=0
end Select
end Sub

Sub ug1_Hit()
	uppergatetoggle=1
	ugtimer.enabled=1
End Sub

Sub ug2_Hit()
	uppergatetoggle=1
	ugtimer.enabled=1
End Sub

sub ugtimer_timer()
ugtimer.enabled=0
uppergatetoggler
end Sub

Sub insertlightsoff()
spinnerarrowoff
llightsoff
kickbacklightsoff
inlanelightsoff
mtarglightoff
RTLIGHTSOFF
BUMPERSTATUSLIGHTSOFF
lefttargetlightsoff
light28.state=0
lrloff
LCHANNELLIGHTSOFF
RRAMPLIGHTSOFF
'bonuslightsoff
upperrolloveroff
bonusmultiplieroff
'logolightsoff
bumpervalueoff
extraballlightsoff
end Sub

sub updateinsertlights()
updatelefttargetlights
updatellight
updatekickbacklights
updateinlanelights
updatemtarglight
UPDATERTLIGHTS
UPDATEBUMPERSTATUSLIGHTS
updatelrl
UPDATERRAMPLIGHTS
UPDATELCHANNEL
updatebonuslights
updateupperrollovers
updatebonusmultiplier
'updatelogolights
updatespinnerarrow
updatebumpervalue
updateextraball
end sub


sub spinnerarrowoff()
spinnerarrow.state=0
end Sub

sub updatespinnerarrow()
spinnerarrowoff
if gamevars(player,7)=0 Then
spinnerarrow.state=1
end if
end Sub

sub updatebonuslights()

end sub

Dim RStep, Lstep

Sub RightSlingShot_Slingshot
    RandomSoundSlingshotRight
    RSling.Visible = 0
    RSling1.Visible = 1
    sling1.TransZ = -20
    RStep = 0
    RightSlingShot.TimerEnabled = 1
IF gameinprogress=TRUE AND TILT=FALSE Then
PLAYFX 16
END If
slingshottrig
End Sub

Sub RightSlingShot_Timer
    Select Case RStep
        Case 3:RSLing1.Visible = 0:RSLing2.Visible = 1:sling1.TransZ = -10
        Case 4:RSLing2.Visible = 0:RSLing.Visible = 1:sling1.TransZ = 0:RightSlingShot.TimerEnabled = 0
    End Select
    RStep = RStep + 1
End Sub

sub slingshottrig()
if gameinprogress=true and tilt=false Then
addscore 10
end if
end Sub




Sub LeftSlingShot_Slingshot
    RandomSoundSlingshotLeft
    LSling.Visible = 0
    LSling1.Visible = 1
    sling2.TransZ = -20
    LStep = 0
    LeftSlingShot.TimerEnabled = 1
slingshottrig
IF gameinprogress=TRUE AND TILT=FALSE Then
PLAYFX 15
END If

End Sub

Sub LeftSlingShot_Timer
    Select Case LStep
        Case 3:LSLing1.Visible = 0:LSLing2.Visible = 1:sling2.TransZ = -10
        Case 4:LSLing2.Visible = 0:LSLing.Visible = 1:sling2.TransZ = 0:LeftSlingShot.TimerEnabled = 0
    End Select
    LStep = LStep + 1
End Sub



sub bumpertimertrig1()
bumperlight1.state=1
'bumperlight1a.state=1
bumpertimer1.enabled=1
end sub
sub bumpertimer1_timer()
bumperlight1.state=0
bumperlight1a.state=0
bumpertimer1.enabled=0
end Sub

sub bumpertimertrig2()
bumperlight2.state=1
'bumperlight2a.state=1
bumpertimer2.enabled=1
end sub
sub bumpertimer2_timer()
bumperlight2.state=0
bumperlight2a.state=0
bumpertimer2.enabled=0
end Sub

sub bumpertimertrig3()
bumperlight3.state=1
'bumperlight3a.state=1
bumpertimer3.enabled=1
end sub
sub bumpertimer3_timer()
bumperlight3.state=0
bumperlight3a.state=0
bumpertimer3.enabled=0
end Sub
dim lightswitch
lightswitch=0

sub llighttoggle()
lightswitch=lightswitch+1
if lightswitch >1 Then
lightswitch=0
end If
updatellight
updateinlanelights
end Sub

sub llightsoff()
llight1.state=0
llight2.state=0
end Sub

sub updatellight()
llightsoff
if lightswitch=0 Then
	llight1.state=1
elseif lightswitch=1 Then
	llight2.state=1
end If
end sub

sub kickbacklightsoff()
kblight1.state=0
kblight2.state=0
kblight3.state=0
kblight4.state=0
end Sub

sub updatekickbacklights()
kickbacklightsoff
if switches(player,61)=1 Then
kblight1.state=1
end If
if switches(player,62)=1 Then
kblight2.state=1
end If
if switches(player,63)=1 Then
kblight3.state=1
end If
if switches(player,64)=1 Then
kblight4.state=1
end If
end Sub

sub checkkickback()
if switches(player,1)=0 then
kickbacklight.state=0
kickbacklight1.state=0

if (switches(player,61)=1 and switches(player,62)=1 and switches(player,63)=1 )  or (switches(player,62)=1 and switches(player,63)=1 and switches(player,64)=1) or (switches(player,61)=1 and switches(player,63)=1 and switches(player,64)=1) or (switches(player,61)=1 and switches(player,62)=1 and switches(player,64)=1) Then
Kicker3.enabled=1
Kicker1.enabled=1
switches(player,1)=1
kickbacklight.state=1
kickbacklight1.state=1

end If

end if
end Sub

Sub targetkb1_Hit()
	'target sound comes from the a_Targets collection
targetkbtrigger1
End Sub
sub targetkbtrigger1()
if gameinprogress=true and tilt=false Then
switches(player,61)=1
updatekickbacklights
checkkickback
end if
end Sub


Sub targetkb2_Hit()
	'target sound comes from the a_Targets collection
targetkbtrigger2
End Sub
sub targetkbtrigger2()
if gameinprogress=true and tilt=false Then
switches(player,62)=1
updatekickbacklights
checkkickback
end if
end Sub

Sub targetkb3_Hit()
	'target sound comes from the a_Targets collection
targetkbtrigger3
End Sub
sub targetkbtrigger3()
if gameinprogress=true and tilt=false Then
switches(player,63)=1
updatekickbacklights
checkkickback
end if
end Sub

Sub targetkb4_Hit()
	'target sound comes from the a_Targets collection
targetkbtrigger4
End Sub
sub targetkbtrigger4()
if gameinprogress=true and tilt=false Then
switches(player,64)=1
updatekickbacklights
checkkickback
end if
end Sub

Sub Trigger13_Hit()
'if gameinprogress=true and tilt=false
rolloverlight.state=0

if rolltimer.enabled=0 Then

if gameinprogress=true and tilt=false then
brollsound
addscore 100
playsound "blip"
	gamevars(player,7)=gamevars(player,7)+1
if 	gamevars(player,7)>3 Then
	gamevars(player,7)=0
end If
'if gamevars(player,7)=0 Then

'end Sub
updatespinnerarrow
updateinlanelights
flashertrig4
end if
rolltimertrig
end if
'end if
End Sub

Sub Trigger13_unHit()
rolloverlight.state=0
end sub

sub inlanelightsoff()
LEFTINLANELIGHT.STATE=0
RIGHTINLANELIGHT.STATE=0
leftinlanelight1.state=0
leftinlanelight2.state=0
leftinlanelight3.state=0
rightinlanelight1.state=0
rightinlanelight2.state=0
rightinlanelight3.state=0
end sub


sub updateinlanelights()
inlanelightsoff
select case gamevars (player, 7)
case 0
case 1
select case lightswitch
case 0
leftinlanelight1.state=1
LEFTINLANELIGHT.STATE=1
case 1
rightinlanelight1.state=1
RIGHTINLANELIGHT.STATE=1
end select
case 2

select case lightswitch
case 0
leftinlanelight2.state=1
LEFTINLANELIGHT.STATE=1
case 1
rightinlanelight2.state=1
RIGHTINLANELIGHT.STATE=1
end select

case 3
select case lightswitch
case 0
leftinlanelight3.state=1
LEFTINLANELIGHT.STATE=1
case 1
rightinlanelight3.state=1
RIGHTINLANELIGHT.STATE=1
end select

end Select
end Sub

sub Trigger1_hit()
TRIGGERTRIG1
end Sub

SUB TRIGGERTRIG1() :pupevent 811
if tilt=false and gameinprogress=true Then
crsound
PLAYFX 20
if ballsinplay>1 Then
addscore (5000*(1+gamevars(player,1)))
flashertrig1
flashertrig2
flashertrig3
flashertrig4
flashertrig5
end if
LightSeq1.play SeqCircleInOn, 10,1,0
if leftinlanetimer.enabled=1 Then
addscore 5000
addbonus 1
addbonus 1
addbonus 1
addbonus 1
addbonus 1
'playfx 18
else 
addscore 2500
end if

'PLAYSOUND "KNOCK"
advancerightramp
if ballsinplay >1 Then
select case gamevars(player,74)
case 0
addscore 5000
addbonus 1
'updatebonuslights.

case 1
addscore 10000
addbonus 2
updatebonuslights
case 2
addscore 15000
addbonus 3
updatebonuslights
case 3
addscore 20000
addbonus 4
updatebonuslights
end select
end if
combotrig
end if


END Sub

Sub advancerightramp()
gamevars(PLAYER,13)=gamevars(PLAYER,13)+1
if gamevars(player,13)>3 Then
gamevars(player,13)=3
end if
IF gamevars(PLAYER,13)=3 and switches(player,18)=0 Then
switches(player,72)=1
'updatelogolights
	gamevars(PLAYER,13)=0 'RESET VALUE OF RIGHT RAMP
	advancelchannel
END if
UPDATERRAMPLIGHTS


end Sub
sub advancelchannel()
gamevars(PLAYER, 74)=gamevars(PLAYER, 74)+1 'add one to left saucer
	IF gamevars(PLAYER, 74)>3 Then
		gamevars(PLAYER, 74)=3
	end if
UPDATELCHANNEL
end Sub

SUB UPDATERRAMPLIGHTS
RRAMPLIGHTSOFF
SELECT CASE gamevars(PLAYER,13)
case 0
RRAMPL1.STATE=2
CASE 1
RRAMPL1.STATE=1
RRAMPL2.STATE=2
CASE 2
RRAMPL1.STATE=1
RRAMPL2.STATE=1
RRAMPL3.STATE=2
CASE 3
RRAMPL1.STATE=2
RRAMPL2.STATE=2
RRAMPL3.STATE=2
END Select

if gamevars(player,74)>=3 then
RRAMPL1.STATE=1
RRAMPL2.STATE=1
RRAMPL3.STATE=1
end if
END Sub





SUB RRAMPLIGHTSOFF()
RRAMPL1.STATE=0
RRAMPL2.STATE=0
RRAMPL3.STATE=0
END Sub

SUB CHECKRRAMP()
IF gamevars(PLAYER,23)=3 Then
gamevars(PLAYER,23)=0
gamevars(PLAYER,74)=gamevars(PLAYER,74)+1 'ADVANCE LEFT CHANNEL VALUE
	IF gamevars(PLAYER,17)>3 Then 
		gamevars(PLAYER,17)=3
	END If
UPDATELCHANNEL

END If
END Sub
SUB LCHANNELLIGHTSOFF()
LCHANNELL1.STATE=0
LCHANNELL2.STATE=0
LCHANNELL3.STATE=0
LCHANNELL4.STATE=0
END Sub

SUB UPDATELCHANNEL()
LCHANNELLIGHTSOFF

SELECT CASE switches(PLAYER,75)' left channel ready
cASE 0
	select case gamevars(PLAYER, 74)
	CASE 0
	LCHANNELL1.STATE=1
	CASE 1
	LCHANNELL1.STATE=1
	LCHANNELL2.STATE=1
	CASE 2

	LCHANNELL1.STATE=1
	LCHANNELL2.STATE=1
	LCHANNELL3.STATE=1
	CASE 3
	LCHANNELL1.STATE=1
	LCHANNELL2.STATE=1
	LCHANNELL3.STATE=1
	LCHANNELL4.STATE=1
	end select
case 1
	select case gamevars(PLAYER,17)
	CASE 0
	LCHANNELL1.STATE=2
	CASE 1
	LCHANNELL1.STATE=2
	LCHANNELL2.STATE=2
	CASE 2

	LCHANNELL1.STATE=2
	LCHANNELL2.STATE=2
	LCHANNELL3.STATE=2
	CASE 3
	LCHANNELL1.STATE=2
	LCHANNELL2.STATE=2
	LCHANNELL3.STATE=2
	LCHANNELL4.STATE=2
	end select
END SELECT

END Sub





sub Trigger2_hit() :pupevent 811
if tilt=false and gameinprogress=true Then
prsound
combotrig
PLAYFX 20
if ballsinplay>1 Then
'addscore (5000*(1+gamevars(player,1))
flashertrig1
flashertrig2
flashertrig3
flashertrig4
flashertrig5
end if
LightSeq1.play SeqCircleInOn, 10,1,0
	if rightinlanetimer.enabled=1 then
		gamevars(player, 8)=gamevars(player,8)+1
playfx 18
	if gamevars(player,8)>5 and switches(player, 18)=0 Then
		gamevars(player, 8)=5
		switches(player,71)=1'strawon
		'updatelogolights
	end If
	end If

		gamevars(player, 8)=gamevars(player,8)+1

	if gamevars(player,8)>5 and switches(player, 18)=0 Then
		gamevars(player, 8)=5
		switches(player,71)=1'strawon
		'updatelogolights
	end If

select case gamevars(player,8)
	case 0
	addscore 1000
	case 1
	addscore 2500
	case 2
	addscore 5000
	case 3
	addscore 7500
	case 4
	addscore 10000
	case 5
	end Select

	updatelrl
	addscore 500
end if

			if gamevars(player,8) =5 and switches(player,8)=0 and switches(player,10)=0 and switches(player,73)=0 Then
				lightextraball
			end if



if ballsinplay>1 then
select case gamevars(player,17)
case 0
addscore 5000*ballsinplay
case 1
addscore 10000*ballsinplay
case 2
addscore 15000*ballsinplay
case 3
addscore 20000*BALLSINPLAY
end select



END IF

end Sub


Sub Trigger4_Hit()'leftinlane
RandomSoundRollover
IF LRWAIT2.ENABLED=0 Then
LRWAIT2.ENABLED=1
if tilt=false and gameinprogress=True Then
playlaugh
advancertargets
'leftinlanetimer.enabled=1
leftinlanetrigger
'Light16.state=1
IF lightswitch=0 THEN
PLAYFX 18
SELECT CASE gamevars(PLAYER,7)
CASE 0
CASE 1
addbonus 1
CASE 2
addbonus 1
addbonus 1
CASE 3
addbonus 1
addbonus 1
addbonus 1
END SELECT
END IF
	llighttoggle

end if
END IF
End Sub

dim leftinlanecounter
leftinlanecounter=0

sub leftinlanetrigger()
leftinlanecounter=0
leftinlanetimer.enabled=0
leftinlanecounter=5
leftinlanetimer.enabled=1
Light16.state=0
end Sub

sub leftinlanetimer_timer()
leftinlanecounter=leftinlanecounter-1
if leftinlanecounter<=0 Then
leftinlanetimer.enabled=0
Light16.state=0
end If



end Sub

Sub Trigger5_Hit()'rightinlane
RandomSoundRollover
IF LRWAIT.ENABLED=0 Then
LRWAIT.ENABLED=1
trigger5trig
END IF
End Sub

sub trigger5trig()
if tilt=false and gameinprogress=True Then
	playlaugh

tritrig 1
rightinlanetimercountertrig
IF lightswitch=0 THEN
PLAYFX 18
SELECT CASE gamevars(PLAYER,7)
CASE 0
CASE 1
addbonus 1
CASE 2
addbonus 1
addbonus 1
CASE 3
addbonus 1
addbonus 1
addbonus 1
END SELECT
END IF
llighttoggle
end if
end Sub

dim togglerampswitch
togglerampswitch=0

sub toggleramp(togglerampswitch)
playsound "solenoidon"

select case togglerampswitch
case 0
	Ramp5.collidable=1
	Ramp5up.collidable=0

	'Ramp5.visible=1
	'Ramp5up.visible=0

primupper.visible=0
primlower.visible=1
case 1
	Ramp5.collidable=0
	Ramp5up.collidable=1
	'Ramp5.visible=0
	'Ramp5up.visible=1
primupper.visible=1
primlower.visible=0
pupevent 817

end Select	

end Sub


sub mtarg1_hit()
mtargtrigger1
end Sub


sub mtarg2_hit()
mtargtrigger2
end Sub


sub mtarg3_hit()
mtargtrigger3
end Sub


sub mtarg4_hit()
mtargtrigger4
end Sub


sub mtarg5_hit()
mtargtrigger5
end Sub


sub mtarglightoff()
mtl1.state=0
mtl2.state=0
mtl3.state=0
mtl4.state=0
mtl5.state=0

end Sub

sub updatemtarglight()
mtarglightoff
if switches(player,13)=1 Then
mtl1.state=1
end If

if switches(player,14)=1 Then
mtl2.state=1
end If

if switches(player,15)=1 Then
mtl3.state=1
end If

if switches(player,16)=1 Then
mtl4.state=1
end If

if switches(player,17)=1 Then
mtl5.state=1
end If
end Sub

sub mtargtrigger1()
if tilt=false and gameinprogress=true Then
if switches(player,13)=0 Then
addbonus 1
end If
switches(player,13)=1
playfx 1
addscore 1000
updatemtarglight
checkmtargs
CROWTRIGGER
end if
end Sub


sub mtargtrigger2()
if tilt=false and gameinprogress=true Then
if switches(player,14)=0 Then
addbonus 1
end If
switches(player,14)=1
playfx 1
addscore 500
updatemtarglight
checkmtargs
CROWTRIGGER
end if
end Sub

sub mtargtrigger3()
if tilt=false and gameinprogress=true Then
if switches(player,15)=0 Then
addbonus 1
end If
switches(player,15)=1
playfx 1
addscore 500
updatemtarglight
checkmtargs
CROWTRIGGER
end if
end Sub

sub mtargtrigger4()
if tilt=false and gameinprogress=true Then
if switches(player,16)=0 Then
addbonus 1
end If

switches(player,16)=1

playfx 1
addscore 500
updatemtarglight
checkmtargs
CROWTRIGGER
end if
end Sub

sub mtargtrigger5()
if tilt=false and gameinprogress=true Then
if switches(player,17)=0 Then
addbonus 1
end If

switches(player,17)=1
playfx 1
addscore 1000
updatemtarglight
checkmtargs
CROWTRIGGER
end if
end Sub


sub checkmtargs()
if switches(player,13)=1 and switches(player,14)=1 and switches(player,15)=1 and switches(player,16)=1 and switches(player,17)=1 Then
if PRIMUPPER.VISIBLE=0 THEN
addscore 10000
playfx 22
toggleramp 1
flashertrig4
flashertrig2
addbonus 1
addbonus 1
addbonus 1
select case switches(player,55)
case 0
dmdmessages 6
case 1
dmdmessages 7
end Select
end If
end If
end Sub

Sub rt1_Hit()
	RTTRIG1
End Sub
Sub rt2_Hit()
	RTTRIG2
End Sub
Sub rt3_Hit()
	RTTRIG3
End Sub

sub advancertargets()
gamevars(player,66)=gamevars(player,66)+1
if gamevars(player,66)>2 Then
gamevars(player,66)=0

end If
select case gamevars(player,66)
case 0
gamevars(player,67)=2
gamevars(player,68)=3
gamevars(player,69)=4
'playsound "knock"
case 1
gamevars(player,67)=3
gamevars(player,68)=4
gamevars(player,69)=2
case 2
gamevars(player,67)=4
gamevars(player,68)=2
gamevars(player,69)=3
end Select
UPDATERTLIGHTS
end Sub


SUB RTTRIG1()
IF TILT=FALSE AND GAMEINPROGRESS=TRUE Then
IF switches(PLAYER, gamevars(player,67))=0 Then
CROWTRIGGER
	switches(PLAYER, gamevars(player,67))=1
	UPDATERTLIGHTS
addscore 500
addbonus 1
END If
checkrt
END IF
END Sub

SUB RTTRIG2()
IF TILT=FALSE AND GAMEINPROGRESS=TRUE Then
IF switches(PLAYER, gamevars(player,68))=0 Then
CROWTRIGGER
	switches(PLAYER, gamevars(player,68))=1
	UPDATERTLIGHTS
addscore 500
addbonus 1
END If
checkrt
END IF
END Sub

SUB RTTRIG3()
IF TILT=FALSE AND GAMEINPROGRESS=TRUE Then
IF switches(PLAYER, gamevars(player,69))=0 Then
CROWTRIGGER
	switches(PLAYER, gamevars(player,69))=1
addscore 500
addbonus 1
	UPDATERTLIGHTS
END If
checkrt
END IF
END Sub

SUB RTLIGHTSOFF()
RTL1.STATE=0
RTL2.STATE=0
RTL3.STATE=0
END Sub

sub checkrt()
if switches(player,2)=1 and switches(player,3)=1 and switches(player,4)=1 then
gamevars(player,72)=gamevars(player,72)+1
if gamevars(PLAYER,72)>3 Then
gamevars(PLAYER,72)=3
end If

select case gamevars(player,72)
case 1
dmdmessages 12

case 2
dmdmessages 9
case 3
dmdmessages 10
end select
switches(player,2)=0
switches(player,3)=0
switches(player,4)=0
UPDATERTLIGHTS
UPDATEBUMPERSTATUSLIGHTS
updatebumpervalue
Else
UPDATEBUMPERSTATUSLIGHTS
updatebumpervalue
end If

end Sub

SUB UPDATERTLIGHTS()
RTLIGHTSOFF

select case gamevars(player, 66)
case 0

IF switches(PLAYER,2)=1 Then
RTL1.STATE=1
END If
IF switches(PLAYER,3)=1 Then
RTL2.STATE=1
END If
IF switches(PLAYER,4)=1 Then
RTL3.STATE=1
END If

case 1

IF switches(PLAYER,3)=1 Then
RTL1.STATE=1
END If

IF switches(PLAYER,4)=1 Then
RTL2.STATE=1
END If

IF switches(PLAYER,2)=1 Then
RTL3.STATE=1
end If

case 2

IF switches(PLAYER,4)=1 Then
RTL1.STATE=1
END If

IF switches(PLAYER,2)=1 Then
RTL2.STATE=1
END If

IF switches(PLAYER,3)=1 Then
RTL3.STATE=1
END If

end Select



END Sub


SUB BUMPERSTATUSLIGHTSOFF()
bumperlightON1.STATE=0
bumperlightON2.STATE=0
bumperlightON3.STATE=0
END Sub

SUB UPDATEBUMPERSTATUSLIGHTS()
BUMPERSTATUSLIGHTSOFF
SELECT CASE gamevars(PLAYER,72)
CASE 1
bumperlightON1.STATE=1
bumperlightON2.STATE=1
bumperlightON3.STATE=1
Case 2
bumperlightON1.STATE=2
bumperlightON2.STATE=2
bumperlightON3.STATE=2
case 3
bumperlightON1.STATE=3
bumperlightON2.STATE=3
bumperlightON3.STATE=3
end select

end Sub

sub flashertrig1()
flasher1.state=1
flashera1.state=1
flasherprim1.image="dome2_0_red"
flashertimer1.enabled=1
end Sub

sub flashertimer1_timer()
flasher1.state=0
flashera1.state=0
flasherprim1.image="dome2_0_red_dark"
flashertimer1.enabled=0
end Sub

sub flashertrig2()
flasher2.state=1
flashera2.state=1
flasherprim2.image="dome2_0_red"

flashertimer2.enabled=1
end Sub

sub flashertimer2_timer()
flasher2.state=0
flashera2.state=0
flasherprim2.image="dome2_0_red_dark"
flashertimer2.enabled=0
end Sub

sub flashertrig3()
flasher3.state=1
flashera3.state=1
flasherprim3.image="dome2_0_red"

flashertimer3.enabled=1
end Sub

sub flashertimer3_timer()
flasher3.state=0
flashera3.state=0
flasherprim3.image="dome2_0_red_dark"
flashertimer3.enabled=0
end Sub

sub flashertrig4()
flasher4.state=1
flashera4.state=1
flasherprim4.image="dome2_0_red"

flashertimer4.enabled=1
end Sub

sub flashertimer4_timer()
flasher4.state=0
flashera4.state=0
flasherprim4.image="dome2_0_red_dark"
flashertimer4.enabled=0
end Sub

sub flashertrig5()
flasher5.state=1
flashera5.state=1
flasherprim5.image="dome2_0_red"
flashertimer5.enabled=1
end Sub

sub flashertimer5_timer()
flasher5.state=0
flashera5.state=0
flasherprim5.image="dome2_0_red_dark"
flashertimer5.enabled=0
end Sub

sub lrloff()
lrl1.state=0
lrl2.state=0
lrl3.state=0
lrl4.state=0
lrl5.state=0
end sub

sub updatelrl()
lrloff
select Case gamevars(player, 8)
case 1
lrl1.state=1
case 2
lrl2.state=1
case 3
lrl3.state=1
case 4
lrl4.state=1
case 5
lrl5.state=1
end select
end Sub
dim rightinlanetimercounter
	rightinlanetimercounter=0

sub rightinlanetimer_timer()
if rightinlanetimercounter >0 Then
rightinlanetimercounter=rightinlanetimercounter-1
Elseif rightinlanetimercounter=0 then
rightinlanetimer.enabled=0
light28.state=0
end If
end Sub

sub rightinlanetimercountertrig()
rightinlanetimer.enabled=0
light28.state=1
rightinlanetimercounter=5
rightinlanetimer.enabled=1
end sub

sub posttoggle()
if post1.isdropped=1 Then
post1.isdropped=0
post2.isdropped=0
playsound "solenoidon"
elseif post1.isdropped=0 Then
post1.isdropped=1
post2.isdropped=1
playsound "solenoidon"
end if
end sub

Sub Target1_Hit()
	target1trig
End Sub

sub target1trig()
if gameinprogress=true and tilt=false then
if lightswitch=0 then
addscore 500
addbonus 1
CROWTRIGGER
advancelefttarget
else
addscore 100
end If
end If
end Sub

Sub Target2_Hit()
	target2trig
End Sub

sub target2trig()
if gameinprogress=true and tilt=false then
if lightswitch=1 then
addscore 500
addbonus 1
advancelefttarget
CROWTRIGGER
else
addscore 100
end If
end If
end sub

sub advancelefttarget()
gamevars(player, 60)=gamevars(player,60)+1
if gamevars(player,60)>3 Then
gamevars(player,60)=3
switches(PLAYER,75)=1
end If
LEFTTARGETCHECK
updatelefttargetlights
end Sub

SUB LEFTTARGETCHECK()
IF gamevars(player,60)=3 AND switches(PLAYER,75)=0 THEN
switches(PLAYER,75)=1
updatelefttargetlights
END If
UPDATELCHANNEL

END Sub


sub lefttargetlightsoff()
ltl1.state=0
ltl2.state=0
ltl3.state=0
end Sub

sub updatelefttargetlights()
lefttargetlightsoff
select case gamevars(player,60)
case 1
ltl1.state=1

case 2
ltl1.state=1
ltl2.state=1

case 3
ltl1.state=1
ltl2.state=1
ltl3.state=1
end Select
end Sub


sub kicker4_hit() :pupevent 808
playmechsound 3
tritrig 4
LightSeq1.play SeqCircleInOn, 10,1,0
lefttimer.enabled=1
end Sub

sub lefttimer_timer()
kicker4.kick 180, 30
lefttimer.enabled=0
triggersaucer
playmechsound 4
flashertrig1
flashertrig4
flashertrig3
end Sub

sub triggersaucer()
	if gameinprogress=true and tilt=False then
		extraballcheck
			if switches(PLAYER,75)=1 Then
				select case gamevars(player,74)
				case 0
					addscore 500
					addbonus 1
				case 1
					addscore 10000
					playfx 20
					addbonus 3
				case 2
					addscore 15000
					playfx 20
					addbonus 3
				case 3
					addbonus 3
					addscore 20000
					playfx 20
				end select
				
				'if gamevars(player,74)<4 Then 'code for keepon
					switches(PLAYER,75)=0
				'elseif gamevars(player,74)>=4 Then
				'	switches(PLAYER,75)=1

				'end If

				updatelefttargetlights
				UPDATELCHANNEL
			end If
	Else
		PLAYFX 17
		addbonus 1
		ADDSCORE 100
	end if

end Sub


dim tripulsesend
dim tripulsecounter

sub tritrig(tripulsesend)
tripulsecounter=0
triplepulsetimer.enabled=1
end Sub

sub triplepulsetimer_timer()
tripulsecounter=tripulsecounter+1
flashertrig1
select case tripulsesend
case 1
flashertrig1
case 2
flashertrig2
case 3
flashertrig3
case 4
flashertrig4
case 5
flashertrig1
end Select
if tripulsecounter >2 Then
triplepulsetimer.enabled=0
end If
end sub

SUB LAUNCHMULTIBALL()
Kicker5.ENABLED=1
mblaunchsound
switches(PLAYER,55)=0
troughrelease
pupevent 818
togglerampswitch=1
END Sub


Sub Kicker5_Hit()
	PlaySoundAt "solenoidon", Kicker5
	KICKER5.KICK 0, 70
	KICKER5.ENABLED=0
End Sub

sub addbonus(bonuspoints)
gamevars(player,4)=gamevars(player,4)+bonuspoints
if gamevars(player,4)>39 then
gamevars(player,4)=39
else
'playsound "blip"
end if

updatebonuslights
end sub

sub updatebonuslights()
'bonuslightsoff
'is greater than 10> if so light 10 light1
'remainder to light the rest
if (gamevars(player,4) mod 10)<=9 Then
for c=0 to ((gamevars(player,4) mod 10)-1)
'bonuslightarray(c).state=1
next

end If

if gamevars(player,4) >=10 and gamevars(player,4)<20 Then
b10.state=1
elseif (gamevars(player,4) >=20 and gamevars(player,4)<30) Then
b20.state=1
elseif gamevars(player,4)>=30 then
b30.state=1
end If
end sub

sub upperrolloveroff()
ur1.state=0
ur2.state=0
ur3.state=0
end Sub

sub updateupperrollovers()
upperrolloveroff
if switches(player, gamevars(player,51))=1 Then
ur1.state=1
end If
if switches(player, gamevars(player,52))=1 Then
ur2.state=1
end If
if switches(player, gamevars(player,53))=1 Then
ur3.state=1
end If
end sub

sub incurvalue()
gamevars(player,50)=gamevars(player,50)+1
if gamevars(player,50)=3 Then
gamevars(player,50)=0
end If
for c=0 to 3
gamevars(player, (51+c))=gamevars(player, (51+c))+1
if gamevars(player, (51+c))>23 Then
gamevars(player, (51+c))=gamevars(player, (51+c))-3
end if
Next

updateupperrollovers
end Sub

sub decurvalue()
gamevars(player,50)=gamevars(player,50)-1
if gamevars(player,50)=-1 Then
gamevars(player,50)=2
end If
for c=0 to 3
gamevars(player, (51+c))=gamevars(player, (51+c))-1
if gamevars(player, (51+c))<=20 Then
gamevars(player, (51+c))=gamevars(player, (51+c))+3
end if
Next

updateupperrollovers
end Sub


sub checkbonusmultitimer()
urtimer.enabled=1
end Sub

sub urtimer_timer()
checkbonusmulti
urtimer.enabled=0
end Sub

sub checkbonusmulti()
if switches(player,21)=1 and switches(player,21)=1 and switches(player,23)=1 then
advancebonusmultiplier
addscore 5000
switches(player,21)=0
switches(player,22)=0
switches(player,23)=0
upperrolloveroff
end if
end Sub

SUB URWAIT_TIMER()
URWAIT.ENABLED=0
END Sub

SUB LRWAIT_TIMER()
LRWAIT.ENABLED=0
END Sub
SUB LRWAIT2_TIMER()
LRWAIT2.ENABLED=0
END Sub

Sub Trigger8_Hit()
RandomSoundRollover
IF URWAIT.ENABLED=0 Then
URWAIT.ENABLED=1
	trigger8trig
END If
End Sub

sub trigger8trig()
if tilt=false and gameinprogress=true Then
RESETCOMBOTRIG
if switches(player,(gamevars(player,51)))=0 Then
playfx 21
switches(player,(gamevars(player,51)))=1
addbonus 1
addscore 1000
end If
updateupperrollovers
checkbonusmultitimer
end if
end Sub

Sub Trigger9_Hit()
RandomSoundRollover
IF URWAIT.ENABLED=0 Then
URWAIT.ENABLED=1
	trigger9trig
END If
End Sub

sub trigger9trig()
if tilt=false and gameinprogress=true Then
RESETCOMBOTRIG
if switches(player,(gamevars(player,52)))=0 Then
PLAYFX 21
switches(player,(gamevars(player,52)))=1
addbonus 1
addscore 1000
end If
updateupperrollovers
checkbonusmultitimer
end if
end Sub


Sub Trigger10_Hit()
RandomSoundRollover
IF URWAIT.ENABLED=0 Then
URWAIT.ENABLED=1
	trigger10trig
END IF
End Sub

sub trigger10trig()
if tilt=false and gameinprogress=true Then
RESETCOMBOTRIG
if switches(player,(gamevars(player,53)))=0 Then
PLAYFX 21
switches(player,(gamevars(player,53)))=1
addbonus 1
addscore 1000
end If
updateupperrollovers
checkbonusmultitimer
end if
end Sub


sub advancebonusmultiplier()
gamevars(player,1)=gamevars(player,1)+1
if gamevars(player,1)<5 Then
dmdmessages 5
downwardstrobetrig
end If
if gamevars(player,1)>4 Then
gamevars(player,1)=4
end if

select case gamevars(player,1)
case 1
playvox 51
pupevent 812 
case 2
playvox 52
pupevent 813
case 3
playvox 53
pupevent 814
case 4
if bm4.state=0 Then
playvox 54
pupevent 815
end If
end select
'dmdmessages 1 ' bonusmultiplier advance message
updatebonusmultiplier
end Sub

sub bonusmultiplieroff()
bm1.state=0
bm2.state=0
bm3.state=0
bm4.state=0
end Sub

sub updatebonusmultiplier()
bonusmultiplieroff
select case gamevars(player,1)
case 0
case 1
bm1.state=1
case 2
bm2.state=1
case 3
bm3.state=1
case 4
bm4.state=1
end Select
end Sub

sub spintrig()
spinnerlight.state=1
spinnertrigtimer.enabled=1
end Sub

sub spinnertrigtimer_timer()
spinnertrigtimer.enabled=0
spinnerlight.state=0
end Sub


'sub logolightsoff()
'logo1.state=0
'logo2.state=0
'logo3.state=0
'logo4.state=0
'logo5.state=0
'logo6.state=0
'logo7.state=0
'logo8.state=0

'end Sub

'sub updatelogolights()
'logolightsoff
'if switches(player,71)=1 Then'straw
'logo1.state=1
'logo2.state=1
'logo3.state=1
'logo4.state=1
'logo5.state=1

'end if
'if switches(player,72)=1 Then 'man
'logo8.state=1
'logo6.state=1
'logo7.state=1
'end if
'if switches(player,18)=1 Then
'logo1.state=2
'logo2.state=2
'logo3.state=2
'logo4.state=2
'logo5.state=2
'logo6.state=2
'logo7.state=2
'logo8.state=2
KnockerSolenoid
'end if


'end Sub

sub leftstripoff()
LightSTRIPa1.state=0
LightSTRIPa2.state=0
LightSTRIPa3.state=0
LightSTRIPa4.state=0
LightSTRIPa5.state=0
LightSTRIPa6.state=0
LightSTRIPa7.state=0
LightSTRIPA8.state=0
LightSTRIPa9.state=0

end Sub

sub leftstripon()

end sub

sub rightstripoff()
LightSTRIPB1.state=0
LightSTRIPB2.state=0
LightSTRIPB3.state=0
LightSTRIPB4.state=0
LightSTRIPB5.state=0
LightSTRIPB6.state=0
LightSTRIPB7.state=0
end Sub

sub rightstripon()
LightSTRIPB1.state=2
LightSTRIPB2.state=2
LightSTRIPB3.state=2
LightSTRIPB4.state=2
LightSTRIPB5.state=2
LightSTRIPB6.state=2
LightSTRIPB7.state=2

end sub



'//////////////////////////////////////////////////////////
'//////////////////////////////////////////////////////////
'//////////////////////////////////////////////////////////
sub test1()'u to trigger
'advancerightramp
'trigger10trig
'advancebonusmultiplier
'switches(player,71)=1
'switches(player,72)=1
'updatelogolights
'Trigger2_hit
'mtarg1_hit
'mtarg2_hit
'mtarg3_hit
'mtarg4_hit
'mtarg5_hit
'downwardstrobetrig
combotrig
end sub



Sub Spinner1_Spin()
	playmechsound 2
spintrigger
End Sub

sub spintrigger()
if gameinprogress=true and tilt=false Then
	if switches(player, 18)=1 then
		addbonus 1
	end if

spintrig
end if
if gameinprogress=true and tilt=false Then
if gamevars(player,7)=0 then
addscore 500
flashertrig1
flashertrig2
Else
addscore 50
end If
end if
end Sub


DIM FXSOUND
SUB PLAYFX(FXSOUND)
SELECT CASE FXSOUND
CASE 1
STOPSOUND "STRAWa"
PLAYSOUND" STRAWa"
CASE 2
STOPSOUND "STRAWB"
PLAYSOUND" STRAWB"
CASE 3
STOPSOUND "STRAWC"
PLAYSOUND "STRAWC"
CASE 4
STOPSOUND "STRAWD"
PLAYSOUND "STRAWD"
CASE 5
STOPSOUND "STRAWE"
PLAYSOUND "STRAWE"
CASE 6
STOPSOUND "STRAWF"
PLAYSOUND "STRAWF"
CASE 7
STOPSOUND "STRAWG"
PLAYSOUND "STRAWG"
CASE 8
STOPSOUND "STRAWH"
PLAYSOUND "STRAWH"
CASE 9
STOPSOUND "STRAWI"
PLAYSOUND "STRAWI"
CASE 10
STOPSOUND "STRAWJ"
PLAYSOUND "STRAWJ"
CASE 11
STOPSOUND "STRAWK"
PLAYSOUND "STRAWK"
CASE 12
STOPSOUND "FXBUMPER"
PLAYSOUND "FXBUMPER"
CASE 13
STOPSOUND "FXDRAIN"
PLAYSOUND "FXDRAIN"
CASE 14
STOPSOUND "FXKICKBACK"
PLAYSOUND "FXKICKBACK"
CASE 15
'STOPSOUND "FXSLING_LEFT"
'PLAYSOUND "FXSLING_LEFT"
CASE 16
'STOPSOUND "FXSLING_RIGHT"
'PLAYSOUND "FXSLING_RIGHT"
CASE 17
STOPSOUND "FXBIGBUMPER"
PLAYSOUND "FXBIGBUMPER"
CASE 18
STOPSOUND "FXZAP"
PLAYSOUND "FXZAP"
CASE 19
STOPSOUND "FXblock"
PLAYSOUND "FXblock" 
case 20
STOPSOUND "FXfullcharge"
PLAYSOUND "FXfullcharge"
case 21
STOPSOUND "FXincrement"
PLAYSOUND "FXincrement"
case 22
STOPSOUND "FXriser4"
PLAYSOUND "FXriser4"
case 23
'STOPSOUND "FXextraball"
'PLAYSOUND "FXextraball"


END SELECT
END SUB

dim musicplay

sub stopmusic
stopsound "bonusbeat"
stopsound "T1 music"
stopsound "strawend"
end Sub
sub PlayTableMusic(musicplay)
stopmusic
select case musicplay
case 1
playsound "bonusbeat", -1
case 2
'playsound "T1 music", -1
case 3
'playsound "strawend"
end Select
end sub

DIM CCOUNTER
CCOUNTER=1
SUB CROWTRIGGER()
CCOUNTER=CCOUNTER+1
IF CCOUNTER>5 Then
CCOUNTER=1
END IF
STOPSOUND "CROW1"
STOPSOUND "CROW2"
STOPSOUND "CROW3"
STOPSOUND "CROW4"
STOPSOUND "CROW5"
SELECT CASE CCOUNTER
CASE 1
PLAYSOUND "CROW1"
CASE 2
PLAYSOUND "CROW2"
CASE 3
PLAYSOUND "CROW3"
CASE 4
PLAYSOUND "CROW4"
CASE 5
PLAYSOUND "CROW5"
END Select
END Sub


sub bumpervalueoff()
bumpervalue1.state=0
bumpervalue2.state=0
bumpervalue3.state=0
bumpervalue4.state=0
end Sub

sub updatebumpervalue()
bumpervalueoff
select case gamevars(player,72)
case 0
bumpervalue1.state=1
case 1
bumpervalue2.state=1
case 2
bumpervalue3.state=1
case 3
bumpervalue4.state=1
end select
end Sub



Function CreditText()
	If FreePlay=1 Then CreditText = "Free Play" Else CreditText = "Credits " & credits
End Function

Sub DMDScore()
	If Not UltraDMD is Nothing Then
		On Error Resume Next
		OldDMDPrio = 0
		UltraDMD.DisplayScoreboard Players, Player, Score(1), Score(2), Score(3), Score(4), "Ball " & (Ball+1), CreditText
		On Error GoTo 0
	End If
End sub
Sub DMDScene (background, toptext, topbright, bottomtext, bottombright, animatein, pause, animateout, prio)		'regular DMD call with priority
	If prio >= OldDMDPrio Then
		If prio = 301 AND OldDMDPrio = 301 Then		'Must be a bumper animation'
			DMDModify 15, toptext, bottomtext
		ElseIf prio = 301 AND OldDMDPrio <> 301 Then
			DMDPop background, toptext, topbright, bottomtext, bottombright, animatein, pause, animateout
		Else
			DMDSceneInt background, toptext, topbright, bottomtext, bottombright, animatein, pause, animateout
		End If
		OldDMDPrio = prio
	End If
End Sub

Sub DMDModify(SceneID, toptext, bottomtext)
	UltraDMD.ModifyScene00 15, "", bottomtext
End Sub

Sub DMDpop(background, toptext, topbright, bottomtext, bottombright, animatein, pause, animateout)
	UltraDMD.DisplayScene00ExWithId 15, False, background, toptext, topbright, -1, bottomtext, bottombright, -1, animatein, pause*pauseadjuster, animateout
End Sub

sub dmdblank()

	If Not UltraDMD is Nothing Then
		UltraDMD.CancelRendering
		UltraDMD.DisplayScene00 "", "", 15, "", 15, 14, 0, 14
			TiDMDScore.Enabled = True
end if
End Sub


Sub DMDSceneInt (background, toptext, topbright, bottomtext, bottombright, animatein, pause, animateout)		'This gets called if the priority is greater than or equal to the current scene in order to interrupt it
	Dim X
	If Not UltraDMD is Nothing Then
		UltraDMD.CancelRendering
		UltraDMD.DisplayScene00 background, toptext, topbright, bottomtext, bottombright, animatein, pause*PauseAdjuster, animateout
		If pause > 0 OR animateIn < 14 OR animateOut < 14 Then
			TiDMDScore.Enabled = False
			TiDMDScore.Enabled = True
        End If
	End If
End Sub
 dim olddmdprio, prio

dim pauseadjuster
pauseadjuster=60
Sub DMDSceneQ (background, toptext, topbright, bottomtext, bottombright, animatein, pause, animateout)			'EP- Called to queue up a video
	Dim X
	If Not UltraDMD is Nothing Then
		UltraDMD.DisplayScene00 background, toptext, topbright, bottomtext, bottombright, animatein, pause*PauseAdjuster, animateout
		If pause > 0 OR animateIn < 14 OR animateOut < 14 Then
			TiDMDScore.Enabled = False
			TiDMDScore.Enabled = True
        End If
	End If
End Sub
OldDMDPrio = 0
Sub TiDMDScore_Timer()
	If Not UltraDMD is Nothing Then
		On Error Resume Next
		If Not UltraDMD.IsRendering Then
			'When the scene finishes rendering, then immediately display the scoreboard
			me.Enabled = False
			DMDScore()
		End If
		On Error GoTo 0
	End If
End Sub

'dmdmessages 6
dim messagetodisplay
sub dmdmessages(messagetodisplay)
select case messagetodisplay
case 0
'potc-title

DMDSceneQ "", "FORREST GUMP", 15, "BY Jagandy 82", 15, 7, 50, 5 '2100ms
case 1
'  
'UltraDMD.DisplayScene00Ex "",  "" & gamevars(player,1), 15, -1, "", -1, -1, 14, 0, 14
 
case 2
 UltraDMD.DisplayScene00Ex "", "Game Over", 15, -1, "", -1, -1, 14, 3000, 14
GAMEOVERTIMER.ENABLED=1
case 3
 UltraDMD.DisplayScene00Ex "", "Extra Ball", 15, -1, "", -1, -1, 14, 3000, 14
case 4
 UltraDMD.DisplayScene00Ex "", "player" & player, 15, -1, "Shoot Again", 15, -1, 14, 0, 14
case 5
 UltraDMD.DisplayScene00Ex "", "Bonus Multiplier", 15, -1, "X" & (gamevars(player,1)+1), 15, -1, 14, 3000, 14
case 6
 UltraDMD.DisplayScene00Ex "", "Lock your ball", 15, -1, "in the trap !", 15, -1, 14, 3000, 14
case 7
 UltraDMD.DisplayScene00Ex "", "Trap one more", 15, -1, "for multiball", 15, -1, 14, 3000, 14
case 8
 UltraDMD.DisplayScene00Ex "", "Ball Saved", 15, -1, "", -1, -1, 14, 0, 14
case 9
 UltraDMD.DisplayScene00Ex "", "Bumper Value", 15, -1, "500 per hit", 15, -1, 14, 3000, 14
case 10
 UltraDMD.DisplayScene00Ex "", "Bumper Value", 15, -1, "1000 per hit", 15, -1, 14, 3000, 14
case 11
	UltraDMD.CancelRendering
 UltraDMD.DisplayScene00Ex "", "Combo", 15, -1, "" & (comboshit-1), 15, -1, 14, 2000, 14
case 12
UltraDMD.DisplayScene00Ex "", "Bumper Value", 15, -1, "100 per hit", 15, -1, 14, 3000, 14
case 99
 UltraDMD.DisplayScene00Ex "", "FORREST GUMP", 15, -1, "by Jagandy 82", 15, -1, 14, 0, 800
end select

end Sub

SUB GAMEOVERTIMER_TIMER()
UltraDMD.CancelRendering
DMDScore
GAMEOVERTIMER.ENABLED=0
END Sub

' Ramp Soundss ' Thanks JP!!!
Sub RHelp1_Hit()
   PlaySoundAtBallVol "fx_metalrolling", 1
    
End Sub

Sub RHelp2_Hit()
    StopSound "fx_metalrolling"
    'drop sound comes from RollingTimer
End Sub

Sub RHelp3_Hit()
    PlaySoundAtBallVol "fx_metalrolling", 1
'    PlaySoundAtBallVol "fx_ballrampdrop", 1
End Sub

Sub RHelp4_Hit()
    StopSound "fx_metalrolling"
    'drop sound comes from RollingTimer
End Sub


sub extraballlightsoff()
extraball.state=0
shootagain.state=0
end Sub

sub updateextraball()
extraballlightsoff
if switches(player,8)=1 Then
extraball.state=1
end If
if switches(player,10)=1 Then
shootagain.state=1
end If
if shootagaincounter >0 Then
shootagain.state=2
end if

end Sub

sub extraballcheck()
if gameinprogress=true and tilt=false Then
if switches(player,8)=1 and switches(player,73)=0 Then
awardextraball
:pupevent 802
end If
end if
end Sub

sub lightextraball()
switches(player,8)=1
updateextraball
end sub

sub awardextraball()
dmdmessages 3
playvox 16
switches(player,8)=0
switches(player,10)=1
switches(player,73)=1
updateextraball
playfx 23
end Sub

sub trigbumpertrim1()
bumpertrim1.state=1
bttimer1.enabled=1
end Sub
sub bttimer1_timer()
bumpertrim1.state=0
bttimer1.enabled=0
end sub

sub trigbumpertrim2()
bumpertrim2.state=1
bttimer2.enabled=1
end Sub
sub bttimer2_timer()
bumpertrim2.state=0
bttimer2.enabled=0
end sub

sub trigbumpertrim3()
bumpertrim3.state=1
bttimer3.enabled=1
end Sub
sub bttimer3_timer()
bumpertrim3.state=0
bttimer3.enabled=0
end sub

dim shootagaincounter

sub shootagaintimertrig()
shootagaincounter=10
shootagaintimer.enabled=1
updateextraball
end Sub

sub shootagaintimer_timer()
if shootagaincounter>0 Then
shootagaincounter=shootagaincounter-1
elseif shootagaincounter=0 or shootagaincounter<0 Then
shootagaincounter=0
shootagaintimer.enabled=0
updateextraball
end If
end Sub

dim dscounter
sub downwardstrobetrig()
dscounter=0
downwardstrobe.enabled=1
end Sub

sub downwardstrobe_timer()
dscounter=dscounter+1
select case dscounter
case 1
flashertrig1
case 2
flashertrig2
case 3
flashertrig3
case 4
flashertrig4
case 5
flashertrig5
case 6
'dscounter.enabled=0
downwardstrobe.enabled=0
end select
end Sub

dim combocounter
dim comboshit
dim comboretrigger
DIM COMBOINPROCESS
COMBOINPROCESS=0






sub combotrig()
if comboINPROCESS=1 Then
CROWTRIGGER
	comboretrigger=1
	comboSHIT=comboshit+1
IF comboshit>=2 Then
	dmdmessages 11
END If
	flashertrig1
	flashertrig2
	flashertrig3
	flashertrig4
	flashertrig5
			IF COMBOSHIT=1 THEN: 
				ADDSCORE 5000
			
			ELSEIF COMBOSHIT=2 THEN 
				ADDSCORE 10000:
			ELSEIF COMBOSHIT=3 THEN 
				ADDSCORE 15000:
			ELSEIF COMBOSHIT>=4 THEN
				ADDSCORE 20000:
			END If

if comboINPROCESS=0 Then
	comboshit=0
	comboretrigger=0
	combocounter=7
	COMBOINPROCESS=1
	combotimer.enabled=1
end If
end Sub

sub combotimer_timer()
if combocounter >0 Then
combocounter=combocounter-1
	if comboretrigger=1 Then
		comboretrigger=0
	END IF
combocounter=7
'end if

elseif combocounter <=0 Then
RESETCOMBOTRIG
end If
end Sub

SUB RESETCOMBOTRIG()

combotimer.enabled=0
comboshit=0
comboretrigger=0
combocounter=0
COMBOINPROCESS=0
END Sub

Sub Trigger11_Hit()
	if gameinprogress=true and tilt=false Then
		addscore 10
if urcomboswitch=0 Then
combotrig
urcombotrigger
end If

	end if
End Sub
dim urcomboswitch
urcomboswitch=0

sub urcombotrigger()
urcomboswitch=1
urcombotimer.enabled=1
end Sub

sub urcombotimer_timer()
urcomboswitch=0
urcombotimer.enabled=0
end Sub


sub rolltimertrig()
rolltimer.enabled=1
end Sub

sub rolltimer_timer()
rolltimer.enabled=0
end Sub

dim voxcounter
sub playvox(voxcounter)
select case voxcounter
case 1
'playsound "vaah"
case 2
'playsound "vaw"
case 3
'playsound "vbreathing1"
case 4
'playsound "vbreathing2"
case 5
'playsound "vbumpercrop"
case 6
'playsound "vcanthideforever"
case 7
'playsound "vcanthideforever2"
case 8
'playsound "vcarved"
case 9
'playsound "vcobsnrobbers"
case 10
'playsound "vcreamyou"
case 11
'playsound "vdontyoucomeback"
case 12
'playsound "vdontyoucomeback2"
case 13
'playsound "vendfriends"
case 14
'playsound "vexercise"
case 15
'playsound "vforcrying"
case 16
'playsound "vfriends" 
case 17
'playsound "vgetoutofmya"
case 18
'playsound "vgetoutofmycorn"
case 19
'playsound "vgetoutofthere"
case 20
'playsound "vgit"
case 21
'playsound "vgitouttahere"
case 22
'playsound "vgitouttahere2"
case 23
'playsound "vgitouttahere3"
case 24
'playsound "vgotmyeyes"
case 25
'playsound "vgotyou"
case 26
'playsound "vgotyou2"
case 27
'playsound "vgrumble"
case 28
'playsound "vgrunt"
case 29
'playsound "vgrunt2"
case 30
'playsound "vgrunt3"
case 31
'playsound "vgrunt4"
case 32
'playsound "vharvesttime"
case 33
'playsound "vheadisspinning"
case 34
'playsound "vhide1"
case 35
'playsound "vhide2"
case 36
'playsound "vicanseeyou"
case 37
'playsound "villjusthide"
case 38
'playsound "vintro1"
case 39
'playsound "vintro2"
case 40
'playsound "vintro3"
case 41
'playsound "vintro4"
case 42
'playsound "vitsharvesttime"
case 43
'playsound "vjackpot"
case 44
'playsound "vjackpot2"
case 45
'playsound "vjustwhen"
case 46
'playsound "vkeepemaway"
case 47
'playsound "vkickback2"
case 48
'playsound "vlaugh"
case 49
'playsound "vlaugh2"
case 50
'playsound "vlaugh3"
case 51
'playsound "vmultiplier2"
case 52
'playsound "vmultiplier3"
case 53
'playsound "vmultiplier4"
case 54
'playsound "vmultiplier5"
case 55
'playsound "vneedtoextercise"
case 56
'playsound "voh"
case 57 
'playsound "voutlanelaugh"
case 58
'playsound "vpumpkinking"
case 59
'playsound "vpumpkinspice"
case 60
'playsound "vputdowncorn"
case 61
'playsound "vputdownpumpkin"
case 62
'playsound "vputthatdown"
case 63
'playsound "vrampitup1"
case 64
'playsound "vsmashesyou"
case 65
'playsound "vsmokelikesilk"
case 66
'playsound "vstandstill"
case 67
'playsound "vstock"
case 68
'playsound "vsuperjackpot"
case 69
'playsound "vthatiswhatiwaswaitingfor"
case 70
'playsound "vtheycallitmaize"
case 71
'playsound "vthislookslikeagood"
case 72
'playsound "vthrashyou"
case 73
'playsound "vthsimaskishot"
case 74
'playsound "vturnyou"
case 75
'playsound "vvoxkickback"
case 76
'playsound "vwatchit"
case 77
'playsound "vwatchit2"
case 78
'playsound "vwatchwhere"
case 79
'playsound "vwhatyougoanddo1"
case 80
'playsound "vwhatyougoanddo2"
case 81
'playsound "vwhenyougetinmycorn"
case 82
'playsound "vyoucanthit"
case 83
'playsound "vyoudontwanna"
case 84
'playsound "vyoulost"
case 85
'playsound "vyououttayourgord"
case 86
'playsound "vyouscared"
end select
end Sub

dim introcycle
introcycle=0

sub playintro()
introcycle=introcycle+1
if introcycle>4 Then
introcycle=1
end If
select case introcycle
case 1
playvox 38
case 2
playvox 39
case 3
playvox 40
case 4
playvox 41
end select
end Sub

DIM BVOXCOUNTER
BVOXCOUNTER=0
SUB BUMPERVOX()
BVOXCOUNTER=BVOXCOUNTER+1
if BVOXCOUNTER>9 Then
BVOXCOUNTER=1
end If
select case BVOXCOUNTER
case 2
playvox 28
case 4
playvox 29
case 6
playvox 30
case 8
playvox 31
end select

End Sub


dim laughcycle
laughcycle=0

sub playlaugh()
laughcycle=laughcycle+1
if laughcycle>3 Then
laughcycle=1
end If
stopsound "vlaugh"
stopsound "vlaugh2"
stopsound "vlaugh3"

select case laughcycle
case 1
playvox 48
case 2
playvox 49
case 3
playvox 50
end select
end Sub



dim mblcycle
mblcycle=0

sub mblaunchsound()
mblcycle=mblcycle+1
if mblcycle>2 Then
mblcycle=1
end If

select case mblcycle
case 1
playvox 32
case 2
playvox 42

end select
end Sub

dim gocycle
gocycle=0

sub gosound()
gocycle=gocycle+1
if gocycle>5 Then
gocycle=1
end If

select case gocycle
case 1
playvox 7
case 2
playvox 11
case 3
playvox 12
case 4
playvox 13
case 5
playvox 46
end select
end Sub


dim lockcycle
lockcycle=0

sub locksound()
lockcycle=lockcycle+1
if lockcycle>2 Then
lockcycle=1
end If

select case lockcycle
case 1
playvox 37
case 2
playvox 71
end select
end Sub


dim brollcycle
brollcycle=0

sub brollsound()
brollcycle=brollcycle+1
if brollcycle>12 Then
brollcycle=1
end If

select case brollcycle
case 2
playvox 18
case 4
playvox 19
case 6
playvox 60
case 8
playvox 61
case 10
playvox 62
case 12
playvox 17

end select
end Sub




dim prcycle
prcycle=0

sub prsound()
prcycle=prcycle+1
if prcycle>12 Then
prcycle=1
end If

select case prcycle
case 1
playvox 63
case 3
playvox 59
case 5
playvox 85
case 7
playvox 64
case 9
playvox 8
case 11
playvox 58

end select
end Sub


dim crcycle
crcycle=0

sub crsound()
crcycle=crcycle+1
if crcycle>14 Then
crcycle=1
end If

select case crcycle
case 1
playvox 81
case 3
playvox 9
case 5
playvox 65
case 7
playvox 67
case 9
playvox 10
case 11
playvox 70
case 13
playvox 69

end select
end Sub


'****************************************
'  High Score 
'**************************************** 
Const HighScoreFilename = "Forrest Gump HighscorePostIt.txt"

Dim HSAHighScore, HSA1, HSA2, HSA3
Dim HSScore1000M, HSScore100M, HSScore10M, HSScoreM, HSScore100k, HSScore10k, HSScoreK, HSScore100, HSScore10, HSScore1, HSScorex	'Define 5 different score values for each reel to use
Dim HSEnterMode, hsLetterFlash, hsEnteredDigits(3), hsCurrentDigit, hsCurrentLetter
Const hsFlashDelay = 4
Const DefaultHighScore = 100
Const DefaultHSA1 = 1
Const DefaultHSA2 = 1
Const DefaultHSA3 = 1

LoadHighScore
Sub LoadHighScore
	Dim FileObj
	Dim ScoreFile
	Dim TextStr
    Dim SavedDataTemp3 'HighScore
    Dim SavedDataTemp4 'HSA1
    Dim SavedDataTemp5 'HSA2
    Dim SavedDataTemp6 'HSA3
    Set FileObj=CreateObject("Scripting.FileSystemObject")
	If Not FileObj.FolderExists(UserDirectory) then 
		Exit Sub
	End if
	If Not FileObj.FileExists(UserDirectory & HighScoreFilename) then
		SetDefaultHSTD:UpdatePostIt:SaveHighScore
		Exit Sub
	End if
	Set ScoreFile=FileObj.GetFile(UserDirectory & HighScoreFilename)
	Set TextStr=ScoreFile.OpenAsTextStream(1,0)
		If (TextStr.AtEndOfStream=True) then
			SetDefaultHSTD:UpdatePostIt:SaveHighScore
			Exit Sub
		End if
		SavedDataTemp3=Textstr.ReadLine ' HighScore
		SavedDataTemp4=Textstr.ReadLine ' HSA1
		SavedDataTemp5=Textstr.ReadLine ' HSA2
		SavedDataTemp6=Textstr.ReadLine ' HSA3
		TextStr.Close
		HSAHighScore=SavedDataTemp3
		HSA1=SavedDataTemp4
		HSA2=SavedDataTemp5
		HSA3=SavedDataTemp6
		UpdatePostIt
	    Set ScoreFile = Nothing
	    Set FileObj = Nothing
End Sub

Sub SetDefaultHSTD  'bad data or missing file - reset and resave
	HSAHighScore = DefaultHighScore
	HSA1 = DefaultHSA1
	HSA2 = DefaultHSA2
	HSA3 = DefaultHSA3
	SaveHighScore
End Sub

Sub LastScoreReels
		HSScorex = LastScore
		HSScore1000M=Int (HSScorex/1000000000)
		HSScore100M=Int ((HSScorex-(HSScore1000M*1000000000))/100000000)
		HSScore10M=Int ((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000))/10000000)
		HSScoreM=Int ((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000))/1000000)
		HSScore100K=Int ((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000)-(HSScoreM*1000000))/100000)    'Calculate the value for the 100,000's digit
		HSScore10K=Int ((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000)-(HSScoreM*1000000)-(HSScore100k*100000))/10000) 'Calculate the value for the 10,000's digit
		HSScoreK=Int((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000)-(HSScoreM*1000000)-(HSScore100k*100000)-(HSScore10K*10000))/1000) 'Calculate the value for the 1000's digit
		HSScore100=Int((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000)-(HSScoreM*1000000)-(HSScore100k*100000)-(HSScore10K*10000)-(HSScoreK*1000))/100) 'Calculate the value for the 100's digit
		HSScore10=Int((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000)-(HSScoreM*1000000)-(HSScore100k*100000)-(HSScore10K*10000)-(HSScoreK*1000)-(HSScore100*100))/10) 'Calculate the value for the 10's digit
		HSScore1=Int(HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000)-(HSScoreM*1000000)-(HSScore100k*100000)-(HSScore10K*10000)-(HSScoreK*1000)-(HSScore100*100)-(HSScore10*10)) 'Calculate the value for the 1's digit

End Sub

Sub UpdatePostIt
		HSScorex = HSAHighScore
		HSScore1000M=Int (HSScorex/1000000000)
		HSScore100M=Int ((HSScorex-(HSScore1000M*1000000000))/100000000)
		HSScore10M=Int ((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000))/10000000)
		HSScoreM=Int ((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000))/1000000)
		HSScore100K=Int ((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000)-(HSScoreM*1000000))/100000)    'Calculate the value for the 100,000's digit
		HSScore10K=Int ((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000)-(HSScoreM*1000000)-(HSScore100k*100000))/10000) 'Calculate the value for the 10,000's digit
		HSScoreK=Int((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000)-(HSScoreM*1000000)-(HSScore100k*100000)-(HSScore10K*10000))/1000) 'Calculate the value for the 1000's digit
		HSScore100=Int((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000)-(HSScoreM*1000000)-(HSScore100k*100000)-(HSScore10K*10000)-(HSScoreK*1000))/100) 'Calculate the value for the 100's digit
		HSScore10=Int((HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000)-(HSScoreM*1000000)-(HSScore100k*100000)-(HSScore10K*10000)-(HSScoreK*1000)-(HSScore100*100))/10) 'Calculate the value for the 10's digit
		HSScore1=Int(HSScorex-(HSScore1000M*1000000000)-(HSScore100M*100000000)-(HSScore10M*10000000)-(HSScoreM*1000000)-(HSScore100k*100000)-(HSScore10K*10000)-(HSScoreK*1000)-(HSScore100*100)-(HSScore10*10)) 'Calculate the value for the 1's digit
		EMReelHSNum01.SetValue(HSScore1000M):If HSScorex<1000000000 Then EMReelHSNum01.SetValue 10:EMReelHSComma01.SetValue 0:Else EMReelHSComma01.SetValue 1
		EMReelHSNum02.SetValue(HSScore100M):If HSScorex<100000000 Then EMReelHSNum02.SetValue 10
		EMReelHSNum03.SetValue(HSScore10M):If HSScorex<10000000 Then EMReelHSNum03.SetValue 10
		EMReelHSNum04.SetValue(HSScoreM):If HSScorex<1000000 Then EMReelHSNum04.SetValue 10:EMReelHSComma02.SetValue 0:Else EMReelHSComma02.SetValue 1
		EMReelHSNum1.SetValue(HSScore100K):If HSScorex<100000 Then EMReelHSNum1.SetValue 10
		EMReelHSNum2.SetValue(HSScore10K):If HSScorex<10000 Then EMReelHSNum2.SetValue 10
		EMReelHSNum3.SetValue(HSScoreK):If HSScorex<1000 Then EMReelHSNum3.SetValue 10:EMReelHSComma.SetValue 0:Else EMReelHSComma.SetValue 1
		EMReelHSNum4.SetValue(HSScore100):If HSScorex<100 Then EMReelHSNum4.SetValue 10
		EMReelHSNum5.SetValue(HSScore10):If HSScorex<10 Then EMReelHSNum5.SetValue 10
		EMReelHSNum6.SetValue(HSScore1)
		EMReelHSName1.SetValue HSA1
		EMReelHSName2.SetValue HSA2
		EMReelHSName3.SetValue HSA3
End Sub

Sub SaveHighScore
	Dim FileObj
	Dim ScoreFile
	Set FileObj=CreateObject("Scripting.FileSystemObject")
	If Not FileObj.FolderExists(UserDirectory) then 
		Exit Sub
	End if
	Set ScoreFile=FileObj.CreateTextFile(UserDirectory & HighScoreFilename,True)
		ScoreFile.WriteLine HSAHighScore
		ScoreFile.WriteLine HSA1
		ScoreFile.WriteLine HSA2
		ScoreFile.WriteLine HSA3
		ScoreFile.Close
	Set ScoreFile=Nothing
	Set FileObj=Nothing
End Sub

Sub HighScoreEntryInit()
	HSEnterMode = True
	hsCurrentDigit = 0
	hsCurrentLetter = 1:HSA1=1
	HighScoreFlashTimer.Interval = 250
	HighScoreFlashTimer.Enabled = True
	hsLetterFlash = hsFlashDelay
End Sub

Sub HighScoreFlashTimer_Timer()
	hsLetterFlash = hsLetterFlash-1
	If hsLetterFlash=1 then 'switch to underscore
		Select Case hsCurrentLetter
			Case 1:
				EMReelHSName1.SetValue 28
			Case 2:
				EMReelHSName2.SetValue 28
			Case 3:
				EMReelHSName3.SetValue 28
		End Select
	End If
	If hsLetterFlash=0 then 'switch back
		hsLetterFlash = hsFlashDelay
		Select Case hsCurrentLetter
			Case 1:
				EMReelHSName1.SetValue HSA1
			Case 2:
				EMReelHSName2.SetValue HSA2
			Case 3:
				EMReelHSName3.SetValue HSA3
		End Select
	End If
End Sub

Sub HighScoreProcessKey(keycode)
    If keycode = LeftFlipperKey Then
		hsLetterFlash = hsFlashDelay
		Select Case hsCurrentLetter
			Case 1:
				HSA1=HSA1-1:If HSA1=-1 Then HSA1=26 'no backspace on 1st digit
				UpdatePostIt
			Case 2:
				HSA2=HSA2-1:If HSA2=-1 Then HSA2=27
				UpdatePostIt
			Case 3:
				HSA3=HSA3-1:If HSA3=-1 Then HSA3=27
				UpdatePostIt
		 End Select
    End If

	If keycode = RightFlipperKey Then
		hsLetterFlash = hsFlashDelay
		Select Case hsCurrentLetter
			Case 1:
				HSA1=HSA1+1:If HSA1>27 Then HSA1=0
				UpdatePostIt
			Case 2:
				HSA2=HSA2+1:If HSA2>27 Then HSA2=0
				UpdatePostIt
			Case 3:
				HSA3=HSA3+1:If HSA3>27 Then HSA3=0
				UpdatePostIt
		 End Select
	End If
	
    If keycode = StartGameKey Then
		Select Case hsCurrentLetter
			Case 1:
				hsCurrentLetter=2 'ok to advance
				HSA2=HSA1 'start at same alphabet spot
				EMReelHSName1.SetValue HSA1:EMReelHSName2.SetValue HSA2
			Case 2:
				If HSA2=27 Then 'bksp
					HSA2=0
					hsCurrentLetter=1
				Else
					hsCurrentLetter=3 'enter it
					HSA3=HSA2 'start at same alphabet spot
				End If
				EMReelHSName2.SetValue HSA2:EMReelHSName3.SetValue HSA3
			Case 3:
				If HSA3=27 Then 'bksp
					HSA3=0
					hsCurrentLetter=2
				Else
					SaveHighScore 'enter it
					HighScoreFlashTimer.Enabled = False
					HSEnterMode = False
				
					UpdatePostIt
					EMReelHSTitle.SetValue 0
				End If
				EMReelHSName3.SetValue HSA3
		End Select
    End If
End Sub

Function PostItHighScoreCheck (keycode)
	PostItHighScoreCheck = 0
    If HSEnterMode Then 
		HighScoreProcessKey(keycode)

		Select Case keycode
			Case LeftFlipperKey, RightFlipperKey, 2, StartGameKey
				PostItHighScoreCheck = 1
		End Select
	End If
End Function

Sub CheckNewHighScorePostIt (newScore)
		If CLng(newScore) > CLng(HSAHighScore) Then 
			HSAHighScore=newScore:HSA1 = 0:HSA2 = 0:HSA3 = 0:UpdatePostIt
			EMReelHSTitle.SetValue 1
			HighScoreEntryInit()
		End If
End Sub
Sub CheckNewHighScorePostIt1Player (newScore1)
	CheckNewHighScorePostIt newScore1
End Sub
Sub CheckNewHighScorePostIt2Player (newScore1, newScore2)
	Dim bestscore
	bestscore = newScore1
	If newScore2 > bestscore then bestscore = newScore2
	CheckNewHighScorePostIt bestscore
End Sub
Sub CheckNewHighScorePostIt3Player (newScore1, newScore2, newScore3)
	Dim bestscore
	bestscore = newScore1
	If newScore2 > bestscore then bestscore = newScore2
	If newScore3 > bestscore then bestscore = newScore3
	CheckNewHighScorePostIt bestscore
End Sub
Sub CheckNewHighScorePostIt4Player (newScore1, newScore2, newScore3, newScore4)
	Dim bestscore
	bestscore = newScore1
	If newScore2 > bestscore then bestscore = newScore2
	If newScore3 > bestscore then bestscore = newScore3
	If newScore4 > bestscore then bestscore = newScore4
	CheckNewHighScorePostIt bestscore
End Sub