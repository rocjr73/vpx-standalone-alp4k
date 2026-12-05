Option Explicit
Const cGameName="break",UseSolenoids=1,UseLamps=1,UseGI=0,UseSync=1
Const SSolenoidOn="SolOn",SSolenoidOff="SolOff",SFlipperOn="FlipperUp",SFlipperOff="FlipperDown",SCoin="Coin3"

On Error Resume Next
ExecuteGlobal GetTextFile("controller.vbs")
If Err Then MsgBox "You need the controller.vbs in order to run this table, available in the vp10 package"
On Error Goto 0

ExecuteGlobal GetTextFile("core.vbs")

'******************** OPTIONS *************************
'******************************************************
'Sound Mod OPTION 

SMod= 1       '1=SOUND MOD 0=NON SOUND MOD 
'******************************************************
'LoadController("VPM") OPTION

ControlMode=2 '1=VPinMAME 2=B2S.Server
'******************************************************
'Color LED's For VPinMAME Window OPTION

COLORLEDs=1   '1=Red 2=Blue 3=Yellow 4=Green 5=Orange
'******************************************************
'Free Play OPTION

FreePlay=1    '1=FREE PLAY (Start adds a credit) 0=COINS REQUIRED
'******************************************************
'******************* END OPTIONS **********************

If ControlMode=1 Then Set Controller = CreateObject("VPinMAME.Controller"):B2SON=0:End If
If ControlMode=2 Then Set Controller = CreateObject("B2S.Server"):B2SON=1:End If

If Table1.ShowDT = true then
    Dim DDD
    For each DDD in DT
        DDD.Visible = 1
    Next
    Ramp001.Visible = 1
    Ramp002.Visible = 1
Else
    Dim EEE   
    For each EEE in DT
        EEE.Visible = 0
    Next
    Ramp001.Visible = 0
    Ramp002.Visible = 0
End If

 'DEDICATED SWITCHES
'--------------------------
'Start	   =0010 /Start Game 9
'Tilt      =0020 /Tilt 17
'Coin1     =0040 /Coin1 25
'Coin2     =0080 /Coin2 33

 Function vpmKeyDown(ByVal KeyCode)
 	On Error Resume Next
	vpmKeyDown=True
	With Controller
		If KeyCode=RightFlipperKey Then .Switch(82)=True
		If KeyCode=LeftFlipperKey  Then .Switch(84)=True
		Select Case KeyCode
			Case StartGameKey
				If FreePlay=1 Then
					'Pulse a coin in, then press Start once the ROM has counted the credit
					.Switch(25)=True
					vpmTimer.AddTimer 100,"Controller.Switch(25)=False'"
					vpmTimer.AddTimer 300,"Controller.Switch(9)=True'"
					vpmTimer.AddTimer 450,"Controller.Switch(9)=False'"
				Else
					.Switch(9)=True
				End If
				If SMod=1 Then PS01.enabled=True:End If
			Case AddCreditKey	.Switch(25)=True:Playsound SCoin:If SMod=1 Then CI01.enabled=True:End If
			Case 5				.Switch(33)=True:Playsound SCoin
			Case 20				vpmNudge.DoNudge   0,6
			Case LeftTiltKey	vpmNudge.DoNudge  75,2
			Case RightTiltKey	vpmNudge.DoNudge 285,2
			Case CenterTiltKey	vpmNudge.DoNudge   0,2
			Case Else			vpmKeyDown=False
		End Select
	End With
	On Error Goto 0
End Function

Function vpmKeyUp(ByVal KeyCode)
	vpmKeyUp=True
	With Controller
		If KeyCode=RightFlipperKey Then .Switch(82)=False
		If KeyCode=LeftFlipperKey  Then .Switch(84)=False
		Select Case KeyCode
			Case StartGameKey	If FreePlay=0 Then .Switch(9)=False
			Case AddCreditKey	.Switch(25)=False
			Case 5				.Switch(33)=False
			Case 61				.Stop:.Run:vpmTimer.Reset
			Case 62				.LockDisplay=Not .LockDisplay
			Case 63				.DoubleSize=Not .DoubleSize
			Case 64				If IsObject(vpmShowDips) Then .Pause=True:vpmShowDips:.Pause=False
			Case Else			vpmKeyUp=False
		End Select
	End With
End Function

Sub Table1_KeyDown(ByVal KeyCode)
 	If KeyCode=PlungerKey Then Plunger.PullBack
    If KeyCode=LeftMagnaSave And BIP=0 Then LUTa=1
    If KeyCode=RightMagnaSave And BIP=0 And LUTa=1 Then NextLUT
	If vpmKeyDown(KeyCode) Then Exit Sub
End Sub

Sub Table1_KeyUp(ByVal KeyCode)
    If KeyCode=LeftMagnaSave Then LUTa=0
	If KeyCode=PlungerKey Then
		Plunger.Fire
		PlaySound"Plunger"
	End If
	If vpmKeyUp(KeyCode) Then Exit Sub
End Sub

' Quick Ball Sound V1.1 by STAT, stefanaustria
' -----------------------
Dim aX, aY, sX, RSound, SBall

Sub TriggerS_Timer()
	aX = int(SBall.VelX): aY = int(SBall.VelY)
	sX = -1.0: If int(Sball.X)>500 Then sX = 1.0
	If (aX>5 OR aY>5) AND Rsound = 0 Then
		RSound=int(RND*4)+1
		PlaySound "Roll "&RSound,0,1.0,sX,0.2 'replace sX to 0 for FullSound
	Elseif (aX<6 AND aY<6) AND Rsound > 0 Then
		StopSound "Roll "&Rsound
		Rsound = 0
	End If
End Sub

Sub TriggerS_Hit()
	Set SBall = Activeball
	TriggerS.TimerInterval = 100
	TriggerS.TimerEnabled = True
	PlaySound "Roll 1"
End Sub
' -----------------------


SolCallback(1)="vpmSolSound SoundFX(""jet3"",DOFcontactors),"
SolCallback(2)="vpmSolSound SoundFX(""jet3"",DOFcontactors),"
SolCallback(3)="vpmSolSound SoundFX(""jet3"",DOFcontactors),"
SolCallback(4)="vpmSolSound SoundFX(""sling"",DOFcontactors),"
SolCallback(5)="vpmSolSound SoundFX(""sling"",DOFcontactors),"
SolCallback(6)="bsR.SolOut"
SolCallback(7)="bsL.SolOut"
SolCallback(8)="dtR.SolDropUp"
SolCallback(9)="dtL.SolDropUp"
SolCallback(10)="vpmSolSound SoundFX(""knocker"",DOFKnocker),"
SolCallback(11)="bsTrough.SolOut"
SolCallback(17)="vpmNudge.SolGameOn"
'SolCallback(sLLFlipper)="vpmSolFlipper LeftFlipper,Nothing,"
'SolCallback(sLRFlipper)="vpmSolFlipper RightFlipper,Nothing,"

SolCallback(sLRFlipper) = "SolRFlipper"
SolCallback(sLLFlipper) = "SolLFlipper"

Sub SolLFlipper(Enabled)
     If Enabled Then
         PlaySound SoundFx("FlipperUp",DOFContactors):LeftFlipper.RotateToEnd
     Else
         PlaySound SoundFx("FlipperDown",DOFContactors):LeftFlipper.RotateToStart
     End If
  End Sub
  
Sub SolRFlipper(Enabled)
     If Enabled Then
         PlaySound SoundFx("FlipperUp",DOFContactors):RightFlipper.RotateToEnd
     Else
         PlaySound SoundFx("FlipperDown",DOFContactors):RightFlipper.RotateToStart
     End If
End Sub

Dim bsTrough,dtL,dtR,bsL,bsR

Sub Table1_Init
	vpmInit Me:LoadLUT
	On Error Resume Next
	With Controller
		.GameName=cGameName
        If COLORLEDs=1 Then .Games(cGameName).Settings.Value("dmd_red") = 250:.Games(cGameName).Settings.Value("dmd_green") = 0:.Games(cGameName).Settings.Value("dmd_blue") = 0:End If
        If COLORLEDs=2 Then .Games(cGameName).Settings.Value("dmd_red") = 0:.Games(cGameName).Settings.Value("dmd_green") = 128:.Games(cGameName).Settings.Value("dmd_blue") = 255:End If
        If COLORLEDs=3 Then .Games(cGameName).Settings.Value("dmd_red") = 255:.Games(cGameName).Settings.Value("dmd_green") = 255:.Games(cGameName).Settings.Value("dmd_blue") = 0:End If
        If COLORLEDs=4 Then .Games(cGameName).Settings.Value("dmd_red") = 0:.Games(cGameName).Settings.Value("dmd_green") = 131:.Games(cGameName).Settings.Value("dmd_blue") = 0:End If
        If COLORLEDs=5 Then .Games(cGameName).Settings.Value("dmd_red") = 255:.Games(cGameName).Settings.Value("dmd_green") = 69:.Games(cGameName).Settings.Value("dmd_blue") = 0:End If

        If SMod=1 Then.Games(cGameName).Settings.Value("sound")=0 :Else:.Games(cGameName).Settings.Value("sound")=1:End If

		If Err Then MsgBox "Can't start Game" & cGameName & vbNewLine & Err.Description:Exit Sub
		.SplashInfoLine="Break '86 (Video Dens 1986)"& vbNewLine &"v2.1b SOUND MOD by XenonPH"
		.ShowFrame=0
		.ShowTitle=0
		.ShowDMDOnly=1
		.HandleMechanics=0
		.HandleKeyboard=0
	End With
    If B2SON= 1 then Controller.Hidden=1:End If
	Controller.Run GetPlayerHwnd
	If Err Then MsgBox Err.Description
	On Error Goto 0

	PinMAMETimer.Interval=PinMAMEInterval
	PinMAMETimer.Enabled=1:If SMod=1 Then GB01.interval=3000:GB01.enabled=True:End If
	
	vpmNudge.TiltSwitch=17
	vpmNudge.Sensitivity=5
	vpmNudge.TiltObj=Array(Bumper1,Bumper2,Bumper3)

	Set bsTrough=New cvpmBallStack
	bsTrough.InitSw 0,1,0,0,0,0,0,0
	bsTrough.InitKick BallRelease,68,7
	bsTrough.InitExitSnd SoundFX("BallRel",DOFcontactors),SoundFX("SolOn",DOFcontactors)
	bsTrough.Balls=1

	Set bsL=New cvpmBallStack
	bsL.InitSaucer KickerL,22,215,8
	bsL.InitExitSnd SoundFX("Popper",DOFcontactors),SoundFX("SolOn",DOFcontactors)
	
	Set bsR=New cvpmBallStack
	bsR.InitSaucer KickerR,14,145,8
	bsR.InitExitSnd SoundFX("Popper",DOFcontactors),SoundFX("SolOn",DOFcontactors)

	Set dtR=New cvpmDropTarget
	dtR.InitDrop Array(S32,S33,S34,S35,S36),Array(26,27,28,29,30)
	dtR.InitSnd SoundFX("FlapClos",DOFcontactors),SoundFX("FlapOpen",DOFcontactors)

 	Set dtL=New cvpmDropTarget
	dtL.InitDrop Array(S52,S53,S54,S55,S56),Array(42,43,44,45,46)
	dtL.InitSnd SoundFX("FlapClos",DOFcontactors),SoundFX("FlapOpen",DOFcontactors)

	vpmMapLights AllLights
 End Sub

'Sub Drain_Hit:bsTrough.AddBall Me:End Sub
Sub Drain_Hit:bsTrough.AddBall Me: TriggerS.TimerEnabled = False:BIP=0
    If SMod=1 Then DR01.enabled=True
End Sub
Sub RightSlingshot_Slingshot:vpmTimer.PulseSw 2:If SMod=1 Then BUM01.enabled=True:FlashLevel5 = 1 : FlasherFlash5_Timer:End If:End Sub
Sub LeftSlingshot_Slingshot:vpmTimer.PulseSw 3:If SMod=1 Then BUM01.enabled=True:FlashLevel4 = 1 : FlasherFlash4_Timer:End If:End Sub
Sub Bumper2_Hit:vpmTimer.PulseSw 4:If SMod=1 Then BUM01.enabled=True:BUMF02.enabled=True:End If:End Sub
Sub Bumper3_Hit:vpmTimer.PulseSw 5:If SMod=1 Then BUM01.enabled=True:BUMF03.enabled=True:End If:End Sub
Sub Bumper1_Hit:vpmTimer.PulseSw 6:If SMod=1 Then BUM01.enabled=True:BUMF01.enabled=True:End If:End Sub
 Sub S12_Hit:Controller.Switch(10)=1:If SMod=1 Then KI02.enabled=True:FlashLevel10 = 1 : FlasherFlash10_Timer:End If:End Sub
 Sub S12_unHit:Controller.Switch(10)=0:End Sub
 Sub S13_Hit:Controller.Switch(11)=1:If SMod=1 Then ROL01.enabled=True:FlashLevel10 = 1 : FlasherFlash10_Timer:End If:End Sub
 Sub S13_unHit:Controller.Switch(11)=0:End Sub
 Sub S14_Hit:vpmTimer.PulseSw 12:End Sub
 Sub S15_Hit:Controller.Switch(13)=1:If SMod=1 Then ROL01.enabled=True:End If:End Sub
Sub S15_unHit:Controller.Switch(13)=0:End Sub
 Sub KickerR_Hit:bsR.AddBall 0:If SMod=1 Then KI01.enabled=True:End If:End Sub
 Sub KickerR_UnHit:If SMod=1 Then KI02.enabled=True:End If:End Sub
Sub S17_Hit:vpmTimer.PulseSw 15:End Sub '30 point switch
 Sub S22_Hit:Controller.Switch(18)=1:If SMod=1 Then KI02.enabled=True:FlashLevel9 = 1 : FlasherFlash9_Timer:End If:End Sub
 Sub S22_unHit:Controller.Switch(18)=0:End Sub
 Sub S23_Hit:Controller.Switch(19)=1:If SMod=1 Then ROL01.enabled=True:FlashLevel9 = 1 : FlasherFlash9_Timer:End If:End Sub
 Sub S23_unHit:Controller.Switch(19)=0:End Sub
 Sub S24_Hit:vpmTimer.PulseSw 20:End Sub
 Sub S25_Hit:Controller.Switch(21)=1:If SMod=1 Then ROL01.enabled=True:End If:End Sub
Sub S25_unHit:Controller.Switch(21)=0:End Sub
 Sub KickerL_Hit:bsL.AddBall 0:If SMod=1 Then KI01.enabled=True:End If:End Sub
 Sub KickerL_UnHit:If SMod=1 Then KI02.enabled=True:End If:End Sub
Sub S27_Hit:vpmTimer.PulseSw 23:End Sub '30 point switch
 Sub S32_Hit:dtR.Hit 1:If SMod=1 Then BUM01.enabled=True:End If:End Sub
Sub S33_Hit:dtR.Hit 2:If SMod=1 Then BUM01.enabled=True:End If:End Sub
Sub S34_Hit:dtR.Hit 3:If SMod=1 Then BUM01.enabled=True:End If:End Sub
Sub S35_Hit:dtR.Hit 4:If SMod=1 Then BUM01.enabled=True:End If:End Sub
Sub S36_Hit:dtR.Hit 5:If SMod=1 Then BUM01.enabled=True:End If:End Sub
Sub S37_Hit:vpmTimer.PulseSw 31:End Sub
 Sub S42_Hit:Controller.Switch(34)=1:If SMod=1 Then ROL01.enabled=True:End If:End Sub
 Sub S42_unHit:Controller.Switch(34)=0:End Sub
Sub S43_Hit:Controller.Switch(35)=1:If SMod=1 Then ROL01.enabled=True:End If:End Sub
 Sub S43_unHit:Controller.Switch(35)=0:End Sub
Sub S44_Hit:Controller.Switch(36)=1:If SMod=1 Then ROL01.enabled=True:End If:End Sub
 Sub S44_unHit:Controller.Switch(36)=0:End Sub
'40=Plays a sound/Check ? - Manual calls this switch "chequeo"
 Sub S52_Hit:dtL.Hit 1:If SMod=1 Then BUM01.enabled=True:End If:End Sub
Sub S53_Hit:dtL.Hit 2:If SMod=1 Then BUM01.enabled=True:End If:End Sub
Sub S54_Hit:dtL.Hit 3:If SMod=1 Then BUM01.enabled=True:End If:End Sub
Sub S55_Hit:dtL.Hit 4:If SMod=1 Then BUM01.enabled=True:End If:End Sub
Sub S56_Hit:dtL.Hit 5:If SMod=1 Then BUM01.enabled=True:End If:End Sub
Sub S57_Hit:vpmTimer.PulseSw 47:End Sub

 'Video Dens - Break
 'by Inkochnito
 Sub editDips
 	Dim vpmDips:Set vpmDips = New cvpmDips
 	With vpmDips
 		.AddForm 700,400,"Break - DIP switches"
 		.AddChk 7,10,180,Array("Match feature",&H00000400)'dip 11
 		.AddChk 205,10,115,Array("Attract sounds",&H00000200)'dip 10
 		.AddFrame 2,30,395,"Score award levels   extra ball, 1st replay, 2nd replay, high score",49152,Array("   800.000, 1.400.000, 2.000.000, 2.600.000",0,"1.000.000, 1.600.000, 2.200.000, 2.800.000",32768,"1.200.000, 1.800.000, 2.400.000, 3.000.000",&H00004000,"1.400.000, 2.000.000, 2.600.000, 3.200.000",49152)'dip 15&16
 		.AddFrame 2,106,190,"Power",&H0000000C,Array("10",0,"8",&H00000004,"6",&H00000008,"4",&H0000000C)'dip 3&4
 		.AddFrame 2,182,190,"Credits per coin",&H00001800,Array("1 credit 1 coin && 5 for 1",0,"1 credit 1 coin && 6 for 1",&H00001000,"2 credits 1 coin && 8 for 1",&H00000800,"1/2 credit 1 coin && 3 for 1",&H00001800)'dip 12&13
 '		.AddFrame 205,30,190,
 		.AddFrame 205,106,190,"Bonus extra ball",&H00000003,Array("6",0,"8",&H00000002,"10",&H00000001,"12",&H00000003)'dip 1&2
 		.AddFrame 205,182,190,"Balls per game",&H00002000,Array("3 balls",0,"5 balls",&H00002000)'dip 14
 		.AddFrame 205,230,190,"Extra ball adjustment",&H00000100,Array("no extra ball",0,"extra ball",&H00000100)'dip 9
 		.AddLabel 50,300,300,20,"After hitting OK, press F3 to reset game with new settings."
 		.ViewDips
 	End With
 End Sub

Sub RealTime_Timer
    RollingUpdate
    DivPrim.RotZ = - Gate004.CurrentAngle
    LeftFlipperTop.rotz = LeftFlipper.CurrentAngle
    RightFlipperTop.rotz = RightFlipper.CurrentAngle
End Sub
 
 
 Set vpmShowDips=GetRef("editDips")


'**********************************
'Sound MOD script by XenonPH

Dim SMod, ControlMode, B2SON, COLORLEDs, FreePlay

'**********************************
'Game Boot Music Timer

Sub GB01_timer
    Playsound("0Break01")
    GB01.enabled=False
    AM01.interval=322000:AM01.enabled=True
End Sub

'**********************************
'Attract Mode Timers

Sub AM01_Timer
    Dim za
    za = INT(3 * RND(1) )
    Select Case za
    Case 0:PlaySound"0Break02":AM02.interval=462000:AM02.enabled=True
    Case 1:PlaySound"0Break03":AM02.interval=225000:AM02.enabled=True
    Case 2:PlaySound"0Break04":AM02.interval=205000:AM02.enabled=True
    End Select
    AM01.enabled=False
End Sub

Sub AM02_Timer
    Dim zb
    zb = INT(3 * RND(1) )
    Select Case zb
    Case 0:PlaySound"0Break05":AM03.interval=237000:AM03.enabled=True
    Case 1:PlaySound"0Break06":AM03.interval=282000:AM03.enabled=True
    Case 2:PlaySound"0Break07":AM03.interval=331000:AM03.enabled=True
    End Select
    AM02.enabled=False
End Sub

Sub AM03_Timer
    Dim zc
    zc = INT(4 * RND(1) )
    Select Case zc
    Case 0:PlaySound"0Break08":AM04.interval=320000:AM04.enabled=True
    Case 1:PlaySound"0Break09":AM04.interval=308000:AM04.enabled=True
    Case 2:PlaySound"0Break10":AM04.interval=290000:AM04.enabled=True
    Case 3:PlaySound"0Break11":AM04.interval=302000:AM04.enabled=True
    End Select
    AM03.enabled=False
End Sub

Sub AM04_Timer
    Dim zd
    zd = INT(4 * RND(1) )
    Select Case zd
    Case 0:PlaySound"0Break12":AM01.interval=278000:AM01.enabled=True
    Case 1:PlaySound"0Break13":AM01.interval=288000:AM01.enabled=True
    Case 2:PlaySound"0Break14":AM01.interval=267000:AM01.enabled=True
    Case 3:PlaySound"0Break01":AM01.interval=322000:AM01.enabled=True
    End Select
    AM04.enabled=False
End Sub

'**********************************
'Coin Insert Sound FX Timer

Sub CI01_Timer
    Dim ze
    ze = INT(3 * RND(1) )
    Select Case ze
    Case 0:PlaySound"00c"
    Case 1:PlaySound"00n"
    Case 2:PlaySound"00c"
    End Select
    FLA01.interval=200:FLA01.enabled=True:FLA02.interval=1500:FLA02.enabled=True
    CI01.enabled=False
End Sub

Sub StopMusic()
    StopSound "0Break01"
    StopSound "0Break02"
    StopSound "0Break03"
    StopSound "0Break04"
    StopSound "0Break05"
    StopSound "0Break06"
    StopSound "0Break07"
    StopSound "0Break08"
    StopSound "0Break09"
    StopSound "0Break10"
    StopSound "0Break11"
    StopSound "0Break12"
    StopSound "0Break13"
    StopSound "0Break14"
End Sub

Sub StopFX()
    StopSound "00a"
    StopSound "00b"
    StopSound "00c"
    StopSound "00d"
    StopSound "00e"
    StopSound "00f"
    StopSound "00g"
    StopSound "00h"
    StopSound "00i"
    StopSound "00j"
   'StopSound "00k"
    StopSound "00l"
    StopSound "00m"
    StopSound "00n"
    StopSound "00o"
    StopSound "00p"
    StopSound "00q"
    StopSound "00r"
    StopSound "00s"
    StopSound "00t"
    StopSound "00w"
    StopSound "00x"
    StopSound "00y"
    StopSound "00z"
End Sub

'**********************************
'Player Start Timer

Dim BIP
BIP=0

Sub PS01_Timer
    If BIP=0 Then
    StopMusic
    PlaySound"00d"
    am01.enabled=False
    am02.enabled=False
    am03.enabled=False
    am04.enabled=False
    PS01.enabled=False
    am01.enabled=True:AM01.interval=6000
    FLA01.interval=200:FLA01.enabled=True:FLA02.interval=3000:FLA02.enabled=True
    Else
    CI01.enabled=True
    PS01.enabled=False
    End If
End Sub

' Ball Release into Plungerlane Trigger
Sub Trigger001_unHit()
    BIP=1:BP=1
    am01.enabled=False
End Sub

Dim BC:BC=0
Dim BP:BP=0

' Plungerlane Trigger
Sub Trigger002_Hit()
    If SMod=0 Then Exit Sub:End If
    If BP=0 Then Exit Sub:End If
    If BP=1 Then BP=0:StopFX:StopMusic:BC=BC+1:End If
    If BC=1 Then
    Dim zf
    zf = INT(4 * RND(1) )
    Select Case zf
    Case 0:PlaySound("0Break02"):IGM02.interval=462000:IGM02.enabled=True
    Case 1:PlaySound("0Break03"):IGM02.interval=225000:IGM02.enabled=True
    Case 2:PlaySound("0Break04"):IGM02.interval=205000:IGM02.enabled=True
    Case 3:PlaySound("0Break05"):IGM02.interval=237000:IGM02.enabled=True
    End Select
    End If
    If BC=2 then
    Dim zg
    zg = INT(5 * RND(1) )
    Select Case zg
    Case 0:PlaySound("0Break06"):IGM02.interval=282000:IGM02.enabled=True
    Case 1:PlaySound("0Break07"):IGM02.interval=331000:IGM02.enabled=True
    Case 2:PlaySound("0Break08"):IGM02.interval=320000:IGM02.enabled=True
    Case 3:PlaySound("0Break09"):IGM01.interval=308000:IGM01.enabled=True
    Case 4:PlaySound("0Break10"):IGM01.interval=290000:IGM01.enabled=True
    End Select
    End If
    If BC=3 then
    Dim zh
    zh = INT(5 * RND(1) )
    Select Case zh
    Case 0:PlaySound("0Break11"):IGM01.interval=302000:IGM01.enabled=True:BC=0
    Case 1:PlaySound("0Break12"):IGM01.interval=278000:IGM01.enabled=True:BC=0
    Case 2:PlaySound("0Break13"):IGM01.interval=288000:IGM01.enabled=True:BC=0
    Case 3:PlaySound("0Break14"):IGM01.interval=267000:IGM01.enabled=True:BC=0
    Case 4:PlaySound("0Break01"):IGM01.interval=322000:IGM01.enabled=True:BC=0
    End Select
    End If
End Sub

'**********************************
'In Game Music Timers

Sub IGM01_Timer
    Dim zi
    zi = INT(7 * RND(1) )
    Select Case zi
    Case 0:PlaySound("0Break02"):IGM02.interval=462000:IGM02.enabled=True
    Case 1:PlaySound("0Break03"):IGM02.interval=225000:IGM02.enabled=True
    Case 2:PlaySound("0Break04"):IGM02.interval=205000:IGM02.enabled=True
    Case 3:PlaySound("0Break05"):IGM02.interval=237000:IGM02.enabled=True
    Case 4:PlaySound("0Break06"):IGM02.interval=282000:IGM02.enabled=True
    Case 5:PlaySound("0Break07"):IGM02.interval=331000:IGM02.enabled=True
    Case 6:PlaySound("0Break08"):IGM02.interval=320000:IGM02.enabled=True
    End Select
    IGM01.enabled=False
End Sub

Sub IGM02_Timer
    Dim zj
    zj = INT(7 * RND(1) )
    Select Case zj
    Case 0:PlaySound("0Break09"):IGM01.interval=308000:IGM01.enabled=True
    Case 1:PlaySound("0Break10"):IGM01.interval=290000:IGM01.enabled=True
    Case 2:PlaySound("0Break11"):IGM01.interval=302000:IGM01.enabled=True
    Case 3:PlaySound("0Break12"):IGM01.interval=278000:IGM01.enabled=True
    Case 4:PlaySound("0Break13"):IGM01.interval=288000:IGM01.enabled=True
    Case 5:PlaySound("0Break14"):IGM01.interval=267000:IGM01.enabled=True
    Case 6:PlaySound("0Break01"):IGM01.interval=322000:IGM01.enabled=True
    End Select
    IGM02.enabled=False
End Sub 

'**********************************
'Rollover FX Timer

Sub ROL01_Timer
    Dim zk
    zk = INT(4 * RND(1) )
    Select Case zk
    Case 0:PlaySound"000a"
    Case 1:PlaySound"000b"
    Case 2:PlaySound"000c"
    Case 3:PlaySound"000d"
    End Select
    ROL01.enabled=False
End Sub

'**********************************
'Bumper Bumpersling DropTargets FX Timer

Sub BUM01_timer 
    Dim zl
    zl = INT(8 * RND(1) )
    Select Case zl
    Case 0:PlaySound"000e"
    Case 1:PlaySound"000f"
    Case 2:PlaySound"000g"
    Case 3:PlaySound"000h"
    Case 4:PlaySound"000i"
    Case 5:PlaySound"000j"
    Case 6:PlaySound"000k"
    Case 7:PlaySound"000l"
    End Select
    BUM01.enabled=False
End Sub

Sub BUMF01_timer 
    Dim zp
    zp = INT(2 * RND(1) )
    Select Case zp
    Case 0:FlashLevel1 = 1 : FlasherFlash1_Timer
    Case 1:FlashLevel6 = 1 : FlasherFlash6_Timer
    End Select
    BUMF01.enabled=False
End Sub

Sub BUMF02_timer 
    Dim zq
    zq = INT(2 * RND(1) )
    Select Case zq
    Case 0:FlashLevel2 = 1 : FlasherFlash2_Timer
    Case 1:FlashLevel7 = 1 : FlasherFlash7_Timer
    End Select
    BUMF02.enabled=False
End Sub

Sub BUMF03_timer 
    Dim zr
    zr = INT(2 * RND(1) )
    Select Case zr
    Case 0:FlashLevel3 = 1 : FlasherFlash3_Timer
    Case 1:FlashLevel8 = 1 : FlasherFlash8_Timer
    End Select
    BUMF03.enabled=False
End Sub

'**********************************
'Upper Kicker Timers

Sub KI01_timer 'HIT
    Dim zm
    zm = INT(4 * RND(1) )
    Select Case zm
    Case 0:PlaySound"00c"
    Case 1:PlaySound"00f"
    Case 2:PlaySound"00n"
    Case 3:PlaySound"00a"
    End Select
    KI01.enabled=False
End Sub

Sub KI02_timer 'UNHIT
    Dim zn
    zn = INT(2 * RND(1) )
    Select Case zn
    Case 0:PlaySound"00k"
    Case 1:PlaySound"000m"
    End Select
    KI02.enabled=False
End Sub

'**********************************
'Drain FX Timer

Sub DR01_Timer
    StopFX:StopMusic
    IGM01.enabled=False:IGM02.enabled=False
    Dim zo
    zo = INT(11 * RND(1) )
    Select Case zo
    Case 0:PlaySound("00b"):AM01.interval=9150:AM01.enabled=True
    Case 1:PlaySound("00e"):AM01.interval=13700:AM01.enabled=True
    Case 2:PlaySound("00g"):AM01.interval=8650:AM01.enabled=True
    Case 3:PlaySound("00h"):AM01.interval=12000:AM01.enabled=True
    Case 4:PlaySound("00i"):AM01.interval=10700:AM01.enabled=True
    Case 5:PlaySound("00j"):AM01.interval=12750:AM01.enabled=True
    Case 6:PlaySound("00l"):AM01.interval=27200:AM01.enabled=True
    Case 7:PlaySound("00m"):AM01.interval=12600:AM01.enabled=True
    Case 8:PlaySound("00o"):AM01.interval=8300:AM01.enabled=True
    Case 9:PlaySound("00p"):AM01.interval=7500:AM01.enabled=True
    Case 10:PlaySound("00t"):AM01.interval=12300:AM01.enabled=True
    End Select
    DR01.enabled=False
End Sub

'*************
'   JP'S Modified LUT
'*************

Dim LUTImage, LUTa
Dim xa
Sub LoadLUT
    xa = LoadValue(cGameName, "LUTImage")
    If(xa <> "") Then LUTImage = xa Else LUTImage = 0
	UpdateLUT
End Sub

Sub SaveLUT
    SaveValue cGameName, "LUTImage", LUTImage
End Sub

Sub NextLUT: LUTImage = (LUTImage +1 ) MOD 13: UpdateLUT: SaveLUT: End Sub

Sub UpdateLUT
Select Case LutImage
Case 0: Table1.ColorGradeImage = "LUT0"
Case 1: Table1.ColorGradeImage = "LUT1"
Case 2: Table1.ColorGradeImage = "LUT2"
Case 3: Table1.ColorGradeImage = "LUT3"
Case 4: Table1.ColorGradeImage = "LUT4"
Case 5: Table1.ColorGradeImage = "LUT5"
Case 6: Table1.ColorGradeImage = "LUT6"
Case 7: Table1.ColorGradeImage = "LUT7"
Case 8: Table1.ColorGradeImage = "LUT8"
Case 9: Table1.ColorGradeImage = "LUT9"
Case 10: Table1.ColorGradeImage = "LUT10"
Case 11: Table1.ColorGradeImage = "LUT11"
Case 12: Table1.ColorGradeImage = "LUT12"
End Select
End Sub

'**********************************
'Flasher FX Timers

Sub FLA01_Timer
    Dim vqa
    vqa = INT(12 * RND(1) )
    Select Case vqa
    Case 0:FlashLevel1 = 1 : FlasherFlash1_Timer
    Case 1:FlashLevel2 = 1 : FlasherFlash2_Timer
    Case 2:FlashLevel3 = 1 : FlasherFlash3_Timer
    Case 3:FlashLevel4 = 1 : FlasherFlash4_Timer
    Case 4:FlashLevel5 = 1 : FlasherFlash5_Timer
    Case 5:FlashLevel6 = 1 : FlasherFlash6_Timer
    Case 6:FlashLevel7 = 1 : FlasherFlash7_Timer
    Case 7:FlashLevel8 = 1 : FlasherFlash8_Timer
    Case 8:FlashLevel9 = 1 : FlasherFlash9_Timer
    Case 9:FlashLevel10 = 1 : FlasherFlash10_Timer
    Case 10:FlashLevel9 = 1 : FlasherFlash9_Timer:FlashLevel10 = 1 : FlasherFlash10_Timer
    Case 11:FlashLevel4 = 1 : FlasherFlash4_Timer:FlashLevel5 = 1 : FlasherFlash5_Timer
    End Select
End Sub

Sub FLA02_Timer
    FLA01.enabled=False
    FLA02.enabled=False
End Sub

'**********************************
' Fluppers Flashers

Dim FlashLevel1, FlashLevel2, FlashLevel3, FlashLevel4, FlashLevel5
Dim FlashLevel6, FlashLevel7, FlashLevel8, FlashLevel9, FlashLevel10
FlasherLight1.IntensityScale = 0
Flasherlight2.IntensityScale = 0
Flasherlight3.IntensityScale = 0
Flasherlight4.IntensityScale = 0
Flasherlight5.IntensityScale = 0
Flasherlight6.IntensityScale = 0
Flasherlight7.IntensityScale = 0
Flasherlight8.IntensityScale = 0
Flasherlight9.IntensityScale = 0
Flasherlight10.IntensityScale = 0

'*** blue flasher ***
Sub FlasherFlash1_Timer()
	dim flashx3, matdim
	If not Flasherflash1.TimerEnabled Then 
		Flasherflash1.TimerEnabled = True
		Flasherflash1.visible = 1
		Flasherlit1.visible = 1
	End If
	flashx3 = FlashLevel1 * FlashLevel1 * FlashLevel1
	Flasherflash1.opacity = 8000 * flashx3
	Flasherlit1.BlendDisableLighting = 10 * flashx3
	Flasherbase1.BlendDisableLighting =  flashx3
	Flasherlight1.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel1)
	Flasherlit1.material = "domelit" & matdim
	FlashLevel1 = FlashLevel1 * 0.85 - 0.01
	If FlashLevel1 < 0.15 Then
		Flasherlit1.visible = 0
	Else
		Flasherlit1.visible = 1
	end If
	If FlashLevel1 < 0 Then
		Flasherflash1.TimerEnabled = False
		Flasherflash1.visible = 0
	End If
End Sub

'*** blue flasher ***
Sub FlasherFlash2_Timer()
	dim flashx3, matdim
	If not Flasherflash2.TimerEnabled Then 
		Flasherflash2.TimerEnabled = True
		Flasherflash2.visible = 1
		Flasherlit2.visible = 1
	End If
	flashx3 = FlashLevel2 * FlashLevel2 * FlashLevel2
	Flasherflash2.opacity = 8000 * flashx3
	Flasherlit2.BlendDisableLighting = 10 * flashx3
	Flasherbase2.BlendDisableLighting =  flashx3
	Flasherlight2.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel2)
	Flasherlit2.material = "domelit" & matdim
	FlashLevel2 = FlashLevel2 * 0.85 - 0.01
	If FlashLevel2 < 0.15 Then
		Flasherlit2.visible = 0
	Else
		Flasherlit2.visible = 1
	end If
	If FlashLevel2 < 0 Then
		Flasherflash2.TimerEnabled = False
		Flasherflash2.visible = 0
	End If
End Sub

'*** blue flasher ***
Sub FlasherFlash3_Timer()
	dim flashx3, matdim
	If not Flasherflash3.TimerEnabled Then 
		Flasherflash3.TimerEnabled = True
		Flasherflash3.visible = 1
		Flasherlit3.visible = 1
	End If
	flashx3 = FlashLevel3 * FlashLevel3 * FlashLevel3
	Flasherflash3.opacity = 8000 * flashx3
	Flasherlit3.BlendDisableLighting = 10 * flashx3
	Flasherbase3.BlendDisableLighting =  flashx3
	Flasherlight3.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel3)
	Flasherlit3.material = "domelit" & matdim
	FlashLevel3 = FlashLevel3 * 0.85 - 0.01
	If FlashLevel3 < 0.15 Then
		Flasherlit3.visible = 0
	Else
		Flasherlit3.visible = 1
	end If
	If FlashLevel3 < 0 Then
		Flasherflash3.TimerEnabled = False
		Flasherflash3.visible = 0
	End If
End Sub

'*** blue flasher ***
Sub FlasherFlash4_Timer()
	dim flashx3, matdim
	If not Flasherflash4.TimerEnabled Then 
		Flasherflash4.TimerEnabled = True
		Flasherflash4.visible = 1
		Flasherlit4.visible = 1
	End If
	flashx3 = FlashLevel4 * FlashLevel4 * FlashLevel4
	Flasherflash4.opacity = 8000 * flashx3
	Flasherlit4.BlendDisableLighting = 10 * flashx3
	Flasherbase4.BlendDisableLighting =  flashx3
	Flasherlight4.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel4)
	Flasherlit4.material = "domelit" & matdim
	FlashLevel4 = FlashLevel4 * 0.85 - 0.01
	If FlashLevel4 < 0.15 Then
		Flasherlit4.visible = 0
	Else
		Flasherlit4.visible = 1
	end If
	If FlashLevel4 < 0 Then
		Flasherflash4.TimerEnabled = False
		Flasherflash4.visible = 0
	End If
End Sub

'*** blue flasher ***
Sub FlasherFlash5_Timer()
	dim flashx3, matdim
	If not Flasherflash5.TimerEnabled Then 
		Flasherflash5.TimerEnabled = True
		Flasherflash5.visible = 1
		Flasherlit5.visible = 1
	End If
	flashx3 = FlashLevel5 * FlashLevel5 * FlashLevel5
	Flasherflash5.opacity = 8000 * flashx3
	Flasherlit5.BlendDisableLighting = 10 * flashx3
	Flasherbase5.BlendDisableLighting =  flashx3
	Flasherlight5.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel5)
	Flasherlit5.material = "domelit" & matdim
	FlashLevel5 = FlashLevel5 * 0.85 - 0.01
	If FlashLevel5 < 0.15 Then
		Flasherlit5.visible = 0
	Else
		Flasherlit5.visible = 1
	end If
	If FlashLevel5 < 0 Then
		Flasherflash5.TimerEnabled = False
		Flasherflash5.visible = 0
	End If
End Sub

'*** Red flasher ***
Sub FlasherFlash6_Timer()
	dim flashx3, matdim
	If not Flasherflash6.TimerEnabled Then 
		Flasherflash6.TimerEnabled = True
		Flasherflash6.visible = 1
		Flasherlit6.visible = 1
	End If
	flashx3 = FlashLevel6 * FlashLevel6 * FlashLevel6
	Flasherflash6.opacity = 1500 * flashx3
	Flasherlit6.BlendDisableLighting = 10 * flashx3
	Flasherbase6.BlendDisableLighting =  flashx3
	Flasherlight6.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel6)
	Flasherlit6.material = "domelit" & matdim
	FlashLevel6 = FlashLevel6 * 0.9 - 0.01
	If FlashLevel6 < 0.15 Then
		Flasherlit6.visible = 0
	Else
		Flasherlit6.visible = 1
	end If
	If FlashLevel6 < 0 Then
		Flasherflash6.TimerEnabled = False
		Flasherflash6.visible = 0
	End If
End Sub

'*** Red flasher ***
Sub FlasherFlash7_Timer()
	dim flashx3, matdim
	If not Flasherflash7.TimerEnabled Then 
		Flasherflash7.TimerEnabled = True
		Flasherflash7.visible = 1
		Flasherlit7.visible = 1
	End If
	flashx3 = FlashLevel7 * FlashLevel7 * FlashLevel7
	Flasherflash7.opacity = 1500 * flashx3
	Flasherlit7.BlendDisableLighting = 10 * flashx3
	Flasherbase7.BlendDisableLighting =  flashx3
	Flasherlight7.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel7)
	Flasherlit7.material = "domelit" & matdim
	FlashLevel7 = FlashLevel7 * 0.9 - 0.01
	If FlashLevel7 < 0.15 Then
		Flasherlit7.visible = 0
	Else
		Flasherlit7.visible = 1
	end If
	If FlashLevel7 < 0 Then
		Flasherflash7.TimerEnabled = False
		Flasherflash7.visible = 0
	End If
End Sub

'*** Red flasher ***
Sub FlasherFlash8_Timer()
	dim flashx3, matdim
	If not Flasherflash8.TimerEnabled Then 
		Flasherflash8.TimerEnabled = True
		Flasherflash8.visible = 1
		Flasherlit8.visible = 1
	End If
	flashx3 = FlashLevel8 * FlashLevel8 * FlashLevel8
	Flasherflash8.opacity = 1500 * flashx3
	Flasherlit8.BlendDisableLighting = 10 * flashx3
	Flasherbase8.BlendDisableLighting =  flashx3
	Flasherlight8.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel8)
	Flasherlit8.material = "domelit" & matdim
	FlashLevel8 = FlashLevel8 * 0.9 - 0.01
	If FlashLevel8 < 0.15 Then
		Flasherlit8.visible = 0
	Else
		Flasherlit8.visible = 1
	end If
	If FlashLevel8 < 0 Then
		Flasherflash8.TimerEnabled = False
		Flasherflash8.visible = 0
	End If
End Sub

'*** Red flasher ***
Sub FlasherFlash9_Timer()
	dim flashx3, matdim
	If not Flasherflash9.TimerEnabled Then 
		Flasherflash9.TimerEnabled = True
		Flasherflash9.visible = 1
		Flasherlit9.visible = 1
	End If
	flashx3 = FlashLevel9 * FlashLevel9 * FlashLevel9
	Flasherflash9.opacity = 1500 * flashx3
	Flasherlit9.BlendDisableLighting = 10 * flashx3
	Flasherbase9.BlendDisableLighting =  flashx3
	Flasherlight9.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel9)
	Flasherlit9.material = "domelit" & matdim
	FlashLevel9 = FlashLevel9 * 0.9 - 0.01
	If FlashLevel9 < 0.15 Then
		Flasherlit9.visible = 0
	Else
		Flasherlit9.visible = 1
	end If
	If FlashLevel9 < 0 Then
		Flasherflash9.TimerEnabled = False
		Flasherflash9.visible = 0
	End If
End Sub

'*** Red flasher ***
Sub FlasherFlash10_Timer()
	dim flashx3, matdim
	If not Flasherflash10.TimerEnabled Then 
		Flasherflash10.TimerEnabled = True
		Flasherflash10.visible = 1
		Flasherlit10.visible = 1
	End If
	flashx3 = FlashLevel10 * FlashLevel10 * FlashLevel10
	Flasherflash10.opacity = 1500 * flashx3
	Flasherlit10.BlendDisableLighting = 10 * flashx3
	Flasherbase10.BlendDisableLighting =  flashx3
	Flasherlight10.IntensityScale = flashx3
	matdim = Round(10 * FlashLevel10)
	Flasherlit10.material = "domelit" & matdim
	FlashLevel10 = FlashLevel10 * 0.9 - 0.01
	If FlashLevel10 < 0.15 Then
		Flasherlit10.visible = 0
	Else
		Flasherlit10.visible = 1
	end If
	If FlashLevel10 < 0 Then
		Flasherflash10.TimerEnabled = False
		Flasherflash10.visible = 0
	End If
End Sub

Sub Table1_Exit():Controller.Games(cGameName).Settings.Value("sound")=1:Controller.Stop:End Sub