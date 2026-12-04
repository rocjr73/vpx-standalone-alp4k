' ****************************************************************
'                       VISUAL PINBALL 10.8
'                    BEETLEJUICE BEETLEJUICE 
'                      By Retro Rommy 6604
'                           Based on 
'                 JPSalas Serious Sam Pinball II Script
'		plain VPX script using core.vbs for supporting functions
'                         Version 6.0.1
' ****************************************************************

Option Explicit
Randomize


' COPY EVERYTHING BELOW TO THE TOP OF YOUR TABLE SCRIPT UNDER OPTION EXPLICIT

'****** PuP Variables ******

Dim usePUP: Dim cPuPPack: Dim PuPlayer: Dim PUPStatus: PUPStatus=false ' dont edit this line!!!

'*************************** PuP Settings for this table ********************************

usePUP   = true               ' enable Pinup Player functions for this table
cPuPPack = "BJBJ"    ' name of the PuP-Pack / PuPVideos folder for this table

'//////////////////// PINUP PLAYER: STARTUP & CONTROL SECTION //////////////////////////

' This is used for the startup and control of Pinup Player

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
    if (usePUP=false or PUPStatus=false) then Exit Sub
    PuPlayer.B2SData "E"&EventNum,1  'send event to Pup-Pack
End Sub

' ******* How to use PUPEvent to trigger / control a PuP-Pack *******

' Usage: pupevent(EventNum)

' EventNum = PuP Exxx trigger from the PuP-Pack

' Example: pupevent 102

' This will trigger E102 from the table's PuP-Pack

' DO NOT use any Exxx triggers already used for DOF (if used) to avoid any possible confusion

'************ PuP-Pack Startup **************

PuPStart(cPuPPack) 'Check for PuP - If found, then start Pinup Player / PuP-Pack


'XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
'/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/
'\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
'/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/
'  Player Options
'\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
'/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/
'\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X 

'XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX 

  

	Rockmusic = 1 'change this to 1 to switch out the background music 
	soundtrackvol = 60 'Set the background audio volume to whatever you'd like out of 100
	videovol = 113 'set the volume you'd like for the videos
    othovol = 100 'set the volume you'd like for the videos
    infernovol = 101 'set the volume you'd like for the videos
    sandwormvol = 87 'set the volume you'd like for the videos
    anbvol = 96 'set the volume you'd like for the videos
    lydiavol = 78 'set the volume you'd like for the videos
    dayovol = 106 'set the volume you'd like for the videos
    rattlejuicevol = 77 'set the volume you'd like for the videos
    astridvol = 80 'set the volume you'd like for the videos
    soulsuckervol = 111 'set the volume you'd like for the videos
    wolfvol = 90 'set the volume you'd like for the videos
    roryvol = 108 'set the volume you'd like for the videos
    jeremyvol = 78 'set the volume you'd like for the videos
    showtime1vol = 103 'set the volume you'd like for the videos
    showtime2vol = 116 'set the volume you'd like for the videos
    showtime3vol = 108 'set the volume you'd like for the videos
    mblockvol = 116 'set the volume you'd like for the videos
    endofmodevol = 100 'set the volume you'd like for the videos
    introvol = 113 'set the volume you'd like for the videos
    drainvol = 100 'set the volume you'd like for the videos
    wizardvol = 89 'set the volume you'd like for the videos
    Audiovol = 100 'set the volume you'd like for the audio FX
	calloutvol = 75 ' set this to whatever you're like your callouts to be
    Topper2vol = 0 ' set this to whatever you're like your topper vol to be
	calloutlowermusicvol = 0 'set to 1 if you want music volume lowered during audio callouts



'XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
'/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/
'\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
'/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/
'   PUPDMD - WIP
'\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
'/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/
'\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  

'**************************
'   PinUp Player Config
'   Change HasPuP = True if using PinUp Player Videos
'**************************

	Dim HasPup:HasPuP = True

'	Dim PuPlayer 

    '***********************************
    'PUP PLAYER SCREEN NUMBER OPTIONS - 
    '***********************************
    '********************************************************************************
    'USE THE BELOW OPTIONS TO SET THE PUP-PACK TO THE SCREEN NUMBERS OF YOUR CHOICE
    '********************************************************************************

			Const pTopper2=0        'change this number to the screen of your choosing for Topper
			Const pDMD=1
            Const pBackglass=2		'change this number to the screen of your choosing for backglass		
			Const pPlayfield=3
			Const pMusic=4
'			Const pBackglassB2S = 2			
			Const pAudio=7
			Const pCallouts=8
            Const pFullDMD=5        'change this number to the screen of your choosing for FullDMD
            

	if HasPuP Then
	on error resume next
	Set PuPlayer = CreateObject("PinUpPlayer.PinDisplay") 
	on error goto 0
	if not IsObject(PuPlayer) then HasPuP = False
	end If

	if HasPuP Then

	PuPlayer.Init pBackglass,"BJBJ"
	If useB2SBG = 1 Then
		PuPlayer.Init pBackglass,"BJBJ"		
	End If
    PuPlayer.Init pFullDMD,"BJBJ"
    PuPlayer.Init pTopper2,"BJBJ"
	PuPlayer.Init pMusic,"BJBJ"
	PuPlayer.Init pAudio,"BJBJ"
	PuPlayer.Init pCallouts,"BJBJ"
	If toppervideo = 1 Then
	PuPlayer.Init pTopper,"BJBJ"
	If useB2SBG = 1 Then
		PuPlayer.Init pBackglass,"BJBJ"		
	End If
	End If

    '**************************************
    'PUP PLAYER TURN ON OR OFF OPTIONS - 
    '**************************************
    '**********************************************************************************************************************************************
    'COMMENT OUT THE LINES ABOVE ( PuPlayer.Init pFullDMD) - (PuPlayer.Init pTopper2) IF YOU WANT TO SHUT OFF THE TOPPER SCREEN OR FULLDMD SCREEN
    '**********************************************************************************************************************************************


	PuPlayer.SetScreenex pBackglass,0,0,0,0,0       'Set PuPlayer DMD TO Always ON    <screen number> , xpos, ypos, width, height, POPUP
    PuPlayer.SetScreenex pAudio,0,0,0,0,2
	PuPlayer.hide pAudio
	PuPlayer.SetScreenex pMusic,0,0,0,0,2
	PuPlayer.hide pMusic
	PuPlayer.SetScreenex pCallouts,0,0,0,0,2
	PuPlayer.hide pCallouts
    PuPlayer.SetScreenex pTopper2,0,0,0,0,0	
    PuPlayer.SetScreenex pFullDMD,0,0,0,0,0
    'PuPlayer.SetScreenex pDMD,0,0,0,0,0	
	If useB2SBG = 1 then 
		PuPlayer.SetScreenex pBackglassB2S,0,0,0,0,0
	If useB2SBG = 1 Then
		PuPlayer.SetScreenex pTopper,0,0,0,0,0	
	End If
	End If  

	Sub chilloutthemusic
		If calloutlowermusicvol = 1 Then
			PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":40 }"
			PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 4, ""FN"":11, ""VL"":40 }"
			PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 7, ""FN"":11, ""VL"":40 }"
			PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 8, ""FN"":11, ""VL"":"&(calloutvol)&" }"
			vpmtimer.addtimer 4500, "turnitbackup'"
		End If
	End Sub

	Sub turnitbackup
		If calloutlowermusicvol = 1 Then
			PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(videovol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(othovol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(infernovol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(sandwormvol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(anbvol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(lydiavol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(dayovol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(rattlejuicevol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(astridvol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(soulsuckervol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(wolfvol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(roryvol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(jeremyvol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(showtime1vol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(showtime2vol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(showtime3vol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(mblockvol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(endofmodevol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(introvol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(drainvol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 2, ""FN"":11, ""VL"":"&(wizardvol)&" }"
			PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 4, ""FN"":11, ""VL"":"&(soundtrackvol)&" }"
			PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 7, ""FN"":11, ""VL"":"&(soundtrackvol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 0, ""FN"":11, ""VL"":"&(Topper2vol)&" }"
            PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 7, ""FN"":11, ""VL"":"&(Audiovol)&" }"
		End If
	End Sub


PuPlayer.playlistadd pMusic,"audioattract", 1 , 0
PuPlayer.playlistadd pMusic,"audiobg", 1 , 0
PuPlayer.playlistadd pMusic,"audioclear", 1 , 0
PuPlayer.playlistadd pMusic,"audiomute", 1 , 0
PuPlayer.playlistadd pAudio,"audioevents", 1 , 0
PuPlayer.playlistadd pAudio,"audiomodes", 1 , 0
PuPlayer.playlistadd pMusic,"audioquotes", 1 , 0
PuPlayer.playlistadd pAudio,"audiomultiballs", 1 , 0
PuPlayer.playlistadd pCallouts,"audiocallouts", 1 , 0
PuPlayer.playlistadd pCallouts,"AudioBallLost", 1 , 0
PuPlayer.playlistadd pCallouts,"AudioJackpots", 1 , 0
PuPlayer.playlistadd pCallouts,"AudioSuperJackpots", 1 , 0
PuPlayer.playlistadd pCallouts,"AudioWizardMode", 1 , 0
PuPlayer.playlistadd pCallouts,"AudioWizardCleared", 1 , 0
PuPlayer.playlistadd pCallouts,"AudioGameLost", 1 , 0
PuPlayer.playlistadd pCallouts,"audiocheers", 1 , 0
PuPlayer.playlistadd pBackglass,"bgs", 1 , 0
PuPlayer.playlistadd pBackglass,"scene", 1 , 0
PuPlayer.playlistadd pBackglass,"videointro", 1 , 0
PuPlayer.playlistadd pBackglass,"videostart", 1 , 0
PuPlayer.playlistadd pBackglass,"videodrain", 1 , 0
PuPlayer.playlistadd pBackglass,"videobase", 1 , 0
PuPlayer.playlistadd pBackglass,"videootho", 1 , 0
PuPlayer.playlistadd pBackglass,"videodir", 1 , 0
PuPlayer.playlistadd pBackglass,"videoshowtime1", 1 , 0
PuPlayer.playlistadd pBackglass,"videoshowtime2", 1 , 0
PuPlayer.playlistadd pBackglass,"videosandworm", 1 , 0
PuPlayer.playlistadd pBackglass,"videoanb", 1 , 0
PuPlayer.playlistadd pBackglass,"videolydia", 1 , 0
PuPlayer.playlistadd pBackglass,"videodayo", 1 , 0
PuPlayer.playlistadd pBackglass,"videorattlejuice", 1 , 0
PuPlayer.playlistadd pBackglass,"videoastrid", 1 , 0
PuPlayer.playlistadd pBackglass,"videosoulsucker", 1 , 0
PuPlayer.playlistadd pBackglass,"videowolf", 1 , 0
PuPlayer.playlistadd pBackglass,"videorory", 1 , 0
PuPlayer.playlistadd pBackglass,"videojeremy", 1 , 0
PuPlayer.playlistadd pBackglass,"gameover", 1 , 0
PuPlayer.playlistadd pBackglass,"MiniPF", 1 , 0
PuPlayer.playlistadd pBackglass,"videoendmode", 1 , 0
PuPlayer.playlistadd pBackglass,"videomblock", 1 , 0
PuPlayer.playlistadd pBackglass,"videowizard", 1 , 0
PuPlayer.playlistadd pBackglass,"EndOfWizardMode", 1 , 0
PuPlayer.playlistadd pBackglass,"LostWizardMode", 1 , 2
PuPlayer.playlistadd pBackglass,"SkillShot", 1 , 0
PuPlayer.playlistadd pBackglass,"Highscore", 1 , 0
PuPlayer.playlistadd pTopper2,"topperintro", 1 , 0
PuPlayer.playlistadd pTopper2,"topperbase", 1 , 0
PuPlayer.playlistadd pTopper2,"topper", 1 , 0
PuPlayer.playlistadd pTopper2,"wizardtopper", 1 , 0
PuPlayer.playlistadd pFullDMD,"fulldmdbase", 1 , 0
PuPlayer.playlistadd pFullDMD,"fulldmd", 1 , 0
End If


Const BallSize = 50  ' 50 is the normal size used in the core.vbs, VP kicker routines uses this value divided by 2
Const BallMass = 1   ' normal ball mass

' Define any Constants
Const cGameName = "BJBJ"
Const TableName = "BJBJ"
Const myVersion = "1.00"
Const MaxPlayers = 4     ' from 1 to 4
Const BallSaverTime = 20 ' in seconds
Const MaxMultiplier = 5  ' limit to 5x in this game, both bonus multiplier and playfield multiplier
Const MaxMultiballs = 5  ' max number of balls during multiballs

' Load the core.vbs for supporting Subs and functions
LoadCoreFiles

Sub LoadCoreFiles
    On Error Resume Next
    ExecuteGlobal GetTextFile("core.vbs")
    If Err Then MsgBox "Can't open core.vbs"
    ExecuteGlobal GetTextFile("controller.vbs")
    If Err Then MsgBox "Can't open controller.vbs"
    On Error Goto 0
End Sub

' Define Global Variables
Dim Audiovol
Dim calloutlowermusicvol
Dim soundtrackvol
Dim Topper2vol
Dim toppervideo
Dim useB2SBG
Dim videovol
Dim othovol
Dim infernovol
Dim sandwormvol
Dim anbvol
Dim lydiavol
Dim dayovol
Dim rattlejuicevol
Dim astridvol
Dim soulsuckervol
Dim wolfvol
Dim roryvol
Dim jeremyvol
Dim showtime1vol
Dim showtime2vol
Dim showtime3vol
Dim mblockvol
Dim endofmodevol
Dim introvol
Dim drainvol
Dim wizardvol
Dim calloutvol
Dim rockmusic
Dim PlayersPlayingGame
Dim CurrentPlayer
Dim Credits
Dim BonusPoints(4)
Dim BonusHeldPoints(4)
Dim BonusMultiplier(4)
Dim PlayfieldMultiplier(4)
Dim bBonusHeld
Dim BallsRemaining(4)
Dim ExtraBallsAwards(4)
Dim Score(4)
Dim HighScore(4)
Dim HighScoreName(4)
Dim Jackpot(4)
Dim SuperJackpot
Dim Tilt
Dim TiltSensitivity
Dim Tilted
Dim TotalGamesPlayed
Dim mBalls2Eject
Dim SkillshotValue(4)
Dim bAutoPlunger
Dim bInstantInfo
Dim bAttractMode

' Define Game Control Variables
Dim LastSwitchHit
Dim BallsOnPlayfield
Dim BallsInLock(4)
Dim BallsInHole

' Define Game Flags
Dim bFreePlay
Dim bGameInPlay
Dim bOnTheFirstBall
Dim bBallInPlungerLane
Dim bBallSaverActive
Dim bBallSaverReady
Dim bMultiBallMode
Dim bMusicOn
Dim bSkillshotReady
Dim bExtraBallWonThisBall
Dim bJustStarted
Dim bJackpot

' core.vbs variables
Dim plungerIM 'used mostly as an autofire plunger during multiballs
Dim cbRight   'captive ball
Dim bsJackal
Dim x
Dim mRightSling  'used for magnet
Dim mLeftSling  'used for magnet
Dim gSling  'used for magnet
Dim TSPINA
Dim magnetdisco 
Dim MagnetDiverter

' *********************************************************************
'                Visual Pinball Defined Script Events
' *********************************************************************

Sub Table1_Init()
    LoadEM
    Dim i
    Randomize
    SpecialTableStartUps
    'Impulse Plunger as autoplunger
    Const IMPowerSetting = 36 ' Plunger Power
    Const IMTime = 1.1        ' Time in seconds for Full Plunge
    Set plungerIM = New cvpmImpulseP
    With plungerIM
        .InitImpulseP swplunger, IMPowerSetting, IMTime
        .Random 1.5
        .InitExitSnd SoundFXDOF("fx_kicker", 141, DOFPulse, DOFContactors), SoundFXDOF("fx_solenoid", 141, DOFPulse, DOFContactors)
        .CreateEvents "plungerIM"
    End With

    Set cbRight = New cvpmCaptiveBall
    With cbRight
        .InitCaptive CapTrigger1, CapWall1, Array(CapKicker1, CapKicker1a), 0
        .NailedBalls = 1
        .ForceTrans = .9
        .MinForce = 3.5
        '.CreateEvents "cbRight"
        .Start
    End With
    CapKicker1.CreateSizedBallWithMass BallSize / 2, BallMass

    ' Jackal hole
    Set bsJackal = New cvpmTrough
    With bsJackal
        .size = 5
        .Initexit JackalHole, 180, 10
        '.InitExitVariance 2, 2
        .MaxBallsPerKick = 1
    End With

    'Magna Slings
    Set mLeftSling = New cvpmMagnet
    With mLeftSling
        .InitMagnet LeftMagnaSling, 17 		' Left Magna Sling Strength (adjust to taste)
        .GrabCenter = False: .Size = 195
        .CreateEvents "mLeftSling"
    End With

    Set mRightSling = New cvpmMagnet
    With mRightSling
        .InitMagnet RightMagnaSling, 17 	' Right Magna Sling Strength (adjust to taste)
        .GrabCenter = False: .Size = 195
        .CreateEvents "mRightSling"
    End With


'Grave Magna
    Set gSling = New cvpmMagnet
    With gSling
        .InitMagnet GraveMagna, 17 		' Left Magna Sling Strength (adjust to taste)
        .GrabCenter = False: .Size = 195
        .CreateEvents "gSling"
    End With


    Set TSPINA = New cvpmTurntable
		    TSPINA.InitTurntable SpinTrigger, 25
		    TSPINA.SpinDown = 10
		    TSPINA.CreateEvents "TSPINA"


    Set magnetdisco = New cvpmMagnet
		    magnetdisco.InitMagnet iman, 15
		    magnetdisco.strength = 10
		    magnetdisco.GrabCenter = True
		    magnetdisco.MagnetOn = False
		    magnetdisco.CreateEvents "magnetdisco"


    Set MagnetDiverter=new cvpmMagnet
		    MagnetDiverter.initMagnet TrMagDiv,20


    ' Misc. VP table objects Initialisation, droptargets, animations...
    VPObjects_Init

    ' load saved values, highscore, names, jackpot
    Loadhs

    ' Initalise the DMD display
    DMD_Init

    ' Init main variables and any other flags
    bFlippersEnabled = True
    bAttractMode = False
    bOnTheFirstBall = False
    bBallInPlungerLane = False
    bBallSaverActive = False
    bBallSaverReady = False
    bMultiBallMode = False
    bGameInPlay = False
    bAutoPlunger = False
    bMusicOn = True
    BallsOnPlayfield = 0
    BallsInLock(1) = 0
    BallsInLock(2) = 0
    BallsInLock(3) = 0
    BallsInLock(4) = 0
    BallsInHole = 0
    LastSwitchHit = ""
    Tilt = 0
    TiltSensitivity = 6
    Tilted = False
    bBonusHeld = False
    bJustStarted = True
    bJackpot = False
    bInstantInfo = False
    ' set any lights for the attract mode
    GiOff
    StartAttractMode

    ' Start the RealTime timer
    RealTime.Enabled = 1
End Sub

'******************
' Captive Ball Subs
'******************
Sub CapTrigger1_Hit:cbRight.TrigHit ActiveBall:End Sub
Sub CapTrigger1_UnHit:cbRight.TrigHit 0:End Sub
Sub CapWall1_Hit:cbRight.BallHit ActiveBall:PlaySoundAtBall "fx_collide":End Sub
Sub CapKicker1a_Hit:cbRight.BallReturn Me:End Sub

'******
' Keys
'******

Sub Table1_KeyDown(ByVal Keycode)

    If keycode =  RightMagnaSave Then
        ' Replace "ActionTarget" with the exact name of your kicker, gate, or solenoid
         If (WormSaveLight.State = 2) Then
        WormSaveKicker. Enabled = 1
        WormsaveRamp.collidable=1 
    End If
End If


    If Keycode = AddCreditKey OR Keycode = AddCreditKey2 Then
        Credits = Credits + 1
        if bFreePlay = False Then DOF 125, DOFOn
        If(Tilted = False)Then
            DMDFlush
            DMD "_", CL("CREDITS: " & Credits), "", eNone, eNone, eNone, 500, True, "fx_coin"
            If NOT bGameInPlay Then ShowTableInfo
        End If
    End If

    If keycode = PlungerKey Then
        Plunger.Pullback
        PlaySoundAt "fx_plungerpull", plunger
        If (WormSaveLight.State = 2) Then
        WormSaveKicker. Enabled = 1
        WormsaveRamp.collidable=1
        'PlaySoundAt "fx_reload", plunger
        End If
    End If

    If hsbModeActive Then
        EnterHighScoreKey(keycode)
        Exit Sub
    End If

        If keycode = LeftTiltKey Then Nudge 90, 6:PlaySound "fx_nudge", 0, 1, -0.1, 0.25
        If keycode = RightTiltKey Then Nudge 270, 6:PlaySound "fx_nudge", 0, 1, 0.1, 0.25
        If keycode = CenterTiltKey Then Nudge 0, 6:PlaySound "fx_nudge", 0, 1, 1, 0.25

    ' Table specific

    ' Normal flipper action

    If bGameInPlay AND NOT Tilted Then

        If keycode = LeftTiltKey Then CheckTilt
        If keycode = RightTiltKey Then CheckTilt
        If keycode = CenterTiltKey Then CheckTilt
        If keycode = MechanicalTilt Then CheckTilt

        If keycode = LeftFlipperKey Then SolLFlipper 1:InstantInfoTimer.Enabled = True
        If keycode = RightFlipperKey Then SolRFlipper 1:InstantInfoTimer.Enabled = True

        If keycode = StartGameKey Then
            If((PlayersPlayingGame < MaxPlayers)AND(bOnTheFirstBall = True))Then

                If(bFreePlay = True)Then
                    PlayersPlayingGame = PlayersPlayingGame + 1
                    TotalGamesPlayed = TotalGamesPlayed + 1
                    DMD "_", CL(PlayersPlayingGame & " PLAYERS"), "", eNone, eBlink, eNone, 500, True, "so_fanfare1"
                Else
                    If(Credits > 0)then
                        PlayersPlayingGame = PlayersPlayingGame + 1
                        TotalGamesPlayed = TotalGamesPlayed + 1
                        Credits = Credits - 1
                        DMD "_", CL(PlayersPlayingGame & " PLAYERS"), "", eNone, eBlink, eNone, 500, True, "so_fanfare1"
                        If Credits < 1 And bFreePlay = False Then DOF 125, DOFOff
                        Else
                            ' Not Enough Credits to start a game.
                            DMD CL("CREDITS " & Credits), CL("INSERT COIN"), "", eNone, eBlink, eNone, 500, True, "so_nocredits"
                    End If
                End If
            End If
        End If
        Else ' If (GameInPlay)

            If keycode = StartGameKey Then
                If(bFreePlay = True)Then
                    If(BallsOnPlayfield = 0)Then
                        ResetForNewGame()
                    End If
                Else
                    If(Credits > 0)Then
                        If(BallsOnPlayfield = 0)Then
                            Credits = Credits - 1
                            If Credits < 1 And bFreePlay = False Then DOF 125, DOFOff
                            ResetForNewGame()
                        End If
                    Else
                        ' Not Enough Credits to start a game.
                        DMD CL("CREDITS " & Credits), CL("INSERT COIN"), "", eNone, eBlink, eNone, 500, True, "so_nocredits"
                        ShowTableInfo
                    End If
                End If
            End If
    End If ' If (GameInPlay)

'test keys
End Sub

Sub Table1_KeyUp(ByVal keycode)

    If keycode = PlungerKey Then
        Plunger.Fire
        PlaySoundAt "fx_plunger", plunger
        If bBallInPlungerLane Then PlaySoundAt "", plunger
    End If

    If hsbModeActive Then
        Exit Sub
    End If

    ' Table specific

    If bGameInPLay AND NOT Tilted Then
        If keycode = LeftFlipperKey Then
            SolLFlipper 0
            InstantInfoTimer.Enabled = False
            If bInstantInfo Then
                DMDScoreNow
                bInstantInfo = False
            End If
        End If
        If keycode = RightFlipperKey Then
            SolRFlipper 0
            InstantInfoTimer.Enabled = False
            If bInstantInfo Then
                DMDScoreNow
                bInstantInfo = False
            End If
        End If
    End If
End Sub

Sub InstantInfoTimer_Timer
    InstantInfoTimer.Enabled = False
    If NOT hsbModeActive Then
        bInstantInfo = True
        DMDFlush
        InstantInfo
    End If
End Sub

Sub InstantInfo
    DMD CL("INSTANT INFO"), "", "", eNone, eNone, eNone, 800, False, ""
    DMD CL("JACKPOT VALUE"), CL(Jackpot(CurrentPlayer)), "", eNone, eNone, eNone, 800, False, ""
    DMD CL("SPINNER VALUE"), CL(spinnervalue(CurrentPlayer)), "", eNone, eNone, eNone, 800, False, ""
    DMD CL("BUMPER VALUE"), CL( bumpervalue(CurrentPlayer)), "", eNone, eNone, eNone, 800, False, ""
    DMD CL("BONUS X"), CL(BonusMultiplier(CurrentPlayer)), "", eNone, eNone, eNone, 800, False, ""
    DMD CL("PLAYFIELD X"), CL(PlayfieldMultiplier(CurrentPlayer)), "", eNone, eNone, eNone, 800, False, ""
    DMD CL("LOCKED BALLS"), CL(BallsInLock(CurrentPlayer)), "", eNone, eNone, eNone, 800, False, ""
    DMD CL("LANE BONUS"), CL(LaneBonus), "", eNone, eNone, eNone, 800, False, ""
    DMD CL("TARGET BONUS"), CL(TargetBonus), "", eNone, eNone, eNone, 800, False, ""
    DMD CL("RAMP BONUS"), CL(RampBonus), "", eNone, eNone, eNone, 800, False, ""
    DMD CL("GHOSTS CAUGHT"), CL(MonstersKilled(CurrentPlayer)), "", eNone, eNone, eNone, 800, False, ""
    DMD CL("HIGHEST SCORE"), CL(HighScoreName(0) & " " & HighScore(0)), "", eNone, eNone, eNone, 800, False, ""
End Sub

'*************
' Pause Table
'*************

Sub table1_Paused
End Sub

Sub table1_unPaused
End Sub

Sub Table1_Exit
    Savehs
    If UseFlexDMD Then FlexDMD.Run = False
    If B2SOn = true Then Controller.Stop
End Sub

'********************
'     Flippers
'********************

Sub SolLFlipper(Enabled)
    If Enabled AND bFlippersEnabled Then 
        PlaySoundAt SoundFXDOF("fx_flipperup", 101, DOFOn, DOFFlippers), LeftFlipper
        LeftFlipper.RotateToEnd
        MiniPFFlipper001.RotateToEnd
        LeftFlipperOn = 1
    Else
        PlaySoundAt SoundFXDOF("fx_flipperdown", 101, DOFOff, DOFFlippers), LeftFlipper
        LeftFlipper.RotateToStart
        MiniPFFlipper001.RotateToStart
        LeftFlipperOn = 0
    End If
End Sub

Sub SolRFlipper(Enabled)
    If Enabled AND bFlippersEnabled Then
        PlaySoundAt SoundFXDOF("fx_flipperup", 102, DOFOn, DOFFlippers), RightFlipper
        RightFlipper.RotateToEnd
        MiniPFFlipper002.RotateToEnd
        RightFlipperOn = 1
    Else
        PlaySoundAt SoundFXDOF("fx_flipperdown", 102, DOFOff, DOFFlippers), RightFlipper
        RightFlipper.RotateToStart
        MiniPFFlipper002.RotateToStart
        RightFlipperOn = 0
    End If
End Sub

' flippers hit Sound

Sub LeftFlipper_Collide(parm)
    PlaySound "fx_rubber_flipper", 0, parm / 60, pan(ActiveBall), 0.1, 0, 0, 0, AudioFade(ActiveBall)
End Sub

Sub RightFlipper_Collide(parm)
    PlaySound "fx_rubber_flipper", 0, parm / 60, pan(ActiveBall), 0.1, 0, 0, 0, AudioFade(ActiveBall)
End Sub

'*********************************************************
' Real Time Flipper adjustments - by JLouLouLou & JPSalas
'        (to enable flipper tricks) 
'*********************************************************

Dim FlipperPower
Dim FlipperElasticity
Dim SOSTorque, SOSAngle
Dim FullStrokeEOS_Torque, LiveStrokeEOS_Torque
Dim LeftFlipperOn
Dim RightFlipperOn

Dim LLiveCatchTimer
Dim RLiveCatchTimer
Dim LiveCatchSensivity

FlipperPower = 3600
FlipperElasticity = 0.6
FullStrokeEOS_Torque = 0.6 ' EOS Torque when flipper hold up ( EOS Coil is fully charged. Ampere increase due to flipper can't move or when it pushed back when "On". EOS Coil have more power )
LiveStrokeEOS_Torque = 0.3 ' EOS Torque when flipper rotate to end ( When flipper move, EOS coil have less Ampere due to flipper can freely move. EOS Coil have less power )

LeftFlipper.EOSTorqueAngle = 10
RightFlipper.EOSTorqueAngle = 10

SOSTorque = 0.2
SOSAngle = 6

LiveCatchSensivity = 10

LLiveCatchTimer = 0
RLiveCatchTimer = 0

LeftFlipper.TimerInterval = 1
LeftFlipper.TimerEnabled = 1

Sub LeftFlipper_Timer 'flipper's tricks timer
'Start Of Stroke Flipper Stroke Routine : Start of Stroke for Tap pass and Tap shoot
    If LeftFlipper.CurrentAngle >= LeftFlipper.StartAngle - SOSAngle Then LeftFlipper.Strength = FlipperPower * SOSTorque else LeftFlipper.Strength = FlipperPower : End If
 
'End Of Stroke Routine : Livecatch and Emply/Full-Charged EOS
	If LeftFlipperOn = 1 Then
		If LeftFlipper.CurrentAngle = LeftFlipper.EndAngle then
			LeftFlipper.EOSTorque = FullStrokeEOS_Torque
			LLiveCatchTimer = LLiveCatchTimer + 1
			If LLiveCatchTimer < LiveCatchSensivity Then
				LeftFlipper.Elasticity = 0
			Else
				LeftFlipper.Elasticity = FlipperElasticity
				LLiveCatchTimer = LiveCatchSensivity
			End If
		End If
	Else
		LeftFlipper.Elasticity = FlipperElasticity
		LeftFlipper.EOSTorque = LiveStrokeEOS_Torque
		LLiveCatchTimer = 0
	End If
	

'Start Of Stroke Flipper Stroke Routine : Start of Stroke for Tap pass and Tap shoot
    If RightFlipper.CurrentAngle <= RightFlipper.StartAngle + SOSAngle Then RightFlipper.Strength = FlipperPower * SOSTorque else RightFlipper.Strength = FlipperPower : End If
 
'End Of Stroke Routine : Livecatch and Emply/Full-Charged EOS
 	If RightFlipperOn = 1 Then
		If RightFlipper.CurrentAngle = RightFlipper.EndAngle Then
			RightFlipper.EOSTorque = FullStrokeEOS_Torque
			RLiveCatchTimer = RLiveCatchTimer + 1
			If RLiveCatchTimer < LiveCatchSensivity Then
				RightFlipper.Elasticity = 0
			Else
				RightFlipper.Elasticity = FlipperElasticity
				RLiveCatchTimer = LiveCatchSensivity
			End If
		End If
	Else
		RightFlipper.Elasticity = FlipperElasticity
		RightFlipper.EOSTorque = LiveStrokeEOS_Torque
		RLiveCatchTimer = 0
	End If
End Sub

'*********
' TILT
'*********

'NOTE: The TiltDecreaseTimer Subtracts .01 from the "Tilt" variable every round

Sub CheckTilt
    If NoTiltLight.State = 1 or NoTiltLight001.State = 1 Then Exit Sub                                    'Called when table is nudged
    Tilt = Tilt + TiltSensitivity                'Add to tilt count
    TiltDecreaseTimer.Enabled = True
    If(Tilt > TiltSensitivity)AND(Tilt < 15)Then 'show a warning
        DMD "_", CL("CAREFUL"), "_", eNone, eBlinkFast, eNone, 500, True, ""
    End if
    If Tilt > 15 Then 'If more that 15 then TILT the table
        Tilted = True
        'display Tilt
        SpecialTilt
        DMDFlush
        DMD "", CL("TILT"), "", eNone, eNone, eNone, 200, False, ""
        DisableTable True
        TiltRecoveryTimer.Enabled = True 'start the Tilt delay to check for all the balls to be drained
    End If
End Sub

Sub TiltDecreaseTimer_Timer
    ' DecreaseTilt
    If Tilt > 0 Then
        Tilt = Tilt - 0.1
    Else
        TiltDecreaseTimer.Enabled = False
    End If
End Sub

Sub DisableTable(Enabled)
    If Enabled Then
        'turn off GI and turn off all the lights
        GiOff
        LightSeqTilt.Play SeqAllOff
        'Disable slings, bumpers etc
        LeftFlipper.RotateToStart
        RightFlipper.RotateToStart
        'Bumper1.Force = 0

        LeftSlingshot.Disabled = 1
        RightSlingshot.Disabled = 1
    Else
        'turn back on GI and the lights
        GiOn
        LightSeqTilt.StopPlay
        'Bumper1.Force = 6
        LeftSlingshot.Disabled = 0
        RightSlingshot.Disabled = 0
        'clean up the buffer display
        DMDFlush
    End If
End Sub

Sub TiltRecoveryTimer_Timer()
    ' if all the balls have been drained then..
    If(BallsOnPlayfield = 0)Then
        ' do the normal end of ball thing (this doesn't give a bonus if the table is tilted)
        EndOfBall()
        TiltRecoveryTimer.Enabled = False
    End If
' else retry (checks again in another second or so)
End Sub

'********************
' Music as wav sounds
'********************


'********************
' Play random quotes
'********************

Dim quote: quote = ""

Sub PlayQuote
    if BJLight.state = 2 Then exit Sub
    Stopit
    Dim tmp
    StopSound quote
    tmp = INT(RND * 83) + 1
    quote = "quote_" &tmp
    PlaySound quote
End Sub


Dim cartoon: cartoon = ""

Sub PlayCartoon
    Dim tmp
    StopSound cartoon
    tmp = INT(RND * 11) + 1
    cartoon = "cartoon_" &tmp
    PlaySound cartoon
End Sub


Dim MonsterScream: MonsterScream = ""

Sub PlayMonsterScream
    Dim tmp
    StopSound MonsterScream
    tmp = INT(RND * 6) + 1
    MonsterScream = "Monster_" &tmp
    PlaySound MonsterScream
End Sub


Dim Demons: Demons = ""

Sub PlayDemons
    Dim tmp
    StopSound Demons
    tmp = INT(RND * 19) + 1
    Demons = "Demon_" &tmp
    PlaySound Demons
End Sub


Dim EletricFX: EletricFX = ""

Sub PlayEletricFX
    Dim tmp
    StopSound EletricFX
    tmp = INT(RND * 9) + 1
    EletricFX = "sfx_" &tmp
    PlaySound EletricFX
End Sub

'**********************
'     GI effects
' independent routine
' it turns on the gi
' when there is a ball
' in play
'**********************

Dim OldGiState
OldGiState = -1   'start witht the Gi off

Sub ChangeGi(col) 'changes the gi color
    Dim bulb
    For each bulb in aGILights
        SetLightColor bulb, col, -1
    Next
End Sub

Sub GIUpdateTimer_Timer
    Dim tmp, obj
    tmp = Getballs
    If UBound(tmp) <> OldGiState Then
        OldGiState = Ubound(tmp)
        If UBound(tmp) = 1 Then 'we have 2 captive balls on the table (-1 means no balls, 0 is the first ball, 1 is the second..)
            GiOff               ' turn off the gi if no active balls on the table, we could also have used the variable ballsonplayfield.
        Else
            Gion
        End If
    End If
End Sub

Sub GiOn
    DOF 118, DOFOn
    Dim bulb
    For each bulb in aGiLights
        bulb.State = 1
    Next
    For each bulb in aBumperLights
        bulb.State = 1
    Next
End Sub

Sub GiOff
    DOF 118, DOFOff
    Dim bulb
    For each bulb in aGiLights
        bulb.State = 0
    Next
    For each bulb in aBumperLights
        bulb.State = 0
    Next
End Sub

' GI, light & flashers sequence effects

Sub GiEffect(n)
    Dim ii
    Select Case n
        Case 0 'all off
            LightSeqGi.Play SeqAlloff
        Case 1 'all blink
            LightSeqGi.UpdateInterval = 10
            LightSeqGi.Play SeqBlinking, , 15, 10
        Case 2 'random
            LightSeqGi.UpdateInterval = 10
            LightSeqGi.Play SeqRandom, 50, , 1000
        Case 3 'all blink fast
            LightSeqGi.UpdateInterval = 10
            LightSeqGi.Play SeqBlinking, , 10, 10
    End Select
End Sub

Sub LightEffect(n)
    Select Case n
        Case 0 ' all off
            LightSeqInserts.Play SeqAlloff
        Case 1 'all blink
            LightSeqInserts.UpdateInterval = 10
            LightSeqInserts.Play SeqBlinking, , 15, 10
        Case 2 'random
            LightSeqInserts.UpdateInterval = 10
            LightSeqInserts.Play SeqRandom, 50, , 1000
        Case 3 'all blink fast
            LightSeqInserts.UpdateInterval = 10
            LightSeqInserts.Play SeqBlinking, , 10, 10
    End Select
End Sub

Sub FlashEffect(n)
    Dim ii
    Select case n
        Case 0 ' all off
            LightSeqFlasher.Play SeqAlloff
        Case 1 'all blink
            LightSeqFlasher.UpdateInterval = 10
            LightSeqFlasher.Play SeqBlinking, , 10, 10
        Case 2 'random
            LightSeqFlasher.UpdateInterval = 10
            LightSeqFlasher.Play SeqRandom, 50, , 1000
        Case 3 'all blink fast
            LightSeqFlasher.UpdateInterval = 10
            LightSeqFlasher.Play SeqBlinking, , 5, 10
    End Select
End Sub

'************************************
' Diverse Collection Hit Sounds v3.0
'************************************

Sub aMetals_Hit(idx):PlaySoundAtBall "fx_MetalHit":End Sub
Sub aMetalWires_Hit(idx):PlaySoundAtBall "fx_MetalWire":End Sub
Sub aRubber_Bands_Hit(idx):PlaySoundAtBall "fx_rubber_band":End Sub
Sub aRubber_LongBands_Hit(idx):PlaySoundAtBall "fx_rubber_longband":End Sub
Sub aRubber_Posts_Hit(idx):PlaySoundAtBall "fx_rubber_post":End Sub
Sub aRubber_Pins_Hit(idx):PlaySoundAtBall "fx_rubber_pin":End Sub
Sub aRubber_Pegs_Hit(idx):PlaySoundAtBall "fx_rubber_peg":End Sub
Sub aPlastics_Hit(idx):PlaySoundAtBall "fx_PlasticHit":End Sub
Sub aGates_Hit(idx):PlaySoundAtBall "fx_Gate":End Sub
Sub aWoods_Hit(idx):PlaySoundAtBall "fx_Woodhit":End Sub

'***************************************************************
'             Supporting Ball & Sound Functions v4.0
'  includes random pitch in PlaySoundAt and PlaySoundAtBall
'***************************************************************

Dim TableWidth, TableHeight

TableWidth = Table1.width
TableHeight = Table1.height

Function Vol(ball) ' Calculates the Volume of the sound based on the ball speed
    Vol = Csng(BallVel(ball) ^2 / 2000)
End Function

Function Pan(ball) ' Calculates the pan for a ball based on the X position on the table. "table1" is the name of the table
    Dim tmp
    tmp = ball.x * 2 / TableWidth-1
    If tmp > 0 Then
        Pan = Csng(tmp ^10)
    Else
        Pan = Csng(-((- tmp) ^10))
    End If
End Function

Function Pitch(ball) ' Calculates the pitch of the sound based on the ball speed
    Pitch = BallVel(ball) * 20
End Function

Function BallVel(ball) 'Calculates the ball speed
    BallVel = (SQR((ball.VelX ^2) + (ball.VelY ^2)))
End Function

Function AudioFade(ball) 'only on VPX 10.4 and newer
    Dim tmp
    tmp = ball.y * 2 / TableHeight-1
    If tmp > 0 Then
        AudioFade = Csng(tmp ^10)
    Else
        AudioFade = Csng(-((- tmp) ^10))
    End If
End Function

Sub PlaySoundAt(soundname, tableobj) 'play sound at X and Y position of an object, mostly bumpers, flippers and other fast objects
    PlaySound soundname, 0, 1, Pan(tableobj), 0.2, 0, 0, 0, AudioFade(tableobj)
End Sub

Sub PlaySoundAtBall(soundname) ' play a sound at the ball position, like rubbers, targets, metals, plastics
    PlaySound soundname, 0, Vol(ActiveBall), pan(ActiveBall), 0.2, Pitch(ActiveBall) * 10, 0, 0, AudioFade(ActiveBall)
End Sub

Function RndNbr(n) 'returns a random number between 1 and n
    Randomize timer
    RndNbr = Int((n * Rnd) + 1)
End Function

'***********************************************
'   JP's VP10 Rolling Sounds + Ballshadow v4.0
'   uses a collection of shadows, aBallShadow
'***********************************************

Const tnob = 19   'total number of balls
Const lob = 2     'number of locked balls
Const maxvel = 40 'max ball velocity
ReDim rolling(tnob)
InitRolling

Sub InitRolling
    Dim i
    For i = 0 to tnob
        rolling(i) = False
    Next
End Sub

Sub RollingUpdate()
    Dim BOT, b, ballpitch, ballvol, speedfactorx, speedfactory
    BOT = GetBalls

    ' stop the sound of deleted balls
    For b = UBound(BOT) + 1 to tnob
        rolling(b) = False
        StopSound("fx_ballrolling" & b)
        aBallShadow(b).Y = 3000
        GlowBall(b).Y = 3000
    Next

    ' exit the sub if no balls on the table
    If UBound(BOT) = lob - 1 Then Exit Sub 'there no extra balls on this table

    ' play the rolling sound for each ball and draw the shadow
    For b = lob to UBound(BOT)
        bobhead001.Roty =   + (BOT(b).Y)\20
        bobhead001.Roty =   - (BOT(b).Y)\20
        bobhead001.Roty =   + (BOT(b).X)\20
        bobhead001.Roty =   - (BOT(b).X)\20
        bobhair001.Roty =   + (BOT(b).Y)\20
        bobhair001.Roty =   - (BOT(b).Y)\20
        bobhair001.Roty =   + (BOT(b).X)\20
        bobhair001.Roty =   - (BOT(b).X)\20
        bobeyes001.Roty =   + (BOT(b).Y)\20
        bobeyes001.Roty =   - (BOT(b).Y)\20
        bobeyes001.Roty =   + (BOT(b).X)\20
        bobeyes001.Roty =   - (BOT(b).X)\20
        bobStitches001.Roty =   + (BOT(b).Y)\20
        bobStitches001.Roty =   - (BOT(b).Y)\20
        bobStitches001.Roty =   + (BOT(b).X)\20
        bobStitches001.Roty =   - (BOT(b).X)\20
        bobhead002.Roty = + - (BOT(b).Y)\20
        bobhead002.Roty = - - (BOT(b).X)\20
        bobhair002.Roty = + - (BOT(b).Y)\20
        bobhair002.Roty = - - (BOT(b).X)\20
        bobeyes002.Roty = + - (BOT(b).Y)\20
        bobeyes002.Roty = - - (BOT(b).X)\20
        bobstitches002.Roty = + - (BOT(b).Y)\20
        bobstitches002.Roty = - - (BOT(b).X)\20
        bobhead003.Roty = BOT(b).Y
        bobhair003.Roty = BOT(b).Y
        bobeyes003.Roty = BOT(b).Y
        bobstitches003.Roty = BOT(b).Y
        bobhead004.Roty = BOT(b).Y
        bobhair004.Roty = BOT(b).Y
        bobeyes004.Roty = BOT(b).Y
        bobStitches004.Roty = BOT(b).Y
        brain.Rotx = BOT(b).x
        brain.Roty = BOT(b).y
        brain001.Rotx = BOT(b).x
        brain001.Roty = BOT(b).y
        eyeball.X = BOT(b).X
        eyeball.Y = BOT(b).Y
        beetlejuice002.Roty = +50 - (BOT(b).x)\20
        beetlejuice002.Roty = +50 - (BOT(b).Y)\20
        beetlejuice.Roty = +50 - (BOT(b).x)\20
        beetlejuice.Roty = +50 - (BOT(b).Y)\20
        GlowBall(b).X = BOT(b).X
        GlowBall(b).Y = BOT(b).Y + 10
        GlowBall(b).Height = BOT(b).Z + 32
        RampWorm.X = BOT(b).X
        RampWorm.Y = BOT(b).Y
        aBallShadow(b).X = BOT(b).X
        aBallShadow(b).Y = BOT(b).Y
        aBallShadow(b).Height = BOT(b).Z -Ballsize/2

        If BallVel(BOT(b))> 1 Then
            If BOT(b).z <30 Then
                ballpitch = Pitch(BOT(b))
                ballvol = Vol(BOT(b))
            Else
                ballpitch = Pitch(BOT(b)) + 50000 'increase the pitch on a ramp
                ballvol = Vol(BOT(b)) * 3
            End If
            rolling(b) = True
            PlaySound("fx_ballrolling" & b), -1, ballvol, Pan(BOT(b)), 0, ballpitch, 1, 0, AudioFade(BOT(b))
        Else
            If rolling(b) = True Then
                StopSound("fx_ballrolling" & b)
                rolling(b) = False
            End If
        End If

        ' rothbauerw's Dropping Sounds
        If BOT(b).VelZ <-1 and BOT(b).z <55 and BOT(b).z> 27 Then 'height adjust for ball drop sounds
            PlaySound "fx_balldrop", 0, ABS(BOT(b).velz) / 17, Pan(BOT(b)), 0, Pitch(BOT(b)), 1, 0, AudioFade(BOT(b))
        End If

        ' jps ball speed & spin control
            BOT(b).AngMomZ = BOT(b).AngMomZ * 0.95
        If BOT(b).VelX AND BOT(b).VelY <> 0 Then
            speedfactorx = ABS(maxvel / BOT(b).VelX)
            speedfactory = ABS(maxvel / BOT(b).VelY)
            If speedfactorx <1 Then
                BOT(b).VelX = BOT(b).VelX * speedfactorx
                BOT(b).VelY = BOT(b).VelY * speedfactorx
            End If
            If speedfactory <1 Then
                BOT(b).VelX = BOT(b).VelX * speedfactory
                BOT(b).VelY = BOT(b).VelY * speedfactory
            End If
        End If
    Next
End Sub

'*****************************
' Ball 2 Ball Collision Sound
'*****************************

Sub OnBallBallCollision(ball1, ball2, velocity)
    PlaySound("fx_collide"), 0, Csng(velocity) ^2 / 2000, Pan(ball1), 0, Pitch(ball1), 0, 0, AudioFade(ball1)
End Sub

' *********************************************************************
'                        User Defined Script Events
' *********************************************************************

' Initialise the Table for a new Game
'
Sub ResetForNewGame()
    Dim i

    bGameInPLay = True

    'resets the score display, and turn off attract mode
    StopAttractMode
    GiOn

    TotalGamesPlayed = TotalGamesPlayed + 1
    CurrentPlayer = 1
    PlayersPlayingGame = 1
    bOnTheFirstBall = True
    For i = 1 To MaxPlayers
        Score(i) = 0
        BonusPoints(i) = 0
        BonusHeldPoints(i) = 0
        BonusMultiplier(i) = 1
        PlayfieldMultiplier(i) = 1
        BallsRemaining(i) = BallsPerGame
        ExtraBallsAwards(i) = 0
    Next

    ' initialise any other flags
    Tilt = 0

    ' initialise Game variables
    Game_Init()

    ' you may wish to start some music, play a sound, do whatever at this point

    vpmtimer.addtimer 1500, "FirstBall '"
End Sub

' This is used to delay the start of a game to allow any attract sequence to
' complete.  When it expires it creates a ball for the player to start playing with

Sub FirstBall
    ' reset the table for a new ball
    ResetForNewPlayerBall()
    ' create a new ball in the shooters lane
    CreateNewBall()
End Sub

' (Re-)Initialise the Table for a new ball (either a new ball after the player has
' lost one or we have moved onto the next player (if multiple are playing))

Sub ResetForNewPlayerBall()
    ' make sure the correct display is upto date
    AddScore 0

    ' set the current players bonus multiplier back down to 1X
    SetBonusMultiplier 1

    ' reduce the playfield multiplier
    SetPlayfieldMultiplier 1

    ' reset any drop targets, lights, game Mode etc..

    BonusPoints(CurrentPlayer) = 0
    bBonusHeld = False
    bExtraBallWonThisBall = False

    'Reset any table specific
    ResetNewBallVariables
    ResetNewBallLights()

    'This is a new ball, so activate the ballsaver
    bBallSaverReady = True

    'and the skillshot
    bSkillShotReady = True

'Change the music ?
End Sub

' Create a new ball on the Playfield

Sub CreateNewBall()
    ' create a ball in the plunger lane kicker.
    BallRelease.CreateSizedBallWithMass BallSize / 2, BallMass

    ' There is a (or another) ball on the playfield
    BallsOnPlayfield = BallsOnPlayfield + 1

    ' kick it out..
    PlaySoundAt SoundFXDOF("fx_Ballrel", 123, DOFPulse, DOFContactors), BallRelease
    BallRelease.Kick 90, 4

' if there is 2 or more balls then set the multibal flag (remember to check for locked balls and other balls used for animations)
' set the bAutoPlunger flag to kick the ball in play automatically
    If BallsOnPlayfield > 1 Then
        DOF 143, DOFPulse
        bMultiBallMode = True
        bAutoPlunger = True
        'ChangeGi 5
    End If
End Sub

' Add extra balls to the table with autoplunger
' Use it as AddMultiball 4 to add 4 extra balls to the table

Sub AddMultiball(nballs)
    mBalls2Eject = mBalls2Eject + nballs
    CreateMultiballTimer.Enabled = True
    'and eject the first ball
    CreateMultiballTimer_Timer
End Sub

' Eject the ball after the delay, AddMultiballDelay
Sub CreateMultiballTimer_Timer()
    ' wait if there is a ball in the plunger lane
    If bBallInPlungerLane Then
        Exit Sub
    Else
        If BallsOnPlayfield < MaxMultiballs Then
            CreateNewBall()
            mBalls2Eject = mBalls2Eject -1
            If mBalls2Eject = 0 Then 'if there are no more balls to eject then stop the timer
                CreateMultiballTimer.Enabled = False
            End If
        Else 'the max number of multiballs is reached, so stop the timer
            mBalls2Eject = 0
            CreateMultiballTimer.Enabled = False
        End If
    End If
End Sub

' The Player has lost his ball (there are no more balls on the playfield).
' Handle any bonus points awarded

Sub EndOfBall()
    Dim AwardPoints, TotalBonus, ii
    AwardPoints = 0
    TotalBonus = 0
    'SpecialDrain
    ' the first ball has been lost. From this point on no new players can join in
    bOnTheFirstBall = False

    ' only process any of this if the table is not tilted.  (the tilt recovery
    ' mechanism will handle any extra balls or end of game)

    If NOT Tilted Then

'add in any bonus points (multipled by the bonus multiplier)
'AwardPoints = BonusPoints(CurrentPlayer) * BonusMultiplier(CurrentPlayer)
'AddScore AwardPoints
'debug.print "Bonus Points = " & AwardPoints
'DMD "", CL("BONUS: " & BonusPoints(CurrentPlayer) & " X" & BonusMultiplier(CurrentPlayer) ), "", eNone, eBlink, eNone, 1000, True, ""

'Count the bonus. This table uses several bonus
'Lane Bonus
        SpecialDrain
        AwardPoints = LaneBonus * 1000
        TotalBonus = AwardPoints
        DMD CL(FormatScore(AwardPoints)), CL("LANE BONUS " & LaneBonus), "", eBlink, eNone, eNone, 800, False, "":Scoretally1

        'Number of Target hits
        AwardPoints = TargetBonus * 2000
        TotalBonus = TotalBonus + AwardPoints
        DMD CL(FormatScore(AwardPoints)), CL("TARGET BONUS " & TargetBonus), "", eBlink, eNone, eNone, 800, False, "":Scoretally2

        'Number of Ramps completed
        AwardPoints = RampBonus * 10000
        TotalBonus = TotalBonus + AwardPoints
        DMD CL(FormatScore(AwardPoints)), CL("RAMP BONUS " & RampBonus), "", eBlink, eNone, eNone, 800, False, "":Scoretally3

        'Number of Monsters Killed
        AwardPoints = MonstersKilled(CurrentPlayer) * 25000
        TotalBonus = TotalBonus + AwardPoints
        DMD CL(FormatScore(AwardPoints)), CL("GHOSTS CAUGHT " & MonstersKilled(CurrentPlayer)), "", eBlink, eNone, eNone, 800, False, "":Scoretally4

        ' calculate the totalbonus
        TotalBonus = TotalBonus * BonusMultiplier(CurrentPlayer) + BonusHeldPoints(CurrentPlayer)

        ' handle the bonus held
        ' reset the bonus held value since it has been already added to the bonus
        BonusHeldPoints(CurrentPlayer) = 0

        ' the player has won the bonus held award so do something with it :)
        If bBonusHeld Then
            If Balls = BallsPerGame Then ' this is the last ball, so if bonus held has been awarded then double the bonus
                TotalBonus = TotalBonus * 2
            End If
        Else ' this is not the last ball so save the bonus for the next ball
            BonusHeldPoints(CurrentPlayer) = TotalBonus
        End If
        bBonusHeld = False

        ' Add the bonus to the score
        DMD CL(FormatScore(TotalBonus)), CL("TOTAL BONUS " & " X" & BonusMultiplier(CurrentPlayer)), "", eBlinkFast, eNone, eNone, 1500, True, ""

        AddScore TotalBonus
        'SpecialDrain

        ' add a bit of a delay to allow for the bonus points to be shown & added up
        vpmtimer.addtimer 6000, "EndOfBall2 '"
        'vpmtimer.addtimer 2500, "Loosers '"
        Loosers
    Else 'if tilted then only add a short delay
        vpmtimer.addtimer 100, "EndOfBall2 '"
    End If
End Sub

' The Timer which delays the machine to allow any bonus points to be added up
' has expired.  Check to see if there are any extra balls for this player.
' if not, then check to see if this was the last ball (of the CurrentPlayer)
'
Sub EndOfBall2()
    ' if were tilted, reset the internal tilted flag (this will also
    ' set TiltWarnings back to zero) which is useful if we are changing player LOL
    Tilted = False
    Tilt = 0
    DisableTable False 'enable again bumpers and slingshots

    ' has the player won an extra-ball ? (might be multiple outstanding)
    If(ExtraBallsAwards(CurrentPlayer) <> 0)Then
        'debug.print "Extra Ball"

        ' yep got to give it to them
        ExtraBallsAwards(CurrentPlayer) = ExtraBallsAwards(CurrentPlayer)- 1

        ' if no more EB's then turn off any shoot again light
        If(ExtraBallsAwards(CurrentPlayer) = 0)Then
            LightShootAgain.State = 0
        End If

        ' You may wish to do a bit of a song AND dance at this point
        DMD CL("EXTRA BALL"), CL("SHOOT AGAIN"), "", eNone, eNone, eBlink, 1000, True, ""

        ' In this table an extra ball will have the skillshot and ball saver, so we reset the playfield for the new ball
        ResetForNewPlayerBall()

        ' Create a new ball in the shooters lane
        CreateNewBall()
    Else ' no extra balls

        BallsRemaining(CurrentPlayer) = BallsRemaining(CurrentPlayer)- 1

        ' was that the last ball ?
        If(BallsRemaining(CurrentPlayer) <= 0)Then
            'debug.print "No More Balls, High Score Entry"

            ' Submit the CurrentPlayers score to the High Score system
            CheckHighScore()
        ' you may wish to play some music at this point

        Else

            ' not the last ball (for that player)
            ' if multiple players are playing then move onto the next one
            EndOfBallComplete()
            'SpecialDrain
        End If
    End If
End Sub

' This function is called when the end of bonus display
' (or high score entry finished) AND it either end the game or
' move onto the next player (or the next ball of the same player)
'
Sub EndOfBallComplete()
    Dim NextPlayer

    'debug.print "EndOfBall - Complete"

    ' are there multiple players playing this game ?
    If(PlayersPlayingGame > 1)Then
        ' then move to the next player
        NextPlayer = CurrentPlayer + 1
        ' are we going from the last player back to the first
        ' (ie say from player 4 back to player 1)
        If(NextPlayer > PlayersPlayingGame)Then
            NextPlayer = 1
        End If
    Else
        NextPlayer = CurrentPlayer
    End If

    'debug.print "Next Player = " & NextPlayer

    ' is it the end of the game ? (all balls been lost for all players)
    If((BallsRemaining(CurrentPlayer) <= 0)AND(BallsRemaining(NextPlayer) <= 0))Then
        ' you may wish to do some sort of Point Match free game award here
        ' generally only done when not in free play mode

        ' set the machine into game over mode
        EndOfGame()

    ' you may wish to put a Game Over message on the desktop/backglass

    Else
        ' set the next player
        CurrentPlayer = NextPlayer

        ' make sure the correct display is up to date
        AddScore 0

        ' reset the playfield for the new player (or new ball)
        ResetForNewPlayerBall()

        ' AND create a new ball
        CreateNewBall()

        ' play a sound if more than 1 player
        If PlayersPlayingGame > 1 Then
            PlaySound "vo_player" &CurrentPlayer
            DMD "_", CL("PLAYER " &CurrentPlayer), "_", eNone, eNone, eNone, 800, True, ""
            'SpecialDrain
        End If
    End If
End Sub

' This function is called at the End of the Game, it should reset all
' Drop targets, AND eject any 'held' balls, start any attract sequences etc..

Sub EndOfGame()
    'debug.print "End Of Game"
    bGameInPLay = False
    table1.ColorGradeImage = "LUT0"
    SpecialEndOfGame
    ' just ended your game then play the end of game tune
    If NOT bJustStarted Then
        'ChangeSong
    End If

    bJustStarted = False
    ' ensure that the flippers are down
    SolLFlipper 0
    SolRFlipper 0

    ' terminate all Mode - eject locked balls
    ' most of the Mode/timers terminate at the end of the ball

    ' set any lights for the attract mode
    GiOff
    StartAttractMode
' you may wish to light any Game Over Light you may have
End Sub

Function Balls
    Dim tmp
    tmp = BallsPerGame - BallsRemaining(CurrentPlayer) + 1
    If tmp > BallsPerGame Then
        Balls = BallsPerGame
    Else
        Balls = tmp
    End If
End Function



'***********************
' END PHOTO ANIMATION
'***********************

Dim PhotoEX
PhotoEX=0

Sub PhotoSFX_Timer
    If PhotoSFX.enabled=true then PhotoEX=PhotoEX+1: End If
    If PhotoEX > 40 Then
          PhotoAnimationTimer.Enabled = True
          PhotoLight.Enabled = True
          PhotoSFX.enabled=false
          PhotoEX=0
    End If
End Sub

' *********************************************************************
'                      Drain / Plunger Functions
' *********************************************************************

' lost a ball ;-( check to see how many balls are on the playfield.
' if only one then decrement the remaining count AND test for End of game
' if more than 1 ball (multi-ball) then kill of the ball but don't create
' a new one
'
Sub Drain_Hit()
    ' Destroy the ball
    Drain.DestroyBall
    ' Exit Sub ' only for debugging - this way you can add balls from the debug window

    BallsOnPlayfield = BallsOnPlayfield - 1

    ' pretend to knock the ball into the ball storage mech
    PlaySoundAt "fx_drain", Drain
    'if Tilted the end Ball Mode
    If Tilted Then
        StopEndOfBallMode
    End If

    ' if there is a game in progress AND it is not Tilted
    If(bGameInPLay = True)AND(Tilted = False)Then

        ' is the ball saver active,
        If(bBallSaverActive = True)Then

            ' yep, create a new ball in the shooters lane
            ' we use the Addmultiball in case the multiballs are being ejected
            AddMultiball 1
            ' we kick the ball with the autoplunger
            bAutoPlunger = True
            ' you may wish to put something on a display or play a sound at this point
            DMD "_", CL("BALL SAVED"), "_", eNone, eBlinkfast, eNone, 800, True, ""
        Else
            ' cancel any multiball if on last ball (ie. lost all other balls)
            If(BallsOnPlayfield = 1)Then
                ' AND in a multi-ball??
                If(bMultiBallMode = True)then
                    ' not in multiball mode any more
                    bMultiBallMode = False
                    ' you may wish to change any music over at this point and
                    ' turn off any multiball specific lights
                    ResetJackpotLights
                    Select Case Battle(CurrentPlayer, 0)
                        Case 13:WinBattle
                    End Select
                    'ChangeGi white
                    'ChangeSong
                End If
            End If

            ' was that the last ball on the playfield
            If(BallsOnPlayfield = 0)Then
                ' End Mode and timers
                'ChangeSong
                'ChangeGi white
                ' Show the end of ball animation
                ' and continue with the end of ball
                ' DMD something?
                StopEndOfBallMode
                vpmtimer.addtimer 200, "EndOfBall '" 'the delay is depending of the animation of the end of ball, since there is no animation then move to the end of ball
            End If
        End If
    End If
End Sub

' The Ball has rolled out of the Plunger Lane and it is pressing down the trigger in the shooters lane
' Check to see if a ball saver mechanism is needed and if so fire it up.

Sub swPlungerRest_Hit()
    'debug.print "ball in plunger lane"
    ' some sound according to the ball position
    PlaySoundAt "fx_sensor", swPlungerRest
    bBallInPlungerLane = True
    ' turn on Launch light is there is one
    'LaunchLight.State = 2

    'be sure to update the Scoreboard after the animations, if any

    ' kick the ball in play if the bAutoPlunger flag is on
    If bAutoPlunger Then
        'debug.print "autofire the ball"
        PlungerIM.AutoFire
        DOF 121, DOFPulse
        PlaySoundAt "", swPlungerRest
        bAutoPlunger = False
    End If
    ' if there is a need for a ball saver, then start off a timer
    ' only start if it is ready, and it is currently not running, else it will reset the time period
    If(bBallSaverReady = True)AND(BallSaverTime <> 0)And(bBallSaverActive = False)Then
        EnableBallSaver BallSaverTime
    Else
        ' show the message to shoot the ball in case the player has fallen sleep
        swPlungerRest.TimerEnabled = 1
    End If
    'Start the Selection of the skillshot if ready
    If bSkillShotReady Then
        UpdateSkillshot()
    End If
    ' remember last trigger hit by the ball.
    LastSwitchHit = "swPlungerRest"
End Sub

' The ball is released from the plunger turn off some flags and check for skillshot

Sub swPlungerRest_UnHit()
    bBallInPlungerLane = False
    swPlungerRest.TimerEnabled = 0 'stop the launch ball timer if active
    If bSkillShotReady Then
        ResetSkillShotTimer.Enabled = 1
    End If
    If bMultiballMode Then
        If BallsOnPlayfield = 2 Then
            'ChangeSong
        End If
    Else
        'ChangeSong
    End If
' turn off LaunchLight
' LaunchLight.State = 0
End Sub

' swPlungerRest timer to show the "launch ball" if the player has not shot the ball during 6 seconds

Sub swPlungerRest_Timer
    DMD "_", CL("SHOOT THE BALL"), "_", eNone, eNone, eNone, 800, True, ""
    swPlungerRest.TimerEnabled = 0
End Sub

Sub EnableBallSaver(seconds)
    'debug.print "Ballsaver started"
    ' set our game flag
    bBallSaverActive = True
    bBallSaverReady = False
    ' start the timer
    BallSaverTimerExpired.Interval = 1000 * seconds
    BallSaverTimerExpired.Enabled = True
    BallSaverSpeedUpTimer.Interval = 1000 * seconds -(1000 * seconds) / 3
    BallSaverSpeedUpTimer.Enabled = True
    ' if you have a ball saver light you might want to turn it on at this point (or make it flash)
    LightShootAgain.BlinkInterval = 160
    LightShootAgain.State = 2
End Sub

' The ball saver timer has expired.  Turn it off AND reset the game flag
'
Sub BallSaverTimerExpired_Timer()
    'debug.print "Ballsaver ended"
    BallSaverTimerExpired.Enabled = False
    ' clear the flag
    bBallSaverActive = False
    ' if you have a ball saver light then turn it off at this point
    LightShootAgain.State = 0
End Sub

Sub BallSaverSpeedUpTimer_Timer()
    'debug.print "Ballsaver Speed Up Light"
    BallSaverSpeedUpTimer.Enabled = False
    ' Speed up the blinking
    LightShootAgain.BlinkInterval = 80
    LightShootAgain.State = 2
End Sub

' *********************************************************************
'                      Supporting Score Functions
' *********************************************************************

' Add points to the score AND update the score board
' In this table we use SecondRound variable to double the score points in the second round after killing Malthael
Sub AddScore(points)
    If(Tilted = False)Then
        ' add the points to the current players score variable
        Score(CurrentPlayer) = Score(CurrentPlayer) + points * PlayfieldMultiplier(CurrentPlayer)
    End if
' you may wish to check to see if the player has gotten a replay
End Sub

' Add bonus to the bonuspoints AND update the score board
Sub AddBonus(points) 'not used in this table, since there are many different bonus items.
    If(Tilted = False)Then
        ' add the bonus to the current players bonus variable
        BonusPoints(CurrentPlayer) = BonusPoints(CurrentPlayer) + points
    End if
End Sub

' Add some points to the current Jackpot.
'
Sub AddJackpot(points)
    ' Jackpots only generally increment in multiball mode AND not tilted
    ' but this doesn't have to be the case
    If(Tilted = False)Then

        ' If(bMultiBallMode = True) Then
        Jackpot(CurrentPlayer) = Jackpot(CurrentPlayer) + points
        DMD "_", CL("INCREASED JACKPOT"), "_", eNone, eNone, eNone, 800, True, ""
    ' you may wish to limit the jackpot to a upper limit, ie..
    '	If (Jackpot >= 6000) Then
    '		Jackpot = 6000
    ' 	End if
    'End if
    End if
End Sub

Sub AddSuperJackpot(points) 'not used in this table
    If(Tilted = False)Then
    End if
End Sub

Sub AddBonusMultiplier(n)
    Dim NewBonusLevel
    ' if not at the maximum bonus level
    if(BonusMultiplier(CurrentPlayer) + n <= MaxMultiplier)then
        ' then add and set the lights
        NewBonusLevel = BonusMultiplier(CurrentPlayer) + n
        SetBonusMultiplier(NewBonusLevel)
        DMD "_", CL("BONUS X " &NewBonusLevel), "_", eNone, eNone, eNone, 2000, True, "fx_bonus"
    Else
        AddScore 50000
        DMD "_", CL("50000"), "_", eNone, eNone, eNone, 800, True, ""
    End if
End Sub

' Set the Bonus Multiplier to the specified level AND set any lights accordingly

Sub SetBonusMultiplier(Level)
    ' Set the multiplier to the specified level
    BonusMultiplier(CurrentPlayer) = Level
    UPdateBonusXLights(Level)
End Sub

Sub UpdateBonusXLights(Level)
    ' Update the lights
    Select Case Level
        Case 1:light56.State = 0:light57.State = 0:light58.State = 0:light59.State = 0
        Case 2:light56.State = 1:light57.State = 0:light58.State = 0:light59.State = 0
        Case 3:light56.State = 0:light57.State = 1:light58.State = 0:light59.State = 0
        Case 4:light56.State = 0:light57.State = 0:light58.State = 1:light59.State = 0
        Case 5:light56.State = 0:light57.State = 0:light58.State = 0:light59.State = 1
    End Select
End Sub

Sub AddPlayfieldMultiplier(n)
    Dim NewPFLevel
    ' if not at the maximum level x
    if(PlayfieldMultiplier(CurrentPlayer) + n <= MaxMultiplier)then
        ' then add and set the lights
        NewPFLevel = PlayfieldMultiplier(CurrentPlayer) + n
        SetPlayfieldMultiplier(NewPFLevel)
        DMD "_", CL("PLAYFIELD X " &NewPFLevel), "_", eNone, eNone, eNone, 2000, True, "fx_bonus"
        HSFlash
    Else 'if the 5x is already lit
        AddScore 50000
        DMD "_", CL("50000"), "_", eNone, eNone, eNone, 2000, True, ""
    End if
'Start the timer to reduce the playfield x every 30 seconds
' pfxtimer.Enabled = 0
' pfxtimer.Enabled = 1
End Sub

' Set the Playfield Multiplier to the specified level AND set any lights accordingly

Sub SetPlayfieldMultiplier(Level)
    ' Set the multiplier to the specified level
    PlayfieldMultiplier(CurrentPlayer) = Level
    UpdatePFXLights(Level)
End Sub

Sub UpdatePFXLights(Level)
' in this table the multiplier is always shown in the score display sub

' Update the lights
Select Case Level
    Case 1:HSLight001.State = 1:HSLight002.State = 0:HSLight003.State = 0:HSLight004.State = 0:HSLight005.State = 0
    Case 2:HSLight001.State = 0:HSLight002.State = 1:HSLight003.State = 0:HSLight004.State = 0:HSLight005.State = 0
    Case 3:HSLight001.State = 0:HSLight002.State = 0:HSLight003.State = 1:HSLight004.State = 0:HSLight005.State = 0
    Case 4:HSLight001.State = 0:HSLight002.State = 0:HSLight003.State = 0:HSLight004.State = 1:HSLight005.State = 0
    Case 5:HSLight001.State = 0:HSLight002.State = 0:HSLight003.State = 0:HSLight004.State = 0:HSLight005.State = 1
    'Case 6:HSLight001.State = 0:HSLight002.State = 0:HSLight003.State = 0:HSLight004.State = 0:HSLight005.State = 1
End Select
' show the multiplier in the DMD
End Sub

Sub AwardExtraBall()
    If NOT bExtraBallWonThisBall Then
        DMD "_", CL(("EXTRA BALL WON")), "_", eNone, eBlink, eNone, 1000, True, SoundFXDOF("fx_Knocker", 122, DOFPulse, DOFKnocker)
        DOF 121, DOFPulse
        ExtraBallsAwards(CurrentPlayer) = ExtraBallsAwards(CurrentPlayer) + 1
        bExtraBallWonThisBall = True
        LightShootAgain.State = 1 'light the shoot again lamp
        GiEffect 2
        LightEffect 2
    END If
End Sub

Sub AwardSpecial()
    DMD "_", CL(("EXTRA GAME WON")), "_", eNone, eBlink, eNone, 1000, True, SoundFXDOF("fx_Knocker", 122, DOFPulse, DOFKnocker)
    DOF 121, DOFPulse
    Credits = Credits + 1
    If bFreePlay = False Then DOF 125, DOFOn
    LightEffect 2
    FlashEffect 2
End Sub

Sub AwardJackpot() 'award a normal jackpot, double or triple jackpot
    'StopSound quote
    Dim tmp
    DMD CL(FormatScore(Jackpot(CurrentPlayer))), CL("JACKPOT"), "d_border", eBlinkFast, eBlinkFast, eNone, 1000, True, ""
    DOF 126, DOFPulse
    tmp = INT(RND * 2)
    Select Case tmp
        Case 0:PlaySound ""
        Case 1:PlaySound ""
        Case 2:PlaySound ""
    End Select
    AddScore Jackpot(CurrentPlayer)
    LightEffect 2
    FlashEffect 2
    'sjekk for superjackpot
    EnableSuperJackpot
End Sub

Sub AwardSuperJackpot() 'this is actually 4 times a jackpot
    SuperJackpot = Jackpot(CurrentPlayer) * 4
    DMD CL(FormatScore(SuperJackpot)), CL("SUPER JACKPOT"), "d_border", eBlinkFast, eBlinkFast, eNone, 1000, True, ""
    DOF 126, DOFPulse
    AddScore SuperJackpot
    LightEffect 2
    FlashEffect 2
    'enabled jackpots again
    StartJackpots
End Sub

Sub AwardSkillshot()
    ResetSkillShotTimer_Timer
    'show dmd animation
    DMD CL(FormatScore(SkillshotValue(CurrentPlayer))), CL(("SKILLSHOT")), "d_border", eBlinkFast, eBlink, eNone, 1000, True, ""
    DOF 127, DOFPulse
    PlaySound "fx_fanfare2"
    Addscore SkillShotValue(CurrentPlayer)
    ' increment the skillshot value with 250.000
    SkillShotValue(CurrentPlayer) = SkillShotValue(CurrentPlayer) + 250000
    'do some light show
    GiEffect 2
    LightEffect 2
End Sub

'*****************************
'    Load / Save / Highscore
'*****************************

Sub Loadhs
    Dim x
    x = LoadValue(TableName, "HighScore1")
    If(x <> "")Then HighScore(0) = CDbl(x)Else HighScore(0) = 100000 End If
    x = LoadValue(TableName, "HighScore1Name")
    If(x <> "")Then HighScoreName(0) = x Else HighScoreName(0) = "AAA" End If
    x = LoadValue(TableName, "HighScore2")
    If(x <> "")then HighScore(1) = CDbl(x)Else HighScore(1) = 100000 End If
    x = LoadValue(TableName, "HighScore2Name")
    If(x <> "")then HighScoreName(1) = x Else HighScoreName(1) = "BBB" End If
    x = LoadValue(TableName, "HighScore3")
    If(x <> "")then HighScore(2) = CDbl(x)Else HighScore(2) = 100000 End If
    x = LoadValue(TableName, "HighScore3Name")
    If(x <> "")then HighScoreName(2) = x Else HighScoreName(2) = "CCC" End If
    x = LoadValue(TableName, "HighScore4")
    If(x <> "")then HighScore(3) = CDbl(x)Else HighScore(3) = 100000 End If
    x = LoadValue(TableName, "HighScore4Name")
    If(x <> "")then HighScoreName(3) = x Else HighScoreName(3) = "DDD" End If
    x = LoadValue(TableName, "Credits")
    If(x <> "")then Credits = CInt(x)Else Credits = 0:If bFreePlay = False Then DOF 125, DOFOff:End If
    x = LoadValue(TableName, "TotalGamesPlayed")
    If(x <> "")then TotalGamesPlayed = CInt(x)Else TotalGamesPlayed = 0 End If
End Sub

Sub Savehs
    SaveValue TableName, "HighScore1", HighScore(0)
    SaveValue TableName, "HighScore1Name", HighScoreName(0)
    SaveValue TableName, "HighScore2", HighScore(1)
    SaveValue TableName, "HighScore2Name", HighScoreName(1)
    SaveValue TableName, "HighScore3", HighScore(2)
    SaveValue TableName, "HighScore3Name", HighScoreName(2)
    SaveValue TableName, "HighScore4", HighScore(3)
    SaveValue TableName, "HighScore4Name", HighScoreName(3)
    SaveValue TableName, "Credits", Credits
    SaveValue TableName, "TotalGamesPlayed", TotalGamesPlayed
End Sub

Sub Reseths
    HighScoreName(0) = "AAA"
    HighScoreName(1) = "BBB"
    HighScoreName(2) = "CCC"
    HighScoreName(3) = "DDD"
    HighScore(0) = 100000
    HighScore(1) = 100000
    HighScore(2) = 100000
    HighScore(3) = 100000
    Savehs
End Sub

' ***********************************************************
'  High Score Initals Entry Functions - based on Black's code
' ***********************************************************

Dim hsbModeActive
Dim hsEnteredName
Dim hsEnteredDigits(3)
Dim hsCurrentDigit
Dim hsValidLetters
Dim hsCurrentLetter
Dim hsLetterFlash

Sub CheckHighscore()
    'puphighscore
    Dim tmp
    tmp = Score(CurrentPlayer)

    If tmp > HighScore(0)Then 'add 1 credit for beating the highscore
        Credits = Credits + 1
        DOF 125, DOFOn
    End If

    If tmp > HighScore(3)Then
        PlaySound SoundFXDOF("fx_Knocker", 122, DOFPulse, DOFKnocker)
        DOF 121, DOFPulse
        HighScore(3) = tmp
        'enter player's name
        HighScoreEntryInit()
    Else
        EndOfBallComplete()
    End If
End Sub

Sub HighScoreEntryInit()
    puphighscore
    hsbModeActive = True
    'PlaySound "vo_greatscore" &RndNbr(6)
    hsLetterFlash = 0

    hsEnteredDigits(0) = " "
    hsEnteredDigits(1) = " "
    hsEnteredDigits(2) = " "
    hsCurrentDigit = 0

    hsValidLetters = " ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789<" ' < is back arrow
    hsCurrentLetter = 1
    DMDFlush()
    HighScoreDisplayNameNow()

    HighScoreFlashTimer.Interval = 250
    HighScoreFlashTimer.Enabled = True
End Sub

Sub EnterHighScoreKey(keycode)
    If keycode = LeftFlipperKey Then
        playsound "fx_Previous"
        hsCurrentLetter = hsCurrentLetter - 1
        if(hsCurrentLetter = 0)then
            hsCurrentLetter = len(hsValidLetters)
        end if
        HighScoreDisplayNameNow()
    End If

    If keycode = RightFlipperKey Then
        playsound "fx_Next"
        hsCurrentLetter = hsCurrentLetter + 1
        if(hsCurrentLetter > len(hsValidLetters))then
            hsCurrentLetter = 1
        end if
        HighScoreDisplayNameNow()
    End If

    If keycode = PlungerKey OR keycode = StartGameKey Then
        if(mid(hsValidLetters, hsCurrentLetter, 1) <> "<")then
            playsound "fx_Enter"
            hsEnteredDigits(hsCurrentDigit) = mid(hsValidLetters, hsCurrentLetter, 1)
            hsCurrentDigit = hsCurrentDigit + 1
            if(hsCurrentDigit = 3)then
                HighScoreCommitName()
            else
                HighScoreDisplayNameNow()
            end if
        else
            playsound "fx_Esc"
            hsEnteredDigits(hsCurrentDigit) = " "
            if(hsCurrentDigit > 0)then
                hsCurrentDigit = hsCurrentDigit - 1
            end if
            HighScoreDisplayNameNow()
        end if
    end if
End Sub

Sub HighScoreDisplayNameNow()
    HighScoreFlashTimer.Enabled = False
    hsLetterFlash = 0
    HighScoreDisplayName()
    HighScoreFlashTimer.Enabled = True
End Sub

Sub HighScoreDisplayName()
    Dim i
    Dim TempTopStr
    Dim TempBotStr

    TempTopStr = "YOUR NAME:"
    dLine(0) = ExpandLine(TempTopStr)
    DMDUpdate 0

    TempBotStr = "    > "
    if(hsCurrentDigit > 0)then TempBotStr = TempBotStr & hsEnteredDigits(0)
    if(hsCurrentDigit > 1)then TempBotStr = TempBotStr & hsEnteredDigits(1)
    if(hsCurrentDigit > 2)then TempBotStr = TempBotStr & hsEnteredDigits(2)

    if(hsCurrentDigit <> 3)then
        if(hsLetterFlash <> 0)then
            TempBotStr = TempBotStr & "_"
        else
            TempBotStr = TempBotStr & mid(hsValidLetters, hsCurrentLetter, 1)
        end if
    end if

    if(hsCurrentDigit < 1)then TempBotStr = TempBotStr & hsEnteredDigits(1)
    if(hsCurrentDigit < 2)then TempBotStr = TempBotStr & hsEnteredDigits(2)

    TempBotStr = TempBotStr & " <    "
    dLine(1) = ExpandLine(TempBotStr)
    DMDUpdate 1
End Sub

Sub HighScoreFlashTimer_Timer()
    HighScoreFlashTimer.Enabled = False
    hsLetterFlash = hsLetterFlash + 1
    if(hsLetterFlash = 2)then hsLetterFlash = 0
    HighScoreDisplayName()
    HighScoreFlashTimer.Enabled = True
End Sub

Sub HighScoreCommitName()
    HighScoreFlashTimer.Enabled = False
    hsbModeActive = False

    hsEnteredName = hsEnteredDigits(0) & hsEnteredDigits(1) & hsEnteredDigits(2)
    if(hsEnteredName = "   ")then
        hsEnteredName = "YOU"
    end if

    HighScoreName(3) = hsEnteredName
    SortHighscore
    EndOfBallComplete()
End Sub

Sub SortHighscore
    Dim tmp, tmp2, i, j
    For i = 0 to 3
        For j = 0 to 2
            If HighScore(j) < HighScore(j + 1)Then
                tmp = HighScore(j + 1)
                tmp2 = HighScoreName(j + 1)
                HighScore(j + 1) = HighScore(j)
                HighScoreName(j + 1) = HighScoreName(j)
                HighScore(j) = tmp
                HighScoreName(j) = tmp2
            End If
        Next
    Next
End Sub

' *************************************************************************
'   JP's Reduced Display Driver Functions (based on script by Black)
' only 5 effects: none, scroll left, scroll right, blink and blinkfast
' 3 Lines, treats all 3 lines as text.
' 1st and 2nd lines are 20 characters long
' 3rd line is just 1 character
' Example format:
' DMD "text1","text2","backpicture", eNone, eNone, eNone, 250, True, "sound"
' Short names:
' dq = display queue
' de = display effect
' *************************************************************************

Const eNone = 0        ' Instantly displayed
Const eScrollLeft = 1  ' scroll on from the right
Const eScrollRight = 2 ' scroll on from the left
Const eBlink = 3       ' Blink (blinks for 'TimeOn')
Const eBlinkFast = 4   ' Blink (blinks for 'TimeOn') at user specified intervals (fast speed)

Const dqSize = 64

Dim dqHead
Dim dqTail
Dim deSpeed
Dim deBlinkSlowRate
Dim deBlinkFastRate

Dim dCharsPerLine(2)
Dim dLine(2)
Dim deCount(2)
Dim deCountEnd(2)
Dim deBlinkCycle(2)

Dim dqText(2, 64)
Dim dqEffect(2, 64)
Dim dqTimeOn(64)
Dim dqbFlush(64)
Dim dqSound(64)

Dim FlexDMD
Dim DMDScene

Sub DMD_Init() 'default/startup values
    If UseFlexDMD Then
        Set FlexDMD = CreateObject("FlexDMD.FlexDMD")
        If Not FlexDMD is Nothing Then
            If FlexDMDHighQuality Then
                FlexDMD.TableFile = Table1.Filename & ".vpx"
                FlexDMD.RenderMode = 2
                FlexDMD.Width = 256
                FlexDMD.Height = 64
                FlexDMD.Clear = True
                FlexDMD.GameName = cGameName
                FlexDMD.Run = True
                Set DMDScene = FlexDMD.NewGroup("Scene")
                DMDScene.AddActor FlexDMD.NewImage("Back", "VPX.d_border")
                DMDScene.GetImage("Back").SetSize FlexDMD.Width, FlexDMD.Height
                For i = 0 to 40
                    DMDScene.AddActor FlexDMD.NewImage("Dig" & i, "VPX.d_empty&dmd=2")
                    Digits(i).Visible = False
                Next
                digitgrid.Visible = False
                For i = 0 to 19 ' Top
                    DMDScene.GetImage("Dig" & i).SetBounds 8 + i * 12, 6, 12, 22
                Next
                For i = 20 to 39 ' Bottom
                    DMDScene.GetImage("Dig" & i).SetBounds 8 + (i - 20) * 12, 34, 12, 22
                Next
                FlexDMD.LockRenderThread
                FlexDMD.Stage.AddActor DMDScene
                FlexDMD.UnlockRenderThread
            Else
                FlexDMD.TableFile = Table1.Filename & ".vpx"
                FlexDMD.RenderMode = 2
                FlexDMD.Width = 128
                FlexDMD.Height = 32
                FlexDMD.Clear = True
                FlexDMD.GameName = cGameName
                FlexDMD.Run = True
                Set DMDScene = FlexDMD.NewGroup("Scene")
                DMDScene.AddActor FlexDMD.NewImage("Back", "VPX.d_border")
                DMDScene.GetImage("Back").SetSize FlexDMD.Width, FlexDMD.Height
                For i = 0 to 40
                    DMDScene.AddActor FlexDMD.NewImage("Dig" & i, "VPX.d_empty&dmd=2")
                    Digits(i).Visible = False
                Next
                digitgrid.Visible = False
                For i = 0 to 19 ' Top
                    DMDScene.GetImage("Dig" & i).SetBounds 4 + i * 6, 3, 6, 11
                Next
                For i = 20 to 39 ' Bottom
                    DMDScene.GetImage("Dig" & i).SetBounds 4 + (i - 20) * 6, 17, 6, 11
                Next
                FlexDMD.LockRenderThread
                FlexDMD.Stage.AddActor DMDScene
                FlexDMD.UnlockRenderThread
            End If
        End If
    Else
        digitgrid.Visible = True
        For i = 0 to 40
            Digits(i).Visible = True
        Next
    End If

    Dim i, j
    DMDFlush()
    deSpeed = 20
    deBlinkSlowRate = 10
    deBlinkFastRate = 5
    dCharsPerLine(0) = 20 'characters lower line
    dCharsPerLine(1) = 20 'characters top line
    dCharsPerLine(2) = 1  'characters back line
    For i = 0 to 2
        dLine(i) = Space(dCharsPerLine(i))
        deCount(i) = 0
        deCountEnd(i) = 0
        deBlinkCycle(i) = 0
        dqTimeOn(i) = 0
        dqbFlush(i) = True
        dqSound(i) = ""
    Next
    dLine(2) = " "
    For i = 0 to 2
        For j = 0 to 64
            dqText(i, j) = ""
            dqEffect(i, j) = eNone
        Next
    Next
    DMD dLine(0), dLine(1), dLine(2), eNone, eNone, eNone, 25, True, ""
End Sub

Sub DMDFlush()
    Dim i
    DMDTimer.Enabled = False
    DMDEffectTimer.Enabled = False
    dqHead = 0
    dqTail = 0
    For i = 0 to 2
        deCount(i) = 0
        deCountEnd(i) = 0
        deBlinkCycle(i) = 0
    Next
End Sub

Sub DMDScore()
    Dim tmp, tmp1, tmp2
    if(dqHead = dqTail)Then
        tmp = RL(FormatScore(Score(Currentplayer)))
        'tmp = CL(FormatScore(Score(Currentplayer) ) )
        'tmp1 = CL("PLAYER " & CurrentPlayer & " BALL " & Balls)
        'tmp1 = FormatScore(Bonuspoints(Currentplayer) ) & " X" &BonusMultiplier(Currentplayer)

        Select Case Battle(CurrentPlayer, 0)
            Case 0:tmp1 = CL("PLAYER " & CurrentPlayer & " BALL " & Balls & " X" & PlayfieldMultiplier(CurrentPlayer))
            Case 1:tmp1 = CL("SPINNERS LEFT " & 100-SpinCount)
            Case 2:tmp1 = CL("BUMPER HITS LEFT " & 60-SuperBumperHIts)
            Case 3:tmp1 = CL("RAMP HITS LEFT " & 6-ramphits3)
            Case 4:tmp1 = CL("ORBIT HITS LEFT " & 6-orbithits)
            Case 5:tmp1 = CL("HIT THE LIGHTS")
            Case 6:tmp1 = CL("HIT THE LIGHTS")
            Case 7:tmp1 = CL("HIT THE TARGETS " & 20-TargetHits7)
            Case 8:tmp1 = CL("HIT THE TARGETS " & 6-TargetHits8)
            Case 9:tmp1 = CL("HIT THE GHOST " & 20-LightHits9)
            Case 10:tmp1 = CL("HIT THE LOOPS " & 6-loopCount)
            Case 11:tmp1 = CL("HIT THE LIT LIGHT " & 8-LightHits11)
            Case 12:tmp1 = CL("HIT RAMPS ORBITS " & 10-RampHits12)
            Case 13:tmp1 = CL("WIZARDJUICE")
        End Select
        tmp2 = ""
    End If
    DMD tmp, tmp1, tmp2, eNone, eNone, eNone, 25, True, ""
End Sub

Sub DMDScoreNow
    DMDFlush
    DMDScore
End Sub

Sub DMD(Text0, Text1, Text2, Effect0, Effect1, Effect2, TimeOn, bFlush, Sound)
    if(dqTail < dqSize)Then
        if(Text0 = "_")Then
            dqEffect(0, dqTail) = eNone
            dqText(0, dqTail) = "_"
        Else
            dqEffect(0, dqTail) = Effect0
            dqText(0, dqTail) = ExpandLine(Text0)
        End If

        if(Text1 = "_")Then
            dqEffect(1, dqTail) = eNone
            dqText(1, dqTail) = "_"
        Else
            dqEffect(1, dqTail) = Effect1
            dqText(1, dqTail) = ExpandLine(Text1)
        End If

        if(Text2 = "_")Then
            dqEffect(2, dqTail) = eNone
            dqText(2, dqTail) = "_"
        Else
            dqEffect(2, dqTail) = Effect2
            dqText(2, dqTail) = Text2 'it is always 1 letter in this table
        End If

        dqTimeOn(dqTail) = TimeOn
        dqbFlush(dqTail) = bFlush
        dqSound(dqTail) = Sound
        dqTail = dqTail + 1
        if(dqTail = 1)Then
            DMDHead()
        End If
    End If
End Sub

Sub DMDHead()
    Dim i
    deCount(0) = 0
    deCount(1) = 0
    deCount(2) = 0
    DMDEffectTimer.Interval = deSpeed

    For i = 0 to 2
        Select Case dqEffect(i, dqHead)
            Case eNone:deCountEnd(i) = 1
            Case eScrollLeft:deCountEnd(i) = Len(dqText(i, dqHead))
            Case eScrollRight:deCountEnd(i) = Len(dqText(i, dqHead))
            Case eBlink:deCountEnd(i) = int(dqTimeOn(dqHead) / deSpeed)
                deBlinkCycle(i) = 0
            Case eBlinkFast:deCountEnd(i) = int(dqTimeOn(dqHead) / deSpeed)
                deBlinkCycle(i) = 0
        End Select
    Next
    if(dqSound(dqHead) <> "")Then
        PlaySound(dqSound(dqHead))
    End If
    DMDEffectTimer.Enabled = True
End Sub

Sub DMDEffectTimer_Timer()
    DMDEffectTimer.Enabled = False
    DMDProcessEffectOn()
End Sub

Sub DMDTimer_Timer()
    Dim Head
    DMDTimer.Enabled = False
    Head = dqHead
    dqHead = dqHead + 1
    if(dqHead = dqTail)Then
        if(dqbFlush(Head) = True)Then
            DMDScoreNow()
        Else
            dqHead = 0
            DMDHead()
        End If
    Else
        DMDHead()
    End If
End Sub

Sub DMDProcessEffectOn()
    Dim i
    Dim BlinkEffect
    Dim Temp

    BlinkEffect = False

    For i = 0 to 2
        if(deCount(i) <> deCountEnd(i))Then
            deCount(i) = deCount(i) + 1

            select case(dqEffect(i, dqHead))
                case eNone:
                    Temp = dqText(i, dqHead)
                case eScrollLeft:
                    Temp = Right(dLine(i), dCharsPerLine(i)- 1)
                    Temp = Temp & Mid(dqText(i, dqHead), deCount(i), 1)
                case eScrollRight:
                    Temp = Mid(dqText(i, dqHead), (dCharsPerLine(i) + 1)- deCount(i), 1)
                    Temp = Temp & Left(dLine(i), dCharsPerLine(i)- 1)
                case eBlink:
                    BlinkEffect = True
                    if((deCount(i)MOD deBlinkSlowRate) = 0)Then
                        deBlinkCycle(i) = deBlinkCycle(i)xor 1
                    End If

                    if(deBlinkCycle(i) = 0)Then
                        Temp = dqText(i, dqHead)
                    Else
                        Temp = Space(dCharsPerLine(i))
                    End If
                case eBlinkFast:
                    BlinkEffect = True
                    if((deCount(i)MOD deBlinkFastRate) = 0)Then
                        deBlinkCycle(i) = deBlinkCycle(i)xor 1
                    End If

                    if(deBlinkCycle(i) = 0)Then
                        Temp = dqText(i, dqHead)
                    Else
                        Temp = Space(dCharsPerLine(i))
                    End If
            End Select

            if(dqText(i, dqHead) <> "_")Then
                dLine(i) = Temp
                DMDUpdate i
            End If
        End If
    Next

    if(deCount(0) = deCountEnd(0))and(deCount(1) = deCountEnd(1))and(deCount(2) = deCountEnd(2))Then

        if(dqTimeOn(dqHead) = 0)Then
            DMDFlush()
        Else
            if(BlinkEffect = True)Then
                DMDTimer.Interval = 10
            Else
                DMDTimer.Interval = dqTimeOn(dqHead)
            End If

            DMDTimer.Enabled = True
        End If
    Else
        DMDEffectTimer.Enabled = True
    End If
End Sub

Function ExpandLine(TempStr) 'id is the number of the dmd line
    If TempStr = "" Then
        TempStr = Space(20)
    Else
        if Len(TempStr) > Space(20)Then
            TempStr = Left(TempStr, Space(20))
        Else
            if(Len(TempStr) < 20)Then
                TempStr = TempStr & Space(20 - Len(TempStr))
            End If
        End If
    End If
    ExpandLine = TempStr
End Function

Function FormatScore(ByVal Num) 'it returns a string with commas (as in Black's original font)
    dim i
    dim NumString
    NumString = CStr(abs(Num))
    For i = Len(NumString)-3 to 1 step -3
        if IsNumeric(mid(NumString, i, 1))then
            NumString = left(NumString, i-1) & chr(asc(mid(NumString, i, 1)) + 128) & right(NumString, Len(NumString)- i)
        end if
    Next
    FormatScore = NumString
End function

Function FL(NumString1, NumString2) 'Fill line
    Dim Temp, TempStr
    If Len(NumString1) + Len(NumString2) < 20 Then
        Temp = 20 - Len(NumString1)- Len(NumString2)
        TempStr = NumString1 & Space(Temp) & NumString2
        FL = TempStr
    End If
End Function

Function CL(NumString) 'center line
    Dim Temp, TempStr
    If Len(NumString) > 20 Then NumString = Left(NumString, 20)
    Temp = (20 - Len(NumString)) \ 2
    TempStr = Space(Temp) & NumString & Space(Temp)
    CL = TempStr
End Function

Function RL(NumString) 'right line
    Dim Temp, TempStr
    If Len(NumString) > 20 Then NumString = Left(NumString, 20)
    Temp = 20 - Len(NumString)
    TempStr = Space(Temp) & NumString
    RL = TempStr
End Function

'**************
' Update DMD
'**************

Sub DMDUpdate(id)
    Dim digit, value
    If UseFlexDMD Then FlexDMD.LockRenderThread
    Select Case id
        Case 0 'top text line
            For digit = 0 to 19
                DMDDisplayChar mid(dLine(0), digit + 1, 1), digit
            Next
        Case 1 'bottom text line
            For digit = 20 to 39
                DMDDisplayChar mid(dLine(1), digit -19, 1), digit
            Next
        Case 2 ' back image - back animations
            If dLine(2) = "" OR dLine(2) = " " Then dLine(2) = "bkempty"
            Digits(40).ImageA = dLine(2)
            If UseFlexDMD Then DMDScene.GetImage("Back").Bitmap = FlexDMD.NewImage("", "VPX." & dLine(2) & "&dmd=2").Bitmap
    End Select
    If UseFlexDMD Then FlexDMD.UnlockRenderThread
End Sub

Sub DMDDisplayChar(achar, adigit)
    If achar = "" Then achar = " "
    achar = ASC(achar)
    Digits(adigit).ImageA = Chars(achar)
    If UseFlexDMD Then DMDScene.GetImage("Dig" & adigit).Bitmap = FlexDMD.NewImage("", "VPX." & Chars(achar) & "&dmd=2&add").Bitmap
End Sub

'****************************
' JP's new DMD using flashers
'****************************

Dim Digits, DigitsBack, Chars(255), Images(255)

DMDInit

Sub DMDInit
    Dim i
    Digits = Array(digit001, digit002, digit003, digit004, digit005, digit006, digit007, digit008, digit009, digit010, _
        digit011, digit012, digit013, digit014, digit015, digit016, digit017, digit018, digit019, digit020,            _
        digit021, digit022, digit023, digit024, digit025, digit026, digit027, digit028, digit029, digit030,            _
        digit031, digit032, digit033, digit034, digit035, digit036, digit037, digit038, digit039, digit040,            _
        digit041)
    For i = 0 to 255:Chars(i) = "d_empty":Next

    Chars(32) = "d_empty"
    'Chars(33) = ""        '!
    'Chars(34) = ""        '"
    'Chars(35) = ""        '#
    'Chars(36) = ""        '$
    'Chars(37) = ""        '%
    'Chars(38) = ""        '&
    'Chars(39) = ""        ''
    'Chars(40) = ""        '(
    'Chars(41) = ""        ')
    'Chars(42) = ""        '*
    'Chars(43) = ""        '+
    'Chars(44) = ""        '
    Chars(45) = "d_minus" '-
    Chars(46) = "d_dot"   '.
    'Chars(47) = ""        '/
    Chars(48) = "d_0"     '0
    Chars(49) = "d_1"     '1
    Chars(50) = "d_2"     '2
    Chars(51) = "d_3"     '3
    Chars(52) = "d_4"     '4
    Chars(53) = "d_5"     '5
    Chars(54) = "d_6"     '6
    Chars(55) = "d_7"     '7
    Chars(56) = "d_8"     '8
    Chars(57) = "d_9"     '9
    Chars(60) = "d_less"  '<
    'Chars(61) = ""        '=
    Chars(62) = "d_more"  '>
    'Chars(64) = ""        '@
    Chars(65) = "d_a"     'A
    Chars(66) = "d_b"     'B
    Chars(67) = "d_c"     'C
    Chars(68) = "d_d"     'D
    Chars(69) = "d_e"     'E
    Chars(70) = "d_f"     'F
    Chars(71) = "d_g"     'G
    Chars(72) = "d_h"     'H
    Chars(73) = "d_i"     'I
    Chars(74) = "d_j"     'J
    Chars(75) = "d_k"     'K
    Chars(76) = "d_l"     'L
    Chars(77) = "d_m"     'M
    Chars(78) = "d_n"     'N
    Chars(79) = "d_o"     'O
    Chars(80) = "d_p"     'P
    Chars(81) = "d_q"     'Q
    Chars(82) = "d_r"     'R
    Chars(83) = "d_s"     'S
    Chars(84) = "d_t"     'T
    Chars(85) = "d_u"     'U
    Chars(86) = "d_v"     'V
    Chars(87) = "d_w"     'W
    Chars(88) = "d_x"     'X
    Chars(89) = "d_y"     'Y
    Chars(90) = "d_z"     'Z
    Chars(94) = "d_up"    '^
    'Chars(95) = "" '_
    'Chars(96) = ""
    'Chars(97) = ""  'a
    'Chars(98) = ""  'b
    'Chars(99) = ""  'c
    'Chars(100) = "" 'd
    'Chars(101) = "" 'e
    'Chars(102) = "" 'f
    'Chars(103) = "" 'g
    'Chars(104) = "" 'h
    'Chars(105) = "" 'i
    'Chars(106) = "" 'j
    'Chars(107) = "" 'k
    'Chars(108) = "" 'l
    'Chars(109) = "" 'm
    'Chars(110) = "" 'n
    'Chars(111) = "" 'o
    'Chars(112) = "" 'p
    'Chars(113) = "" 'q
    'Chars(114) = "" 'r
    'Chars(115) = "" 's
    'Chars(116) = "" 't
    'Chars(117) = "" 'u
    'Chars(118) = "" 'v
    'Chars(119) = "" 'w
    'Chars(120) = "" 'x
    'Chars(121) = "" 'y
    'Chars(122) = "" 'z
    'Chars(123) = "" '{
    'Chars(124) = "" '|
    'Chars(125) = "" '}
    'Chars(126) = "" '~
    'used in the FormatScore function
    Chars(176) = "d_0a" '0.
    Chars(177) = "d_1a" '1.
    Chars(178) = "d_2a" '2.
    Chars(179) = "d_3a" '3.
    Chars(180) = "d_4a" '4.
    Chars(181) = "d_5a" '5.
    Chars(182) = "d_6a" '6.
    Chars(183) = "d_7a" '7.
    Chars(184) = "d_8a" '8.
    Chars(185) = "d_9a" '9.
End Sub


'****************************************
' Real Time updatess using the GameTimer
'****************************************
'used for all the real time updates

Sub Realtime_Timer
    RollingUpdate
End Sub

' flipper animations

Sub LeftFlipper_Animate:
    LeftFlipperTop.RotZ = LeftFlipper.CurrentAngle:
    LeftFlipperTopSkull.RotZ = LeftFlipper.CurrentAngle:
    LeftFlipperTop001.RotZ = MiniPFFlipper001.CurrentAngle:
    LeftFlipperTopSkull001.RotZ = MiniPFFlipper001.CurrentAngle:
    LeftFlipperGlow.RotZ = LeftFlipper.CurrentAngle: 
End Sub


Sub RightFlipper_Animate: 
    RightFlipperTop.RotZ = RightFlipper.CurrentAngle:
    RightFlipperTopSkull.RotZ = RightFlipper.CurrentAngle:
    RightFlipperTop001.RotZ = MiniPFFlipper002.CurrentAngle:
    RightFlipperTopSkull001.RotZ = MiniPFFlipper002.CurrentAngle:
    RightFlipperGlow.RotZ = RightFlipper.CurrentAngle: 
End Sub


Sub DoorF_Animate: doorp.Roty = - DoorF.CurrentAngle + 90: End Sub

'********************************************************************************************
' Only for VPX 10.2 and higher.
' FlashForMs will blink light or a flasher for TotalPeriod(ms) at rate of BlinkPeriod(ms)
' When TotalPeriod done, light or flasher will be set to FinalState value where
' Final State values are:   0=Off, 1=On, 2=Return to previous State
'********************************************************************************************

Sub FlashForMs(MyLight, TotalPeriod, BlinkPeriod, FinalState) 'thanks gtxjoe for the first version

    If TypeName(MyLight) = "Light" Then

        If FinalState = 2 Then
            FinalState = MyLight.State 'Keep the current light state
        End If
        MyLight.BlinkInterval = BlinkPeriod
        MyLight.Duration 2, TotalPeriod, FinalState
    ElseIf TypeName(MyLight) = "Flasher" Then

        Dim steps

        ' Store all blink information
        steps = Int(TotalPeriod / BlinkPeriod + .5) 'Number of ON/OFF steps to perform
        If FinalState = 2 Then                      'Keep the current flasher state
            FinalState = ABS(MyLight.Visible)
        End If
        MyLight.UserValue = steps * 10 + FinalState 'Store # of blinks, and final state

        ' Start blink timer and create timer subroutine
        MyLight.TimerInterval = BlinkPeriod
        MyLight.TimerEnabled = 0
        MyLight.TimerEnabled = 1
        ExecuteGlobal "Sub " & MyLight.Name & "_Timer:" & "Dim tmp, steps, fstate:tmp=me.UserValue:fstate = tmp MOD 10:steps= tmp\10 -1:Me.Visible = steps MOD 2:me.UserValue = steps *10 + fstate:If Steps = 0 then Me.Visible = fstate:Me.TimerEnabled=0:End if:End Sub"
    End If
End Sub

'******************************************
' Change light color - simulate color leds
' changes the light color and state
' 12 colors: red, orange, amber, yellow...
'******************************************

'colors
Const red = 1
Const orange = 2
Const amber = 3
Const yellow = 4
Const darkgreen = 5
Const green = 6
Const blue = 7
Const darkblue = 8
Const purple = 9
Const white = 10
Const teal = 11
Const ledwhite = 12

Sub SetLightColor(n, col, stat) 'stat 0 = off, 1 = on, 2 = blink, -1= no change
    Select Case col
        Case red
            n.color = RGB(18, 0, 0)
            n.colorfull = RGB(255, 0, 0)
        Case orange
            n.color = RGB(18, 3, 0)
            n.colorfull = RGB(255, 64, 0)
        Case amber
            n.color = RGB(193, 49, 0)
            n.colorfull = RGB(255, 153, 0)
        Case yellow
            n.color = RGB(18, 18, 0)
            n.colorfull = RGB(255, 255, 0)
        Case darkgreen
            n.color = RGB(0, 8, 0)
            n.colorfull = RGB(0, 64, 0)
        Case green
            n.color = RGB(0, 16, 0)
            n.colorfull = RGB(0, 128, 0)
        Case blue
            n.color = RGB(0, 18, 18)
            n.colorfull = RGB(0, 255, 255)
        Case darkblue
            n.color = RGB(0, 8, 8)
            n.colorfull = RGB(0, 64, 64)
        Case purple
            n.color = RGB(64, 0, 96)
            n.colorfull = RGB(128, 0, 192)
        Case white 'bulb
            n.color = RGB(193, 91, 0)
            n.colorfull = RGB(255, 197, 143)
        Case teal
            n.color = RGB(1, 64, 62)
            n.colorfull = RGB(2, 128, 126)
        Case ledwhite
            n.color = RGB(255, 197, 143)
            n.colorfull = RGB(255, 252, 224)
    End Select
    If stat <> -1 Then
        n.State = 0
        n.State = stat
    End If
End Sub

Sub SetFlashColor(n, col, stat) 'stat 0 = off, 1 = on, -1= no change - no blink for the flashers, use FlashForMs
    Select Case col
        Case red
            n.color = RGB(255, 0, 0)
        Case orange
            n.color = RGB(255, 64, 0)
        Case amber
            n.color = RGB(255, 153, 0)
        Case yellow
            n.color = RGB(255, 255, 0)
        Case darkgreen
            n.color = RGB(0, 64, 0)
        Case green
            n.color = RGB(0, 128, 0)
        Case blue
            n.color = RGB(0, 255, 255)
        Case darkblue
            n.color = RGB(0, 64, 64)
        Case purple
            n.color = RGB(128, 0, 192)
        Case white 'bulb
            n.color = RGB(255, 197, 143)
        Case teal
            n.color = RGB(2, 128, 126)
         Case ledwhite
            n.color = RGB(255, 252, 224)
    End Select
    If stat <> -1 Then
        n.Visible = stat
    End If
End Sub

'*************************
' Rainbow Changing Lights
'*************************

Dim RGBStep, RGBFactor, rRed, rGreen, rBlue, RainbowLights

Sub StartRainbow(n)
    set RainbowLights = n
    RGBStep = 0
    RGBFactor = 5
    rRed = 255
    rGreen = 0
    rBlue = 0
    RainbowTimer.Enabled = 1
End Sub

Sub StopRainbow()
    Dim obj
    RainbowTimer.Enabled = 0
    RainbowTimer.Enabled = 0
End Sub

Sub RainbowTimer_Timer 'rainbow led light color changing
    Dim obj
    Select Case RGBStep
        Case 0 'Green
            rGreen = rGreen + RGBFactor
            If rGreen > 255 then
                rGreen = 255
                RGBStep = 1
            End If
        Case 1 'Red
            rRed = rRed - RGBFactor
            If rRed < 0 then
                rRed = 0
                RGBStep = 2
            End If
        Case 2 'Blue
            rBlue = rBlue + RGBFactor
            If rBlue > 255 then
                rBlue = 255
                RGBStep = 3
            End If
        Case 3 'Green
            rGreen = rGreen - RGBFactor
            If rGreen < 0 then
                rGreen = 0
                RGBStep = 4
            End If
        Case 4 'Red
            rRed = rRed + RGBFactor
            If rRed > 255 then
                rRed = 255
                RGBStep = 5
            End If
        Case 5 'Blue
            rBlue = rBlue - RGBFactor
            If rBlue < 0 then
                rBlue = 0
                RGBStep = 0
            End If
    End Select
    For each obj in RainbowLights
        obj.color = RGB(rRed \ 10, rGreen \ 10, rBlue \ 10)
        obj.colorfull = RGB(rRed, rGreen, rBlue)
    Next
End Sub

' ********************************
'   Table info & Attract Mode
' ********************************

Sub ShowTableInfo
    Dim ii
    'info goes in a loop only stopped by the credits and the startkey
    If Score(1)Then
        DMD CL("LAST SCORE"), CL("PLAYER 1 " &FormatScore(Score(1))), "", eNone, eNone, eNone, 3000, False, ""
    End If
    If Score(2)Then
        DMD CL("LAST SCORE"), CL("PLAYER 2 " &FormatScore(Score(2))), "", eNone, eNone, eNone, 3000, False, ""
    End If
    If Score(3)Then
        DMD CL("LAST SCORE"), CL("PLAYER 3 " &FormatScore(Score(3))), "", eNone, eNone, eNone, 3000, False, ""
    End If
    If Score(4)Then
        DMD CL("LAST SCORE"), CL("PLAYER 4 " &FormatScore(Score(4))), "", eNone, eNone, eNone, 3000, False, ""
    End If
    DMD "", CL("GAME OVER"), "", eNone, eBlink, eNone, 2000, False, ""
    If bFreePlay Then
        DMD "", CL("FREE PLAY"), "", eNone, eBlink, eNone, 2000, False, ""
    Else
        If Credits > 0 Then
            DMD CL("CREDITS " & Credits), CL("PRESS START"), "", eNone, eBlink, eNone, 2000, False, ""
        Else
            DMD CL("CREDITS " & Credits), CL("INSERT COIN"), "", eNone, eBlink, eNone, 2000, False, ""
        End If
    End If
    DMD "        RETRO ROMMY", "         PRESENTS", "d_jppresents", eNone, eNone, eNone, 3000, False, ""
    DMD "", "", "SeriousSam2", eNone, eNone, eNone, 4000, False, ""
    DMD "", CL("ROM VERSION " &myversion), "", eNone, eNone, eNone, 2000, False, ""
    DMD CL("HIGHSCORES"), Space(dCharsPerLine(1)), "", eScrollLeft, eScrollLeft, eNone, 20, False, ""
    DMD CL("HIGHSCORES"), "", "", eBlinkFast, eNone, eNone, 1000, False, ""
    DMD CL("HIGHSCORES"), "1> " &HighScoreName(0) & " " &FormatScore(HighScore(0)), "", eNone, eScrollLeft, eNone, 2000, False, ""
    DMD "_", "2> " &HighScoreName(1) & " " &FormatScore(HighScore(1)), "", eNone, eScrollLeft, eNone, 2000, False, ""
    DMD "_", "3> " &HighScoreName(2) & " " &FormatScore(HighScore(2)), "", eNone, eScrollLeft, eNone, 2000, False, ""
    DMD "_", "4> " &HighScoreName(3) & " " &FormatScore(HighScore(3)), "", eNone, eScrollLeft, eNone, 2000, False, ""
    DMD Space(dCharsPerLine(0)), Space(dCharsPerLine(1)), "", eScrollLeft, eScrollLeft, eNone, 500, False, ""
End Sub

Sub StartAttractMode
    'ChangeSong
    StartLightSeq
    DMDFlush
    ShowTableInfo
End Sub

Sub StopAttractMode
    DMDScoreNow
    LightSeqAttract.StopPlay
    LightSeqFlasher.StopPlay
End Sub

Sub StartLightSeq()
    'lights sequences
    LightSeqFlasher.UpdateInterval = 150
    LightSeqFlasher.Play SeqRandom, 10, , 50000
    LightSeqAttract.UpdateInterval = 25
    LightSeqAttract.Play SeqBlinking, , 5, 150
    LightSeqAttract.Play SeqRandom, 40, , 4000
    LightSeqAttract.Play SeqAllOff
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqUpOn, 50, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqDownOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqCircleOutOn, 15, 2
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqUpOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqDownOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqUpOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqDownOn, 25, 1
    LightSeqAttract.UpdateInterval = 10
    LightSeqAttract.Play SeqCircleOutOn, 15, 3
    LightSeqAttract.UpdateInterval = 5
    LightSeqAttract.Play SeqRightOn, 50, 1
    LightSeqAttract.UpdateInterval = 5
    LightSeqAttract.Play SeqLeftOn, 50, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqRightOn, 50, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqLeftOn, 50, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqRightOn, 40, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqLeftOn, 40, 1
    LightSeqAttract.UpdateInterval = 10
    LightSeqAttract.Play SeqRightOn, 30, 1
    LightSeqAttract.UpdateInterval = 10
    LightSeqAttract.Play SeqLeftOn, 30, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqRightOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqLeftOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqRightOn, 15, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqLeftOn, 15, 1
    LightSeqAttract.UpdateInterval = 10
    LightSeqAttract.Play SeqCircleOutOn, 15, 3
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqLeftOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqRightOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqLeftOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqUpOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqDownOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqUpOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqDownOn, 25, 1
    LightSeqAttract.UpdateInterval = 5
    LightSeqAttract.Play SeqStripe1VertOn, 50, 2
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqCircleOutOn, 15, 2
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqStripe1VertOn, 50, 3
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqLeftOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqRightOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqLeftOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqUpOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqDownOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqCircleOutOn, 15, 2
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqStripe2VertOn, 50, 3
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqLeftOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqRightOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqLeftOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqUpOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqDownOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqUpOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqDownOn, 25, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqStripe1VertOn, 25, 3
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqStripe2VertOn, 25, 3
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqUpOn, 15, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqDownOn, 15, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqUpOn, 15, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqDownOn, 15, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqUpOn, 15, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqDownOn, 15, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqRightOn, 15, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqLeftOn, 15, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqRightOn, 15, 1
    LightSeqAttract.UpdateInterval = 8
    LightSeqAttract.Play SeqLeftOn, 15, 1
End Sub

Sub LightSeqAttract_PlayDone()
    StartLightSeq()
End Sub

Sub LightSeqTilt_PlayDone()
    LightSeqTilt.Play SeqAllOff
End Sub

Sub LightSeqSkillshot_PlayDone()
    LightSeqSkillshot.Play SeqAllOff
End Sub

'***********************************************************************
' *********************************************************************
'                     Table Specific Script Starts Here
' *********************************************************************
'***********************************************************************

' droptargets, animations, etc
Sub VPObjects_Init
End Sub

' tables variables and Mode init
Dim LaneBonus
Dim TargetBonus
Dim RampBonus
Dim BumperValue(4)
Dim BumperHits
Dim SuperBumperHits
Dim SpinnerValue(4)
Dim MonstersKilled(4)
Dim SpinCount
Dim RampHits3
Dim RampHits12
Dim OrbitHits
Dim TargetHits7
Dim TargetHits8
Dim CaptiveBallHits
Dim LightHits9
Dim LightHits11
Dim loopCount
Dim BattlesWon(4)
Dim Battle(4, 15) '12 battles, 1 final battle
Dim NewBattle
Dim PowerupHits

Sub Game_Init() 'called at the start of a new game
    Dim i, j
    bExtraBallWonThisBall = False
    'Play some Music
    'ChangeSong
    SpecialGameStartups
    'Init Variables
    LaneBonus = 0 'it gets deleted when a new ball is launched
    TargetBonus = 0
    RampBonus = 0
    BumperHits = 0
    For i = 1 to 4
        SkillshotValue(i) = 500000
        Jackpot(i) = 100000
        MonstersKilled(i) = 0
        BallsInLock(i) = 0
        SpinnerValue(i) = 1000
        BumperValue(i) = 210 'start at 210 and every 30 hits its value is increased by 500 points
    Next
    ResetBattles
    SpinCount = 0
    SuperBumperHits = 0
    RampHits3 = 0
    RampHits12 = 0
    OrbitHits = 0
    TargetHits7 = 0
    TargetHits8 = 0
    CaptiveBallHits = 0
    loopCount = 0
    PowerupHits = 0
    LightHits9 = 0
    LightHits11 = 0
    'Init Delays/Timers
    'MainMode Init()
    'Init lights
    TurnOffPlayfieldLights()
    CloseDoor
End Sub

Sub StopEndOfBallMode() 'this sub is called after the last ball is drained
    ResetSkillShotTimer_Timer
    StopBattle
End Sub

Sub ResetNewBallVariables() 'reset variables for a new ball or player
    Dim i
    LaneBonus = 0
    TargetBonus = 0
    RampBonus = 0
    BumperHits = 0
    ' select a battle
    SelectBattle
End Sub

Sub ResetNewBallLights() 'turn on or off the needed lights before a new ball is released
' UpdatePFXLights(PlayfieldMultiplier(CurrentPlayer)) 'ensure the multiplier is displayed right
Light13.State = 0
Light16.State = 0
End Sub

Sub TurnOffPlayfieldLights()
    Dim a
    For each a in aLights
        a.State = 0
    Next
End Sub

Sub UpdateSkillShot() 'Setup and updates the skillshot lights
    LightSeqSkillshot.Play SeqAllOff
    Light48.State = 2
    Light18.State = 2
    Gate2.Open = 1
    Gate3.Open = 1
    DMD CL("HIT LIT LIGHT"), CL("FOR SKILLSHOT"), "", eNone, eNone, eNone, 1500, True, ""
End Sub

Sub ResetSkillShotTimer_Timer 'timer to reset the skillshot lights & variables
    ResetSkillShotTimer.Enabled = 0
    bSkillShotReady = False
    LightSeqSkillshot.StopPlay
    If Light18.State = 2 Then Light18.State = 0
    Light48.State = 0
    Gate2.Open = 0
    Gate3.Open = 0
    DMDScoreNow
End Sub

' *********************************************************************
'                        Table Object Hit Events
'
' Any target hit Sub will follow this:
' - play a sound
' - do some physical movement
' - add a score, bonus
' - check some variables/Mode this trigger is a member of
' - set the "LastSwitchHit" variable in case it is needed later
' *********************************************************************



'*********************************************************
' Slingshots has been hit
' In this table the slingshots change the outlanes lights

Dim LStep, RStep

Sub LeftSlingShot_Slingshot
    If Tilted Then Exit Sub
    PlaySoundAt SoundFXDOF("fx_slingshot", 103, DOFPulse, DOFcontactors), Lemk
    DOF 105, DOFPulse
    LeftSling4.Visible = 1
    Lemk.RotX = 26
    LStep = 0
    LeftSlingShot.TimerEnabled = True
    ' add some points
    AddScore 210
    ' add some effect to the table?
    ' remember last trigger hit by the ball
    LastSwitchHit = "LeftSlingShot"
    ChangeOutlanes
    'ShakeLeftCat
End Sub

Sub LeftSlingShot_Timer
    Select Case LStep
        Case 1:LeftSLing4.Visible = 0:LeftSLing3.Visible = 1:Lemk.RotX = 14
        Case 2:LeftSLing3.Visible = 0:LeftSLing2.Visible = 1:Lemk.RotX = 2
        Case 3:LeftSLing2.Visible = 0:Lemk.RotX = -10:LeftSlingShot.TimerEnabled = 0
    End Select
    LStep = LStep + 1
End Sub

Sub RightSlingShot_Slingshot
    If Tilted Then Exit Sub
    PlaySoundAt SoundFXDOF("fx_slingshot", 104, DOFPulse, DOFcontactors), Remk
    DOF 106, DOFPulse
    RightSling4.Visible = 1
    Remk.RotX = 26
    RStep = 0
    RightSlingShot.TimerEnabled = True
    ' add some points
    AddScore 210
    ' add some effect to the table?
    ' remember last trigger hit by the ball
    LastSwitchHit = "RightSlingShot"
    ChangeOutlanes
    'ShakeRightCat
End Sub

Sub RightSlingShot_Timer
    Select Case RStep
        Case 1:RightSLing4.Visible = 0:RightSLing3.Visible = 1:Remk.RotX = 14
        Case 2:RightSLing3.Visible = 0:RightSLing2.Visible = 1:Remk.RotX = 2
        Case 3:RightSLing2.Visible = 0:Remk.RotX = -10:RightSlingShot.TimerEnabled = 0
    End Select
    RStep = RStep + 1
End Sub

Sub ChangeOutlanes
    Dim tmp
    tmp = light13.State
    light13.State = light16.State
    light16.State = tmp
End Sub

'*********
' Bumpers
'*********
' after each 30 hits the bumpers increase their score value by 500 points up to 3210
' and they increase the playfield multiplier.

Sub Bumper1_Hit
    If NOT Tilted Then
        PlaySoundAt SoundFXDOF("fx_bumper", 109, DOFPulse, DOFContactors), Bumper1
        DOF 138, DOFPulse
        ' add some points
        AddScore BumperValue(CurrentPlayer)
        If Battle(CurrentPlayer, 0) = 2 Then
            SuperBumperHits = SuperBumperHits + 1
            Addscore 5000
            CheckWinBattle
        End If
        ' remember last trigger hit by the ball
        LastSwitchHit = "Bumper1"
    End If
    CheckBumpers
End Sub

Sub Bumper2_Hit
    If NOT Tilted Then
        PlaySoundAt SoundFXDOF("fx_bumper", 110, DOFPulse, DOFContactors), Bumper2
        DOF 140, DOFPulse
        ' add some points
        AddScore BumperValue(CurrentPlayer)
        If Battle(CurrentPlayer, 0) = 2 Then
            SuperBumperHits = SuperBumperHits + 1
            Addscore 5000
            CheckWinBattle
        End If
        ' remember last trigger hit by the ball
        LastSwitchHit = "Bumper2"
    End If
    CheckBumpers
End Sub

Sub Bumper3_Hit
    If NOT Tilted Then
        PlaySoundAt SoundFXDOF("fx_bumper", 107, DOFPulse, DOFContactors), Bumper3
        DOF 137, DOFPulse
        ' add some points
        AddScore BumperValue(CurrentPlayer)
        If Battle(CurrentPlayer, 0) = 2 Then
            SuperBumperHits = SuperBumperHits + 1
            Addscore 5000
            CheckWinBattle
        End If
        ' remember last trigger hit by the ball
        LastSwitchHit = "Bumper3"
    End If
    CheckBumpers
End Sub

' Check the bumper hits

Sub CheckBumpers()
    ' increase the bumper hit count and increase the bumper value after each 30 hits
    BumperHits = BumperHits + 1
    If BumperHits MOD 30 = 0 Then
        If BumperValue(CurrentPlayer) < 3210 Then
            BumperValue(CurrentPlayer) = BumperValue(CurrentPlayer) + 500
        End If
        ' lit the playfield multiplier light
        light54.State = 1
    End If
End Sub

'*************************
' Top & Inlanes: Bonus X
'*************************
' lit the 2 top lane lights and the 2 inlane lights to increase the bonus multiplier

Sub sw1_Hit
    DOF 128, DOFPulse
    PlaySoundAtBall "fx_sensor"
    If Tilted Then Exit Sub
    LaneBonus = LaneBonus + 1
    Light17.State = 1
    FlashForMs f8, 1000, 50, 0
    If bSkillShotReady Then
        ResetSkillShotTimer_Timer
    Else
        CheckBonusX
    End If
End Sub

Sub sw6_Hit
    DOF 129, DOFPulse
    PlaySoundAtBall "fx_sensor"
    If Tilted Then Exit Sub
    LaneBonus = LaneBonus + 1
    Light18.State = 1
    FlashForMs f8, 1000, 50, 0
    If bSkillShotReady Then
        Awardskillshot
    Else
        CheckBonusX
    End If
End Sub

Sub sw4_Hit
    DOF 133, DOFPulse
    PlaySoundAtBall "fx_sensor"
    If Tilted Then Exit Sub
    LaneBonus = LaneBonus + 1
    Light14.State = 1
    FlashForMs f6, 1000, 50, 0
    AddScore 5000
    CheckBonusX
' Do some sound or light effect
End Sub

Sub sw3_Hit
    DOF 134, DOFPulse
    PlaySoundAtBall "fx_sensor"
    If Tilted Then Exit Sub
    LaneBonus = LaneBonus + 1
    Light15.State = 1
    FlashForMs f7, 1000, 50, 0
    AddScore 5000
    CheckBonusX
' Do some sound or light effect
End Sub

Sub CheckBonusX
    If Light17.State + Light18.State + Light14.State + Light15.State = 4 Then
        AddBonusMultiplier 1
        GiEffect 1
        FlashForMs Light17, 1000, 50, 0
        FlashForMs Light18, 1000, 50, 0
        FlashForMs Light14, 1000, 50, 0
        FlashForMs Light15, 1000, 50, 0
    End IF
End Sub

'************************************
' Flipper OutLanes: Virtual kickback
'************************************
' if the light is lit then activate the ballsave

Sub sw2_Hit
    DOF 132, DOFPulse
    PlaySoundAtBall "fx_sensor"
    If Tilted Then Exit Sub
    LaneBonus = LaneBonus + 1
    AddScore 50000
    ' Do some sound or light effect
    ' do some check
    If light13.State = 1 Then
        EnableBallSaver 5
    End If
End Sub

Sub sw5_Hit
    DOF 135, DOFPulse
    PlaySoundAtBall "fx_sensor"
    If Tilted Then Exit Sub
    LaneBonus = LaneBonus + 1
    AddScore 50000
    ' Do some sound or light effect
    ' do some check
    If Light16.State = 1 Then
        EnableBallSaver 5
    End If
End Sub

'************
'  Spinners
'************

Sub spinner1_Spin
    If Tilted Then Exit Sub
    Addscore spinnervalue(CurrentPlayer)
    PlaySoundAt "fx_spinner", spinner1
    DOF 136, DOFPulse
    Select Case Battle(CurrentPlayer, 0)
        Case 1
            Addscore 3000
            SpinCount = SpinCount + 1
            CheckWinBattle
    End Select
End Sub

Sub spinner2_Spin
    If Tilted Then Exit Sub
    PlaySoundAt "fx_spinner", spinner2
    DOF 124, DOFPulse
    Addscore spinnervalue(CurrentPlayer)
    Select Case Battle(CurrentPlayer, 0)
        Case 1
            Addscore 3000
            SpinCount = SpinCount + 1
            CheckWinBattle
    End Select
End Sub

'*********************************
'      The Lock Targets
'*********************************

Sub Target13_Hit
    PlaySoundAt SoundFXDOF("fx_target", 116, DOFPulse, DOFTargets), Target10
    If Tilted Then Exit Sub
    AddScore 5000
    PlayCartoon
    TargetBonus = TargetBonus + 1
    ' Do some sound or light effect
    Light19.State = 1
    FlashForMs f4, 1000, 50, 0
    ' do some check
    Check2BankTargets
    Select Case Battle(CurrentPlayer, 0)
        Case 5
            If Light31.State = 2 Then
                Light31.State = 0
                Addscore 100000
                CheckWinBattle
                PlayDemons
            End If
        Case 6
            If Light31.State = 2 Then
                Light33.State = 2
                Light31.State = 0
                Addscore 100000
                CheckWinBattle
                windayoTimer.Enabled = True
            End If
        Case 8:TargetHits8 = TargetHits8 + 1:Addscore 25000:CheckWinBattle
        Case 9
            If Light31.State = 2 Then
                'AddScore 100000
                'FlashEffect 3
                'LightHits9 = LightHits9 + 1
                'CheckWinBattle
                'DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
        Case 11
            If Light31.State = 2 Then
                AddScore 120000
                FlashEffect 3
                LightHits11 = LightHits11 + 1
                CheckWinBattle
                DMD "_", CL(FormatScore("120000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
    End Select
    LastSwitchHit = "Target13"
End Sub

Sub Target1_Hit
    PlaySoundAt SoundFXDOF("fx_target", 116, DOFPulse, DOFTargets), Target1
    If Tilted Then Exit Sub
    AddScore 5000
    PlayCartoon
    TargetBonus = TargetBonus + 1
    ' Do some sound or light effect
    Light20.State = 1
    FlashForMs f5, 1000, 50, 0
    ' do some check
    Check2BankTargets
    Select Case Battle(CurrentPlayer, 0)
        Case 5
            If Light29.State = 2 Then
                Light29.State = 0
                Addscore 100000
                CheckWinBattle
                PlayDemons
            End If
        Case 6
            If Light29.State = 2 Then
                Light29.State = 0
                Addscore 100000
                WinBattle
                windayoTimer.Enabled = True
            End If
        Case 8:TargetHits8 = TargetHits8 + 1:Addscore 25000:CheckWinBattle
        Case 9
            If Light29.State = 2 Then
                'AddScore 100000
                'FlashEffect 3
                'LightHits9 = LightHits9 + 1
                'CheckWinBattle
                'DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
        Case 11
            If Light29.State = 2 Then
                AddScore 120000
                FlashEffect 3
                LightHits11 = LightHits11 + 1
                CheckWinBattle
                DMD "_", CL(FormatScore("120000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
    End Select
    LastSwitchHit = "Target1"
End Sub

Sub Check2BankTargets
    If light19.state + light20.state = 2 Then
        light19.state = 0
        light20.state = 0
        LightEffect 1
        FlashEffect 1
        Addscore 20000
        If(Light46.State = 0)AND(bMultiballMode = FALSE)Then 'lit the lock light if it is off, open the sphynx door and activate the lock switch
            Light46.State = 1
            openDoor
            KnockKnock
            'PlaySound "vo_lockislit"
            DMD "_", CL("LOCK IS LIT"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
        ElseIf light53.State = 0 Then 'lit the increase jackpot light if the lock light is lit
            light53.State = 1
        'PlaySound "vo_IncreaseJakpot"
        Else
            Addscore 30000
        End If
    End If
End Sub

'**************************
' The Lock: Main Multiball
'**************************
' the lock is a virtual lock, where the locked balls are simply counted

Sub Door_Hit
    PlaySoundAt "fx_woodhit", doorf
    OpenDoor
    'KnockKnock
End Sub

Sub Trigger001_Hit: PlaySoundAt "fx_hole_enter", lock: End Sub

Sub lock_Hit
    Dim delay
    delay = 500
    bsJackal.AddBall Me
    CloseDoor
    Newarrivals
    If(bJackpot = True)AND(light45.State = 2)Then
        light45.State = 0
        AwardJackpot
    End If
    If light46.State = 1 Then 'lock the ball
        BallsInLock(CurrentPlayer) = BallsInLock(CurrentPlayer) + 1
        delay = 4000
        Select Case BallsInLock(CurrentPlayer)
            Case 1:DMD "_", CL("BALL 1 LOCKED"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
            Case 2:DMD "_", CL("BALL 2 LOCKED"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
            Case 3:DMD "_", CL("BALL 3 LOCKED"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
        End Select
        light46.State = 0
        If BallsInLock(CurrentPlayer) = 3 Then 'start multiball
            vpmtimer.addtimer 2000, "StartMainMultiball '"
        End If
    End If
    Select Case Battle(CurrentPlayer, 0)
        Case 5
            If Light37.State = 2 Then
                Light37.State = 0
                Addscore 100000
                CheckWinBattle
                Delay = 1000
                PlayDemons
            End If
        Case 6
            If Light37.State = 2 Then
                Light34.State = 2
                Light37.State = 0
                Addscore 100000
                CheckWinBattle
                windayoTimer.Enabled = True
                Delay = 1000
            End If
        Case 9
            If Light37.State = 2 Then
                'AddScore 100000
                'FlashEffect 3
                'LightHits9 = LightHits9 + 1
                'CheckWinBattle
                'DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
        Case 11
            If Light37.State = 2 Then
                AddScore 120000
                FlashEffect 3
                LightHits11 = LightHits11 + 1
                CheckWinBattle
                DMD "_", CL(FormatScore("120000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
    End Select
    'If(Battle(CurrentPlayer, NewBattle) = 2)AND(Battle(CurrentPlayer, 0) = 0)Then 'the battle is ready, so start it
     '   vpmtimer.addtimer 2000, "StartBattle '"
        delay = 6000
    'End If
    vpmtimer.addtimer delay, "JackalExit '"
End Sub

Sub StartMainMultiball
    AddMultiball 3
    DMD "_", CL("MULTIBALL"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
    StartJackpots
    EnableBallSaver 20
    'ChangeGi 5
    'reset BallsInLock variable
    BallsInLock(CurrentPlayer) = 0
End Sub

Sub OpenDoor
    doorf.RotateToEnd
    door.IsDropped = 1
    'BJGreenFade002.State =2
    'KnockKnock
End Sub

Sub CloseDoor
    If Light4.State = 2 Then Exit Sub
    doorf.RotateToStart
    door.IsDropped = 0
    'BJGreenFade002.State =0
End Sub

'**********
' Jackpots
'**********
' Jackpots are enabled during the Main multiball and the wizard battles

Sub StartJackpots
    bJackpot = true
    'turn on the jackpot lights
    Select Case Battle(CurrentPlayer, 0)
        Case 9 'Anubis - jackpots on the ramps
            light44.State = 2
            light40.State = 2
        Case 10 'Osiris - jackpots on the sphynxs
            light42.State = 2
            light40.State = 2
            light45.State = 2
        Case 11 'Horus - jackpots on the ramps
            light44.State = 2
            light40.State = 2
        Case 12 'Ra - jackpots on the sphynxs
            light42.State = 2
            light40.State = 2
            light45.State = 2
        Case 13 'final battle - all jackpots on
            light42.State = 2
            light41.State = 2
            light40.State = 2
            light44.State = 2
            light45.State = 2
            Light49.State = 2
            light51.State = 2
        Case Else
            If bMultiballMode Then
                light44.State = 2
                light49.State = 2
            End If
    End Select
End Sub

Sub ResetJackpotLights 'when multiball is finished, resets jackpot and superjackpot lights
    bJackpot = False
    light42.State = 0
    light41.State = 0
    light40.State = 0
    light44.State = 0
    light45.State = 0
    Light49.State = 0
    light51.State = 0
End Sub

Sub EnableSuperJackpot
    If bJackpot = True Then
        If light42.State + light41.State + light40.State + light44.State + light45.State + Light49.State + light51.State = 0 Then
            'PlaySound "vo_superjackpotislit"
            light48.State = 2
            light52.State = 2
        End If
    End If
End Sub

'***********************************
' Blue Targets:  The Mummy Targets
'***********************************

Sub Target2_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 120, DOFPulse, DOFTargets)
    If Tilted Then Exit Sub
    AddScore 5000
    TargetBonus = TargetBonus + 1
    LastSwitchHit = "Target2"
    ' Do some sound or light effect
    Light23.State = 1
    ' do some check
    Select Case Battle(CurrentPlayer, 0)
        Case 7:TargetHits7 = TargetHits7 + 1:Addscore 10000:CheckWinBattle
    End Select
    Check6BankTargets
End Sub

Sub Target4_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 120, DOFPulse, DOFTargets)
    If Tilted Then Exit Sub
    AddScore 5000
    TargetBonus = TargetBonus + 1
    LastSwitchHit = "Target4"
    ' Do some sound or light effect
    Light24.State = 1
    ' do some check
    Select Case Battle(CurrentPlayer, 0)
        Case 7:TargetHits7 = TargetHits7 + 1:Addscore 10000:CheckWinBattle
    End Select
    Check6BankTargets
End Sub

Sub Target5_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 113, DOFPulse, DOFTargets)
    If Tilted Then Exit Sub
    AddScore 5000
    TargetBonus = TargetBonus + 1
    LastSwitchHit = "Target5"
    ' Do some sound or light effect
    Light25.State = 1
    ' do some check
    Select Case Battle(CurrentPlayer, 0)
        Case 7:TargetHits7 = TargetHits7 + 1:Addscore 10000:CheckWinBattle
    End Select
    Check6BankTargets
End Sub

Sub Target7_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 113, DOFPulse, DOFTargets)
    If Tilted Then Exit Sub
    AddScore 5000
    TargetBonus = TargetBonus + 1
    LastSwitchHit = "Target7"
    ' Do some sound or light effect
    Light26.State = 1
    ' do some check
    Select Case Battle(CurrentPlayer, 0)
        Case 7:TargetHits7 = TargetHits7 + 1:Addscore 10000:CheckWinBattle
    End Select
    Check6BankTargets
End Sub

Sub Target10_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 114, DOFPulse, DOFTargets)
    If Tilted Then Exit Sub
    AddScore 5000
    TargetBonus = TargetBonus + 1
    LastSwitchHit = "Target10"
    ' Do some sound or light effect
    Light27.State = 1
    ' do some check
    Select Case Battle(CurrentPlayer, 0)
        Case 7:TargetHits7 = TargetHits7 + 1:Addscore 10000:CheckWinBattle
    End Select
    Check6BankTargets
End Sub

Sub Target8_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 114, DOFPulse, DOFTargets)
    If Tilted Then Exit Sub
    AddScore 5000
    TargetBonus = TargetBonus + 1
    LastSwitchHit = "Target8"
    ' Do some sound or light effect
    Light28.State = 1
    ' do some check
    Select Case Battle(CurrentPlayer, 0)
        Case 7:TargetHits7 = TargetHits7 + 1:Addscore 10000:CheckWinBattle
    End Select
    Check6BankTargets
End Sub

Sub Check6BankTargets
    Dim tmp
    FlashForMs f1, 1000, 50, 0
    FlashForMs f3, 1000, 50, 0
    FlashForMs f4, 1000, 50, 0
    FlashForMs f4, 1000, 50, 0
    tmp = INT(RND * 26) + 1
    PlaySoundAtBall "enemy_" &tmp
    ' if all 6 targets are hit then kill a monster & activate the mystery light
    If light23.state + light24.state + light25.state + light26.state + light27.state + light28.state = 6 Then
        ' enable ball saver on the outlanes
        light13.State = 1
        light16.State = 0
        ' increase the spinner value
        spinnervalue(CurrentPlayer) = spinnervalue(CurrentPlayer) + 1000
        ' kill a monster
        MonstersKilled(CurrentPlayer) = MonstersKilled(CurrentPlayer) + 1
        DMD " YOU CAUGHT", "  A GHOST", "monster_" &tmp, eNone, eNone, eNone, 2500, True, ""
        LightEffect 1
        FlashEffect 1
        ' Lit the Mystery light if it is off
        If Light38.State = 1 Then
            AddScore 50000
        Else
            Light38.State = 1
            AddScore 25000
        End If
        ' reset the lights
        light23.state = 0
        light24.state = 0
        light25.state = 0
        light26.state = 0
        light27.state = 0
        light28.state = 0
    End If
End Sub

' Playfiel Multiplier timer: reduces the multiplier after 30 seconds

Sub pfxtimer_Timer
    If PlayfieldMultiplier(CurrentPlayer) > 1 Then
        PlayfieldMultiplier(CurrentPlayer) = PlayfieldMultiplier(CurrentPlayer)-1
        SetPlayfieldMultiplier PlayfieldMultiplier(CurrentPlayer)
    Else
        pfxtimer.Enabled = 0
    End If
End Sub

'*****************
'  Captive Target
'*****************

Sub Target9_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 113, DOFPulse, DOFTargets)
    If Tilted Then Exit Sub
    If bSkillShotReady Then
        Awardskillshot
        Exit Sub
    End If
    AddScore 5000 'all targets score 5000
    ' Do some sound or light effect
    ' do some check
    If(bJackpot = True)AND(light52.State = 2)Then
        AwardSuperJackpot
        light52.State = 0
        light48.State = 0
        StartJackpots
    End If
    Select Case Battle(CurrentPlayer, 0)
        Case 0:SelectBattle 'no battle is active then change to another battle
    End Select

    ' increase the playfield multiplier for 30 seconds
    If light54.State = 1 Then
        AddPlayfieldMultiplier 1
        light54.State = 0
    End If

    ' increase Jackpot
    If light53.State = 1 Then
        AddJackpot 50000
        light53.State = 0
    End If
    
   If BallsOnPlayfield = 1 Then
   light52.State = 0
   Light48.State = 0
   End If
End Sub

'****************************
'  Jackal Hole Hit & Awards
'****************************

Sub JackalHole_Hit
    Dim Delay
    Delay = 200
    PlaySoundAt "fx_hole_enter", JackalHole
    bsJackal.AddBall Me
    If NOT Tilted Then
        ' do something
        If(bJackpot = True)AND(light40.State = 2)Then
            light40.State = 0
            AwardJackpot
            'Delay = 7500
            KickTheB
        End If
        If light38.State = 1 Then ' mystery light is lit
            light38.State = 0
            GiveRandomAward
            StartRoulette
            RWonn
            Delay = 7500
        End If
        If light39.State = 2 Then ' extra ball is lit
            light39.State = 0
            AwardExtraBall
            KickTheB
            'Delay = 7500
        End If
        Select Case Battle(CurrentPlayer, 0)
            Case 5
                If Light32.State = 2 Then
                    Light32.State = 0
                    Addscore 100000
                    'CheckWinBattle
                    KickTheB
                    'Delay = 7500
                    PlayDemons
                End If
            Case 6
                If Light32.State = 2 Then
                    Light36.State = 2
                    Light32.State = 0
                    Addscore 100000
                    CheckWinBattle
                    windayoTimer.Enabled = True
                    'Delay = 7500
                    KickTheB
                End If
            Case 9
                If Light32.State = 2 Then
                    AddScore 100000
                    FlashEffect 3
                    DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
                End If
            Case 11
                If Light32.State = 2 Then
                    AddScore 120000
                    FlashEffect 3
                    DMD "_", CL(FormatScore("120000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
                End If
        End Select
    End If
    vpmtimer.addtimer Delay, "JackalExit '"
End Sub

Sub JackalExit()
    If bsJackal.Balls > 0 Then
        FlashForMs f1, 1000, 50, 0
        PlaySoundAt SoundFXDOF("fx_kicker", 119, DOFPulse, DOFContactors), JackalHole
        DOF 121, DOFPulse
        PlaySoundAt "fx_cannon", JackalHole
        StopRoulette
        Callcenter
        RWoff
        GraveKickoutFlasher
        'add a small delay before actually kicking the ball
        vpmtimer.addtimer 500, "bsJackal.ExitSol_On '"
    End If
    'kick out all the balls
    If bsJackal.Balls > 0 Then
        vpmtimer.Addtimer 500, "JackalExit '"
    End If
End Sub

Sub GiveRandomAward() 'from the Jackal Sphynx
    Dim tmp, tmp2
    'StartRoulette
    ' show some random values on the dmd
    DMD CL("ROULETTE AWARD"), "", "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA POINTS"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("PLAYFIELD X"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("BUMPER VALUE"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA POINTS"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA BALL"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("BONUS X"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA POINTS"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("SPINNER VALUE"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("BUMPER VALUE"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA POINTS"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("PLAYFIELD X"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA POINTS"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("BUMPER VALUE"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA POINTS"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA BALL"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA POINTS"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("PLAYFIELD X"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("BUMPER VALUE"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA POINTS"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA BALL"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("BONUS X"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA POINTS"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("SPINNER VALUE"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("BUMPER VALUE"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA POINTS"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("PLAYFIELD X"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA POINTS"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("BUMPER VALUE"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA POINTS"), "", eNone, eNone, eNone, 50, False, "fx_spinner"
    DMD "_", CL("EXTRA BALL"), "", eNone, eNone, eNone, 50, False, "fx_spinner"

    tmp = INT(RND(1) * 80)
    Select Case tmp
        Case 1, 2, 3, 4, 5, 6 'Lit Extra Ball
            DMD "", CL("LOOSER"), "", eNone, eBlink, eNone, 1500, True, "fx_fanfare1"
            'light39.State = 2
            vpmtimer.addtimer 5000, "RouletteExtraBallLit '"
            'vpmtimer.addtimer 9000, "light39.State = 2 '"
            vpmtimer.addtimer 5000, "Looser '"
        Case 7, 8, 13, 14, 15 '100,000 points
            DMD CL("BIG POINTS"), CL("100000"), "", eBlink, eBlink, eNone, 1500, True, "fx_fanfare1"
            AddScore 100000
            vpmtimer.addtimer 5000, "RouletteBigPoints '"
        Case 9, 10, 11, 12 'Hold Bonus
            DMD CL("BONUS HELD"), CL("ACTIVATED"), "", eBlink, eBlink, eNone, 1500, True, "fx_fanfare1"
            bBonusHeld = True
            vpmtimer.addtimer 5000, "RouletteBonusHeld '"
        Case 16, 17, 18 'Increase Bonus Multiplier
            DMD CL("INCREASED"), CL("BONUS X"), "", eBlink, eBlink, eNone, 1500, True, "fx_fanfare1"
            AddBonusMultiplier 1
            vpmtimer.addtimer 5000, "RouletteBonusX '"
        Case 19, 20, 21 'Complete Battle
            If Battle(CurrentPlayer, 0) > 0 AND Battle(CurrentPlayer, 0) < 13 Then
                DMD CL("YOU"), CL("LOOSE"), "", eBlink, eBlink, eNone, 1500, True, "fx_fanfare1"
                'WinBattle
                vpmtimer.addtimer 5000, "Looser '"
                vpmtimer.addtimer 5000, "RouletteModeWon '"
            Else
                DMD CL("BIG POINTS"), CL("100000"), "", eBlink, eBlink, eNone, 1500, True, "fx_fanfare1"
                AddScore 100000
                vpmtimer.addtimer 5000, "RouletteBigPoints '"
            End If
        Case 22, 23, 36, 37, 38 'PlayField multiplier
            DMD CL("INCREASED"), CL("PLAYFIELD X"), "", eBlink, eBlink, eNone, 1500, True, "fx_fanfare1"
            AddPlayfieldMultiplier 1
            vpmtimer.addtimer 5000, "RoulettePFX '"
        Case 24, 25, 26, 27, 28 '100,000 points
            DMD CL("BIG POINTS"), CL("100000"), "", eBlink, eBlink, eNone, 1500, True, "fx_fanfare1"
            AddScore 100000
            vpmtimer.addtimer 3000, "RouletteBigPoints '"
        Case 29, 30, 31, 32, 33, 34, 35 'Increase Bumper value
            BumperValue(CurrentPlayer) = BumperValue(CurrentPlayer) + 500
            DMD CL("BUMPER VALUE"), CL(BumperValue(CurrentPlayer)), "", eBlink, eBlink, eNone, 1500, True, "fx_fanfare1"
            vpmtimer.addtimer 5000, "RouletteBumperValue '"
        Case 39, 40, 43, 44 'extra multiball
            DMD CL("YOU"), CL("LOOSE"), "", eBlink, eBlink, eNone, 1500, True, "fx_fanfare1"
            'AwardExtraBall
            'WormSaveLight.State = 2
            vpmtimer.addtimer 5000, "Looser '"
            vpmtimer.addtimer 5000, "RouletteExtraBall '"
        Case 45, 46, 47, 48 ' Ball Save
            DMD CL("BALL SAVE"), CL("ACTIVATED"), "", eBlink, eBlink, eNone, 1500, True, "fx_fanfare1"
            EnableBallSaver 20
            vpmtimer.addtimer 5000, "RouletteBallSave '"
        Case 49, 50, 51, 52
            DMD CL("OUTLANE SAVER"), CL("ACTIVATED"), "", eBlink, eBlink, eNone, 1500, True, "fx_fanfare1"
            Light13.State = 1
            vpmtimer.addtimer 5000, "RouletteOutLanes '"
        Case ELSE 'Add a Random score from 10.000 to 100,000 points
            tmp2 = INT((RND) * 9) * 10000 + 10000
            DMD CL("EXTRA POINTS"), CL(tmp2), "", eBlink, eBlink, eNone, 1500, True, "fx_fanfare1"
            AddScore tmp2
            vpmtimer.addtimer 5000, "RouletteExtraPoints '"
    End Select
End Sub

'*******************
'   The Orbit lanes
'*******************

Sub sw8_Hit
    DOF 130, DOFPulse
    PlaySoundAtBall "fx_sensor"
    If Tilted Then Exit Sub
    LaneBonus = LaneBonus + 1
    If(bJackpot = True)AND(light41.State = 2)Then
        light41.State = 0
        AwardJackpot
    End If
    Select Case Battle(CurrentPlayer, 0)
        Case 4:OrbitHits = OrbitHits + 1:Addscore 70000:CheckWinBattle
        Case 5
            If Light33.State = 2 Then
                Light33.State = 0
                Addscore 100000
                CheckWinBattle
                PlayDemons
            End If
        Case 6
            If Light33.State = 2 Then
                Light32.State = 2
                Light33.State = 0
                Addscore 100000
                CheckWinBattle
                windayoTimer.Enabled = True
            End If
        Case 9
            If Light33.State = 2 Then
                'AddScore 100000
                'FlashEffect 3
                'LightHits9 = LightHits9 + 1
                'CheckWinBattle
                'DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
        Case 10
            If LastSwitchHit = "sw7" Then
                LastSwitchHit = ""
                loopCount = loopCount + 1
                Addscore 140000
                CheckWinBattle
            End If
        Case 11
            If Light33.State = 2 Then
                AddScore 120000
                FlashEffect 3
                LightHits11 = LightHits11 + 1
                CheckWinBattle
                DMD "_", CL(FormatScore("120000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
        Case 12
            If Light33.State = 2 Then
                RampHits12 = RampHits12 + 1
                Light34.State = 2
                Light36.State = 2
                Light33.State = 0
                Light35.State = 0
                Addscore 100000
                CheckWinBattle
            End If
    End Select
    LastSwitchHit = "sw8"
End Sub

Sub sw7_Hit
    DOF 131, DOFPulse
    PlaySoundAtBall "fx_sensor"
    If Tilted Then Exit Sub
    LaneBonus = LaneBonus + 1
    If(bJackpot = True)AND(light51.State = 2)Then
        light51.State = 0
        AwardJackpot
    End If
    Select Case Battle(CurrentPlayer, 0)
        Case 4:OrbitHits = OrbitHits + 1:Addscore 70000:CheckWinBattle
        Case 5
            If Light35.State = 2 Then
                Light35.State = 0
                Addscore 100000
                CheckWinBattle
                PlayDemons
            End If
        Case 6
            If Light35.State = 2 Then
                Light29.State = 2
                Light35.State = 0
                Addscore 100000
                CheckWinBattle
                windayoTimer.Enabled = True
            End If
        Case 9
            If Light35.State = 2 Then
                'AddScore 100000
                'FlashEffect 3
                'LightHits9 = LightHits9 + 1
                'CheckWinBattle
                'DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
        Case 10
            If LastSwitchHit = "sw8" Then
                LastSwitchHit = ""
                loopCount = loopCount + 1
                Addscore 140000
                CheckWinBattle
            End If
        Case 11
            If Light35.State = 2 Then
                AddScore 120000
                FlashEffect 3
                LightHits11 = LightHits11 + 1
                CheckWinBattle
                DMD "_", CL(FormatScore("120000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
        Case 12
            If Light35.State = 2 Then
                RampHits12 = RampHits12 + 1
                Light34.State = 2
                Light36.State = 2
                Light33.State = 0
                Light35.State = 0
                Addscore 100000
                CheckWinBattle
            End If
    End Select
    LastSwitchHit = "sw7"
End Sub

'****************
'     Ramps
'****************

Sub LeftRampDone_Hit
    Dim tmp
    If Tilted Then Exit Sub
    'increase the ramp bonus
    RampBonus = RampBonus + 1
    If(bJackpot = True)AND(light44.State = 2)Then
        light44.State = 0
        AwardJackpot
    End If
    'PowerUp - left ramp only counts the variable
    PowerupHits = PowerupHits + 1
    CheckPowerup
    'Battles
    Select Case Battle(CurrentPlayer, 0)
        Case 3:RampHits3 = RampHits3 + 1:Addscore 100000:PlayMonsterScream:CheckWinBattle
        Case 5
            If Light36.State = 2 Then
                Light36.State = 0
                Addscore 100000
                CheckWinBattle
                PlayDemons
            End If
        Case 6
            If Light36.State = 2 Then
                Light37.State = 2
                Light36.State = 0
                Addscore 100000
                CheckWinBattle
                windayoTimer.Enabled = True
            End If
        Case 9
            If Light36.State = 2 Then
                'AddScore 100000
                'FlashEffect 3
                'LightHits9 = LightHits9 + 1
                'CheckWinBattle
                'DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
        Case 11
            If Light36.State = 2 Then
                AddScore 120000
                FlashEffect 3
                LightHits11 = LightHits11 + 1
                CheckWinBattle
                DMD "_", CL(FormatScore("120000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
        Case 12
            If Light36.State = 2 Then
                RampHits12 = RampHits12 + 1
                Light34.State = 0
                Light36.State = 0
                Light33.State = 2
                Light35.State = 2
                Addscore 100000
                CheckWinBattle
            End If
        Case else
            ' play ss quote
            PlayQuote
    End Select
    'check for combos
    if LastSwitchHit = "RightRampDone" OR LastSwitchHit = "LeftRampDone" Then
        Addscore jackpot(CurrentPlayer)
        DMD CL("COMBO"), CL(jackpot(CurrentPlayer)), "_", eNone, eBlinkFast, eNone, 1000, True, ""
    End If
    LastSwitchHit = "LeftRampDone"
End Sub

Sub RightRampDone_Hit
    Dim tmp
    If Tilted Then Exit Sub
    'increase the ramp bonus
    RampBonus = RampBonus + 1
    If(bJackpot = True)AND(light49.State = 2)Then
        light49.State = 0
        AwardJackpot
    End If
    'Powerup - rightt ramp counts the variable and give the jackpot if light31 is lit
    If light50.State = 2 Then
        DMD CL("CHARGE AWARD"), CL(jackpot(CurrentPlayer)), "_", eNone, eBlinkFast, eNone, 1000, True, ""
        AddScore Jackpot(CurrentPlayer)
        LightEffect 2
        FlashEffect 2
    Else
        PowerupHits = PowerupHits + 1
        CheckPowerup
    End If
    'Battles
    Select Case Battle(CurrentPlayer, 0)
        Case 3:RampHits3 = RampHits3 + 1:Addscore 100000:PlayMonsterScream:CheckWinBattle
        Case 5
            If Light34.State = 2 Then
                Light34.State = 0
                Addscore 100000
                CheckWinBattle
                PlayDemons
            End If
        Case 6
            If Light34.State = 2 Then
                Light35.State = 2
                Light34.State = 0
                Addscore 100000
                CheckWinBattle
                windayoTimer.Enabled = True
            End If
        Case 9
            If Light34.State = 2 Then
                'AddScore 100000
                'FlashEffect 3
                'LightHits9 = LightHits9 + 1
                'CheckWinBattle
                'DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
        Case 11
            If Light34.State = 2 Then
                AddScore 120000
                FlashEffect 3
                LightHits11 = LightHits11 + 1
                CheckWinBattle
                DMD "_", CL(FormatScore("120000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
        Case 12
            If Light34.State = 2 Then
                RampHits12 = RampHits12 + 1
                Light34.State = 0
                Light36.State = 0
                Light33.State = 2
                Light35.State = 2
                Addscore 100000
                CheckWinBattle
            End If
        Case else
            ' play ss quote
            PlayQuote
    End Select

    'check for combos
    if LastSwitchHit = "RightRampDone" OR LastSwitchHit = "LeftRampDone" Then
        Addscore jackpot(CurrentPlayer)
        DMD CL("COMBO"), CL(jackpot(CurrentPlayer)), "_", eNone, eBlinkFast, eNone, 1000, True, ""
    End If
    LastSwitchHit = "RightRampDone"
End Sub

'******************
' Left Sphynx : Ram
'******************

Sub Target12_Hit
    PlaySoundAtBall "fx_target"
    If Tilted Then Exit Sub
    If(bJackpot = True)AND(light42.State = 2)Then
        light42.State = 0
        AwardJackpot
    End If
    Select Case Battle(CurrentPlayer, 0)
        Case 5
            If Light30.State = 2 Then
                Light30.State = 0
                Addscore 100000
                CheckWinBattle
                PlayDemons
            End If
        Case 6
            If Light30.State = 2 Then
                Light31.State = 2
                Light30.State = 0
                Addscore 100000
                CheckWinBattle
                windayoTimer.Enabled = True
            End If
        Case 9
            If Light30.State = 2 Then
                'AddScore 100000
                'FlashEffect 3
                'LightHits9 = LightHits9 + 1
                'CheckWinBattle
                'DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
        Case 11
            If Light30.State = 2 Then
                AddScore 120000
                FlashEffect 3
                LightHits11 = LightHits11 + 1
                CheckWinBattle
                DMD "_", CL(FormatScore("120000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
    End Select
    LastSwitchHit = "Target12"
End Sub

'************************
'       Battles
'************************

' This table has 12 main battles, and a final battle
' you may choose any the 12 main battles you want to play
' After completing all 12 battles you play the final battle

' current active battle number is stored in Battle(CurrentPlayer,0)

Sub SelectBattle 'select a new random battle if none is active
    Dim i
    If Battle(CurrentPlayer, 0) = 0 Then
        ' reset the battles that are not finished
        For i = 1 to 12
            If Battle(CurrentPlayer, i) = 2 Then Battle(CurrentPlayer, i) = 0
        Next
        If BattlesWon(CurrentPlayer) = 12 tHEN
            NewBattle = 13:Battle(CurrentPlayer, NewBattle) = 2:StartPreWizardMode '13 battle is the wizard
        Else
            NewBattle = INT(RND * 12 + 1)
            do while Battle(CurrentPlayer, NewBattle) <> 0
                NewBattle = INT(RND * 12 + 1)
            loop
            Battle(CurrentPlayer, NewBattle) = 2
            Light47.State = 2
            UpdateBattleLights
        End iF
    'debug.print "newbatle " & newbattle
    End If
End Sub

' Update the lights according to the battle's state
Sub UpdateBattleLights
    Light11.State = Battle(CurrentPlayer, 1)
    Light12.State = Battle(CurrentPlayer, 2)
    Light9.State = Battle(CurrentPlayer, 3)
    Light10.State = Battle(CurrentPlayer, 4)
    Light7.State = Battle(CurrentPlayer, 5)
    Light8.State = Battle(CurrentPlayer, 6)
    Light002.State = Battle(CurrentPlayer, 6)
    Light5.State = Battle(CurrentPlayer, 7)
    Light001.State = Battle(CurrentPlayer, 7)
    Light6.State = Battle(CurrentPlayer, 8)
    Light1.State = Battle(CurrentPlayer, 9)
    Light2.State = Battle(CurrentPlayer, 12)
    Light4.State = Battle(CurrentPlayer, 11)
    Light3.State = Battle(CurrentPlayer, 10)
End Sub

' Starting a battle means to setup some lights and variables, maybe timers
' Battle lights will always blink during an active battle
Sub StartBattle
    Battle(CurrentPlayer, 0) = NewBattle
    Light47.State = 0:Kicker002.Enabled = 0
    Kicker002.Enabled = 0
    ModeLight. State = 1
    SMTrigger2.Enabled = False
    SMTrigger3.Enabled = False
    PhotoAnimationTimer.Enabled = True
    Trigger002.Enabled = False
    WormSaveLight. state = 2
    BJGreenFade004. State = 0
    Zblocker001.isdropped = 1
    pupMute
    'EnableBallSaver 15 'start a 15 seconds ball save
    Select Case NewBattle
        Case 1         'Astrid = Super Spinners
            DMD CL("SAVE"), CL("ASTRID"), "", eNone, eNone, eNone, 1900, True, ""
            DMD CL("SO"), CL("SHOOT THE SPINNERS"), "", eNone, eNone, eNone, 1900, True, ""
            Light33.State = 2
            Light35.State = 2
            SpinCount = 0
            StartAstridMode
        Case 2 'Wolf = Super Pop Bumpers
            DMD CL("WOLF"), CL("HIT THE POP BUMPERS"), "", eNone, eNone, eNone, 1500, True, ""
            Light55.State = 2
            LightSeqBumpers.Play SeqRandom, 10, , 1000
            SuperBumperHits = 0
            StartWolfMode
        Case 3 'Worm = Ramps
            DMD CL("MODE"), CL("SANDWORM"), "", eNone, eNone, eNone, 1900, True, ""
            DMD CL(""), CL("SHOOT THE RAMPS"), "", eNone, eNone, eNone, 1500, True, ""
            Light36.State = 2
            Light34.State = 2
            RampHits3 = 0
            StartRampWormMode
        Case 4 'Rory = Orbits
            DMD CL("RORY"), CL("SHOOT THE ORBITS"), "", eNone, eNone, eNone, 1500, True, ""
            Light33.State = 2
            Light35.State = 2
            OrbitHits = 0
            StartRoryMode
        Case 5 'Delores = Shoot the lights 2
            DMD CL("MODE"), CL("SOUL SUCKER"), "", eNone, eNone, eNone, 1900, True, ""
            DMD CL("NOW"), CL("SHOOT THE LIGHTS"), "", eNone, eNone, eNone, 1500, True, ""
            Light29.State = 2
            Light30.State = 2
            Light31.State = 2
            Light32.State = 2
            Light33.State = 2
            Light34.State = 2
            Light35.State = 2
            Light36.State = 2
            Light37.State = 2
            StartDeloresMode
        Case 6 'Day O= Shoot the lights 1
            DMD CL("DAYO"), CL("DINNER PARTY"), "", eNone, eNone, eNone, 1900, True, ""
            DMD CL("SO"), CL("SHOOT THE LIGHTS"), "", eNone, eNone, eNone, 1500, True, ""
            Light30.State = 2
            'vpmtimer.addtimer 6100, "StartDance '"
            StartDayO
        Case 7 'Book =  Blue Target Frenzy
            DMD CL("GET"), CL("THE BOOK"), "", eNone, eNone, eNone, 1900, True, ""
            DMD CL("WATCH OUT"), CL("FOR THE"), "", eNone, eNone, eNone, 1900, True, ""
            DMD CL("GHOST"), CL("MAGNETS"), "", eNone, eNone, eNone, 1900, True, ""
            DMD CL("NOW"), CL("SHOOT THE TARGETS"), "", eNone, eNone, eNone, 1500, True, ""
            LightSeqBlueTargets.Play SeqRandom, 10, , 1000
            TargetHits7 = 0
            StartBarbandAdam
        Case 8 'Lydia = Left & Right Targets
            DMD CL("LYDIAS"), CL("DARK ROOM"), "", eNone, eNone, eNone, 1900, True, ""
            DMD CL(""), CL("SHOOT THE TARGETS"), "", eNone, eNone, eNone, 1500, True, ""
            Light31.State = 2
            Light29.State = 2
            TargetHits8 = 0
            StartLydiaMode
        Case 9 'Jeremy = Follow the Lights 1
            DMD CL("MODE"), CL("JEREMY"), "", eNone, eNone, eNone, 1500, True, ""
            DMD CL("SHOOT"), CL("FOR THE GHOST"), "", eNone, eNone, eNone, 1900, True, ""
            FollowTheLights.Enabled = 1
            LightHits9 = 0
            StartJeremyMode
        Case 10 'Rattle = Super Loops
            DMD CL("MODE"), CL("RATTLEJUICE"), "", eNone, eNone, eNone, 1900, True, ""
            DMD CL(""), CL("SHOOT THE LOOPS"), "", eNone, eNone, eNone, 1500, True, ""
            Light33.State = 2
            Light35.State = 2
            Gate2.Open = 1
            Gate3.Open = 1
            loopCount = 0
            StartRattleJuiceMode
        Case 11 'Otho = Follow the Lights 2
            DMD CL("OTHOS"), CL("SEANCE"), "", eNone, eNone, eNone, 1900, True, ""
            DMD CL(""), CL("SHOOT LIT LIGHTS"), "", eNone, eNone, eNone, 1900, True, ""
            StartOtho
            FollowTheLights.Enabled = 1
            LightHits11 = 0
        Case 12 'Inferno = Ramps and Orbits
            'uses the ramphits12 to count the hits
            DMD CL("DANTES"), CL("INFERNO ROOM"), "", eNone, eNone, eNone, 1900, True, ""
            DMD CL("INFERNO"), CL("SHOOT RAMPS ORBITS"), "", eNone, eNone, eNone, 1500, True, ""
            Light36.State = 2
            Light34.State = 2
            RampHits12 = 0
            StartInferno
        Case 13 'Beetlejuice Wizard - the final battle
            DMD CL("WIZARDJUICE"), CL("SHOOT THE JACKPOTS"), "", eNone, eNone, eNone, 1500, True, ""
            'AddMultiball 4
            StartJackpots
            ChangeGi 5
    End Select
End Sub

' check if the battle is completed
Sub CheckWinBattle
    'dim tmp
    'tmp = INT(RND * 7) + 1
    'PlaySound "fx_thunder" & tmp
    DOF 126, DOFPulse
    LightSeqInserts.StopPlay 'stop the light effects before starting again so they don't play too long.
    LightEffect 3
    FlashEffect 3
    'SMTrigger2.Enabled = False
    'SMTrigger3.Enabled = False
    'SMTrigger.Enabled = True
    Select Case NewBattle
        Case 1
            If SpinCount = 100 Then 
               WinBattle
               pupastridend
               DMD "", CL("ASTRID COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
             End if
        Case 2
            If SuperBumperHits = 60 Then 
               WinBattle
               pupwolfend
               DMD "", CL("WOLF COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, "" 
             End if
        Case 3
            If RampHits3 = 6 Then 
               WinBattle
               pupsandwormend
               DMD "", CL("WORM COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, "" 
             End if
        Case 4
            If OrbitHits = 6 Then 
               WinBattle
               puproryend
               DMD "", CL("RORY COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, "" 
             End if
        Case 5
            If Light29.State + Light30.State + Light31.State + Light33.State + Light34.State + Light35.State + Light36.State + Light37.State = 0 Then
               WinBattle
               pupdelend
               DMD "", CL("DEL COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
               FlagTime28.Enabled = True
               FlagTime21.Enabled = False 
             End if 
        Case 6
            If Light29.State + Light30.State + Light31.State + Light32.State + Light33.State + Light34.State + Light35.State + Light36.State + Light37.State = 0 Then
               WinBattle
               pupdayoend
               DMD "", CL("DAYO COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, "" 
             End if  
        Case 7
            If TargetHits7 = 20 Then 
               WinBattle
               pupanbend
               DMD "", CL("BOOK COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
             End if
        Case 8
            If TargetHits8 = 6 Then 
               WinBattle
               puplydiaend
               DMD "", CL("LYDIA COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
             End if
        Case 9
            If LightHits9 = 20 Then
               WinBattle
               pupjerend
               DMD "", CL("JEREMY COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
             End if
        Case 10:
            If loopCount = 6 Then
               WinBattle
               puprattleend
               DMD "", CL("RATTLE COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
             End If
        Case 11
            If LightHits11 = 8 Then
               WinBattle
               DMD "", CL("OTHO COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
               pupothoend
             End if
        Case 12
            If RampHits12 = 10 Then
               WinBattle
               pupdirend
               DMD "", CL("INFERNO COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
             End if
    End Select
End Sub

Sub StopBattle 'called at the end of a ball
    Dim i
    'Modefail
    Battle(CurrentPlayer, 0) = 0
    For i = 0 to 15
        If Battle(CurrentPlayer, i) = 2 Then Battle(CurrentPlayer, i) = 0
    Next
    UpdateBattleLights
    StopBattle2
    NewBattle = 0
End Sub

'called after completing a battle
Sub WinBattle
    Dim tmp
    BattlesWon(CurrentPlayer) = BattlesWon(CurrentPlayer) + 1
    Battle(CurrentPlayer, 0) = 0
    Battle(CurrentPlayer, NewBattle) = 1
    UpdateBattleLights
    FlashEffect 2
    LightEffect 2
    GiEffect 2
    Modewinjuice
    Zblocker001.isdropped = 0
    TurnOffBallSaverr
    SaftyNet
    'EnableBallSaver 1
    KillCallcenterLight.state = 1
    NoTiltLight001.State = 1
    vpmtimer.Addtimer 500, "JackalExit '"
    'DMD "", CL("BATTLE COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, "fx_Explosion01"
    DOF 139, DOFPulse
    tmp = INT(RND * 4)
    Select Case tmp
        Case 0:vpmtimer.addtimer 1500, "PlaySound """" '"
        Case 1:vpmtimer.addtimer 1500, "PlaySound """" '"
        Case 2:vpmtimer.addtimer 1500, "PlaySound """" '"
        Case 3:vpmtimer.addtimer 1500, "PlaySound """" '"
    End Select
    StopBattle2
    NewBattle = 0
    SelectBattle 'automatically select a new battle
    'add a multiball after each 2 won battles
    Select Case BattlesWon(CurrentPlayer)
        Case 3, 6, 9:PlaySound "":vpmtimer.addtimer 9000, "light39.State = 2 '":ToMiniPFKicker001. Enabled = 1:Trigger003. Enabled = True   
    End Select
    'ChangeSong
End Sub

Sub StopBattle2
    'Turn off the bomb lights
    Light29.State = 0
    Light30.State = 0
    Light31.State = 0
    Light32.State = 0
    Light33.State = 0
    Light34.State = 0
    Light35.State = 0
    Light36.State = 0
    Light37.State = 0
    ' stop some timers or reset battle variables
    Select Case NewBattle
        Case 1:SpinCount = 0
        Case 2:Light55.State = 0:LightSeqBumpers.StopPlay:SuperBumperHits = 0
        Case 3, 12:
        Case 4:OrbitHits = 0
        Case 7:LightSeqBlueTargets.StopPlay
        Case 8:
        Case 9, 11:FollowTheLights.Enabled = 0
        Case 10:LoopCount = 0:Gate2.Open = 0:Gate3.Open = 0
        Case 13:ResetBattles:SelectBattle
    End Select
End Sub

Sub ResetBattles
    Dim i, j
    For j = 0 to 4
        BattlesWon(j) = 0
        For i = 0 to 12
            Battle(CurrentPlayer, i) = 0
        Next
    Next
    NewBattle = 0
End Sub

'Extra subs for the battles

Sub LightSeqAllTargets_PlayDone()
    LightSeqAllTargets.Play SeqRandom, 10, , 1000
End Sub

Sub LightSeqBumpers_PlayDone()
    LightSeqBumpers.Play SeqRandom, 10, , 1000
End Sub

Sub LightSeqBlueTargets_PlayDone()
    LightSeqBlueTargets.Play SeqRandom, 10, , 1000
End Sub

' Wizards modes timer
Dim FTLstep:FTLstep = 0

Sub FollowTheLights_Timer
    Light29.State = 0
    Light30.State = 0
    Light31.State = 0
    Light32.State = 0
    Light33.State = 0
    Light34.State = 0
    Light35.State = 0
    Light36.State = 0
    Light37.State = 0
    Select Case Battle(CurrentPlayer, 0)
        Case 9
            Select case FTLstep
                Case 0:FTLstep = 1:Light29.State = 2:GhostM.Roty = 25:GhostM.Y = 1326.666:GhostM.X = 701.3334':Ghost29On
                Case 1:FTLstep = 2:Light30.State = 2:GhostM.Roty = -25:GhostM.Y = 1396:GhostM.X = 164':Ghost30On
                Case 2:FTLstep = 3:Light31.State = 2:GhostM.Roty = -25:GhostM.Y = 1190.667:GhostM.X = 228':Ghost31On
                Case 3:FTLstep = 4:Light32.State = 2:GhostM.Roty = -25:GhostM.Y = 1009.333:GhostM.X = 288':Ghost32On
                Case 4:FTLstep = 5:Light33.State = 2:GhostM.Roty = -25:GhostM.Y = 931.9999:GhostM.X = 165.3334':Ghost33On
                Case 5:FTLstep = 6:Light34.State = 2:GhostM.Roty = 18:GhostM.Y = 1136:GhostM.X = 606.6667':Ghost34On
                Case 6:FTLstep = 7:Light35.State = 2:GhostM.Roty = 20:GhostM.Y = 1104:GhostM.X = 750.6667':Ghost35On
                Case 7:FTLstep = 8:Light36.State = 2:GhostM.Roty = -18:GhostM.Y = 757.3331:GhostM.X = 337.3333':Ghost36On
                Case 8:FTLstep = 0:Light37.State = 2:GhostM.Roty = 0:GhostM.Y = 785.3331:GhostM.X = 437.3334':Ghost37On
            End Select
        Case 11
            FTLstep = INT(RND * 9)
            Select case FTLstep
                Case 0:Light29.State = 2
                Case 1:Light30.State = 2
                Case 2:Light31.State = 2
                Case 3:Light32.State = 2
                Case 4:Light33.State = 2
                Case 5:Light34.State = 2
                Case 6:Light35.State = 2
                Case 7:Light36.State = 2
                Case 8:Light37.State = 2
            End Select
    End Select
End Sub

'**********************
' Power up Jackpot
'**********************
' 30 seconds hurry up with jackpots on the right ramp
' uses variable PowerupHits and the light50

Sub CheckPowerup
    If light50.State = 0 Then
        If PowerupHits MOD 10 = 0 Then
            EnablePowerup
        End If
    End If
End Sub

Sub EnablePowerup
    ' start the timers
    PowerupTimerExpired.Enabled = True
    PowerupSpeedUpTimer.Enabled = True
    ' turn on the light
    Light50.BlinkInterval = 160
    Light50.State = 2
    light43.BlinkInterval = 160
    light43.State = 2
End Sub

Sub PowerupTimerExpired_Timer()
    PowerupTimerExpired.Enabled = False
    ' turn off the light
    Light50.State = 0
    light43.State = 0
End Sub

Sub PowerupSpeedUpTimer_Timer()
    PowerupSpeedUpTimer.Enabled = False
    ' Speed up the blinking
    Light50.BlinkInterval = 80
    Light50.State = 2
    light43.BlinkInterval = 80
    light43.State = 2
End Sub



'*********************************
' Table Options F12 User Options
'*********************************
' Table1.Option arguments are: 
' - option name, minimum value, maximum value, step between valid values, default value, unit (0=None, 1=Percent), an optional array of literal strings

Dim BallsPerGame, UseFlexDMD, OldUseFlex, FlexDMDHighQuality
UseFlexDMD = False 'initialize variable
OldUseFlex = False

Sub Table1_OptionEvent(ByVal eventId)
    Dim x, y

    ' Desktop DMD
    x = Table1.Option("DMD Type", 0, 1, 1, 1, 0, Array("Desktop DMD", "FlexDMD") )
    If UseFlexDMD AND x = 0 Then FlexDMD.Run = False
    If X then UseFlexDMD = True Else UseFlexDMD = False

    ' FlexDMD Quality
    x = Table1.Option("FlexDMD Quality", 0, 1, 1, 1, 0, Array("Low", "High") )
    If x Then FlexDMDHighQuality = True Else FlexDMDHighQuality = False
    If OldUseFlex <> UseFlexDMD Then
        DMD_Init
        If NOT bGameInPlay Then ShowTableInfo
        OldUseFlex = UseFlexDMD 
    End If   

    ' Cabinet rails
    x = Table1.Option("Cabinet Rails", 0, 1, 1, 1, 0, Array("Hide", "Show") )
    For each y in aRails:y.visible = x:next

    ' Side Blades
    x = Table1.Option("Side Blades", 0, 1, 1, 1, 0, Array("Hide", "Show") )
    For each y in aSideBlades:y.SideVisible = x:next

    ' Balls per Game
    x = Table1.Option("Balls per Game", 0, 1, 1, 0, 0, Array("3 Balls", "5 Balls") )
    If x = 1 Then BallsPerGame = 5 Else BallsPerGame = 3

    ' FreePlay
    x = Table1.Option("Free Play", 0, 1, 1, 0, 0, Array("No", "Yes") )
    If x then bFreePlay = True Else bFreePlay = False

End Sub

Sub UpdateLUT
    Select Case LutImage
        Case 0:table1.ColorGradeImage = "LUT0"
        Case 1:table1.ColorGradeImage = "LUT1"
        Case 2:table1.ColorGradeImage = "LUT2"
        Case 3:table1.ColorGradeImage = "LUT3"
        Case 4:table1.ColorGradeImage = "LUT4"
        Case 5:table1.ColorGradeImage = "LUT5"
        Case 6:table1.ColorGradeImage = "LUT6"
        Case 7:table1.ColorGradeImage = "LUT7"
        Case 8:table1.ColorGradeImage = "LUT8"
        Case 9:table1.ColorGradeImage = "LUT9"
        Case 10:table1.ColorGradeImage = "LUT10"
        Case 11:table1.ColorGradeImage = "LUT Warm 0"
        Case 12:table1.ColorGradeImage = "LUT Warm 1"
        Case 13:table1.ColorGradeImage = "LUT Warm 2"
        Case 14:table1.ColorGradeImage = "LUT Warm 3"
        Case 15:table1.ColorGradeImage = "LUT Warm 4"
        Case 16:table1.ColorGradeImage = "LUT Warm 5"
        Case 17:table1.ColorGradeImage = "LUT Warm 6"
        Case 18:table1.ColorGradeImage = "LUT Warm 7"
        Case 19:table1.ColorGradeImage = "LUT Warm 8"
        Case 20:table1.ColorGradeImage = "LUT Warm 9"
        Case 21:table1.ColorGradeImage = "LUT Warm 10"
    End Select
End Sub



'*******************
' Ghost animations
'*******************


Dim GDir
GDir = 5 'this is both the direction, if + goes up, if - goes down, and also the speed

Sub FlagTimeG_Timer
    ghost002.x = ghost002.x + GDir
    If ghost002.x > 700 Then GDir = -5 'goes down
    If ghost002.x < 400 Then GDir = 5
End Sub


Dim GD2ir
GD2ir = 5 'this is both the direction, if + goes up, if - goes down, and also the speed

Sub FlagTimeG2_Timer
    ghost003.x = ghost003.x + GD2ir
    ghost003.x = ghost003.x + GD2ir
    If ghost003.x > 400 Then GD2ir = -5 'goes down
    If ghost003.x < 120 Then GD2ir = 5
End Sub


Dim GD3ir
GD3ir = 5 'this is both the direction, if + goes up, if - goes down, and also the speed

Sub FlagTimeG3_Timer
    ghost001.x = ghost001.x + GD3ir
    If ghost001.x > 894 Then GD3ir = -5 'goes down
    If ghost001.x < 700 Then GD3ir = 5
End Sub


Dim GD4ir
GD4ir = 5 'this is both the direction, if + goes up, if - goes down, and also the speed

Sub FlagTimeG4_Timer
    ghost004.y = ghost004.y + GD4ir
    If ghost004.y > 600 Then GD4ir = -5 'goes down
    If ghost004.y < 400 Then GD4ir = 5
End Sub


'*********************************
' SandWorm Animations and Timers
'*********************************

Dim GFDir
GFDir = 5 'this is both the direction, if + goes up, if - goes down, and also the speed

Sub FlagTime_Timer
    If ShowtimeLight. State =1 Then Exit Sub
    saneworm.Rotx = saneworm.Rotx + GFDir
    If saneworm.Rotx > 18 Then GFDir = -5 'goes down
    If saneworm.Rotx < -10 Then GFDir = 5
    Ltimer.Enabled = True
    Uptimer.Enabled = False 
    Timer001.Enabled = True
End Sub


Dim GFDir2
GFDir2 = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime2_Timer
    If ShowtimeLight. State =1 Then Exit Sub
    saneworm.Rotz = saneworm.Rotz + GFDir2
    If saneworm.Rotz > 26 Then GFDir2 = -5 'goes down
    If saneworm.Rotz < -8 Then GFDir2 = 5
    Ltimer.Enabled = False
    Uptimer.Enabled = True 
    Timer001.Enabled = True
End Sub


Sub Ltimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If ShowtimeLight. State =1 Then Exit Sub
    Ltimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    FlagTime.Enabled = False
    FlagTime2.Enabled = True
End Sub


Sub Uptimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If ShowtimeLight. State =1 Then Exit Sub
    Uptimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    FlagTime.Enabled = True
    FlagTime2.Enabled = False
End Sub


Sub Timer001_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If ShowtimeLight. State =1 Then Exit Sub
    Timer001.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    FlagTime.Enabled = False
    FlagTime2.Enabled = False
    Timer002.Enabled = True
End Sub


Sub Timer002_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If ShowtimeLight. State =1 Then Exit Sub
    Timer002.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    FlagTime.Enabled = False
    FlagTime2.Enabled = False
    Timer001.Enabled = True
End Sub


Sub SandwormDance
    saneworm.visible = 1
    sandworm.visible = 0
    FlagTime.Enabled = True
End Sub
'vpmtimer.addtimer 6100, "SandwormDance '"




'*********************************
' Portal Animations and Timers
'*********************************

Dim PTDir
PTDir = 5 'this is both the direction, if + goes up, if - goes down, and also the speed

Sub FlagTime3_Timer
    Portal.Roty = Portal.Roty + PTDir
    Portal.Rotz = Portal.Rotz + PTDir
    Portal001.Rotz = Portal001.Rotz + PTDir
    Portal002.Rotx = Portal002.Rotx + PTDir
    Portal002.Rotz = Portal002.Rotz + PTDir
    If Portal.Rotz > 18 Then PTDir = -5 'goes down
    If Portal.Roty > 18 Then PTDir = -5 'goes down
    If Portal001.Rotz > 18 Then PTDir = -5 'goes down
    If Portal002.Rotz > 18 Then PTDir = -5 'goes down
    If Portal002.Rotx > 18 Then PTDir = -5 'goes down
End Sub


Sub PortalFlash
    FlashForMs Portal, 1000, 50, 1
    FlashForMs Portal002, 1000, 50, 1
    FlashForMs Portal001, 1000, 51, 0
    'FlashForMs PortalStrike, 1000, 53, 0
    PortalStriking
    PlaySound "Zap"
End Sub


Sub PortalFlash2
    FlashForMs Portal, 1000, 50, 0
    FlashForMs Portal002, 1000, 50, 0
    FlashForMs Portal001, 1000, 51, 0
    'FlashForMs PortalStrike, 1000, 51, 0
    PortalStriking
    PlaySound "Zap"
End Sub


Sub PortalStriking
If Table1.ShowDT = True then
   FlashForMs PortalStrike001, 1000, 51, 0
Else
   FlashForMs PortalStrike, 1000, 51, 0
   End If
End Sub


'*********************************
' Beacon Flasher Animations 
'*********************************

Dim BeaconDir
BeaconDir = 5 'this is both the direction, if + goes up, if - goes down, and also the speed

Sub FlagTime24_Timer
    BeaconFlasher.Rotz = BeaconFlasher.Rotz + BeaconDir
    If BeaconFlasher.Rotz > 18 Then BeaconDir = -5 'goes down
End Sub


'Dim Beacon2Dir
'Beacon2Dir = 5 'this is both the direction, if + goes up, if - goes down, and also the speed

Sub FlagTime31_Timer
    BeaconFlasher001.Rotz = BeaconFlasher001.Rotz + 10
    'If BeaconFlasher001.Rotz > 18 Then Beacon2Dir = -5 'goes down
End Sub


Sub StartAPBeacon
    FlagTime31.Enabled = True
    BeaconFlasher001.visible = 1
End Sub


Sub StopAPBeacon
    FlagTime31.Enabled = False
    BeaconFlasher001.visible = 0
End Sub



'*********************************
' Roulette Wheel Animations 
'*********************************

Dim MWDir
MWDir = 5 'this is both the direction, if + goes up, if - goes down, and also the speed

Sub FlagTime23_Timer
    RouletteWheel.Rotz = RouletteWheel.Rotz + MWDir
    If RouletteWheel.Rotz > 18 Then MWDir = 5 'goes down
End Sub



Sub FlagTime32_Timer
    Wheel002.Rotz = Wheel002.Rotz + 10
End Sub


Dim i29

i29 = 0



Sub MWTimer_timer
    RouletteWheel.ImageA = "MW" &i29
    i29 = (i29 + 1) MOD 13
End Sub


Sub StartMW
    MWTimer.Enabled = True
    'Stars.visible = 1
    vpmtimer.addtimer 200, "RouletteWheel.visible = 1 '"
End Sub


Sub StopMW
    MWTimer.Enabled = False
    RouletteWheel.visible = 0
End Sub



Sub StopRoulette
   ' FlagTime23.Enabled = False
   ' RouletteWheel.visible = 0
End Sub


Sub RWonn
    FlagTime32.Enabled = True
    Wheel001.visible = 1
    Wheel002.visible = 1
End Sub



Sub StartRoulette
    if BJLight.State = 2 then Exit Sub
    StartMW
    StopRouletteTrigger.Enabled = True
End Sub


Sub RouletteExtraBall
    if BJLight.State = 2 then Exit Sub
    RouletteWheel001.visible = 1
    RouletteWheel.visible = 0
    RouletteWheelAward.imageA = "MYS_EXTRABALL"
    FlashForMs RouletteWheelAward, 3000, 120, 0
    vpmtimer.addtimer 3000, "RouletteOff '"
End Sub


Sub RouletteBallSave
    if BJLight.State = 2 then Exit Sub
    RouletteWheel001.visible = 1
    RouletteWheel.visible = 0
    RouletteWheelAward.imageA = "MYS_BALLSAVE"
    FlashForMs RouletteWheelAward, 3000, 120, 0
    vpmtimer.addtimer 3000, "RouletteOff '"
End Sub


Sub RouletteBigPoints
    if BJLight.State = 2 then Exit Sub
    RouletteWheel001.visible = 1
    RouletteWheel.visible = 0
    RouletteWheelAward.imageA = "MYS_BIGPOINTS"
    FlashForMs RouletteWheelAward, 3000, 120, 0
    vpmtimer.addtimer 3000, "RouletteOff '"
End Sub


Sub RouletteBonusX
    if BJLight.State = 2 then Exit Sub
    RouletteWheel001.visible = 1
    RouletteWheel.visible = 0
    RouletteWheelAward.imageA = "MYS_BONUSX"
    FlashForMs RouletteWheelAward, 3000, 120, 0
    vpmtimer.addtimer 3000, "RouletteOff '"
End Sub


Sub RouletteBonusHeld
    if BJLight.State = 2 then Exit Sub
    RouletteWheel001.visible = 1
    RouletteWheel.visible = 0
    RouletteWheelAward.imageA = "MYS_BONUSHELD"
    FlashForMs RouletteWheelAward, 3000, 120, 0
    vpmtimer.addtimer 3000, "RouletteOff '"
End Sub


Sub RouletteBumperValue
    if BJLight.State = 2 then Exit Sub
    RouletteWheel001.visible = 1
    RouletteWheel.visible = 0
    RouletteWheelAward.imageA = "MYS_BUMPERVALUE"
    FlashForMs RouletteWheelAward, 3000, 120, 0
    vpmtimer.addtimer 3000, "RouletteOff '"
End Sub


Sub RouletteExtraBallLit
    if BJLight.State = 2 then Exit Sub
    RouletteWheel001.visible = 1
    RouletteWheel.visible = 0
    RouletteWheelAward.imageA = "MYS_EXTRALIT"
    FlashForMs RouletteWheelAward, 3000, 120, 0
    vpmtimer.addtimer 3000, "RouletteOff '"
End Sub


Sub RouletteExtraPoints
    if BJLight.State = 2 then Exit Sub
    RouletteWheel001.visible = 1
    RouletteWheel.visible = 0
    RouletteWheelAward.imageA = "MYS_EXTRAPOINTS"
    FlashForMs RouletteWheelAward, 3000, 120, 0
    vpmtimer.addtimer 3000, "RouletteOff '"
End Sub


Sub RouletteModeWon
    if BJLight.State = 2 then Exit Sub
    RouletteWheel001.visible = 1
    RouletteWheel.visible = 0
    RouletteWheelAward.imageA = "MYS_MODEWON"
    FlashForMs RouletteWheelAward, 3000, 120, 0
    vpmtimer.addtimer 3000, "RouletteOff '"
End Sub


Sub RouletteOutLanes
    if BJLight.State = 2 then Exit Sub
    RouletteWheel001.visible = 1
    RouletteWheel.visible = 0
    RouletteWheelAward.imageA = "MYS_OUTLANE"
    FlashForMs RouletteWheelAward, 3000, 120, 0
    vpmtimer.addtimer 3000, "RouletteOff '"
End Sub


Sub RoulettePFX
    if BJLight.State = 2 then Exit Sub
    RouletteWheel001.visible = 1
    RouletteWheel.visible = 0
    RouletteWheelAward.imageA = "MYS_PFX"
    FlashForMs RouletteWheelAward, 3000, 120, 0
    vpmtimer.addtimer 3000, "RouletteOff '"
End Sub
    

Sub RouletteOff
     RouletteWheel001.visible = 0
    'FlagTime23.Enabled = False
    RouletteWheel.visible = 0
    StopMW
    'Wheel002.visible = 0
    'Wheel002.Z = 185
End Sub


Sub RWoff
    Wheel001.visible = 0
    Wheel002.visible = 0
    Wheel002.Rotz = 185
    FlagTime32.Enabled = False
End Sub


Sub StopRouletteTrigger_Hit
    RouletteOff
    vpmtimer.addtimer 50, "StopRouletteTrigger.Enabled = False '"
    vpmtimer.addtimer 3000, "RouletteOff '"
End Sub


'vpmtimer.addtimer 3000, "RouletteExtraBall '"
'*********************************
' Dance DayO Animations
'*********************************

Dim DanceDir2
DanceDir2 = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime6_Timer
    BnA.Roty = BnA.Roty + DanceDir2
    If BnA.Roty > -65 Then DanceDir2 = -5 'goes down
    If BnA.Roty < -80 Then DanceDir2 = 5
End Sub


Dim DanceDir3
DanceDir3 = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime7_Timer
    snakehead.Roty = snakehead.Roty + DanceDir3
    snakemouth.Roty = snakemouth.Roty + DanceDir3
    If snakehead.Roty > -5 Then DanceDir3 = -5 'goes down
    If snakehead.Roty < -10 Then DanceDir3 = 5
    If snakemouth.Roty > -5 Then DanceDir3 = -5 'goes down
    If snakemouth.Roty < -10 Then DanceDir3 = 5
End Sub


Dim DanceDir4
DanceDir4 = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime8_Timer
    beetleduckbody.Roty = beetleduckbody.Roty + DanceDir4
    beetleduckhair.Roty = beetleduckhair.Roty + DanceDir4
    If beetleduckbody.Roty > 65 Then DanceDir4 = -5 'goes down
    If beetleduckbody.Roty < 55 Then DanceDir4 = 5
    If beetleduckhair.Roty > 65 Then DanceDir4 = -5 'goes down
    If beetleduckhair.Roty < 55 Then DanceDir4 = 5
End Sub


Sub StopDance
    beetleduckbody.Roty = 55
    beetleduckhair.Roty = 55
    snakehead.Roty = 0
    snakemouth.Roty = 0
    BnA.Roty = -70
    FlagTime6.Enabled = False
    FlagTime7.Enabled = False
    FlagTime8.Enabled = False
End Sub


Sub StartDance
    FlagTime6.Enabled = True
    FlagTime7.Enabled = True
    FlagTime8.Enabled = True
    FlagTime.Enabled = True
    saneworm.visible = 1
    sandworm.visible = 0
End Sub


'*********************************
' Head banging Animations
'*********************************

Dim HeadBangDir
HeadBangDir = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime12_Timer
    snakehead.Rotx = snakehead.Rotx + HeadBangDir
    snakemouth.Rotx = snakemouth.Rotx + HeadBangDir
    If snakehead.Rotx > 95 Then HeadBangDir = -5 'goes down
    If snakehead.Rotx < 90 Then HeadBangDir = 5
    If snakemouth.Rotx > 95 Then HeadBangDir = -5 'goes down
    If snakemouth.Rotx < 90 Then HeadBangDir = 5
End Sub



Dim HeadBangDir2
HeadBangDir2 = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime13_Timer
    sandworm.Rotx = sandworm.Rotx + HeadBangDir2
    If sandworm.Rotx > 115 Then HeadBangDir2 = -5 'goes down
    If sandworm.Rotx < 110 Then HeadBangDir2 = 5
End Sub


Dim HeadBangDir3
HeadBangDir3 = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime15_Timer
    BnA.Rotx = BnA.Rotx + HeadBangDir3
    If BnA.Rotx > 95 Then HeadBangDir3 = -5 'goes down
    If BnA.Rotx < 90 Then HeadBangDir3 = 5
End Sub


Dim HeadBangDir4
HeadBangDir4 = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime16_Timer
    ZombieHand001.Rotx = ZombieHand001.Rotx + HeadBangDir4
    ZombieHand003.Rotx = ZombieHand003.Rotx + HeadBangDir4
    ZombieHand004.Rotx = ZombieHand004.Rotx + HeadBangDir4
    ZombieHand006.Rotx = ZombieHand006.Rotx + HeadBangDir4
    If ZombieHand001.Rotx > 9 Then HeadBangDir4 = -5 'goes down
    If ZombieHand001.Rotx < -1 Then HeadBangDir4 = 5
    If ZombieHand003.Rotx > 9 Then HeadBangDir4 = -5 'goes down
    If ZombieHand003.Rotx < -1 Then HeadBangDir4 = 5
    If ZombieHand004.Rotx > 9 Then HeadBangDir4 = -5 'goes down
    If ZombieHand004.Rotx < -1 Then HeadBangDir4 = 5
    If ZombieHand006.Rotx > 9 Then HeadBangDir4 = -5 'goes down
    If ZombieHand006.Rotx < -1 Then HeadBangDir4 = 5
End Sub


Dim HeadBangDir5
HeadBangDir5 = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime17_Timer
    ZombieHand002.Rotx = ZombieHand002.Rotx + HeadBangDir5
    ZombieHand005.Rotx = ZombieHand005.Rotx + HeadBangDir5
    If ZombieHand002.Rotx > 4 Then HeadBangDir5 = -5 'goes down
    If ZombieHand002.Rotx < -9 Then HeadBangDir5 = 5
    If ZombieHand005.Rotx > 4 Then HeadBangDir5 = -5 'goes down
    If ZombieHand005.Rotx < -9 Then HeadBangDir5 = 5
End Sub


Dim HeadBangDir6
HeadBangDir6 = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime18_Timer
    beetleduckbody.Rotx = beetleduckbody.Rotx + HeadBangDir6
    beetleduckhair.Rotx = beetleduckhair.Rotx + HeadBangDir6
    If beetleduckbody.Rotx > 115 Then HeadBangDir6 = -5 'goes down
    If beetleduckbody.Rotx < 105 Then HeadBangDir6 = 5
    If beetleduckhair.Rotx > 115 Then HeadBangDir6 = -5 'goes down
    If beetleduckhair.Rotx < 105 Then HeadBangDir6 = 5
End Sub




'*********************************
' Del Animations
'*********************************

Dim DelDir
DelDir = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime21_Timer
    DEL.z = DEL.z + DelDir
    If DEL.z > 150 Then DelDir = -5 'goes down
    If DEL.z < 140 Then DelDir = 5
End Sub


Dim DelEndDir
DelEndDir = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime30_Timer
    vpmtimer.addtimer 2500, "FlagTime30.Enabled = False '"
    DEL.z = DEL.z + DelEndDir
    If DEL.z > 150 Then DelEndDir = -5 'goes down
End Sub




Dim BatDir2
BatDir2 = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime22_Timer
    GhostM.z = GhostM.z + BatDir2
    If GhostM.z > 70 Then BatDir2 = -5 'goes down
    If GhostM.z < 50 Then BatDir2 = 5
End Sub



'*********************************
' WizardJuice Animations
'*********************************


Dim WizJuiceDir
WizJuiceDir = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime25_Timer
    beetlejuice001.z = beetlejuice001.z + WizJuiceDir
    If beetlejuice001.z < -80 Then WizJuiceDir = 5
End Sub


Dim WizJuice2Dir
WizJuice2Dir = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime26_Timer
    beetlejuice002.z = beetlejuice002.z + WizJuice2Dir
    If beetlejuice002.z > 80 Then WizJuice2Dir = -5 'goes down
    If beetlejuice002.z < 70 Then WizJuice2Dir = 5
End Sub


Dim WizJuice3Dir
WizJuice3Dir = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime27_Timer
    beetlejuice003.z = beetlejuice003.z + WizJuice3Dir
    If beetlejuice003.z > 70 Then WizJuice3Dir = -5 'goes down
End Sub


Dim WizwormDir
WizwormDir = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime28_Timer
    vpmtimer.addtimer 5000, "FlagTime28.Enabled = False '"
    vpmtimer.addtimer 6000, "FlagTime27.Enabled = True '"
    vpmtimer.addtimer 6000, "FlagTime29.Enabled = True '"
    vpmtimer.addtimer 6000, "FlagTime30.Enabled = True '"
    WizWorm.visible = 1
    beetlejuice002.visible = 0
    WizWorm.z = WizWorm.z + WizwormDir
    If WizWorm.z < 300 Then WizwormDir = -5
    If WizWorm.z < 200 Then WizwormDir = 5
End Sub


Dim Wizworm2Dir
Wizworm2Dir = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime29_Timer
    vpmtimer.addtimer 1900, "FlagTime29.Enabled = False '"
    vpmtimer.addtimer 2000, "WizWorkBack '"
    vpmtimer.addtimer 3000, "WizBeetleback '"
    vpmtimer.addtimer 2500, "FlagTime27.Enabled = False '"
    WizWorm.z = WizWorm.z + Wizworm2Dir
    If WizWorm.z < 300 Then Wizworm2Dir = -5
End Sub


Sub WizWorkBack
    WizWorm.z = -100
    WizWorm.visible = 0
End Sub


Sub WizBeetleback
    beetlejuice003.z = 70
    beetlejuice003.visible = 0
    DEL.z = 140
    DEL.visible = 0
End Sub




'*********************************
' Camera Animations
'*********************************
Dim CamDir
CamDir = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime14_Timer
    camera.z = camera.z + CamDir
    If camera.z > 75 Then CamDir = -5 'goes down
    If camera.z < 65 Then CamDir = 5
End Sub


'*********************************
' HandBook Animations
'*********************************

Dim BookDir
BookDir = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime9_Timer
    HandBook.z = HandBook.z + BookDir
    If HandBook.z > 75 Then BookDir = -5 'goes down
    If HandBook.z < 65 Then BookDir = 5
End Sub


Dim BookDir2
BookDir2 = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime10_Timer
    BnA.z = BnA.z + BookDir2
    If BnA.z > 45 Then BookDir2 = -5 'goes down
    If BnA.z < 35 Then BookDir2 = 5
End Sub


'*********************************
' Hammer Animations
'*********************************

Dim HammerDir
HammerDir = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime11_Timer
    Hammer.Rotz = Hammer.Rotz + HammerDir
    If Hammer.Rotz > -1 Then HammerDir = -5 'goes down
    If Hammer.Rotz < -40 Then HammerDir = 5
    HighSrtiker004.visible = 0
    SwingTimer.Enabled = True
End Sub


Sub StopHammer
    FlagTime11.Enabled = False
    HighSrtiker004.visible = 1
    Hammer.visible = 0
    Hammer.Rotz = 0
End Sub

Sub RightRampHammer_Hit
    FlagTime11.Enabled = True
    Hammer.visible = 1
    PlaySound "Mini High Striker"
    HSFlash
End Sub


Sub RightOrbitHammer_Hit
    FlagTime11.Enabled = True
    Hammer.visible = 1
    PlaySound "Mini High Striker"
    HSFlash
End Sub


Sub RightOrbitHammerOn_Hit
    If Light35.State = 2 Then
    RightOrbitHammer.Enabled = True
    End If
    If Light35.State = 0 Then
    RightOrbitHammer.Enabled = False
End If
End Sub


Sub RightRampHammerOn_Hit
    If Light34.State = 2 Then
    RightRampHammer.Enabled = True
    End If
    If Light34.State = 0 Then
    RightRampHammer.Enabled = False
End If
End Sub


Sub LeftRampHammer_Hit
    FlagTime11.Enabled = True
    Hammer.visible = 1
    PlaySound "Mini High Striker"
End Sub


Sub LeftOrbitHammer_Hit
    FlagTime11.Enabled = True
    Hammer.visible = 1
    PlaySound "Mini High Striker"
End Sub


Sub LeftRampHammerOn_Hit
    If Light36.State = 2 Then
    LeftRampHammer.Enabled = True
    End If
    If Light36.State = 0 Then
    LeftRampHammer.Enabled = False
End If
End Sub


Sub LeftOrbitHammerOn_Hit
    If Light33.State = 2 Then
    LeftOrbitHammer.Enabled = True
    End If
    If Light33.State = 0 Then
    LeftOrbitHammer.Enabled = False
End If
End Sub


Sub SwingTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    SwingTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    StopHammer
End Sub


Sub HSFlash
    HSLightSeq.UpdateInterval = 10
    HSLightSeq.Play SeqRandom, 50, , 1000
    FlagTime11.Enabled = True
    Hammer.visible = 1
    PlaySound "Mini High Striker"
End Sub

Sub HSAttrackLights
    HSLight001.State = 2
    HSLight002.State = 2
    HSLight003.State = 2
    HSLight004.State = 2
    HSLight005.State = 2
End Sub



Sub HSAttrackLightsStop
    HSLight001.State = 0
    HSLight002.State = 0
    HSLight003.State = 0
    HSLight004.State = 0
    HSLight005.State = 0
End Sub



'*********************************
' Snake and Rattle Animations
'*********************************

Dim SnakePos

	Sub SnakeShake()
		SnakePos = 3
		SnakeShakeTimer.Enabled = True
	End Sub

	Sub SnakeShakeTimer_Timer()
		snakehead.RotY = SnakePos
        snakemouth.RotY = SnakePos
        snakeRattler.RotZ = SnakePos
        If SnakePos <= 0.1 AND SnakePos >= -0.1 Then Me.Enabled = False:Exit Sub
		If SnakePos < 0 Then
			SnakePos = ABS(SnakePos)- 0.1
		Else
			SnakePos = - SnakePos + 0.1
		End If
	End Sub


Sub SnakeShakeTrigger001_Hit
    SnakeShake
    PlaySound "Rattlesnake"
End Sub


Sub SnakeShakeTrigger002_Hit
    SnakeShake
    PlaySound "Rattlesnake"
End Sub


Dim SnakeDir
SnakeDir = 5 'this is both the direction, if + goes left, if - goes down, and also the speed

Sub FlagTime19_Timer
    snakehead.Roty = snakehead.Roty + SnakeDir
    snakemouth.Roty = snakemouth.Roty + SnakeDir
    If snakehead.Roty > -1 Then SnakeDir = -5 'goes down
    If snakehead.Roty < -17 Then SnakeDir = 5
    If snakemouth.Roty > -1 Then SnakeDir = -5 'goes down
    If snakemouth.Roty < -17 Then SnakeDir = 5
End Sub



'*********************************
' Sandworm Shake Animations
'*********************************

Dim WormPos

	Sub WormShake()
		WormPos = 3
		WormShakeTimer.Enabled = True
	End Sub

	Sub WormShakeTimer_Timer()
		sandworm.RotZ = WormPos
        If WormPos <= 0.1 AND WormPos >= -0.1 Then Me.Enabled = False:Exit Sub
		If WormPos < 0 Then
			WormPos = ABS(WormPos)- 0.1
		Else
			WormPos = - WormPos + 0.1
		End If
	End Sub

Sub WormShakeTrigger_Hit
    WormShake
    PlayMonsterScream
End Sub

'*********************************
' Zombie Hand Animations
'*********************************

Dim Zombie1Pos

	Sub Zombie1Shake()
		Zombie1Pos = 3
		ZombieShakeTimer001.Enabled = True
	End Sub

	Sub ZombieShakeTimer001_Timer()
		ZombieHand006.RotY = Zombie1Pos
        If Zombie1Pos <= 0.1 AND Zombie1Pos >= -0.1 Then Me.Enabled = False:Exit Sub
		If Zombie1Pos < 0 Then
			Zombie1Pos = ABS(Zombie1Pos)- 0.1
		Else
			Zombie1Pos = - Zombie1Pos + 0.1
		End If
	End Sub


Sub ZombieShakeTrigger001_Hit
    Zombie1Shake
End Sub


Sub ZombieShakeTrigger008_Hit
    Zombie1Shake
End Sub


Dim Zombie2Pos

	Sub Zombie2Shake()
		Zombie2Pos = 3
		ZombieShakeTimer002.Enabled = True
	End Sub

	Sub ZombieShakeTimer002_Timer()
		ZombieHand001.RotY = Zombie2Pos
        ZombieHand002.RotY = Zombie2Pos
        If Zombie2Pos <= 0.1 AND Zombie2Pos >= -0.1 Then Me.Enabled = False:Exit Sub
		If Zombie2Pos < 0 Then
			Zombie2Pos = ABS(Zombie2Pos)- 0.1
		Else
			Zombie2Pos = - Zombie2Pos + 0.1
		End If
	End Sub


Sub ZombieShakeTrigger002_Hit
    Zombie2Shake
End Sub


Sub ZombieShakeTrigger007_Hit
    Zombie2Shake
End Sub


Dim Zombie3Pos

	Sub Zombie3Shake()
		Zombie3Pos = 3
		ZombieShakeTimer003.Enabled = True
	End Sub

	Sub ZombieShakeTimer003_Timer()
		ZombieHand003.RotY = Zombie3Pos
        ZombieHand004.RotY = Zombie3Pos
        If Zombie3Pos <= 0.1 AND Zombie3Pos >= -0.1 Then Me.Enabled = False:Exit Sub
		If Zombie3Pos < 0 Then
			Zombie3Pos = ABS(Zombie3Pos)- 0.1
		Else
			Zombie3Pos = - Zombie3Pos + 0.1
		End If
	End Sub


Sub ZombieShakeTrigger003_Hit
    Zombie3Shake
End Sub


Sub ZombieShakeTrigger006_Hit
    Zombie3Shake
End Sub


Dim Zombie4Pos

	Sub Zombie4Shake()
		Zombie4Pos = 3
		ZombieShakeTimer004.Enabled = True
	End Sub

	Sub ZombieShakeTimer004_Timer()
		ZombieHand005.RotY = Zombie4Pos
        If Zombie4Pos <= 0.1 AND Zombie4Pos >= -0.1 Then Me.Enabled = False:Exit Sub
		If Zombie4Pos < 0 Then
			Zombie4Pos = ABS(Zombie4Pos)- 0.1
		Else
			Zombie4Pos = - Zombie4Pos + 0.1
		End If
	End Sub


Sub ZombieShakeTrigger004_Hit
    Zombie4Shake
End Sub


Sub ZombieShakeTrigger005_Hit
    Zombie4Shake
End Sub


Sub ZombieShakeTrigger009_Hit
    Zombie4Shake
End Sub


Sub ZombieShakeTrigger010_Hit
    Zombie4Shake
End Sub


Sub ZombieShakeTrigger011_Hit
    Zombie4Shake
End Sub




'*********************************
' Big Ghost Animations
'*********************************

Dim GhostPos

	Sub GhostShake()
		GhostPos = 3
		GhostShakeTimer.Enabled = True
	End Sub

	Sub GhostShakeTimer_Timer()
		GhostM.RotY = GhostPos
        If GhostPos <= 0.1 AND GhostPos >= -0.1 Then Me.Enabled = False:Exit Sub
		If GhostPos < 0 Then
			GhostPos = ABS(GhostPos)- 0.1
		Else
			GhostPos = - GhostPos + 0.1
		End If
	End Sub




'*********************************
' Disco BAll Animations
'*********************************


Sub FlagTime20_Timer
    DiscoBall.Rotz = DiscoBall.Rotz + 10
    DiscoLight.Rotz = DiscoLight.Rotz + 10
End Sub


'***************************************************************************************************
' Showtime Kicker (Kicker that feeds to the Sandworm) Triggers and Timers That allow modes to Start
'***************************************************************************************************

Sub Trigger002_Hit
    If Battle(CurrentPlayer, 0) = 0 Then
    'saneworm.visible = 0
    'sandworm.visible = 1
    Zblocker001.isdropped = 0
    Kicker002.Enabled = 1
   End If
   if BJLight.state = 2 Then
   Kicker002.Enabled = 0
   Zblocker001.isdropped = 1
   End If
   If ModeLight. State = 1 Then
   Kicker002.Enabled = 0
 End If
End Sub




Sub SMTimer001_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    SMTimer001.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    SMTrigger.Enabled = False
    SMTrigger2.Enabled = True
End Sub


Sub SMTimer002_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    SMTimer002.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    SMTrigger2.Enabled = False
    SMTrigger3.Enabled = True
End Sub


Sub SMTrigger_Hit
    SMTimer001.Enabled = True
End Sub


Sub SMTrigger2_Hit
    SMTimer002.Enabled = True
End Sub


Sub SMTrigger3_Hit
    ShowtimeLight3. State = 0
End Sub





Sub Kicker002_Hit
    StopSound quote
    PlayMonsterScream
    BJGreenFade004. State = 0
    WormSave001.visible = 1
    Trigger002.Enabled = False
    sandworm.visible = 0
    WormSave001.y = 630.6323
    vpmtimer.addtimer 4000, "ModeKickit '"
    vpmtimer.addtimer 4000, "WormSave001.visible = 0 '"
    vpmtimer.addtimer 1800, "MoveHimBack '"
    Showtime
    WormShakeTrigger.Enabled = False
    If  ShowtimeLight3. State = 1 Then
    StartBattle
    StopSound MonsterScream
    Portal.visible = 0
    Portal002.visible = 0
    ShowtimeLight. State = 0
    Light47.State = 0
    End If
End Sub


Sub Kickitagain
    Kicker001.CreateBall:Kicker003.Enabled = 0
End Sub

Sub ModeKickit
    Kicker003.DestroyBall:
    vpmtimer.addtimer 1000, "Kickitagain '"
    vpmtimer.addtimer 1000, "sandworm.visible = 1 '"
End Sub


Sub MoveHimBack
    Kicker002.DestroyBall:
    WormSave001.y = 504.6323
    Kicker003.CreateBall:Kicker002.Enabled = 0
end Sub





Sub Timer003_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    Timer003.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    Kicker001.Kick 100,9:Kicker002.Enabled = 0
End Sub



Sub Showtime
    If ShowtimeLight. State = 1 Then
    barbshowtime1
    delshowtime1
    astridshowtime1
    roryshowtime1
    wolfshowtime1
    dinnershowtime1
    othoshowtime1
    jershowtime1
    lydiashowtime1
    sandwormshowtime1
    infernoshowtime1
    rattleshowtime1
    vpmtimer.addtimer 5900, "ShowtimeKick '"
    vpmtimer.addtimer 5900, "BJGreenFade004. State = 2 '"
    End If
    If ShowtimeLight2. State = 1 Then
    barbshowtime2
    delshowtime2
    astridshowtime2
    roryshowtime2
    wolfshowtime2
    dinnershowtime2
    othoshowtime2
    jershowtime2
    Lydiashowtime2
    sandwormshowtime2
    infernoshowtime2
    rattleshowtime2
    vpmtimer.addtimer 6100, "ShowtimeKick2 '"
    vpmtimer.addtimer 6100, "BJGreenFade004. State = 2 '"
    End If
    If ShowtimeLight3. State = 1 Then
    vpmtimer.addtimer 6000, "CloseDoor '"
    End If
End Sub


Sub ShowtimeKick
    Kicker001.Kick 205,9:Kicker002.Enabled = 1
    Trigger002.Enabled = True
    ShowtimeLight. State = 0
    ShowtimeLight2. State = 1
    WormShakeTrigger.Enabled = True
    EnableBallSaver 4
End Sub


Sub ShowtimeKick2
    Kicker001.Kick 205,9:Kicker002.Enabled = 1
    Trigger002.Enabled = True
    ShowtimeLight2. State = 0
    ShowtimeLight3. State = 1
    WormShakeTrigger.Enabled = True
    EnableBallSaver 4
End Sub


Sub ShowtimeKick3
    Kicker001.Kick 205,9:Kicker002.Enabled = 0
    Trigger002.Enabled = True
    WormShakeTrigger.Enabled = True
    BJGreenFade004. State = 0
End Sub




'************************
'End of Mode Kickers
'************************

Sub EndOfModeKicker001_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker001.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker002_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker002.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker003_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker003.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker004_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker004.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker005_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker005.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker006_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker006.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker007_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker007.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker008_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker008.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker009_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker009.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker010_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker010.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker011_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker011.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker012_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker012.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker013_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker013.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker014_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker014.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub EndOfModeKicker015_Hit
    HouseGate.Open = False
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    EndOfModeKicker015.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub



Sub EndOfModeTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    EndOfModeTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    EndOfModeOff
    OpenHouseGate
    pupBGmusicrestart
    vpmtimer.Addtimer 500, "JackalExit '"
    vpmtimer.addtimer 1500, "StartTheGame '"
    Zblocker.isdropped = 1
    Zblocker001.isdropped = 0
    ZombieHand007.visible = 0
    EndOfModeFlasher.State =0
    ModeLight. State = 0
    KillCallcenterLight.state = 0
    NoTiltLight001.State = 0
    FlagTime24.Enabled = False
    vpmtimer.addtimer 3000, "PreWizKickerTrigger001.Enabled = False '"
    vpmtimer.addtimer 3000, "PreWizKicker001.Enabled = 0 '"
    KillDelMode
End Sub


Sub EndOfModeOn
    if wizfinishedLight. State = 1 Then Exit Sub
    EndOfModeKicker001.Enabled = 1
    EndOfModeKicker002.Enabled = 1
    EndOfModeKicker003.Enabled = 1
    EndOfModeKicker004.Enabled = 1
    EndOfModeKicker005.Enabled = 1
    EndOfModeKicker006.Enabled = 1
    EndOfModeKicker007.Enabled = 1
    EndOfModeKicker008.Enabled = 1
    EndOfModeKicker009.Enabled = 1
    EndOfModeKicker010.Enabled = 1
    EndOfModeKicker011.Enabled = 1
    EndOfModeKicker012.Enabled = 1
    EndOfModeKicker013.Enabled = 1
    EndOfModeKicker014.Enabled = 1
    EndOfModeKicker015.Enabled = 1
End Sub


Sub EndOfModeOff
    EndOfModeKicker001.Enabled = 0
    EndOfModeKicker002.Enabled = 0
    EndOfModeKicker003.Enabled = 0
    EndOfModeKicker004.Enabled = 0
    EndOfModeKicker005.Enabled = 0
    EndOfModeKicker006.Enabled = 0
    EndOfModeKicker007.Enabled = 0
    EndOfModeKicker008.Enabled = 0
    EndOfModeKicker009.Enabled = 0
    EndOfModeKicker010.Enabled = 0
    EndOfModeKicker011.Enabled = 0
    EndOfModeKicker012.Enabled = 0
    EndOfModeKicker013.Enabled = 0
    EndOfModeKicker014.Enabled = 0
    EndOfModeKicker015.Enabled = 0
End Sub



Sub OpenHouseGate
    HouseGate.Open = True
End Sub




Sub HGateTrigger_Hit
    'HouseGate.Open = 0
    'vpmtimer.addtimer 6500, "OpenHouseGate '"
End Sub



Sub PreWizKickerTrigger_Hit
    PreWizKicker.Enabled = 1
End Sub


Sub PreWizKickerTrigger001_Hit
    PreWizKicker001.Enabled = 1
End Sub


Sub PreWizKicker_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    PreWizKicker.DestroyBall:
    PreWizKickOut.CreateBall:
    PreWizKickOut.Kick 100, a
End Sub


Sub PreWizKicker001_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    PreWizKicker001.DestroyBall:
    PreWizKickOut001.CreateBall:
    PreWizKickOut001.Kick 100, a
End Sub


'************************
'No MB Kickers
'************************

Sub NoMBKicker001_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    NoMBKicker001.DestroyBall:
    NoMBKicker006.CreateBall:NoMBKicker006.Enabled = 0
    NoMBKicker006.Kick 100, a
End Sub


Sub NoMBKicker002_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    NoMBKicker002.DestroyBall:
    NoMBKicker006.CreateBall:NoMBKicker006.Enabled = 0
    NoMBKicker006.Kick 100, a
End Sub


Sub NoMBKicker003_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    NoMBKicker003.DestroyBall:
    NoMBKicker006.CreateBall:NoMBKicker006.Enabled = 0
    NoMBKicker006.Kick 100, a
End Sub


Sub NoMBKicker004_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    NoMBKicker004.DestroyBall:
    NoMBKicker006.CreateBall:NoMBKicker006.Enabled = 0
    NoMBKicker006.Kick 100, a
End Sub


Sub NoMBKicker005_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    NoMBKicker005.DestroyBall:
    NoMBKicker006.CreateBall:NoMBKicker006.Enabled = 0
    NoMBKicker006.Kick 100, a
End Sub


Sub NoMBKicker009_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    NoMBKicker009.DestroyBall:
    NoMBKicker006.CreateBall:NoMBKicker006.Enabled = 0
    NoMBKicker006.Kick 100, a
End Sub


Sub NoMBKicker010_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    NoMBKicker010.DestroyBall:
    NoMBKicker006.CreateBall:NoMBKicker006.Enabled = 0
    NoMBKicker006.Kick 100, a
End Sub


Sub NoMBKicker011_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    NoMBKicker011.DestroyBall:
    NoMBKicker006.CreateBall:NoMBKicker006.Enabled = 0
    NoMBKicker006.Kick 100, a
End Sub


Sub NoMBKicker012_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    NoMBKicker012.DestroyBall:
    NoMBKicker006.CreateBall:NoMBKicker006.Enabled = 0
    NoMBKicker006.Kick 100, a
End Sub


Sub NoMBKicker013_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    NoMBKicker013.DestroyBall:
    NoMBKicker006.CreateBall:NoMBKicker006.Enabled = 0
    NoMBKicker006.Kick 100, a
End Sub


Sub NoMBKOn
    NoMBKicker001.Enabled = 1
    NoMBKicker002.Enabled = 1
    NoMBKicker003.Enabled = 1
    NoMBKicker004.Enabled = 1
    NoMBKicker005.Enabled = 1
    NoMBKicker009.Enabled = 1
    NoMBKicker010.Enabled = 1
    NoMBKicker011.Enabled = 1
    NoMBKicker012.Enabled = 1
    NoMBKicker013.Enabled = 1
End Sub


Sub NoMBKOff
    NoMBKicker001.Enabled = 0
    NoMBKicker002.Enabled = 0
    NoMBKicker003.Enabled = 0
    NoMBKicker004.Enabled = 0
    NoMBKicker005.Enabled = 0
    NoMBKicker009.Enabled = 0
    NoMBKicker010.Enabled = 0
    NoMBKicker011.Enabled = 0
    NoMBKicker012.Enabled = 0
    NoMBKicker013.Enabled = 0
End Sub

'NoMBKOn
'vpmtimer.addtimer 25000, "NoMBKOff '"
 'NoMBKOn


'********************************************************
' Special Drain, Mode Won, Mode Faild and Tilt Functions
'********************************************************

Sub SpecialDrain
    pupdrain
    CloseDoor
    puptopperbase
    pupfulldmdbase
    WormSaver
    StopSound quote
    StopSound Demons
    BJGreenFade004. State = 0
    Zblocker001.isdropped = 0
    Counter.Image = "counter0"
    DEL.visible = 0
    WormSaveLight. state = 0
    Trigger002.Enabled = True
    SMTrigger.Enabled = True
    SMTrigger2.Enabled = False
    SMTrigger3.Enabled = False
    SMTimer001.Enabled = False
    SMTimer002.Enabled = False
    SMTimer003.Enabled = False
    Kicker002.Enabled = 1
    ShowtimeLight. State = 1
    ShowtimeLight2. State = 0
    ShowtimeLight3. State = 0
    saneworm.visible = 0
    sandworm.visible = 1
    ghost001.visible = 0
    ghost002.visible = 0
    ghost003.visible = 0
    ghost004.visible = 0
    beetlejuice002.visible = 0
    beetlejuice.visible = 1
    table1.ColorGradeImage = "LUT0" 'This changes the LUTImage after certian modes if you want another default Lut change the number 0-10
    FlagTimeG.Enabled = False
    FlagTimeG2.Enabled = False
    FlagTimeG3.Enabled = False
    FlagTimeG4.Enabled = False
    FlagTime25.Enabled = False
    FlagTime26.Enabled = False
    OrthoHouseTrigger.Enabled = False
    Zblocker.isdropped = 1
    ZombieHand007.visible = 0
    LuttTrigger.Enabled = True
    MusicRestartTrigger.Enabled = True
    beetlejuice.Image = "beetlejuiceM"
    ModeLight. State = 0
    wizfinishedLight.State = 0
    pupMute
    StopBarbandAdam
    StopDance
    ChangeGi white
    ChangeGIIntensity 1
    GlowBallAllOff
    StopRampWormMode
    StopOthoMode
    StopHeadbang
    StopRattleJuice
    StopInferno
    StopDeloresMode
    StopWoldMode
    StopRoryMode
    StopJeremyMode
    StopDayO
    Stopastridandlydia
    AllSignLightsCabStop
    AllSignLightsDTStop
End Sub


Sub SpecialTilt
    pupbase
    CloseDoor
    puptopperbase
    pupfulldmdbase
    WormSaver
    StopSound quote
    StopSound Demons
    BJGreenFade004. State = 0
    Zblocker001.isdropped = 0
    Counter.Image = "counter0"
    DEL.visible = 0
    WormSaveLight. state = 0
    Trigger002.Enabled = True
    SMTrigger.Enabled = True
    SMTrigger2.Enabled = False
    SMTrigger3.Enabled = False
    SMTimer001.Enabled = False
    SMTimer002.Enabled = False
    SMTimer003.Enabled = False
    Kicker002.Enabled = 1
    ShowtimeLight. State = 1
    ShowtimeLight2. State = 0
    ShowtimeLight3. State = 0
    saneworm.visible = 0
    sandworm.visible = 1
    ghost001.visible = 0
    ghost002.visible = 0
    ghost003.visible = 0
    ghost004.visible = 0
    beetlejuice002.visible = 0
    beetlejuice.visible = 1
    table1.ColorGradeImage = "LUT0" 'This changes the LUTImage after certian modes if you want another default Lut change the number 0-10
    FlagTimeG.Enabled = False
    FlagTimeG2.Enabled = False
    FlagTimeG3.Enabled = False
    FlagTimeG4.Enabled = False
    FlagTime25.Enabled = False
    FlagTime26.Enabled = False
    OrthoHouseTrigger.Enabled = False
    Zblocker.isdropped = 1
    ZombieHand007.visible = 0
    LuttTrigger.Enabled = True
    MusicRestartTrigger.Enabled = True
    beetlejuice.Image = "beetlejuiceM"
    ModeLight. State = 0
    wizfinishedLight.State = 0
    pupMute
    StopBarbandAdam
    StopDance
    ChangeGi white
    ChangeGIIntensity 1
    GlowBallAllOff
    StopRampWormMode
    StopOthoMode
    StopHeadbang
    StopRattleJuice
    StopInferno
    StopDeloresMode
    StopWoldMode
    StopRoryMode
    StopJeremyMode
    StopDayO
    Stopastridandlydia
    AllSignLightsCabStop
    AllSignLightsDTStop
End Sub


Sub LuttTrigger_Hit
    table1.ColorGradeImage = "LUT4"
    SignLightss
    OpenDoor
    BJGreenFade004. State = 2
    vpmtimer.addtimer 250, "LutTriggerOff '"
End Sub


Sub LutTriggerOff
    LuttTrigger.Enabled = False
End Sub
    


Sub Modewinjuice
    pupMute
    puptopperbase
    OpenDoor
    StopSound quote
    StopSound Demons
    BJGreenFade004. State = 2
    Trigger002.Enabled = False
    SMTrigger.Enabled = True
    SMTrigger2.Enabled = False
    SMTrigger3.Enabled = False
    SMTimer001.Enabled = False
    SMTimer002.Enabled = False
    SMTimer003.Enabled = False
    Kicker002.Enabled = 0
    ShowtimeLight. State = 0
    ShowtimeLight2. State = 0
    ShowtimeLight3. State = 0
    saneworm.visible = 0
    sandworm.visible = 1
    ghost001.visible = 0
    ghost002.visible = 0
    ghost003.visible = 0
    ghost004.visible = 0
    table1.ColorGradeImage = "LUT4" 'This changes the LUTImage after certian modes if you want another default Lut change the number 0-10
    FlagTimeG.Enabled = False
    FlagTimeG2.Enabled = False
    FlagTimeG3.Enabled = False
    FlagTimeG4.Enabled = False
    OrthoHouseTrigger.Enabled = False
    EndOfModeTimer.Enabled = True
    beetlejuice.Image = "beetlejuiceM"
    vpmtimer.addtimer 9000, "EndOfModeLight '"
    WormSaveLight. state = 0
    PreWizKickerTrigger001.Enabled = True
    WormSaver
    EndOfModeOn
    StopDance
    ChangeGi white
    ChangeGIIntensity 1
    GlowBallAllOff
    StopBarbandAdam
    StopRampWormMode
    StopOthoMode
    StopHeadbang
    StopRattleJuice
    StopInferno
    StopDeloresMode
    StopWoldMode
    StopRoryMode
    StopJeremyMode
    StopDayO
    Stopastridandlydia
    Glowball001Drain
End Sub



'****************************
'End of Game Functions
'****************************

Sub SpecialEndOfGame
    SignLightss
    HSAttrackLights
    pupMute
    pupgameover
    MusicRestartTrigger.Enabled = False
    LuttTrigger.Enabled = False
    DayoLight. State =1
    ColorChangeTimer001.Enabled = True
End Sub



'********************************
'Score Tally Effects after Drain
'********************************

Sub TurnOffBallSaverr
    if BJLight. State = 1 Then Exit Sub
    EnableBallSaver 1
End Sub


Sub EndOfModeLight
    EndOfModeFlasher.State =2
    FlagTime24.Enabled = True
End Sub


Sub Scoretally1
    LightSeqFlasher.UpdateInterval = 10
    LightSeqFlasher.Play SeqBlinking, , 10, 10
    LightSeqGi.UpdateInterval = 10
    LightSeqGi.Play SeqBlinking, , 15, 10
    ChangeGi green
End Sub


Sub Scoretally2
    LightSeqFlasher.UpdateInterval = 10
    LightSeqFlasher.Play SeqRandom, 50, , 1000
    LightSeqGi.UpdateInterval = 10
    LightSeqGi.Play SeqRandom, 50, , 1000
    ChangeGi purple
End Sub


Sub Scoretally3
    LightSeqGi.UpdateInterval = 10
    LightSeqGi.Play SeqBlinking, , 15, 10
    LightSeqFlasher.UpdateInterval = 10
    LightSeqFlasher.Play SeqBlinking, , 10, 10
    ChangeGi red
End Sub


Sub Scoretally4
    LightSeqGi.UpdateInterval = 10
    LightSeqGi.Play SeqRandom, 50, , 1000
    LightSeqFlasher.UpdateInterval = 10
    LightSeqFlasher.Play SeqRandom, 50, , 1000
    ChangeGi white
End Sub

'****************************************
' Special tabele and game start ups
'****************************************

Sub SpecialGameStartups
    pupfulldmdbase
    pupstartup
    KillCallcenterLight.state = 1
    PrewizTarget001.isdropped= 1
    vpmtimer.addtimer 10000, "OpenDoor '"
    vpmtimer.addtimer 10000, "StartTheGame '"
    vpmtimer.addtimer 10000, "Rampsbakup '"
    vpmtimer.addtimer 10000, "BJGreenFade004. State = 2 '"
    vpmtimer.addtimer 10000, "KillCallcenterLight.state = 0 '"
    ShowtimeLight. State = 0
    Portal.visible = 0
    Portal002.visible = 0
    kicker002.Enabled = 0
    trigger002.Enabled = False
    RightRampDone.Enabled = False
    LeftRampDone.Enabled = False
    table1.ColorGradeImage = "LUT4" 'This changes the LUTImage after certian modes if you want another default Lut change the number 0-10
    Zblocker.isdropped = 1
    Zblocker001.isdropped = 0
    HouseGate.Open = 0
    WormShakeTrigger.Enabled = True
    PlaySound "Lydia Summons Beetlejuice"
    pupBGmusicstart
    DayoLight. State =0
    ColorChangeTimer001.Enabled = False
    ColorChangeTimer002.Enabled = False
    ColorChangeTimer003.Enabled = False
    ColorChangeTimer004.Enabled = False
    ChangeGi white
    HSAttrackLightsStop
End Sub


Sub Rampsbakup
    RightRampDone.Enabled = True
    LeftRampDone.Enabled = True
End Sub



Sub StartTheGame
    ShowtimeLight. State = 1
    kicker002.Enabled = 1
    trigger002.Enabled = True
End Sub

Sub SpecialTableStartUps
    SignLightss
    'pupintro
    pupintroStart
    HSAttrackLights
    pupfulldmdbase
    puptopperbase
    MiniPFAllOff
    PrewizTarget001.isdropped= 1
    backgate.Open = 0
    deltargetblocker.isdropped = 1
    DayoLight. State =1
    ColorChangeTimer001.Enabled = True
End Sub

'****************************************
' RainBow Changing Flashers
'****************************************

Sub RainBowPurple
    SetLightColor ColorChangeFlasher001, purple, 2
    SetLightColor ColorChangeFlasher002, purple, 2
    SetLightColor ColorChangeFlasher003, purple, 2
    SetLightColor ColorChangeFlasher004, purple, 2
    SetLightColor ColorChangeFlasher005, purple, 2
    SetLightColor ColorChangeFlasher006, purple, 2
    SetLightColor ColorChangeFlasher007, purple, 2
    SetLightColor ColorChangeFlasher008, purple, 2
    SetLightColor ColorChangeFlasher009, purple, 2
End Sub


Sub RainBowGreen
    SetLightColor ColorChangeFlasher001, Green, 2
    SetLightColor ColorChangeFlasher002, Green, 2
    SetLightColor ColorChangeFlasher003, Green, 2
    SetLightColor ColorChangeFlasher004, Green, 2
    SetLightColor ColorChangeFlasher005, Green, 2
    SetLightColor ColorChangeFlasher006, Green, 2
    SetLightColor ColorChangeFlasher007, Green, 2
    SetLightColor ColorChangeFlasher008, Green, 2
    SetLightColor ColorChangeFlasher009, Green, 2
End Sub


Sub RainBowRed
    SetLightColor ColorChangeFlasher001, Red, 2
    SetLightColor ColorChangeFlasher002, Red, 2
    SetLightColor ColorChangeFlasher003, Red, 2
    SetLightColor ColorChangeFlasher004, Red, 2
    SetLightColor ColorChangeFlasher005, Red, 2
    SetLightColor ColorChangeFlasher006, Red, 2
    SetLightColor ColorChangeFlasher007, Red, 2
    SetLightColor ColorChangeFlasher008, Red, 2
    SetLightColor ColorChangeFlasher009, Red, 2
End Sub


Sub RainBowBlue
    SetLightColor ColorChangeFlasher001, Blue, 2
    SetLightColor ColorChangeFlasher002, Blue, 2
    SetLightColor ColorChangeFlasher003, Blue, 2
    SetLightColor ColorChangeFlasher004, Blue, 2
    SetLightColor ColorChangeFlasher005, Blue, 2
    SetLightColor ColorChangeFlasher006, Blue, 2
    SetLightColor ColorChangeFlasher007, Blue, 2
    SetLightColor ColorChangeFlasher008, Blue, 2
    SetLightColor ColorChangeFlasher009, Blue, 2
End Sub


Sub RainBowAllOff
    ColorChangeFlasher001.State = 0
    ColorChangeFlasher002.State = 0
    ColorChangeFlasher003.State = 0
    ColorChangeFlasher004.State = 0
    ColorChangeFlasher005.State = 0
    ColorChangeFlasher006.State = 0
    ColorChangeFlasher007.State = 0
    ColorChangeFlasher008.State = 0
    ColorChangeFlasher009.State = 0
    RainBowFadeeTimer.Enabled = False
    RainBowFadeeGreenTimer.Enabled = False
    RainBowFadeeRedTimer.Enabled = False
    RainBowFadeeBlueTimer.Enabled = False
End Sub

Sub RainBowFlashingg
    FlashForMs ColorChangeFlasher001, 1000, 50, 2
End Sub


Sub RainBowFading
    RainBowPurple
    RainBowFadeeGreenTimer.Enabled = True
End Sub


Sub RainBowFadeeTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If RainBowOnOffLight. State =0 Then Exit Sub
    RainBowFadeeTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    RainBowFading
End Sub


Sub RainBowFadeeGreenTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If RainBowOnOffLight. State =0 Then Exit Sub
    RainBowFadeeGreenTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    RainBowGreen
    RainBowFadeeRedTimer.Enabled = True
End Sub


Sub RainBowFadeeRedTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If RainBowOnOffLight. State =0 Then Exit Sub
    RainBowFadeeRedTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    RainBowRed
    RainBowFadeeBlueTimer.Enabled = True
End Sub


Sub RainBowFadeeBlueTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If RainBowOnOffLight. State =0 Then Exit Sub
    RainBowFadeeBlueTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    RainBowBlue
    RainBowFadeeTimer.Enabled = True
End Sub




'****************************************
' Starts Otho Animations and LUT Change
'****************************************

Sub StartOtho
    pupotho
    pupothoFullDMD
    puptopperotho
    StartStars
    ChangeGi green
    GlowBallAllOn
    ChangeGIIntensity 3
    OpenDoor
    RainBowGreen
    vpmtimer.addtimer 5500, "NoMBKOff '"
    vpmtimer.addtimer 27000, "CallAnnouncement '"
    NoMBKOn
    PlaySound "fx_thunder1"
    OthoLight. State = 1
    APFadeGreen001.State =2
    APFadeGreen002.State =2
    APFadeGreen003.State =2
    BJGreenFade001.State =2
    BJGreenFade002.State =2
    table1.ColorGradeImage = "LUT8"
    ghost001.visible = 1
    ghost002.visible = 1
    ghost003.visible = 1
    ghost004.visible = 1
    FlagTimeG.Enabled = True
    FlagTimeG2.Enabled = True
    FlagTimeG3.Enabled = True
    FlagTimeG4.Enabled = True
    OrthoHouseTrigger.Enabled = True
    vpmtimer.addtimer 28000, "ShowtimeKick3 '"
    vpmtimer.addtimer 27000, "EnableBallSaver 25 '"
    OthoLightShow1
    vpmtimer.addtimer 4000, "OthoLightShow2 '"
    vpmtimer.addtimer 8000, "OthoLightShow1 '"
    vpmtimer.addtimer 12000, "OthoLightShow2 '"
    vpmtimer.addtimer 16000, "OthoLightShow1 '"
    vpmtimer.addtimer 20000, "OthoLightShow2 '"
    vpmtimer.addtimer 4000, "OthoLightShow3 '"
    vpmtimer.addtimer 8000, "OthoLightShow4 '"
    vpmtimer.addtimer 12000, "OthoLightShow3 '"
    vpmtimer.addtimer 16000, "OthoLightShow4 '"
    vpmtimer.addtimer 20000, "OthoLightShow3 '"
End Sub

Sub OrthoHouseTrigger_Hit
    Select Case Battle(CurrentPlayer, 0)
    Case 11
            If Light37.State = 2 Then
                AddScore 120000
                FlashEffect 3
                LightHits11 = LightHits11 + 1
                CheckWinBattle
                DMD "_", CL(FormatScore("120000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
            End If
    End Select
End Sub


Sub StopOthoMode
    StopStars
    OthoLight. State = 0
    APFadeGreen001.State =0
    APFadeGreen002.State =0
    APFadeGreen003.State =0
    BJGreenFade001.State =0
    BJGreenFade002.State =0
    ghost001.visible = 0
    ghost002.visible = 0
    ghost003.visible = 0
    ghost004.visible = 0
    RainBowAllOff
End Sub


Sub OthoLightShow1
    LightSeqFlasher.UpdateInterval = 10
    LightSeqFlasher.Play SeqBlinking, , 10, 10
End Sub


Sub OthoLightShow2
    PlaySound "fx_thunder2"
    LightSeqFlasher.UpdateInterval = 10
    LightSeqFlasher.Play SeqRandom, 50, , 1000
End Sub


Sub OthoLightShow3
    PlaySound "fx_thunder3"
    LightSeqGi.UpdateInterval = 10
    LightSeqGi.Play SeqRandom, 50, , 1000
End Sub


Sub OthoLightShow4
    PlaySound "fx_thunder4"
    LightSeqGi.UpdateInterval = 10
    LightSeqGi.Play SeqBlinking, , 15, 10
End Sub


'Sub OthoGateOpen
   ' othogate.Open = 1
'End Sub
    


'****************************************
' Starts Barb and Adam
'****************************************

Sub StartBarbandAdam
    ChangeGi purple
    ChangeGIIntensity 2
    pupANB
    pupANBFullDMD
    puptopperanb
    StartAnBElectro
    vpmtimer.addtimer 14000, "ShowtimeKick3 '"
    vpmtimer.addtimer 13000, "CallAnnouncement '"
    vpmtimer.addtimer 13000, "EnableBallSaver 25 '"
    FlagTime9.Enabled = True
    FlagTime10.Enabled = True
    GraveMagTrigger.Enabled = True
    RightMagTrigger.Enabled = True
    LeftMagTrigger.Enabled = True
    table1.ColorGradeImage = "LUT5"
    vpmtimer.addtimer 15000, "BookMB '"
 End Sub


Sub BookMB
    AddMultiball 2
End Sub


Sub StopBarbandAdam
    pupfulldmdbase
    StopAllElectro
    vpmtimer.addtimer 4000, "StopAllElectro '"
    ElectroFlasher004.visible = 0
    ElectroFlasher003.visible = 0
    ElectroFlasher002.visible = 0
    ElectroFlasher001.visible = 0
    FlagTime9.Enabled = False
    FlagTime10.Enabled = False
    GraveMagTrigger.Enabled = False
    RightMagTrigger.Enabled = False
    LeftMagTrigger.Enabled = False
    BnA.Rotx = 90
    BnA.Roty = -70
    BnA.Rotz = 0
    BnA.Z = 36
    HandBook.Rotx = 90
    HandBook.Roty = 35
    HandBook.Rotz = 0
    HandBook.Z = 65
End Sub


'****************************************
' Starts Day'o 
'****************************************

Sub StartDayO
    pupdayo
    pupdayoFullDMD
    puptopperdayo
    ChangeGi purple
    ChangeGIIntensity 2
    DayoLight. State =1
    PurpleDanceFlash
    WormLeftRamp025.Enabled = False
    WormRightRamp016.Enabled = False
    vpmtimer.addtimer 7200, "ShowtimeKick3 '"
    vpmtimer.addtimer 7300, "StartDance '"
    vpmtimer.addtimer 7300, "sandworm.visible = 0 '"
    vpmtimer.addtimer 7100, "EnableBallSaver 25 '"
    vpmtimer.addtimer 7100, "CallAnnouncement '"
    table1.ColorGradeImage = "LUT5"
    ColorChangeTimer001.Enabled = True
End Sub


Sub StopDayO
    DayoLight. State =0
    WormLeftRamp025.Enabled = True
    WormRightRamp016.Enabled = True
    ColorChangeTimer001.Enabled = False
    ColorChangeTimer002.Enabled = False
    ColorChangeTimer003.Enabled = False
    ColorChangeTimer004.Enabled = False
End Sub



Sub ColorChangeTimer001_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If DayoLight. State =0 Then Exit Sub
    ColorChangeTimer001.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    ChangeGi red
    RedDanceFlash
    ColorChangeTimer002.Enabled = True
End Sub


Sub ColorChangeTimer002_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If DayoLight. State =0 Then Exit Sub
    ColorChangeTimer002.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    ChangeGi green
    GreenDanceFlash
    ColorChangeTimer003.Enabled = True
End Sub


Sub ColorChangeTimer003_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If DayoLight. State =0 Then Exit Sub
    ColorChangeTimer003.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    ChangeGi blue
    BlueDanceFlash
    ColorChangeTimer004.Enabled = True
End Sub


Sub ColorChangeTimer004_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If DayoLight. State =0 Then Exit Sub
    ColorChangeTimer004.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    ChangeGi purple
    PurpleDanceFlash
    ColorChangeTimer001.Enabled = True
End Sub


Sub PurpleDanceFlash
    FlashForMs AP2FadePurple001, 1000, 50, 0
    FlashForMs AP2FadePurple002, 1000, 50, 0
    FlashForMs AP2FadePurple003, 1000, 50, 0
End Sub


Sub RedDanceFlash
    FlashForMs AP2FadeRed001, 1000, 50, 0
    FlashForMs AP2FadeRed002, 1000, 50, 0
    FlashForMs AP2FadeRed003, 1000, 50, 0
End Sub


Sub GreenDanceFlash
    FlashForMs AP2FadeGreen001, 1000, 50, 0
    FlashForMs AP2FadeGreen002, 1000, 50, 0
    FlashForMs AP2FadeGreen003, 1000, 50, 0
End Sub


Sub BlueDanceFlash
    FlashForMs AP2FadeBlue001, 1000, 50, 0
    FlashForMs AP2FadeBlue002, 1000, 50, 0
    FlashForMs AP2FadeBlue003, 1000, 50, 0
End Sub



'****************************************
' Starts Inferno
'****************************************

Sub StartInferno
    pupinferno
    pupdirFullDMD
    puptopperinferno
    ChangeGi red
    ChangeGIIntensity 2
    StartAPBeacon
    StartTorch
    StartElectroRNR
    SpinTrigger001.Enabled = True
    Zblocker.isdropped = 0
    vpmtimer.addtimer 14000, "ShowtimeKick3 '"
    vpmtimer.addtimer 13000, "CallAnnouncement '"
    vpmtimer.addtimer 13000, "EnableBallSaver 30 '"
    table1.ColorGradeImage = "LUT5"
    vpmtimer.addtimer 21000, "InfernoMB '"
    vpmtimer.addtimer 25000, "ZombieHand007.visible = 0 '"
    vpmtimer.addtimer 25000, "Zblocker.isdropped = 1 '"
    vpmtimer.addtimer 25000, "SpinTrigger001.Enabled = False '"
    vpmtimer.addtimer 25000, "StopAllElectro '"
    vpmtimer.addtimer 29000, "StopAllElectro '"
    LeftRampHammerOn.Enabled = True
    RightRampHammerOn.Enabled = True
    LeftOrbitHammerOn.Enabled = True
    RightOrbitHammerOn.Enabled = True
    FlagTime20.Enabled = True
    DiscoBall.visible = 1
    DiscoLight.visible = 1
End Sub


Sub StopInferno
    pupfulldmdbase
    StopAPBeacon
    StopTorch
    StopAllElectro
    vpmtimer.addtimer 4000, "StopAllElectro '"
    SpinTrigger001.Enabled = False
    APFadeRed001.State =0
    APFadeRed002.State =0
    APFadeRed003.State =0
    LeftRampHammerOn.Enabled = False
    RightRampHammerOn.Enabled = False
    LeftOrbitHammerOn.Enabled = False
    RightOrbitHammerOn.Enabled = False
    FlagTime20.Enabled = False
    DiscoBall.visible = 0
    DiscoLight.visible = 0
    RightOrbitHammer.Enabled = False
    RightRampHammer.Enabled = False
    LeftRampHammer.Enabled = False
    LeftOrbitHammer.Enabled = False
End Sub


Sub InfernoMB
    AddMultiball 2
End Sub


'****************************************
' Starts Lydia and Astrid Modes
'****************************************
Sub StartAstridMode
    ChangeGi blue
    ChangeGIIntensity 2
    pupastrid
    pupastridFullDMD
    puptopperastrid
    StartCosmic
    vpmtimer.addtimer 16000, "ShowtimeKick3 '"
    vpmtimer.addtimer 15000, "CallAnnouncement '"
    vpmtimer.addtimer 15000, "EnableBallSaver 25 '"
    vpmtimer.addtimer 16000, "StartHeadBang '"
    vpmtimer.addtimer 17000, "AstridMB '"
End Sub


Sub AstridMB
    AddMultiball 2
End Sub



Sub StartLydiaMode
    ChangeGi red
    ChangeGIIntensity 2
    puplydia
    puplydiaFullDMD
    puptopperlydia
    vpmtimer.addtimer 15000, "ShowtimeKick3 '"
    vpmtimer.addtimer 14000, "CallAnnouncement '"
    vpmtimer.addtimer 14000, "EnableBallSaver 25 '"
    beetlejuice.Image = "beetlejuiceMRed"
    table1.ColorGradeImage = "LUT5"
    APFadeRed001.State =2
    APFadeRed002.State =2
    APFadeRed003.State =2
    vpmtimer.addtimer 16000, "StartHeadBang '"
End Sub


Sub StartHeadBang
    FlagTime12.Enabled = True
    FlagTime13.Enabled = True
    FlagTime14.Enabled = True
    FlagTime15.Enabled = True
    FlagTime16.Enabled = True
    FlagTime17.Enabled = True
    FlagTime18.Enabled = True
End Sub


Sub StopHeadbang
    FlagTime12.Enabled = False
    FlagTime13.Enabled = False
    FlagTime14.Enabled = False
    FlagTime15.Enabled = False
    FlagTime16.Enabled = False
    FlagTime17.Enabled = False
    FlagTime18.Enabled = False
    APFadeRed001.State =0
    APFadeRed002.State =0
    APFadeRed003.State =0
    sandworm.Rotx = 110
    sandworm.Roty = 110
    sandworm.Rotz = 0
    snakehead.Rotx = 90
    snakehead.Roty = 0
    snakehead.Rotz = 0
    snakemouth.Rotx = 90
    snakemouth.Roty = 0
    snakemouth.Rotz = 0
    BnA.Rotx = 90
    BnA.Roty = -70
    BnA.Rotz = 0
    BnA.Z = 36
    camera.Rotx = 99
    camera.Roty = 30
    camera.Rotz = 0
    ZombieHand001.Rotx = 0
    ZombieHand001.Roty = 0
    ZombieHand001.Rotz = 0
    ZombieHand002.Rotx = 0
    ZombieHand002.Roty = 0
    ZombieHand002.Rotz = -32
    ZombieHand003.Rotx = 0
    ZombieHand003.Roty = 0
    ZombieHand003.Rotz = -25
    ZombieHand004.Rotx = 0
    ZombieHand004.Roty = 0
    ZombieHand004.Rotz = 50
    ZombieHand005.Rotx = 0
    ZombieHand005.Roty = 0
    ZombieHand005.Rotz = 29
    ZombieHand006.Rotx = 0
    ZombieHand006.Roty = 0
    ZombieHand006.Rotz = 50
    beetleduckbody.Rotx = 105
    beetleduckbody.Roty = 55
    beetleduckbody.Rotz = 0
    beetleduckhair.Rotx = 105
    beetleduckhair.Roty = 55
    beetleduckhair.Rotz = 0
End Sub


Sub Stopastridandlydia
    pupfulldmdbase
    puptopperbase
    StopCosmic
End Sub



'****************************************
' Starts Delores Mode
'****************************************


Sub StartDeloresMode
    SwitchBob
    ChangeGi purple
    ChangeGIIntensity 2
    pupsoulsucker
    pupdelFullDMD
    puptopperdel
    vpmtimer.addtimer 11000, "ShowtimeKick3 '"
    vpmtimer.addtimer 10000, "CallAnnouncement '"
    vpmtimer.addtimer 10000, "EnableBallSaver 25 '"
    table1.ColorGradeImage = "LUT5"
    ZombieShakeTrigger001.Enabled = True
    ZombieShakeTrigger002.Enabled = True
    ZombieShakeTrigger003.Enabled = True
    ZombieShakeTrigger004.Enabled = True
    ZombieShakeTrigger005.Enabled = True
    ZombieShakeTrigger006.Enabled = True
    ZombieShakeTrigger007.Enabled = True
    ZombieShakeTrigger008.Enabled = True
    ZombieShakeTrigger009.Enabled = True
    ZombieShakeTrigger010.Enabled = True
    ZombieShakeTrigger011.Enabled = True
    FlagTime21.Enabled = True
    DEL.visible = 1
End Sub


Sub StopDeloresMode
    pupfulldmdbase
    SwitchBobBack
    StopSound Demons
    FlagTime21.Enabled = False
    ZombieShakeTrigger001.Enabled = False
    ZombieShakeTrigger002.Enabled = False
    ZombieShakeTrigger003.Enabled = False
    ZombieShakeTrigger004.Enabled = False
    ZombieShakeTrigger005.Enabled = False
    ZombieShakeTrigger006.Enabled = False
    ZombieShakeTrigger007.Enabled = False
    ZombieShakeTrigger008.Enabled = False
    ZombieShakeTrigger009.Enabled = False
    ZombieShakeTrigger010.Enabled = False
    ZombieShakeTrigger011.Enabled = False
End Sub



Sub SwitchBob
    bobhead001.visible = 0
    bobhead002.visible = 0
    bobhead003.visible = 1
    bobhead004.visible = 1
    bobhair001.visible = 0
    bobhair002.visible = 0
    bobhair003.visible = 1
    bobhair004.visible = 1
    bobeyes001.visible = 0
    bobeyes002.visible = 0
    bobeyes003.visible = 1
    bobeyes004.visible = 1
    bobStitches001.visible = 0
    bobstitches002.visible = 0
    bobstitches003.visible = 1
    bobStitches004.visible = 1
End Sub


Sub SwitchBobBack
    bobhead001.visible = 1
    bobhead002.visible = 1
    bobhead003.visible = 0
    bobhead004.visible = 0
    bobhair001.visible = 1
    bobhair002.visible = 1
    bobhair003.visible = 0
    bobhair004.visible = 0
    bobeyes001.visible = 1
    bobeyes002.visible = 1
    bobeyes003.visible = 0
    bobeyes004.visible = 0
    bobStitches001.visible = 1
    bobstitches002.visible = 1
    bobstitches003.visible = 0
    bobStitches004.visible = 0
End Sub


Sub DelJackalTrigger_Hit
      If Light32.State = 2 Then
      Light32.State = 0
      Addscore 100000
      CheckWinBattle
      Delay = 1000
    End If
End Sub


Sub KillDelMode
    DelJackalTrigger.Enabled = False
    deltargetblocker.isdropped = 1
End Sub



'****************************************
' Starts Rattle Snake
'****************************************
    
Sub StartRattleJuiceMode
    ChangeGi green
    ChangeGIIntensity 2
    puprattlejuice
    puprattleFullDMD
    puptopperrattlejuice
    vpmtimer.addtimer 11000, "ShowtimeKick3 '"
    vpmtimer.addtimer 10000, "CallAnnouncement '"
    vpmtimer.addtimer 10000, "EnableBallSaver 25 '"
    table1.ColorGradeImage = "LUT5"
    FlagTime19.Enabled = True
    SnakeShakeTrigger001.Enabled = True
    SnakeShakeTrigger002.Enabled = True
End Sub



Sub StopRattleJuice
    pupfulldmdbase
    FlagTime19.Enabled = False
    SnakeShakeTrigger001.Enabled = False
    SnakeShakeTrigger002.Enabled = False
    snakehead.Rotx = 90
    snakehead.Roty = 0
    snakehead.Rotz = 0
    snakemouth.Rotx = 90
    snakemouth.Roty = 0
    snakemouth.Rotz = 0
    snakeRattler.Rotx = 90
    snakeRattler.Roty = 0
    snakeRattler.Rotz = 0
End Sub



'****************************************
' Starts Ramp Worm 
'****************************************

Sub StartRampWormMode
    pupsandworm
    pupwormFullDMD
    puptoppersandworm
    ChangeGi orange
    ChangeGIIntensity 2
    StartElectroRNR
    SpinTrigger001.Enabled = True
    vpmtimer.addtimer 5500, "NoMBKOff '"
    NoMBKOn
    vpmtimer.addtimer 6300, "ShowtimeKick3 '"
    vpmtimer.addtimer 5200, "CallAnnouncement '"
    vpmtimer.addtimer 6200, "EnableBallSaver 25 '"
    vpmtimer.addtimer 6200, "ZombieHand007.visible = 1 '"
    table1.ColorGradeImage = "LUT5"
    RampWormTriggerOn2.Enabled = True
    RampWormTriggerOn.Enabled = True
    WormRightRamp016.Enabled = True
    WormLeftRamp025.Enabled = True
    Zblocker.isdropped = 0
End Sub 


Sub StopRampWormMode
    pupfulldmdbase
    StopAllElectro
    vpmtimer.addtimer 4000, "StopAllElectro '"
    DiscoKicker.Kick 170,9
    DiscoKicker.Enabled = 0
    ElectroFlasher004.visible = 0
    ElectroFlasher003.visible = 0
    ElectroFlasher002.visible = 0
    ElectroFlasher001.visible = 0
    SpinTrigger001.Enabled = False
    WormRightRamp016.Enabled = False
    WormLeftRamp025.Enabled = False
    RampWormTriggerOn2.Enabled = False
    RampWormTriggerOn.Enabled = False
    WormLeftRamp001.Enabled = False
    WormRightRamp001.Enabled = False
    RampWorm.visible = 0
    sandworm.visible = 1
End Sub
      


'****************************************
' Rampworm Triggers and POV
'****************************************

Sub RampWormTriggerOn_Hit
    If BallsOnPlayfield = 2 or BallsOnPlayfield = 3 or BallsOnPlayfield = 4 or BallsOnPlayfield = 5  Then exit Sub
    If BallsOnPlayfield = 1 And Light9.State = 2 Then
    WormLeftRamp001.Enabled = True
    WormRightRamp001.Enabled = True
    sandworm.visible = 0
    Else
    WormLeftRamp001.Enabled = False
    WormRightRamp001.Enabled = False
    sandworm.visible = 1
    End If
End Sub


Sub RampWormTriggerOn2_Hit
    If BallsOnPlayfield = 2 or BallsOnPlayfield = 3 or BallsOnPlayfield = 4 or BallsOnPlayfield = 5  Then exit Sub
    If BallsOnPlayfield = 1 And Light9.State = 2 Then
    WormLeftRamp001.Enabled = True
    WormRightRamp001.Enabled = True
    sandworm.visible = 0
    Else
    WormLeftRamp001.Enabled = False
    WormRightRamp001.Enabled = False
    sandworm.visible = 1
    End If
End Sub
    
    


Sub WormLeftRamp001_Hit
    RampWorm.Roty = 113
    RampWorm.Rotz = 0
    RampWorm.Y = 219.3333
    RampWorm.X = 330.6667
    RampWorm.Z = 160
    RampWorm.visible = 1
    sandworm.visible = 0
End Sub


Sub WormLeftRamp002_Hit
    RampWorm.Roty = 120
End Sub


Sub WormLeftRamp003_Hit
    RampWorm.Roty = 133
End Sub


Sub WormLeftRamp004_Hit
    RampWorm.Roty = 143
End Sub


Sub WormLeftRamp005_Hit
    RampWorm.Roty = 135
End Sub


Sub WormLeftRamp006_Hit
    RampWorm.Roty = 130
End Sub


Sub WormLeftRamp007_Hit
    RampWorm.Roty = 118
End Sub


Sub WormLeftRamp008_Hit
    RampWorm.Roty = 108
End Sub


Sub WormLeftRamp009_Hit
    RampWorm.Roty = 95
End Sub


Sub WormLeftRamp010_Hit
    RampWorm.Roty = 87
End Sub


Sub WormLeftRamp011_Hit
    RampWorm.Roty = 81
    RampWorm.Z = 120
End Sub


Sub WormLeftRamp012_Hit
    RampWorm.Roty = 73
End Sub


Sub WormLeftRamp013_Hit
    RampWorm.Roty = 76
End Sub


Sub WormLeftRamp014_Hit
    RampWorm.Roty = 84
End Sub


Sub WormLeftRamp015_Hit
    RampWorm.Roty = 99
End Sub


Sub WormLeftRamp016_Hit
    RampWorm.Roty = 110
End Sub


Sub WormLeftRamp017_Hit
    RampWorm.Roty = 104
End Sub


Sub WormLeftRamp018_Hit
    RampWorm.Roty = 90
End Sub


Sub WormLeftRamp019_Hit
    RampWorm.Roty = 75
End Sub


Sub WormLeftRamp020_Hit
    RampWorm.Roty = 62
End Sub


Sub WormLeftRamp021_Hit
    RampWorm.Roty = 70
End Sub


Sub WormLeftRamp022_Hit
    RampWorm.Roty = 84
End Sub


Sub WormLeftRamp023_Hit
    RampWorm.Roty = 88
    RampWorm.Rotz = -100
    RampWorm.Z = 30
End Sub


Sub WormLeftRamp024_Hit
    RampWorm.Roty = 88
    RampWorm.Rotz = -100
    RampWorm.Z = -30
End Sub


Sub WormLeftRamp025_Hit
    RampWorm.visible = 0
    sandworm.visible = 1
End Sub



Sub WormRightRamp001_Hit
    RampWorm.Roty = 30
    RampWorm.Rotz = 0
    RampWorm.Y = 305.3249
    RampWorm.X = 553.6297
    RampWorm.Z = 160
    RampWorm.visible = 1
End Sub


Sub WormRightRamp002_Hit
    RampWorm.Roty = 45
End Sub


Sub WormRightRamp003_Hit
    RampWorm.Roty = 65
End Sub


Sub WormRightRamp004_Hit
    RampWorm.Roty = 70
End Sub


Sub WormRightRamp005_Hit
    RampWorm.Roty = 66
End Sub


Sub WormRightRamp006_Hit
    RampWorm.Roty = 70
    RampWorm.Z = 120
End Sub


Sub WormRightRamp007_Hit
    RampWorm.Roty = 81
End Sub


Sub WormRightRamp008_Hit
    RampWorm.Roty = 88
End Sub


Sub WormRightRamp009_Hit
    RampWorm.Roty = 94
End Sub


Sub WormRightRamp010_Hit
    RampWorm.Roty = 101
End Sub


Sub WormRightRamp011_Hit
    RampWorm.Roty = 111
End Sub


Sub WormRightRamp012_Hit
    RampWorm.Roty = 117
End Sub


Sub WormRightRamp013_Hit
    RampWorm.Roty = 130
End Sub


Sub WormRightRamp014_Hit
    RampWorm.Roty = 130
    RampWorm.Rotz = -100
    RampWorm.Z = 30
End Sub


Sub WormRightRamp015_Hit
    RampWorm.Roty = 130
    RampWorm.Rotz = -100
    RampWorm.Z = -30
End Sub


Sub WormRightRamp016_Hit
    RampWorm.visible = 0
    sandworm.visible = 1
End Sub



'*************************
' Starts Rory Mode
'*************************

Sub StartRoryMode
    ISeedYou
    EyeballOn
    puprory
    puproryFullDMD
    puptopperrory
    ChangeGi purple
    ChangeGIIntensity 2
    StartElectroRNR
    LeftFlipperTopSkull.visible = 0
    RightFlipperTopSkull.visible = 0   
    SpinTrigger001.Enabled = True
    LeftFlipperGlow.visible = 1
    RightFlipperGlow.visible = 1
    vpmtimer.addtimer 14000, "ShowtimeKick3 '"
    vpmtimer.addtimer 13000, "CallAnnouncement '"
    vpmtimer.addtimer 13000, "ZombieHand007.visible = 1 '"
    vpmtimer.addtimer 13000, "EnableBallSaver 25 '"
    table1.ColorGradeImage = "LUT5"
    vpmtimer.addtimer 5500, "NoMBKOff '"
    NoMBKOn
    Zblocker.isdropped = 0
End Sub


Sub StopRoryMode
    pupfulldmdbase
    ISeedYouNot
    EyeballOff
    StopAllElectro
    DiscoKicker.Kick 170,9
    DiscoKicker.Enabled = 0
    vpmtimer.addtimer 4000, "StopAllElectro '"
    ElectroFlasher004.visible = 0
    ElectroFlasher003.visible = 0
    ElectroFlasher002.visible = 0
    ElectroFlasher001.visible = 0
    SpinTrigger001.Enabled = False
    LeftFlipperGlow.visible = 0
    RightFlipperGlow.visible = 0
    LeftFlipperTopSkull.visible = 1
    RightFlipperTopSkull.visible = 1 
End Sub


Sub ISeedYouNot
    bobhead001.visible = 1
    bobhead002.visible = 1
    bobhair001.visible = 1
    bobhair002.visible = 1
    bobeyes001.visible = 1
    bobeyes002.visible = 1
    bobStitches001.visible = 1
    bobstitches002.visible = 1
    eyeball001.visible = 0
    eyeball002.visible = 0
    eyeball.visible = 0
End Sub


Sub ISeedYou
    bobhead001.visible = 0
    bobhead002.visible = 0
    bobhair001.visible = 0
    bobhair002.visible = 0
    bobeyes001.visible = 0
    bobeyes002.visible = 0
    bobStitches001.visible = 0
    bobstitches002.visible = 0
    eyeball001.visible = 1
    eyeball002.visible = 1
End Sub


Sub EyeballTirgger001_Hit
    eyeball.Z = 20
    eyeball.visible = 0
End Sub



Sub RightEyeSpinTimer_Timer
    eyeball002.Roty = Spinner2.CurrentAngle
End Sub


Sub LeftEyeSpinTimer_Timer
    eyeball001.Roty = Spinner1.CurrentAngle
End Sub


Sub EyeballTirgger002_Hit
    If BallsOnPlayfield = 2 or BallsOnPlayfield = 3 or BallsOnPlayfield = 4 or BallsOnPlayfield = 5  Then exit Sub
    eyeball.visible = 1
    eyeball.Z = 50
End Sub


Sub EyeballTirgger003_Hit
    eyeball.Z = 60
End Sub


Sub EyeballTirgger004_Hit
    eyeball.Z = 70
End Sub


Sub EyeballTirgger005_Hit
    eyeball.Z = 80
End Sub


Sub EyeballTirgger006_Hit
    eyeball.Z = 90
End Sub


Sub EyeballTirgger007_Hit
    eyeball.Z = 100
End Sub


Sub EyeballTirgger008_Hit
    eyeball.Z = 110
End Sub


Sub EyeballTirgger009_Hit
    eyeball.Z = 120
End Sub


Sub EyeballTirgger010_Hit
    eyeball.Z = 130
End Sub


Sub EyeballTirgger011_Hit
    eyeball.Z = 140
End Sub


Sub EyeballTirgger012_Hit
    If BallsOnPlayfield = 2 or BallsOnPlayfield = 3 or BallsOnPlayfield = 4 or BallsOnPlayfield = 5  Then exit Sub
    eyeball.Z = 50
    eyeball.visible = 1
End Sub


Sub EyeballTirgger013_Hit
    eyeball.Z = 65
End Sub


Sub EyeballTirgger014_Hit
    eyeball.Z = 75
End Sub


Sub EyeballTirgger015_Hit
    eyeball.Z = 85
End Sub


Sub EyeballTirgger016_Hit
    eyeball.Z = 105
End Sub


Sub EyeballTirgger017_Hit
    eyeball.Z = 75
End Sub


Sub EyeballTirgger018_Hit
    eyeball.visible = 0
End Sub


Sub EyeballTirgger019_Hit
    eyeball.Z = 95
End Sub


Sub EyeballTirgger020_Hit
    eyeball.visible = 0
End Sub


Sub EyeballTirgger021_Hit
    eyeball.visible = 0
End Sub


Sub EyeballTirgger022_Hit
    If BallsOnPlayfield = 2 or BallsOnPlayfield = 3 or BallsOnPlayfield = 4 or BallsOnPlayfield = 5  Then exit Sub
    eyeball.visible = 1
End Sub


Sub EyeballTirgger023_Hit
    If BallsOnPlayfield = 2 or BallsOnPlayfield = 3 or BallsOnPlayfield = 4 or BallsOnPlayfield = 5  Then exit Sub
    eyeball.visible = 1
End Sub


Sub EyeballTirgger024_Hit
    eyeball.visible = 0
End Sub


Sub EyeballTirgger025_Hit
    eyeball.visible = 0
End Sub



Sub Eyeball60Tirgger_Hit
    eyeball.Z = 100
End Sub


Sub EyeballOn
    EyeballTirgger001.Enabled = True
    EyeballTirgger002.Enabled = True
    EyeballTirgger003.Enabled = True
    EyeballTirgger004.Enabled = True
    EyeballTirgger005.Enabled = True
    EyeballTirgger006.Enabled = True
    EyeballTirgger007.Enabled = True
    EyeballTirgger008.Enabled = True
    EyeballTirgger009.Enabled = True
    EyeballTirgger010.Enabled = True
    EyeballTirgger011.Enabled = True
    EyeballTirgger012.Enabled = True
    EyeballTirgger013.Enabled = True
    EyeballTirgger014.Enabled = True
    EyeballTirgger015.Enabled = True
    EyeballTirgger016.Enabled = True
    EyeballTirgger017.Enabled = True
    EyeballTirgger018.Enabled = True
    EyeballTirgger019.Enabled = True
    EyeballTirgger020.Enabled = True
    EyeballTirgger021.Enabled = True
    EyeballTirgger022.Enabled = True
    EyeballTirgger023.Enabled = True
    EyeballTirgger024.Enabled = True
    EyeballTirgger025.Enabled = True
    Eyeball60Tirgger.Enabled = True
End Sub


Sub EyeballOff
    EyeballTirgger001.Enabled = False
    EyeballTirgger002.Enabled = False
    EyeballTirgger003.Enabled = False
    EyeballTirgger004.Enabled = False
    EyeballTirgger005.Enabled = False
    EyeballTirgger006.Enabled = False
    EyeballTirgger007.Enabled = False
    EyeballTirgger008.Enabled = False
    EyeballTirgger009.Enabled = False
    EyeballTirgger010.Enabled = False
    EyeballTirgger011.Enabled = False
    EyeballTirgger012.Enabled = False
    EyeballTirgger013.Enabled = False
    EyeballTirgger014.Enabled = False
    EyeballTirgger015.Enabled = False
    EyeballTirgger016.Enabled = False
    EyeballTirgger017.Enabled = False
    EyeballTirgger018.Enabled = False
    EyeballTirgger019.Enabled = False
    EyeballTirgger020.Enabled = False
    EyeballTirgger022.Enabled = False
    EyeballTirgger023.Enabled = False
    EyeballTirgger024.Enabled = False
    EyeballTirgger025.Enabled = False
    Eyeball60Tirgger.Enabled = False
End Sub




'*************************
' Starts Wolf Mode
'*************************


Sub StartWolfMode
    BrainOn
    pupwolf
    pupwolfFullDMD
    puptopperwolf
    ChangeGi orange
    ChangeGIIntensity 2
    table1.ColorGradeImage = "LUT5"
    vpmtimer.addtimer 8000, "ShowtimeKick3 '"
    vpmtimer.addtimer 7000, "CallAnnouncement '"
    vpmtimer.addtimer 7000, "EnableBallSaver 25 '"
End Sub

Sub StopWoldMode
    BrainOff
    pupfulldmdbase
End Sub


Sub BrainOn
    bobhead001.visible = 0
    bobhead002.visible = 0
    bobhair001.visible = 0
    bobhair002.visible = 0
    bobeyes001.visible = 0
    bobeyes002.visible = 0
    bobStitches001.visible = 0
    bobstitches002.visible = 0
    brain.visible = 1
    brain001.visible = 1
End Sub


Sub BrainOff
    bobhead001.visible = 1
    bobhead002.visible = 1
    bobhair001.visible = 1
    bobhair002.visible = 1
    bobeyes001.visible = 1
    bobeyes002.visible = 1
    bobStitches001.visible = 1
    bobstitches002.visible = 1
    brain.visible = 0
    brain001.visible = 0
End Sub



'*************************
' Starts Jeremy Mode
'*************************
    
Sub StartJeremyMode
    pupjeremy
    pupjeremyFullDMD
    puptopperjer
    GhostAllOn
    table1.ColorGradeImage = "LUTBlack_Light"
    GhostM.visible = 1
    FlagTime22.Enabled = True
    vpmtimer.addtimer 14000, "ShowtimeKick3 '"
    vpmtimer.addtimer 13000, "CallAnnouncement '"
    vpmtimer.addtimer 13000, "EnableBallSaver 25 '"
End Sub


Sub StopJeremyMode
    GhostM.visible = 0
    FlagTime22.Enabled = False
    GhostShakeOff
    GhostAllOff
End Sub



Sub GhostShakeTrigger001_Hit
    'Light30
    Select Case Battle(CurrentPlayer, 0)
    Case 9
    If Light30.State = 2 Then
    PlayDemons
    GhostShake
    AddScore 100000
    FlashEffect 3
    LightHits9 = LightHits9 + 1
    CheckWinBattle
    DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
    End If
    End Select
End Sub


Sub GhostShakeTrigger002_Hit
    'Light31
    Select Case Battle(CurrentPlayer, 0)
    Case 9
    If Light31.State = 2 Then
    PlayDemons
    GhostShake
    AddScore 100000
    FlashEffect 3
    LightHits9 = LightHits9 + 1
    CheckWinBattle
    DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
    End If
    End Select
End Sub


Sub GhostShakeTrigger003_Hit
    'Light33
    Select Case Battle(CurrentPlayer, 0)
    Case 9
    If Light33.State = 2 Then
    PlayDemons
    GhostShake
    AddScore 100000
    FlashEffect 3
    LightHits9 = LightHits9 + 1
    CheckWinBattle
    DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
    End If
    End Select
End Sub


Sub GhostShakeTrigger004_Hit
    'Light32
    Select Case Battle(CurrentPlayer, 0)
    Case 9
    If Light32.State = 2 Then
    PlayDemons
    GhostShake
    AddScore 100000
    FlashEffect 3
    LightHits9 = LightHits9 + 1
    CheckWinBattle
    DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
    End If
    End Select
End Sub


Sub GhostShakeTrigger005_Hit
    'Light36
    Select Case Battle(CurrentPlayer, 0)
    Case 9
    If Light36.State = 2 Then
    PlayDemons
    GhostShake
    AddScore 100000
    FlashEffect 3
    LightHits9 = LightHits9 + 1
    CheckWinBattle
    DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
    End If
    End Select
End Sub


Sub GhostShakeTrigger006_Hit
    'Light37
    Select Case Battle(CurrentPlayer, 0)
    Case 9
    If Light37.State = 2 Then
    PlayDemons
    GhostShake
    AddScore 100000
    FlashEffect 3
    LightHits9 = LightHits9 + 1
    CheckWinBattle
    DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
    End If
    End Select
End Sub


Sub GhostShakeTrigger007_Hit
    'Light34
    Select Case Battle(CurrentPlayer, 0)
    Case 9
    If Light34.State = 2 Then
    PlayDemons
    GhostShake
    AddScore 100000
    FlashEffect 3
    LightHits9 = LightHits9 + 1
    CheckWinBattle
    DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
    End If
    End Select
End Sub


Sub GhostShakeTrigger008_Hit
    'Light35
    Select Case Battle(CurrentPlayer, 0)
    Case 9
    If Light35.State = 2 Then
    PlayDemons
    GhostShake
    AddScore 100000
    FlashEffect 3
    LightHits9 = LightHits9 + 1
    CheckWinBattle
    DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
    End If
    End Select
End Sub


Sub GhostShakeTrigger009_Hit
    'Light29
    Select Case Battle(CurrentPlayer, 0)
    Case 9
    If Light29.State = 2 Then
    PlayDemons
    GhostShake
    AddScore 100000
    FlashEffect 3
    LightHits9 = LightHits9 + 1
    CheckWinBattle
    DMD "_", CL(FormatScore("100000")), "_", eNone, eBlinkFast, eNone, 500, True, ""
    End If
    End Select
End Sub


Sub Ghost30On
    GhostShakeTrigger001.Enabled = True
    GhostShakeTrigger002.Enabled = False
    GhostShakeTrigger003.Enabled = False
    GhostShakeTrigger004.Enabled = False
    GhostShakeTrigger005.Enabled = False
    GhostShakeTrigger006.Enabled = False
    GhostShakeTrigger007.Enabled = False
    GhostShakeTrigger008.Enabled = False
    GhostShakeTrigger009.Enabled = False
End Sub


Sub Ghost31On
    GhostShakeTrigger001.Enabled = False
    GhostShakeTrigger002.Enabled = True
    GhostShakeTrigger003.Enabled = False
    GhostShakeTrigger004.Enabled = False
    GhostShakeTrigger005.Enabled = False
    GhostShakeTrigger006.Enabled = False
    GhostShakeTrigger007.Enabled = False
    GhostShakeTrigger008.Enabled = False
    GhostShakeTrigger009.Enabled = False
End Sub


Sub Ghost33On
    GhostShakeTrigger001.Enabled = False
    GhostShakeTrigger002.Enabled = False
    GhostShakeTrigger003.Enabled = True
    GhostShakeTrigger004.Enabled = False
    GhostShakeTrigger005.Enabled = False
    GhostShakeTrigger006.Enabled = False
    GhostShakeTrigger007.Enabled = False
    GhostShakeTrigger008.Enabled = False
    GhostShakeTrigger009.Enabled = False
End Sub


Sub Ghost32On
    GhostShakeTrigger001.Enabled = False
    GhostShakeTrigger002.Enabled = False
    GhostShakeTrigger003.Enabled = False
    GhostShakeTrigger004.Enabled = True
    GhostShakeTrigger005.Enabled = False
    GhostShakeTrigger006.Enabled = False
    GhostShakeTrigger007.Enabled = False
    GhostShakeTrigger008.Enabled = False
    GhostShakeTrigger009.Enabled = False
End Sub


Sub Ghost36On
    GhostShakeTrigger001.Enabled = False
    GhostShakeTrigger002.Enabled = False
    GhostShakeTrigger003.Enabled = False
    GhostShakeTrigger004.Enabled = False
    GhostShakeTrigger005.Enabled = True
    GhostShakeTrigger006.Enabled = False
    GhostShakeTrigger007.Enabled = False
    GhostShakeTrigger008.Enabled = False
    GhostShakeTrigger009.Enabled = False
End Sub


Sub Ghost37On
    GhostShakeTrigger001.Enabled = False
    GhostShakeTrigger002.Enabled = False
    GhostShakeTrigger003.Enabled = False
    GhostShakeTrigger004.Enabled = False
    GhostShakeTrigger005.Enabled = False
    GhostShakeTrigger006.Enabled = True
    GhostShakeTrigger007.Enabled = False
    GhostShakeTrigger008.Enabled = False
    GhostShakeTrigger009.Enabled = False
End Sub


Sub Ghost34On
    GhostShakeTrigger001.Enabled = False
    GhostShakeTrigger002.Enabled = False
    GhostShakeTrigger003.Enabled = False
    GhostShakeTrigger004.Enabled = False
    GhostShakeTrigger005.Enabled = False
    GhostShakeTrigger006.Enabled = False
    GhostShakeTrigger007.Enabled = True
    GhostShakeTrigger008.Enabled = False
    GhostShakeTrigger009.Enabled = False
End Sub


Sub Ghost35On
    GhostShakeTrigger001.Enabled = False
    GhostShakeTrigger002.Enabled = False
    GhostShakeTrigger003.Enabled = False
    GhostShakeTrigger004.Enabled = False
    GhostShakeTrigger005.Enabled = False
    GhostShakeTrigger006.Enabled = False
    GhostShakeTrigger007.Enabled = False
    GhostShakeTrigger008.Enabled = True
    GhostShakeTrigger009.Enabled = False
End Sub


Sub Ghost29On
    GhostShakeTrigger001.Enabled = False
    GhostShakeTrigger002.Enabled = False
    GhostShakeTrigger003.Enabled = False
    GhostShakeTrigger004.Enabled = False
    GhostShakeTrigger005.Enabled = False
    GhostShakeTrigger006.Enabled = False
    GhostShakeTrigger007.Enabled = False
    GhostShakeTrigger008.Enabled = False
    GhostShakeTrigger009.Enabled = True
End Sub


Sub GhostAllOn
    GhostShakeTrigger001.Enabled = True
    GhostShakeTrigger002.Enabled = True
    GhostShakeTrigger003.Enabled = True
    GhostShakeTrigger004.Enabled = True
    GhostShakeTrigger005.Enabled = True
    GhostShakeTrigger006.Enabled = True
    GhostShakeTrigger007.Enabled = True
    GhostShakeTrigger008.Enabled = True
    GhostShakeTrigger009.Enabled = True
End Sub


Sub GhostAllOff
    GhostShakeTrigger001.Enabled = False
    GhostShakeTrigger002.Enabled = False
    GhostShakeTrigger003.Enabled = False
    GhostShakeTrigger004.Enabled = False
    GhostShakeTrigger005.Enabled = False
    GhostShakeTrigger006.Enabled = False
    GhostShakeTrigger007.Enabled = False
    GhostShakeTrigger008.Enabled = False
    GhostShakeTrigger009.Enabled = False
End Sub


Sub GhostShakeOff
    GhostShakeTrigger001.Enabled = False
    GhostShakeTrigger002.Enabled = False
    GhostShakeTrigger003.Enabled = False
    GhostShakeTrigger004.Enabled = False
    GhostShakeTrigger005.Enabled = False
    GhostShakeTrigger006.Enabled = False
    GhostShakeTrigger007.Enabled = False
    GhostShakeTrigger008.Enabled = False
    GhostShakeTrigger009.Enabled = False
End Sub

'*********************************
' Glowball Purple On and Off
'*********************************

Sub GlowBallAllOn
    GlowBall001.visible = 1
    GlowBall002.visible = 1
    GlowBall003.visible = 1
    GlowBall004.visible = 1
    GlowBall005.visible = 1
    GlowBall006.visible = 1
    GlowBall007.visible = 1
    GlowBall008.visible = 1
End Sub


Sub GlowBallAllOff
    GlowBall001.visible = 0
    GlowBall002.visible = 0
    GlowBall003.visible = 0
    GlowBall004.visible = 0
    GlowBall005.visible = 0
    GlowBall006.visible = 0
    GlowBall007.visible = 0
    GlowBall008.visible = 0
End Sub



Sub Glowball001Drain
    GlowBall001.X = 488
    GlowBall001.Y = 2748
    GlowBall002.X = 488
    GlowBall002.Y = 2748
    GlowBall003.X = 488
    GlowBall003.Y = 2748
    GlowBall004.X = 488
    GlowBall004.Y = 2748
    GlowBall005.X = 488
    GlowBall005.Y = 2748
    GlowBall006.X = 488
    GlowBall006.Y = 2748
End Sub
    


'*********************************
' This Changes The GI Intensity
'*********************************

Dim GiIntensity
GiIntensity = 1   'used for the LUT changing to increase the GI lights when the table is darker

Sub ChangeGiIntensity(factor) 'changes the intensity scale
    Dim bulb
    For each bulb in aGiLights
        bulb.IntensityScale = GiIntensity * factor
    Next
End Sub


'*********************************
' Zombie Magntes and Triggers
'*********************************

Sub RightMagTrigger_Hit
    mRightSling.MagnetOn = True
    vpmtimer.addtimer 2900, "RightMagOff '"
    PlayEletricFX
    ZombieHand009.visible = 1
    ElectroFlasher003.visible = 1
End Sub


Sub RightMagOff
    mRightSling.MagnetOn = False
    ZombieHand009.visible = 0
    ElectroFlasher003.visible = 0
End Sub


Sub LeftMagTrigger_Hit
    mLeftSling.MagnetOn = True
    PlayEletricFX
    ZombieHand008.visible = 1
    ElectroFlasher002.visible = 1
    vpmtimer.addtimer 2900, "LeftMagOff '"
End Sub


Sub LeftMagOff
    mLeftSling.MagnetOn = False
    ZombieHand008.visible = 0
    ElectroFlasher002.visible = 0
End Sub


Sub GraveMagTrigger_Hit
    gSling.MagnetOn = True
    PlayEletricFX
    ZombieHand010.visible = 1
    ElectroFlasher004.visible = 1
    vpmtimer.addtimer 2900, "GraveMagOff '"
End Sub


Sub GraveMagOff
    gSling.MagnetOn = False
    ZombieHand010.visible = 0
    ElectroFlasher004.visible = 0
End Sub


'*************************
' Camera Animations
'*************************

Dim PhotoCnt
PhotoCnt= 0
PhotoAnimationTimer.Interval=17*3 '<-- increase this number to make animation slower. 17 is 60 fps, 17*2 is 30 fps, 17*3 is 20 fps (roughly)

Sub PhotoAnimationTimer_Timer
	'Initialize the animation
	If PhotoFlasher001.visible = False Then 
		PhotoFlasher001.visible = True
        vpmtimer.addtimer 1500, "Photo '"
        FlashForMs CamFlashLight, 800, 0, 0
        PlaySound "PolaroidSound Effects"
		PhotoCnt = 0
	End If

	'Select the correct frame
	If PhotoCnt > 99 Then
		PhotoFlasher001.imageA = "Photo" & PhotoCnt
	Elseif PhotoCnt > 9 Then
		PhotoFlasher001.imageA = "Photo0" & PhotoCnt
	Else
		PhotoFlasher001.imageA = "Photo00" & PhotoCnt
	End If
	PhotoCnt = PhotoCnt + 1
    PhotoLight.State=1

	'Finish animation
	If PhotoCnt> 40 Then    
		PhotoCnt = 0
        'Photo
        PhotoAnimationTimer.Enabled = False
		PhotoFlasher001.visible = False
    End If
End Sub



Sub Photo
    If Light5.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "PhotoBnA"
    vpmtimer.addtimer 7000, "PhotoGone '"
    End If
    If Light11.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "PhotoAstrid"
    vpmtimer.addtimer 7000, "PhotoGone '"
    End If
    If Light3.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "PhotoRattleJuice"
    vpmtimer.addtimer 7000, "PhotoGone '"
    End If
    If Light2.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "PhotoInferno"
    vpmtimer.addtimer 7000, "PhotoGone '"
    End If
    If Light8.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "PhotodeliaNcharles"
    vpmtimer.addtimer 7000, "PhotoGone '"
    End If
    If Light4.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "PhotoOtho"
    vpmtimer.addtimer 7000, "PhotoGone '"
    End If
    If Light9.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "PhotoSandworm"
    vpmtimer.addtimer 7000, "PhotoGone '"
    End If
    If Light6.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "PhotoLydia"
    vpmtimer.addtimer 4500, "PhotoGone '"
    End If
    If Light1.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "Photojeremy"
    vpmtimer.addtimer 7000, "PhotoGone '"
    End If
    If Light10.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "PhotoRory"
    vpmtimer.addtimer 7000, "PhotoGone '"
    End If
    If Light12.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "PhotoWolf"
    vpmtimer.addtimer 7000, "PhotoGone '"
    End If
    If Light7.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "PhotoDelores"
    vpmtimer.addtimer 7000, "PhotoGone '"
    End If
    If BJLight.State =2 Then
    PhotoFlasher002.visible = True
    PhotoFlasher002.imageA = "PhotoBJBJ"
    vpmtimer.addtimer 7000, "PhotoGone '"
    End If
End Sub


Sub PhotoGone
    PhotoFlasher002.visible = False
End Sub


'****************************
' Sign Lights and Animations
'****************************


Sub StartLightSignSeq()
    SignTopLight001.State = 2
    SignTopLight002.State = 2
    SignTopLight003.State = 2
    SignTopLight004.State = 2
    SignTopLight005.State = 2
    SignTopLight006.State = 2
    SignTopLight007.State = 2
    SignTopLight008.State = 2
    SignTopLight009.State = 2
    SignTopLight010.State = 2
    SignTopLight011.State = 2
    SignTopLight012.State = 2
    '
    SignsideLLight001.State = 2
    SignsideLLight002.State = 2
    SignsideLLight003.State = 2
    SignsideLLight004.State = 2
    SignsideLLight005.State = 2
    SignsideLLight006.State = 2
    SignsideLLight007.State = 2
    '
    SignBottomLight001.State = 2
    SignBottomLight002.State = 2
    SignBottomLight003.State = 2
    SignBottomLight004.State = 2
    SignBottomLight005.State = 2
    SignBottomLight006.State = 2
    SignBottomLight007.State = 2
    SignBottomLight008.State = 2
    SignBottomLight009.State = 2
    SignBottomLight010.State = 2
    SignBottomLight011.State = 2
    SignBottomLight012.State = 2
    '
    SignsideRLight001.State = 2
    SignsideRLight002.State = 2
    SignsideRLight003.State = 2
    SignsideRLight004.State = 2
    SignsideRLight005.State = 2
    SignsideRLight006.State = 2
    SignsideRLight007.State = 2
    '
    SignArrowBLLight001.State = 2
    SignArrowBLLight002.State = 2
    SignArrowBLLight003.State = 2
    SignArrowBLLight004.State = 2
    SignArrowBLLight005.State = 2
    SignArrowBLLight006.State = 2
    SignArrowBLLight007.State = 2
    SignArrowBLLight008.State = 2
    '
    SignArrowBRLight001.State = 2
    SignArrowBRLight002.State = 2
    SignArrowBRLight003.State = 2
    SignArrowBRLight004.State = 2
    SignArrowBRLight005.State = 2
    SignArrowBRLight006.State = 2
    '
    SignFaceLight001.State = 2
    '
    SignArrowLLight001.State = 2
    SignArrowLLight002.State = 2
    SignArrowLLight003.State = 2
    SignArrowLLight004.State = 2
    SignArrowLLight005.State = 2
    '
    SignArrowRLight001.State = 2
    SignArrowRLight002.State = 2
    SignArrowRLight003.State = 2
    SignArrowRLight004.State = 2
    SignArrowRLight005.State = 2
    SignArrowRLight006.State = 2
End Sub




Sub StopLightSignCabSeq()
    SignTopLight001.State = 0
    SignTopLight002.State = 0
    SignTopLight003.State = 0
    SignTopLight004.State = 0
    SignTopLight005.State = 0
    SignTopLight006.State = 0
    SignTopLight007.State = 0
    SignTopLight008.State = 0
    SignTopLight009.State = 0
    SignTopLight010.State = 0
    SignTopLight011.State = 0
    SignTopLight012.State = 0
    '
    SignsideLLight001.State = 0
    SignsideLLight002.State = 0
    SignsideLLight003.State = 0
    SignsideLLight004.State = 0
    SignsideLLight005.State = 0
    SignsideLLight006.State = 0
    SignsideLLight007.State = 0
    '
    SignBottomLight001.State = 0
    SignBottomLight002.State = 0
    SignBottomLight003.State = 0
    SignBottomLight004.State = 0
    SignBottomLight005.State = 0
    SignBottomLight006.State = 0
    SignBottomLight007.State = 0
    SignBottomLight008.State = 0
    SignBottomLight009.State = 0
    SignBottomLight010.State = 0
    SignBottomLight011.State = 0
    SignBottomLight012.State = 0
    '
    SignsideRLight001.State = 0
    SignsideRLight002.State = 0
    SignsideRLight003.State = 0
    SignsideRLight004.State = 0
    SignsideRLight005.State = 0
    SignsideRLight006.State = 0
    SignsideRLight007.State = 0
    '
    SignArrowBLLight001.State = 0
    SignArrowBLLight002.State = 0
    SignArrowBLLight003.State = 0
    SignArrowBLLight004.State = 0
    SignArrowBLLight005.State = 0
    SignArrowBLLight006.State = 0
    SignArrowBLLight007.State = 0
    SignArrowBLLight008.State = 0
    '
    SignArrowBRLight001.State = 0
    SignArrowBRLight002.State = 0
    SignArrowBRLight003.State = 0
    SignArrowBRLight004.State = 0
    SignArrowBRLight005.State = 0
    SignArrowBRLight006.State = 0
    '
    SignFaceLight001.State = 0
    '
    SignArrowLLight001.State = 0
    SignArrowLLight002.State = 0
    SignArrowLLight003.State = 0
    SignArrowLLight004.State = 0
    SignArrowLLight005.State = 0
    '
    SignArrowRLight001.State = 0
    SignArrowRLight002.State = 0
    SignArrowRLight003.State = 0
    SignArrowRLight004.State = 0
    SignArrowRLight005.State = 0
    SignArrowRLight006.State = 0
End Sub


Sub StartLightSignDTSeq
    SignTopLightDT001.State = 2
    SignTopLightDT002.State = 2
    SignTopLightDT003.State = 2
    SignTopLightDT004.State = 2
    SignTopLightDT005.State = 2
    SignTopLightDT006.State = 2
    SignTopLightDT007.State = 2
    SignTopLightDT008.State = 2
    SignTopLightDT009.State = 2
    SignTopLightDT010.State = 2
    SignTopLightDT011.State = 2
    SignTopLightDT012.State = 2
    '
    SignSideLLightDT001.State = 2
    SignsideLLightDT002.State = 2
    SignsideLLightDT003.State = 2
    SignsideLLightDT004.State = 2
    SignsideLLightDT005.State = 2
    SignsideLLightDT006.State = 2
    SignsideLLightDT007.State = 2
    '
    SignBottomLightDT001.State = 2
    SignBottomLightDT002.State = 2
    SignBottomLightDT003.State = 2
    SignBottomLightDT004.State = 2
    SignBottomLightDT005.State = 2
    SignBottomLightDT006.State = 2
    SignBottomLightDT007.State = 2
    SignBottomLightDT008.State = 2
    SignBottomLightDT009.State = 2
    SignBottomLightDT010.State = 2
    SignBottomLightDT011.State = 2
    SignBottomLightDT012.State = 2
    '
    SignsideRLightDT001.State = 2
    SignsideRLightDT002.State = 2
    SignsideRLightDT003.State = 2
    SignsideRLightDT004.State = 2
    SignsideRLightDT005.State = 2
    SignsideRLightDT006.State = 2
    SignsideRLightDT007.State = 2
    '
    SignArrowBLLightDT001.State = 2
    SignArrowBLLightDT002.State = 2
    SignArrowBLLightDT003.State = 2
    SignArrowBLLightDT004.State = 2
    SignArrowBLLightDT005.State = 2
    SignArrowBLLightDT006.State = 2
    '
    SignArrowBRLightDT001.State = 2
    SignArrowBRLightDT002.State = 2
    SignArrowBRLightDT003.State = 2
    SignArrowBRLightDT004.State = 2
    '
    SignFaceLightDT001.State = 2
    '
    SignArrowLLightDT001.State = 2
    SignArrowLLightDT002.State = 2
    SignArrowLLightDT003.State = 2
    SignArrowLLightDT004.State = 2
    SignArrowLLightDT005.State = 2
    '
    SignArrowRLightDT001.State = 2
    SignArrowRLightDT002.State = 2
    SignArrowRLightDT003.State = 2
    SignArrowRLightDT004.State = 2
    SignArrowRLightDT005.State = 2
    SignArrowRLightDT006.State = 2
End Sub


Sub StopLightSignDTSeq()
    SignTopLightDT001.State = 0
    SignTopLightDT002.State = 0
    SignTopLightDT003.State = 0
    SignTopLightDT004.State = 0
    SignTopLightDT005.State = 0
    SignTopLightDT006.State = 0
    SignTopLightDT007.State = 0
    SignTopLightDT008.State = 0
    SignTopLightDT009.State = 0
    SignTopLightDT010.State = 0
    SignTopLightDT011.State = 0
    SignTopLightDT012.State = 0
    '
    SignSideLLightDT001.State = 0
    SignsideLLightDT002.State = 0
    SignsideLLightDT003.State = 0
    SignsideLLightDT004.State = 0
    SignsideLLightDT005.State = 0
    SignsideLLightDT006.State = 0
    SignsideLLightDT007.State = 0
    '
    SignBottomLightDT001.State = 0
    SignBottomLightDT002.State = 0
    SignBottomLightDT003.State = 0
    SignBottomLightDT004.State = 0
    SignBottomLightDT005.State = 0
    SignBottomLightDT006.State = 0
    SignBottomLightDT007.State = 0
    SignBottomLightDT008.State = 0
    SignBottomLightDT009.State = 0
    SignBottomLightDT010.State = 0
    SignBottomLightDT011.State = 0
    SignBottomLightDT012.State = 0
    '
    SignsideRLightDT001.State = 0
    SignsideRLightDT002.State = 0
    SignsideRLightDT003.State = 0
    SignsideRLightDT004.State = 0
    SignsideRLightDT005.State = 0
    SignsideRLightDT006.State = 0
    SignsideRLightDT007.State = 0
    '
    SignArrowBLLightDT001.State = 0
    SignArrowBLLightDT002.State = 0
    SignArrowBLLightDT003.State = 0
    SignArrowBLLightDT004.State = 0
    SignArrowBLLightDT005.State = 0
    SignArrowBLLightDT006.State = 0
    '
    SignArrowBRLightDT001.State = 0
    SignArrowBRLightDT002.State = 0
    SignArrowBRLightDT003.State = 0
    SignArrowBRLightDT004.State = 0
    '
    SignFaceLightDT001.State = 0
    '
    SignArrowLLightDT001.State = 0
    SignArrowLLightDT002.State = 0
    SignArrowLLightDT003.State = 0
    SignArrowLLightDT004.State = 0
    SignArrowLLightDT005.State = 0
    '
    SignArrowRLightDT001.State = 0
    SignArrowRLightDT002.State = 0
    SignArrowRLightDT003.State = 0
    SignArrowRLightDT004.State = 0
    SignArrowRLightDT005.State = 0
    SignArrowRLightDT006.State = 0
End Sub



Sub SignTopArrowsON
    SignArrowLLight001.State = 2
    SignArrowLLight002.State = 2
    SignArrowLLight003.State = 2
    SignArrowLLight004.State = 2
    SignArrowLLight005.State = 2
    '
    SignArrowRLight001.State = 2
    SignArrowRLight002.State = 2
    SignArrowRLight003.State = 2
    SignArrowRLight004.State = 2
    SignArrowRLight005.State = 2
    SignArrowRLight006.State = 2
End Sub


Sub SignTopArrowsOff
    SignArrowLLight001.State = 0
    SignArrowLLight002.State = 0
    SignArrowLLight003.State = 0
    SignArrowLLight004.State = 0
    SignArrowLLight005.State = 0
    '
    SignArrowRLight001.State = 0
    SignArrowRLight002.State = 0
    SignArrowRLight003.State = 0
    SignArrowRLight004.State = 0
    SignArrowRLight005.State = 0
    SignArrowRLight006.State = 0
End Sub


Sub AllSignLightsDT
    StartLightSignDTSeq
End Sub


Sub AllSignLightsCab
    StartLightSignSeq
End Sub


Sub AllSignLightsCabStop
    StopLightSignCabSeq
   CabFlashTimer.Enabled = False
   CabFlashTimer2.Enabled = False
End Sub


Sub AllSignLightsDTStop
    StopLightSignDTSeq
    DTFlashTimer.Enabled = False
    DTFlashTimer2.Enabled = False
End Sub


Sub SignLightss
If Table1.ShowDT = True then
   AllSignLightsCabStop
   AllSignLightsDT
   'SignTopArrowsON
   DTFlashTimer.Enabled = True
   '
   CabFlashTimer.Enabled = False
   CabFlashTimer2.Enabled = False
Else
   AllSignLightsCab
   AllSignLightsDTStop
   'SignTopArrowsON
   CabFlashTimer.Enabled = True
   '
   DTFlashTimer.Enabled = False
   DTFlashTimer2.Enabled = False
   End If
End Sub



Sub SignFlashCab
    If Table1.ShowDT = False then
    SignCabLightSeq.UpdateInterval = 10
    SignCabLightSeq.Play SeqRandom, 50, , 1000
    End If
End Sub



Sub CabFlashTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If Table1.ShowDT = True then Exit Sub
    CabFlashTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    SignFlashCab
    CabFlashTimer2.Enabled = True
    
End Sub


Sub CabFlashTimer2_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If Table1.ShowDT = True then Exit Sub
    CabFlashTimer2.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    SignFlashCab
    CabFlashTimer.Enabled = True
End Sub



Sub SignFlashDT
    If Table1.ShowDT = True then
    SignDTLightSeq.UpdateInterval = 10
    SignDTLightSeq.Play SeqRandom, 50, , 1000
    End If
End Sub



Sub DTFlashTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If Table1.ShowDT = False then Exit Sub
    DTFlashTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    SignFlashDT
    DTFlashTimer2.Enabled = True
    
End Sub


Sub DTFlashTimer2_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    If Table1.ShowDT = False then Exit Sub
    DTFlashTimer2.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    SignFlashDT
    DTFlashTimer.Enabled = True
End Sub



'*************************
' Wizard Mode Start
'*************************

Sub wizghost1
    'wizghostunderkicker001.Kick 180,5:
    wizghostkicker001.Kick 25,100:wizghostkicker001.Enabled = 1
    wizghostkicker002.Kick 95,100:wizghostkicker002.Enabled = 1
    wizghostkicker003.Kick 180,100:wizghostkicker003.Enabled = 1
    wizghostkicker004.Kick 275,100:wizghostkicker004.Enabled = 1
End Sub



Sub Wiz1kickit
    wizghostkicker001.Kick 40,100:wizghostkicker001.Enabled = 0
End Sub


Sub wizghostkicker001_hit
    wizghostkicker001.Kick 25,100:
End Sub


Sub wizghostkicker002_hit
    wizghostkicker002.Kick 95,100:
End Sub


Sub wizghostkicker003_hit
    wizghostkicker003.Kick 180,100:
End Sub




Sub wizghostkicker004_hit
    wizghostkicker004.Kick 275,100:
End Sub
	
	
	Sub underkicker001_Hit
    underkicker001.DestroyBall:
    wizghostkicker001.CreateBall:wizghostkicker001.Enabled = 0:underkicker001.Enabled = 0
    vpmtimer.addtimer 11000, "wizghost1 '"
End Sub


Sub underkicker002_Hit
    underkicker002.DestroyBall:
    wizghostkicker002.CreateBall:wizghostkicker002.Enabled = 0:underkicker002.Enabled = 0
End Sub



Sub underkicker003_Hit
    underkicker003.DestroyBall:
    wizghostkicker003.CreateBall:wizghostkicker003.Enabled = 0:underkicker003.Enabled = 0
End Sub



Sub underkicker004_Hit
    underkicker004.DestroyBall:
    wizghostkicker004.CreateBall:wizghostkicker004.Enabled = 0:underkicker004.Enabled = 0
End Sub


Sub WizStartKill
    DisableFlippers False
    MagicRamp.collidable=0
    MagicRamp001.collidable=0
    wizghostkicker001.Enabled = 0
    wizghostkicker002.Enabled = 0
    wizghostkicker003.Enabled = 0
    wizghostkicker004.Enabled = 0
    underkicker001.Enabled = 0
    underkicker002.Enabled = 0
    underkicker003.Enabled = 0
    underkicker004.Enabled = 0
    beetlejuice001.visible = 0
    beetlejuice002.visible = 1
    FlagTime26.Enabled = True
    HouseGate.Open = 1
    ColorChangeTimer001.Enabled = True
    Zblocker.isdropped = 1
    Zblocker001.isdropped = 1
    DayoLight. State =1
    OpenHouseGate
    StopPurp
End Sub



Sub WizPreStart
    EnableBallSaver 20
    AddMultiball 4
    bjlight.State = 2
    Portal.visible = 0
    Portal002.visible = 0
    ShowtimeLight. State = 0
    NoTiltLight.State = 1
    NoTiltLight001.State = 1
    kicker002.Enabled = 0
    trigger002.Enabled = False
    Zblocker.isdropped = 1
    Zblocker001.isdropped = 1
    ZombieHand007.visible = 0
    EndOfModeFlasher.State =0
    FlagTime24.Enabled = False
    Trigger002.Enabled = True
    KillDelMode
    kicker002.Enabled = 0
    MagicRamp.collidable=1
    MagicRamp001.collidable=1
    wizghostkicker001.Enabled = 1
    wizghostkicker002.Enabled = 1
    wizghostkicker003.Enabled = 1
    wizghostkicker004.Enabled = 1
    underkicker001.Enabled = 1
    underkicker002.Enabled = 1
    underkicker003.Enabled = 1
    underkicker004.Enabled = 1
    beetlejuice001.visible = 1
    beetlejuice.visible = 0
    FlagTime25.Enabled = True
    PreWizKickerTrigger.Enabled = False
    PreWizKicker.Enabled = 0
    PreWizKickOut.Enabled = 0
    ColorChangeTimer001.Enabled = True
    DayoLight. State =1
    table1.ColorGradeImage = "LUT7"
    ChangeGIIntensity 3
    SwitchBob
    WizFXPreStarts1.Enabled = True
    WizFXPreStarts2.Enabled = True
    WizFXPreStarts3.Enabled = True
    WizFXPreStarts4.Enabled = True
End Sub


Sub WizFXPreStarts1_Timer
    WizFXPreStarts1.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    StartStars
    StartTorch
    StartHeadBang
    OpenHouseGate
    WizStartKill
End Sub


Sub WizFXPreStarts2_Timer
    WizFXPreStarts2.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    StartPurp
    PurpZapp
End Sub


Sub WizFXPreStarts3_Timer
    WizFXPreStarts3.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    'WizStartKill
End Sub


Sub WizFXPreStarts4_Timer
    WizFXPreStarts4.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    FlagTime25.Enabled = False
End Sub




Sub WizPreTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    WizPreTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    FlagTime25.Enabled = True
    WizPreStart
    UpdateBattleLights:StartBattle
    pupwiz
    pupwizardFullDMD
    puptopperwizard
    pupMute
    EndOfModeOff
    EnableBallSaver 20
    WizDrainKickersAllOff
    StartCosmicFlippers
    GlowBallAllOn
    vpmtimer.addtimer 4000, "WizDrainKickersAllOn '"
    PreWizKickerTrigger.Enabled = False
    PreWizKicker.Enabled = 0
    PreWizKickOut.Enabled = 0
    WormSaveLight.State = 0
    PrewizTarget001.isdropped= 1
    WizardModeTimer.Enabled = True
End Sub


Sub StartPreWizardMode
    EnableBallSaver 1
    AutoKicker001.Enabled = 1
    vpmtimer.addtimer 5000, "AutoKicker001.Enabled = 0 '"
    PrewizTarget001.isdropped= 0
    WizPreTimer.Enabled = True
    EndOfModeTimer.Enabled = False
    PreWizKickerTrigger001.Enabled = False
    PreWizKicker001.Enabled = 0
    PreWizKickerTrigger.Enabled = True
    bjlight.State = 2
    Portal.visible = 0
    Portal002.visible = 0
    ShowtimeLight. State = 0
    NoTiltLight.State = 1
    NoTiltLight001.State = 1
    kicker002.Enabled = 0
    trigger002.Enabled = False
    BJGreenFade004. State = 0
    Zblocker001.isdropped = 1
    GlowBallAllOn
    EndOfModeOn
End Sub


Sub EndBJWizardMode
    '
End Sub


Sub WizDrainKickersAllOn
    wizkilldrainkicker.Enabled = 1
    wizkilldrainkicker001.Enabled = 1
    wizkilldrainkicker002.Enabled = 1
End Sub


Sub WizDrainKickersAllOff
    wizkilldrainkicker.Enabled = 0
    wizkilldrainkicker001.Enabled = 0
    wizkilldrainkicker002.Enabled = 0
End Sub

'****************
'cosmic Flippers
'****************
Dim i31, i32
i31 = 0
i32 = 0

Sub cosmicflippertimer_timer
    LeftFlipperTop.image = "RC" &i31
    RightFlipperTop.image = "RC" &i32
    i31 = (i31 + 1) MOD 22
    i32 = (i32 + 1) MOD 22
End Sub

Sub StartCosmicFlippers
    cosmicflippertimer.Enabled = True
End Sub


Sub StopCosmicFlippers
    cosmicflippertimer.Enabled = False
    LeftFlipperTop.image = "flipper_topS1"
    RightFlipperTop.image = "flipper_topS1"
End Sub


Sub WizardModeTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    WizardModeTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    EndofWizardTimer.Enabled = True
    EndOfModeTimer.Enabled = False
    table1.ColorGradeImage = "LUT5"
    ChangeGIIntensity 1
    GlowBallAllOff
    StopStars
    StopCosmicFlippers
    SwitchBobBack
    StopTorch
    StopHeadbang
    EndOfModeOn
    DisableFlippers True
    DayoLight. State =0
    ColorChangeTimer001.Enabled = False
    ColorChangeTimer002.Enabled = False
    ColorChangeTimer003.Enabled = False
    ColorChangeTimer004.Enabled = False
    bjlight.State = 1
    vpmtimer.addtimer 36000, "FlagTime28.Enabled = True '"
    vpmtimer.addtimer 36000, "Endjuice '"
End Sub


Sub EndofWizardTimer_Timer
    EndofWizardTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    OpenHouseGate
    StartTheGame
    pupbase
    puptopperbase
    pupfulldmdbase
    EndOfModeOff
    NoTiltLight001.State = 0
    NoTiltLight.State = 0
    wizfinishedLight.State = 1
    FlagTime28.Enabled = False
    EndOfModeTimer.Enabled = False
    wizkilldrainkicker.Enabled = 0
    wizkilldrainkicker001.Enabled = 0
    wizkilldrainkicker002.Enabled = 0
    KillAutokickerLight.State = 1
    vpmtimer.addtimer 3900, "DisableFlippers False '"
    vpmtimer.addtimer 4100, "bjlight.State = 0 '"
    vpmtimer.addtimer 5100, "wizfinishedLight.State = 0 '"
    vpmtimer.addtimer 9000, "KillAutokickerLight.State = 0 '"
    vpmtimer.addtimer 10000, "AutoKicker002.Enabled = 0 '"
End Sub


Sub wizkilldrainkicker_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    wizkilldrainkicker.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub wizkilldrainkicker001_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    wizkilldrainkicker001.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub wizkilldrainkicker002_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    wizkilldrainkicker002.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub Endjuice
    beetlejuice003.visible = 1
    beetlejuice002.visible = 0
End Sub 


'*************************
' PUP Base Drain and Intro
'*************************
    
Sub pupbase
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",0,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub puptopperbase
    PuPlayer.playlistplayex pTopper2,"topperbase","basetopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopper
    PuPlayer.playlistplayex pTopper2,"fulldmdbase","fulldmdBase.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub pupfulldmdbase
    PuPlayer.playlistplayex pFullDMD,"fulldmdbase","fulldmdBase.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub pupintro
    PuPlayer.playlistplayex pBackglass,"videointro","",introvol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupintroStart
    PuPlayer.playlistplayex pBackglass,"videointro","intro1.mkv",introvol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupdrain
    PuPlayer.playlistplayex pBackglass,"videodrain","",drainvol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",drainvol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupgameover
    PuPlayer.playlistplayex pBackglass,"gameover","endofgame.mkv",videovol,1
    PuPlayer.playlistplayex pBackglass,"videointro","",videovol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupstartup
    PuPlayer.playlistplayex pBackglass,"videostart","start.mkv",0,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",0,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub puphighscore
    PuPlayer.playlistplayex pBackglass,"Highscore","highscore.mkv",videovol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",videovol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


'*************************
' PUP Topper Mode Videos
'*************************

Sub puptopperastrid
    PuPlayer.playlistplayex pTopper2,"topper","astridtopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopperwolf
    PuPlayer.playlistplayex pTopper2,"topper","wolftopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopperanb
    PuPlayer.playlistplayex pTopper2,"topper","anbtopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopperdayo
    PuPlayer.playlistplayex pTopper2,"topper","dayotopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopperdel
    PuPlayer.playlistplayex pTopper2,"topper","deltopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopperinferno
    PuPlayer.playlistplayex pTopper2,"topper","infernotopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopperjer
    PuPlayer.playlistplayex pTopper2,"topper","jertopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopperlydia
    PuPlayer.playlistplayex pTopper2,"topper","lydiatopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopperotho
    PuPlayer.playlistplayex pTopper2,"topper","othotopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopperrattlejuice
    PuPlayer.playlistplayex pTopper2,"topper","rattlejuicetopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopperrory
    PuPlayer.playlistplayex pTopper2,"topper","rorytopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptoppersandworm
    PuPlayer.playlistplayex pTopper2,"topper","sandwormtopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopperwizard
    PuPlayer.playlistplayex pTopper2,"wizardtopper","WizTopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub


Sub puptopperMiniPF
    PuPlayer.playlistplayex pTopper2,"topper","MPFTopper.mkv",0,1
    PuPlayer.SetBackground pTopper2,1
End Sub




'*************************
' PUP FullDMD Mode Videos
'*************************

Sub pupANBFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","anbfulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub pupastridFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","astridfulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub pupdelFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","delfulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub pupdirFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","dirfulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub puprattleFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","rattlefulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub puproryFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","roryfulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub pupwolfFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","wolffulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub pupwormFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","wormfulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub pupdayoFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","dayofulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub puplydiaFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","lydiafulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub pupjeremyFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","jerfulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub pupothoFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","othofulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub pupwizardFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","wizardfulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


Sub pupMiniPFFullDMD
    PuPlayer.playlistplayex pFullDMD,"fulldmd","MPFfulldmd.mkv",0,1
    PuPlayer.SetBackground pFullDMD,1
End Sub


'*************************
' PUP Mode Videos
'*************************

Sub pupANB
    PuPlayer.playlistplayex pBackglass,"videoanb","ANB.mkv",anbvol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupjeremy
    PuPlayer.playlistplayex pBackglass,"videojeremy","jeremy.mkv",jeremyvol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub puprory
    PuPlayer.playlistplayex pBackglass,"videorory","rory.mkv",roryvol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupwolf
    PuPlayer.playlistplayex pBackglass,"videowolf","wolf.mkv",wolfvol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupsoulsucker
    PuPlayer.playlistplayex pBackglass,"videosoulsucker","soulsucker.mkv",soulsuckervol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupastrid
    PuPlayer.playlistplayex pBackglass,"videoastrid","astrid.mkv",astridvol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub puprattlejuice
    PuPlayer.playlistplayex pBackglass,"videorattlejuice","rattlejuice.mkv",rattlejuicevol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupdayo
    PuPlayer.playlistplayex pBackglass,"videodayo","dayo.mkv",dayovol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub puplydia
    PuPlayer.playlistplayex pBackglass,"videolydia","lydia.mkv",lydiavol,1
    PuPlayer.SetBackground pBackglass,1
End Sub



Sub pupsandworm
    PuPlayer.playlistplayex pBackglass,"videosandworm","Sandworm.mkv",sandwormvol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupinferno
    PuPlayer.playlistplayex pBackglass,"videodir","DTInferno.mkv",infernovol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupotho
    PuPlayer.playlistplayex pBackglass,"videootho","Otho.mkv",othovol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupwiz
    PuPlayer.playlistplayex pBackglass,"videowizard","WIZARDJUICE.mkv",wizardvol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",wizardvol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupMiniPF
    PuPlayer.playlistplayex pBackglass,"MiniPF","MPF.mkv",100,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",100,1
    PuPlayer.SetBackground pBackglass,1
End Sub


'*************************
' PUP Mode End Videos
'*************************

Sub pupothoend
    PuPlayer.playlistplayex pBackglass,"videoendmode","othoend.mkv",endofmodevol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",endofmodevol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupdirend
    PuPlayer.playlistplayex pBackglass,"videoendmode","dirend.mkv",endofmodevol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",endofmodevol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupwolfend
    PuPlayer.playlistplayex pBackglass,"videoendmode","wolfend.mkv",endofmodevol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",endofmodevol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub puproryend
    PuPlayer.playlistplayex pBackglass,"videoendmode","roryend.mkv",endofmodevol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",endofmodevol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupdelend
    PuPlayer.playlistplayex pBackglass,"videoendmode","delend.mkv",endofmodevol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",endofmodevol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupjerend
    PuPlayer.playlistplayex pBackglass,"videoendmode","jerend.mkv",endofmodevol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",endofmodevol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub puprattleend
    PuPlayer.playlistplayex pBackglass,"videoendmode","rattleend.mkv",endofmodevol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",endofmodevol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupsandwormend
    PuPlayer.playlistplayex pBackglass,"videoendmode","sandwormend.mkv",endofmodevol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",endofmodevol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupanbend
    PuPlayer.playlistplayex pBackglass,"videoendmode","anbend.mkv",endofmodevol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",endofmodevol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub puplydiaend
    PuPlayer.playlistplayex pBackglass,"videoendmode","lydiaend.mkv",80,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",80,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupastridend
    PuPlayer.playlistplayex pBackglass,"videoendmode","astridend.mkv",85,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",85,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupwizardend
    PuPlayer.playlistplayex pBackglass,"EndOfWizardMode","wizend.mkv",videovol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",videovol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub pupdayoend
    PuPlayer.playlistplayex pBackglass,"videoendmode","dayoend.mkv",endofmodevol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",endofmodevol,1
    PuPlayer.SetBackground pBackglass,1
End Sub


Sub windayo
    If light8.state = 1 Then
    pupdayoend
    DMD "", CL("DAYO COMPLETED"), "_", eNone, eBlinkFast, eNone, 1000, True, ""
    End If
End Sub 


Sub windayoTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    windayoTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    windayo
End Sub


'*************************
' PUP Showtime Videos
'*************************

Sub pupshowtime
    If Light5.State = 2 then
    barbshowtime1
    End If
    If Light7.State = 2 then
    delshowtime1
    End If
    If Light11.State = 2 then
    astridshowtime1
    End If
    If Light10.State = 2 then
    roryshowtime1
    End If
    If Light12.State = 2 then
    wolfshowtime1
    End If
    If Light8.State = 2 then
    dinnershowtime1
    End If
    If Light4.State = 2 then
    othoshowtime1
    End If
    If Light1.State = 2 then
    jershowtime1
Else
    lydiashowtime1
    End If
End Sub


Sub pupshowtime2
    If Light5.State = 2 then
    barbshowtime2
    End If
    If Light11.State = 2 then
    astridshowtime2
    End If
    If Light10.State = 2 then
    roryshowtime2
    End If
    If Light8.State = 2 then
    dinnershowtime2
    End If
    If Light4.State = 2 then
    othoshowtime2
    End If
    If Light7.State = 2 then
    delshowtime2
    End If
    If Light12.State = 2 then
    wolfshowtime2
    End If
    If Light1.State = 2 then
    jershowtime2
Else
    Lydiashowtime2
    End If
End Sub




Sub barbshowtime1
    If Light5.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime1","showtimebarb1.mkv",showtime2vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime2vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub barbshowtime2
    If Light5.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime2","showtimebarb2.mkv",showtime2vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime2vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub delshowtime1
    If Light7.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime1","delshowtime1.mkv",showtime1vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime1vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub delshowtime2
    If Light7.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime2","bjshowtime3.mkv",videovol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",videovol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub astridshowtime1
    If Light11.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime1","astridshowtime1.mkv",showtime3vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime3vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub astridshowtime2
    If Light11.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime2","astridshowtime2.mkv",showtime1vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime1vol,1
    PuPlayer.SetBackground pBackglass,1
end If
End Sub


Sub roryshowtime1
    If Light10.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime1","roryshowtime1.mkv",videovol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",videovol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub roryshowtime2
    If Light10.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime2","roryshowtime2.mkv",videovol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",videovol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub wolfshowtime1
    If Light12.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime1","wolfshowtime1.mkv",videovol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",videovol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub wolfshowtime2
    If Light12.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime2","bjshowtime4.mkv",showtime2vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime2vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub dinnershowtime1
    If Light8.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime1","bjshowtime1.mkv",showtime2vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime2vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub dinnershowtime2
    If Light8.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime2","bjshowtime2.mkv",showtime2vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime2vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub othoshowtime1
    If Light4.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime1","bjshowtime2.mkv",videovol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",videovol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub othoshowtime2
    If Light4.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime2","bjshowtime1.mkv",showtime2vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime2vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub jershowtime1
    If Light1.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime1","bjshowtime3.mkv",videovol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",videovol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub jershowtime2
    If Light1.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime2","bjshowtime4.mkv",showtime2vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime2vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub Lydiashowtime1
    If Light6.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime1","showtime1.mkv",showtime1vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime1vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub Lydiashowtime2
    If Light6.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime2","showtime2.mkv",showtime1vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime1vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub sandwormshowtime1
    If Light9.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime1","showtime1.mkv",showtime1vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime1vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub sandwormshowtime2
    If Light9.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime2","showtime2.mkv",showtime1vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime1vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub infernoshowtime1
    If Light2.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime1","showtime1.mkv",showtime1vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime1vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub infernoshowtime2
    If Light2.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime2","showtime2.mkv",showtime1vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime1vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub rattleshowtime1
    If Light3.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime1","showtime1.mkv",showtime1vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime1vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub


Sub rattleshowtime2
    If Light3.State = 2 then
    PuPlayer.playlistplayex pBackglass,"videoshowtime2","showtime2.mkv",showtime1vol,1
    PuPlayer.playlistplayex pBackglass,"videobase","Base.mkv",showtime1vol,1
    PuPlayer.SetBackground pBackglass,1
End If
End Sub



'*************************
' PUP Background Audio
'*************************

Sub pupBGmusicstart
    PuPlayer.playlistplayex pMusic,"audiobg","2.mp3",soundtrackvol,1
    PuPlayer.SetLoop pMusic,1
End Sub


Sub pupBGmusicrestart
    PuPlayer.playlistplayex pMusic,"audiobg","",soundtrackvol,1
    PuPlayer.SetLoop pMusic,1
End Sub


Sub pupMute
    PuPlayer.playlistplayex pMusic,"audiomute","Mute.mp3",0,1
    PuPlayer.SetLoop pMusic,1
End Sub


Sub KillMusicTrigger
    MusicRestartTrigger.Enabled = False
End Sub
    


Sub MusicRestartTrigger_Hit
    pupBGmusicrestart
    vpmtimer.addtimer 50, "KillMusicTrigger '"
End Sub


'*************************
' Disable Flippers
'*************************

Dim bFlippersEnabled
Sub DisableFlippers(enabled)
    If enabled Then
        SolLFlipper 0
        SolRFlipper 0
        bFlippersEnabled = 0
    Else
        bFlippersEnabled = 1
    End If
End Sub



'*************************
' Sandwomd Saver
'*************************

Sub WormSaver
    WormSave.x = 433.4321
    WormSave.y = 2030.632
    WormSave.z = 35
    WormSaveKicker. Enabled = 0
    WormsaveRamp.collidable=0
End Sub


Sub WormSaveKicker_Hit
    vpmtimer.addtimer 1000, "WormKick '"
    WormSaveLight. state = 0
End Sub

Sub WormKick
    WormSaveKicker.Kick -1,25:WormSave.y = 1866.632
    PlaySound "Monster Roar"'
    PlayMonsterScream
    vpmtimer.addtimer 1000, "WormSaver '"
End Sub


Sub sandwormsaver
    If WormSaveLight.State = 2 Then
        WormSaveKicker. Enabled = 1
    End If
End Sub

Sub KnockKnock
    PlaySound "KNOCK 3 TIMES"
End Sub


'*************************
' Now Serving Counter
'*************************

Sub CounterNS
    if Light11. state = 2 then
    Counter.Image = "counter1"
    End If
    if Light12. state = 2 then
    Counter.Image = "counter2"
    End If 
    if Light9. state = 2 then
    Counter.Image = "counter3"
    End If 
    if Light10. state = 2 then
    Counter.Image = "counter4"
    End If 
    if Light7. state = 2 then
    Counter.Image = "counter5"
    End If 
    if Light8. state = 2 then
    Counter.Image = "counter6"
    End If 
    if Light5. state = 2 then
    Counter.Image = "counter7"
    End If 
    if Light6. state = 2 then
    Counter.Image = "counter8"
    End If 
    if Light1. state = 2 then
    Counter.Image = "counter9"
    End If 
    if Light2. state = 2 then
    Counter.Image = "counter12"
    End If 
    if Light4. state = 2 then
    Counter.Image = "counter11"
    End If 
    if Light3. state = 2 then
    Counter.Image = "counter10"
    End If 
    if BJLight. state = 2 then
    Counter.Image = "counter13"
    End If 
End Sub


Sub CounterTrigger_Hit
    CounterNS
End Sub


'*************************
' Drain and Grave Quotes
'*************************

Sub Loosers
    Dim tmp
    tmp = INT(RND * 4)
    Select Case tmp
        Case 0:vpmtimer.addtimer 2500, "PlaySound ""cutadeal"" '"
        Case 1:vpmtimer.addtimer 2500, "PlaySound ""nicemodel"" '"
        Case 2:vpmtimer.addtimer 2500, "PlaySound ""workwithme"" '"
        Case 3:vpmtimer.addtimer 2500, "PlaySound ""loosers"" '"
    End Select
    'PlaySound "loosers"
End Sub


Sub Looser
    PlaySound "loosers"
End Sub



Sub Stopit
    StopSound "takeanumber"
    StopSound "callcenter"
End Sub


Sub Callcenter
    if BJLight.state = 2 or KillCallcenterLight.state = 1  or BallsOnPlayfield = 2 or BallsOnPlayfield = 3 or BallsOnPlayfield = 4 or BallsOnPlayfield = 5  Then exit Sub
    StopSound quote
    Dim tmp
    tmp = INT(RND * 5)
    Select Case tmp
        Case 0:PlaySound "takeanumber"
        Case 1:PlaySound "callcenter"
        Case 2:PlaySound "54mill"
        Case 3:PlaySound "Appointment"
        Case 4:PlaySound "info"
    End Select
End Sub


Sub CallAnnouncement
    PlaySound "Announcement NS"
End Sub


Sub Newarrivals
    If BJLight.state = 2 or KillCallcenterLight.state = 1 or BallsOnPlayfield = 2 or BallsOnPlayfield = 3 or BallsOnPlayfield = 4 or BallsOnPlayfield = 5 Then exit Sub
    StopSound quote
    PlaySound "newarrivals"
End Sub




'***************************
'  left ramp charge trigger
'***************************

Sub LeftRampcharge_Hit
    If light43.State = 2 Then
        DMD CL("CHARGE AWARD"), CL(jackpot(CurrentPlayer)), "_", eNone, eBlinkFast, eNone, 1000, True, ""
        AddScore Jackpot(CurrentPlayer)
        LightEffect 2
        FlashEffect 2
   End If
End Sub


'***********
'  torch
'***********
Dim i1, i2, i3, i4, i10, i11, i12, i13
i1 = 0
i2 = 4
i3 = 6
i4 = 7
i10 = 0
i11 = 4
i12 = 4
i13 = 0

Sub torchtimer_timer
    torch1.visible = 1
    torch2.visible = 1
    torch3.visible = 1
    torch4.visible = 1
    torch1.ImageA = "torch" &i1
    torch2.imageA = "torch" &i2
    torch3.imageA = "torch" &i3
    torch4.imageA = "torch" &i4
    Ramp16.Image = "RF" &i10
    Ramp13.image = "RF" &i11
    Ramp15.image = "RF" &i12
    Ramp14.image = "RF" &i13
    i1 = (i1 + 1) MOD 8
    i2 = (i2 + 1) MOD 8
    i3 = (i3 + 1) MOD 8
    i4 = (i4 + 1) MOD 8
    i10 = (i10 + 1) MOD 8
    i11 = (i11 + 1) MOD 8
    i12 = (i12 + 1) MOD 8
    i13 = (i13 + 1) MOD 8
End Sub


Sub StartTorch
    torchtimer.Enabled = True
End Sub


Sub StopTorch
    torchtimer.Enabled = False
    Ramp16.Image = "ramp_holes" 
    Ramp13.image = "ramp_holes" 
    Ramp15.image = "ramp_holes" 
    Ramp14.image = "ramp_holes"
    torch1.visible = 0
    torch2.visible = 0
    torch3.visible = 0
    torch4.visible = 0
End Sub


'LeftFlipperTop
'***********
'cosmic ramp
'***********
Dim i16, i17, i18, i19, i20, i21
i16 = 0
i17 = 4
i18 = 4
i19 = 0
i20 = 6
i21 = 6

Sub cosmictimer_timer
    Ramp16.Image = "RC" &i16
    Ramp13.image = "RC" &i17
    Ramp15.image = "RC" &i18
    Ramp14.image = "RC" &i19
    LeftFlipperTop.image = "RC" &i19
    RightFlipperTop.image = "RC" &i19
    i16 = (i16 + 1) MOD 22
    i17 = (i17 + 1) MOD 22
    i18 = (i18 + 1) MOD 22
    i19 = (i19 + 1) MOD 22
End Sub


Sub StartCosmic
    cosmictimer.Enabled = True
End Sub


Sub StopCosmic
    cosmictimer.Enabled = False
    Ramp16.Image = "ramp_holes" 
    Ramp13.image = "ramp_holes" 
    Ramp15.image = "ramp_holes" 
    Ramp14.image = "ramp_holes"
    LeftFlipperTop.image = "flipper_topS1"
    RightFlipperTop.image = "flipper_topS1"
End Sub



'***********
'  purp
'***********
Dim i5, i6 ,i7 ,i8
i5 = 1
i6 = 4
i7 = 0
i8 = 3


Sub purptimer_timer
    purp1.ImageA = "purple" &i5
    purp2.imageA = "purple" &i6
    purp3.ImageA = "purple" &i7
    purp4.imageA = "purple" &i8
    i5 = (i5 + 1) MOD 8
    i6 = (i6 + 1) MOD 8
    i7 = (i6 + 1) MOD 8
    i8 = (i6 + 1) MOD 8
End Sub


Sub StartPurp
    If Table1.ShowDT = True then
    vpmtimer.addtimer 50, "purp1.visible = 1 '"
    vpmtimer.addtimer 50, "purp2.visible = 1 '"
    purptimer.Enabled = True
    Else
    vpmtimer.addtimer 50, "purp3.visible = 1 '"
    vpmtimer.addtimer 50, "purp4.visible = 1 '"
    purptimer.Enabled = True
    End If
End Sub


Sub StopPurp
    purptimer.Enabled = False
    purp1.visible = 0
    purp2.visible = 0
    purp3.visible = 0
    purp4.visible = 0
End Sub


Sub PurpZapp
    PlaySound "PurpZap"
End Sub



'***********
'  Stars
'***********
Dim i9
i9 = 2



Sub starstimer_timer
    stars.ImageA = "S" &i9
    i9 = (i9 + 1) MOD 8
End Sub


Sub StartStars
    starstimer.Enabled = True
    vpmtimer.addtimer 200, "Stars.visible = 1 '"
End Sub


Sub StopStars
    starstimer.Enabled = False
    Stars.visible = 0
End Sub



'***********
'  Electro
'***********
Dim i25
i25 = 0



Sub Electrotimer_timer
    ElectroFlasher001.ImageA = "EL" &i25
    i25 = (i25 + 1) MOD 8
End Sub


Sub StartElectro
    Electrotimer.Enabled = True
End Sub


Sub StopElectro
    Electrotimer.Enabled = False
    ElectroFlasher001.visible = 0
End Sub



Dim i26
i26 = 7




Sub Electrotimer001_timer
    ElectroFlasher002.ImageA = "EL" &i26
    i26 = (i26 + 1) MOD 8
End Sub


Sub StartElectroLeft
    Electrotimer001.Enabled = True
End Sub


Sub StopElectroLeft
    Electrotimer001.Enabled = False
    ElectroFlasher002.visible = 0
End Sub



Dim i27
i27 = 7




Sub Electrotimer002_timer
    ElectroFlasher003.ImageA = "EL" &i27
    i27 = (i27 + 1) MOD 8
End Sub


Sub StartElectroRight
    Electrotimer002.Enabled = True
End Sub


Sub StopElectroRight
    Electrotimer002.Enabled = False
    ElectroFlasher003.visible = 0
End Sub



Dim i28
i28 = 7




Sub Electrotimer003_timer
    ElectroFlasher004.ImageA = "EL" &i28
    i28 = (i28 + 1) MOD 8
End Sub


Sub StartElectroGrave
    Electrotimer003.Enabled = True
End Sub


Sub StopElectroGrave
    Electrotimer003.Enabled = False
    ElectroFlasher004.visible = 0
End Sub


Sub StopAllElectro
    StartElectroGrave
    StartElectroRight
    StartElectroLeft
    StartElectro
    ElectroFlasher004.visible = 0
    ElectroFlasher003.visible = 0
    ElectroFlasher002.visible = 0
    ElectroFlasher001.visible = 0
End Sub


Sub StartAnBElectro
    StartElectroGrave
    StartElectroRight
    StartElectroLeft
End Sub


Sub StartElectroRNR
    StartElectro
End Sub


'***********
'  Slings
'***********
Dim i14, i15
i14 = 2
i15 = 4



Sub SlingAtimer_timer
    Wall010.Image = "g" &i14
    Wall011.Image = "g" &i15
    i14 = (i14 + 1) MOD 13
    i15 = (i15 + 1) MOD 13
End Sub


Sub StartSlingA
    SlingAtimer.Enabled = True
End Sub


'***********
' AutoKicker
'***********

Sub AutoKicker_Hit
    DOF 121, DOFPulse
    PlaySoundAt "", swPlungerRest
    AutoKicker.Kick 0,100:
End Sub


Sub AutoKicker001_Hit
    DOF 121, DOFPulse
    PlaySoundAt "", swPlungerRest
    AutoKicker001.Kick 0,100:
End Sub


Sub AutoKicker002_Hit
    DOF 121, DOFPulse
    PlaySoundAt "", swPlungerRest
    AutoKicker002.Kick 0,100:
End Sub


Sub SaftyNet
    If KillAutokickerLight.State = 1 Then Exit Sub
    AutoKicker002.Enabled = True
    vpmtimer.addtimer 12000, "AutoKicker002.Enabled = False '"
End Sub
    


Sub AutokickTrigger_Hit
    If LightShootAgain.State = 0 Then
    AutoKicker.Enabled = 0
    End If
    If LightShootAgain.State = 1 Then
    AutoKicker.Enabled = 0
    End If
    If LightShootAgain.State = 2 Then
    'AutoKicker.Kick 0,100:
    AutoKicker.Enabled = 1
    'DOF 121, DOFPulse
    'PlaySoundAt "", swPlungerRest
    End If
End Sub


Sub GraveKickoutFlasher
    If Light4. State = 2 then Exit Sub
    FlashForMs BJGreenFade003, 1000, 51, 0
End Sub


'********************************************************************************
' Left Ramp Kicker :This is to make sure the ball doesn't get stuck on the ramp
'********************************************************************************
Sub LLKicker_Hit
    LLKicker.Kick 117,9
End Sub


'*************************************************
' Magnet spinner For Rory and Sandworm modes
'*************************************************

Sub SpinTrigger001_Hit
    TSPINA.SpinDown= True
    magnetdisco.MagnetOn= True
    'MagnetDiverter.MagnetOn= True
    PlayEletricFX
    DiscoKicker.Enabled = 1
    EleSoloTimer.Enabled = True
    ElectroFlasher001.visible = 1
end Sub


Sub EleSoloTimer_Timer
    EleSoloTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    MagnetDiverter.MagnetOn= False
    magnetdisco.MagnetOn= False
    TSPINA.SpinDown= False
    DiscoKicker.Kick 170,9
    DiscoKicker.Enabled = 0
    ElectroFlasher001.visible = 0
End Sub


'*************************************
' Mini PF 
'*************************************

Sub MiniPFKicker_Hit
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    MiniPFKicker.DestroyBall:
    MiniPFKicker2.CreateBall:
    MiniPFKicker2.Kick 190,10, a
End Sub


'***********
' MPF Stars
'***********
Dim i22
i22 = 2



Sub MPFstarstimer_timer
    MiniPFBottomStarsWall.Image = "RC" &i22
    i22 = (i22 + 1) MOD 22
End Sub


Sub StartMPFStars
    MPFstarstimer.Enabled = True
    MiniPFBottomStarsWall.visible = 1
End Sub


Sub StopMPFStars
    MPFstarstimer.Enabled = False
    MiniPFBottomStarsWall.visible = 0
End Sub



'****************
' MPF Play Timer
'****************

Sub MiniPFPlayTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    MiniPFPlayTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    vpmtimer.addtimer 5000, "MoveMINIPFBack '"
    MiniPFKicker.Enabled = 0
    MiniPFDrainKicker001.Enabled = 1
    MiniPFDrainKicker002.Enabled = 1
    MiniPFDrainKicker003.Enabled = 1
    DisableFlippers True
End Sub


Sub ByeByeBob
    bobhead001.visible = 0
    bobhead002.visible = 0
    bobhair001.visible = 0
    bobhair002.visible = 0
    bobeyes001.visible = 0
    bobeyes002.visible = 0
    bobStitches001.visible = 0
    bobstitches002.visible = 0
End Sub


Sub HelloBob
    bobhead001.visible = 1
    bobhead002.visible = 1
    bobhair001.visible = 1
    bobhair002.visible = 1
    bobeyes001.visible = 1
    bobeyes002.visible = 1
    bobStitches001.visible = 1
    bobstitches002.visible = 1
End Sub


'************
' MPF All On
'************


Sub MiniPFAllOn
pupMiniPF
pupMiniPFFullDMD
puptopperMiniPF
pupMute
StartMPFStars
DisableFlippers False
CallAnnouncement
vpmtimer.addtimer 2000, "StopMPFLightningAniTimer '"
BJGreenFade004. State = 0
NoTiltLight.State = 1
MiniPFKicker.Enabled = 1
MiniPFPlayTimer.Enabled = True
SandWormRamp.collidable=0
MiniPFRamp1.visible = 1
MiniPFRamp1.collidable=1				
MiniPFRamp2.visible = 1
MiniPFRamp2.collidable=1
MiniPFRamp3.visible = 1
MiniPFRamp3.collidable=1
MiniPFBallG.visible = 1
MiniPFBallG.collidable=1
MiniPFTarget001.visible = 1
MiniPFTarget001.visible = 1
MiniPFTarget002.visible = 1
MiniPFTarget003.visible = 1
MiniPFTarget004.visible = 1
MiniPFTarget005.visible = 1
MiniPFTarget006.visible = 1
MiniPFBumper001.Capvisible = 1
MiniPFBumper001.Basevisible = 1
MiniPFBumper001.Skirtvisible = 1
MiniPFBumper001.Ringvisible = 1
MiniPFBumper002.Capvisible = 1
MiniPFBumper002.Basevisible = 1
MiniPFBumper002.Skirtvisible = 1
MiniPFBumper002.Ringvisible = 1
MiniPFBottomStarsWall.visible = 1
MiniPFBottomStarsWall.Sidevisible = 1
MiniPFBottom.visible = 1
MiniPFBottom.Sidevisible = 1
MiniPFSides.visible = 1
MiniPFSides.Sidevisible = 1
MiniPFBackWallCenter.visible = 1
MiniPFBackWallCenter.Sidevisible = 1
MiniPFBackWallR.visible = 1
MiniPFBackWallR.Sidevisible = 1
MiniPFLeftFlipperG.visible = 1
MiniPFLeftFlipperG.Sidevisible = 1
MiniPFRightFlipperG.visible = 1
MiniPFRightFlipperG.Sidevisible = 1
'
MiniPFTopWall.collidable=1
MiniPFTarget001.collidable=1
MiniPFTarget001.collidable=1
MiniPFTarget002.collidable=1
MiniPFTarget003.collidable=1
MiniPFTarget004.collidable=1
MiniPFTarget005.collidable=1
MiniPFTarget006.collidable=1
MiniPFBumper001.collidable=1
MiniPFBumper002.collidable=1
MiniPFBottomStarsWall.collidable=1
MiniPFBottom.collidable=1
MiniPFSides.collidable=1
MiniPFBackWallCenter.collidable=1
MiniPFBackWallR.collidable=1
MiniPFLeftFlipperG.collidable=1
MiniPFRightFlipperG.collidable=1
MPF_Underflipperwall001.collidable=1
MPF_Underflipperwall002.collidable=1
'
MiniPFRampTop1.visible = 1
MiniPFRampTop2.visible = 1
MiniPFRampTop3.visible = 1
MiniPFRampTop4.visible = 1
MiniPFRampTop5.visible = 1
MiniPFRampTop6.visible = 1
MiniPFSpinner001.visible = 1
MiniPFSpinner002.visible = 1
MiniPFFlipper001.visible = 1
MiniPFFlipper002.visible = 1
MiniPFBallTopG.visible = 1
WaitingRoomSign.visible = 1
'
MiniPFKicker. Enabled = 1
MiniPFBumperLight001.State = 2
MiniPFBumperLight002.State = 2
'
LeftFlipperTop001.visible = 1
LeftFlipperTopSkull001.visible = 1
RightFlipperTop001.visible = 1
RightFlipperTopSkull001.visible = 1
'
MPF_Ramp_LTrigger.Enabled = True
MPF_Ramp_RTrigger.Enabled = True
SJPT_NotifyTrigger.Enabled = True
End Sub


'************
' MPF All Off
'************


Sub MiniPFAllOff
StopMPFStars
SandWormRamp.collidable=1
MiniPFRamp1.visible = 0
MiniPFRamp1.collidable=10
MiniPFRamp2.visible = 0
MiniPFRamp2.collidable=0
MiniPFRamp3.visible = 0
MiniPFRamp3.collidable=0
MiniPFBallG.visible = 0
MiniPFBallG.collidable=0
MiniPFTarget001.visible = 0
MiniPFTarget001.visible = 0
MiniPFTarget002.visible = 0
MiniPFTarget003.visible = 0
MiniPFTarget004.visible = 0
MiniPFTarget005.visible = 0
MiniPFTarget006.visible = 0
MiniPFTarget007.visible = 0
MiniPFTarget008.visible = 0
MiniPFTarget009.visible = 0
MiniPFTarget010.visible = 0
MiniPFBumper001.Capvisible = 0
MiniPFBumper001.Basevisible = 0
MiniPFBumper001.Skirtvisible = 0
MiniPFBumper001.Ringvisible = 0
MiniPFBumper002.Capvisible = 0
MiniPFBumper002.Basevisible = 0
MiniPFBumper002.Skirtvisible = 0
MiniPFBumper002.Ringvisible = 0
MiniPFBottomStarsWall.visible = 0
MiniPFBottomStarsWall.Sidevisible = 0
MiniPFBumper002.Basevisible = 0
MiniPFBottom.visible = 0
MiniPFBottom.Sidevisible = 0
MiniPFSides.visible = 0
MiniPFSides.Sidevisible = 0
MiniPFBackWallCenter.visible = 0
MiniPFBackWallCenter.Sidevisible = 0
MiniPFBackWallR.visible = 0
MiniPFBackWallR.Sidevisible = 0
MiniPFLeftFlipperG.visible = 0
MiniPFLeftFlipperG.Sidevisible = 0
MiniPFRightFlipperG.visible = 0
MiniPFRightFlipperG.Sidevisible = 0
'
MiniPFTopWall.collidable=0
MiniPFTarget001.collidable=0
MiniPFTarget001.collidable=0
MiniPFTarget002.collidable=0
MiniPFTarget003.collidable=0
MiniPFTarget004.collidable=0
MiniPFTarget005.collidable=0
MiniPFTarget006.collidable=0
MiniPFTarget007.collidable=0
MiniPFTarget008.collidable=0
MiniPFTarget009.collidable=0
MiniPFTarget010.collidable=0
MiniPFBumper001.collidable=0
MiniPFBumper002.collidable=0
MiniPFBottomStarsWall.collidable=0
MiniPFBottom.collidable=0
MiniPFSides.collidable=0
MiniPFBackWallCenter.collidable=0
MiniPFBackWallR.collidable=0
MiniPFLeftFlipperG.collidable=0
MiniPFRightFlipperG.collidable=0
MPF_Underflipperwall001.collidable=0
MPF_Underflipperwall002.collidable=0
MiniPFTarget006.IsDropped = 1
'
MiniPFRampTop1.visible = 0
MiniPFRampTop2.visible = 0
MiniPFRampTop3.visible = 0
MiniPFRampTop4.visible = 0
MiniPFRampTop5.visible = 0
MiniPFRampTop6.visible = 0
MiniPFSpinner001.visible = 0
MiniPFSpinner002.visible = 0
MiniPFFlipper001.visible = 0
MiniPFFlipper002.visible = 0
MiniPFBallTopG.visible = 0
WaitingRoomSign.visible = 0
'
MiniPFKicker. Enabled = 0
'
MiniPFALight.State = 0
MiniPFFLight.State = 0
MiniPFTLight.State = 0
MiniPFELight001.State = 0
MiniPFRLight.State = 0
MiniPFLLight.State = 0
MiniPFILight.State = 0
MiniPFFLight002.State = 0
MiniPFELight002.State = 0
MiniPFSJPLight.State = 0
MiniPFBumperLight001.State = 0
MiniPFBumperLight002.State = 0
'
LeftFlipperTop001.visible = 0
LeftFlipperTopSkull001.visible = 0
RightFlipperTop001.visible = 0
RightFlipperTopSkull001.visible = 0
'
MPF_Ramp_RKicker.Enabled = 0
MPF_Ramp_LKicker.Enabled = 0
MPF_Ramp_LTrigger.Enabled = False
MPF_Ramp_RTrigger.Enabled = False
SJPT_NotifyTrigger.Enabled = False
End Sub



Sub MiniPFPreStart
    BJGreenFade004. State = 0
    vpmtimer.addtimer 7000, "MiniPFAnimTimer.Enabled = True '"
    vpmtimer.addtimer 12000, "StopMiniPFAni '"
End Sub


Sub ToTheMiniPFKicker
    ToMiniPFKicker001.DestroyBall:
    ToMiniPFKicker002.CreateBall:ToMiniPFKicker001. Enabled = 0:Trigger003. Enabled = False
    ToMiniPFKicker002.Kick 190,10 
End Sub


Sub ToMiniPFKicker001_Hit
    MiniPFPreStart
    End Sub


Sub MiniPFDrainKicker001_Hit
    HouseGate.Open = False
    vpmtimer.addtimer 11000, "EndOfModeLight '"
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    MiniPFDrainKicker001.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0:MiniPFDrainKicker001. Enabled = 0:MiniPFDrainKicker002. Enabled = 0:MiniPFDrainKicker003. Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub MiniPFDrainKicker002_Hit
    HouseGate.Open = False
    vpmtimer.addtimer 11000, "EndOfModeLight '"
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    MiniPFDrainKicker002.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0:MiniPFDrainKicker001. Enabled = 0:MiniPFDrainKicker002. Enabled = 0:MiniPFDrainKicker003. Enabled = 0
    HouseKicker.Kick 100, a
End Sub


Sub MiniPFDrainKicker003_Hit
    HouseGate.Open = False
    vpmtimer.addtimer 11000, "EndOfModeLight '"
    Dim a
    a = ABS(ActiveBall.VelY) / 2
    MiniPFDrainKicker003.DestroyBall:
    HouseKicker.CreateBall:HouseKicker.Enabled = 0:MiniPFDrainKicker001. Enabled = 0:MiniPFDrainKicker002. Enabled = 0:MiniPFDrainKicker003. Enabled = 0
    HouseKicker.Kick 100, a
End Sub


'****************
' MPF Animations
'****************


Sub MiniPFAnimTimer_Timer
     MiniPFModel.visible = 1
     MiniPFModel.z = MiniPFModel.z + 10
End Sub

Sub MiniPFAnimTimer001_timer
    MiniPFModel.z = MiniPFModel.z - 10
end Sub


Sub StopMiniPFAni
    MiniPFAnimTimer.Enabled = False
    vpmtimer.addtimer 3000, "RotMiniPF '"
    vpmtimer.addtimer 5000, "DropMiniPF '"
End Sub

Sub RotMiniPF
    MiniPFModel.Roty = 0
    StartMPFLightningAniTimer
End Sub

Sub DropMiniPF
    MiniPFModel.z = 137.2444
    MiniPFElectroFlasher.visible = 1
    vpmtimer.addtimer 3000, "MiniPFModel.visible = 0 '"
    vpmtimer.addtimer 3000, "MiniPFAllOn '"
    vpmtimer.addtimer 5000, "ToTheMiniPFKicker '"
End Sub


Sub RotMiniPFBack
    MiniPFModel.Roty = 90
End Sub


Sub DropMiniPFBack
    MiniPFModel.z = 220
End Sub


Sub StopMiniPFReturn
    HelloBob
    pupBGmusicrestart
    MiniPFShakeRepeat001.Enabled = False
    MiniPFShakeRepeat002.Enabled = False
    MiniPFCover001.ImageA = "MiniPF Soild"
    MiniPFCover002.ImageA = "MiniPF Soild"
    MiniPFCover001.visible = 0
    MiniPFCover002.visible = 0
    MiniPFCover003.visible = 0
    MiniPFCover004.visible = 0
    MiniPFAnimTimer001.Enabled = False
    MiniPFModel.Roty = 90
    MiniPFModel.z = -400
    MiniPFModel.visible = 0
    vpmtimer.addtimer 5500, "OpenHouseGate '"
    vpmtimer.addtimer 4500, "DisableFlippers False '"
    vpmtimer.addtimer 5500, "NoTiltLight.State = 0 '"
    vpmtimer.addtimer 5500, "EnableBallSaver 15 '"
    vpmtimer.addtimer 5500, "EndOfModeFlasher.State =0 '"
    vpmtimer.addtimer 5500, "FlagTime24.Enabled = False '"
    ChangeGi white
    table1.ColorGradeImage = "LUT4"
    BJGreenFade004. State = 2
    PortalLight.State = 0
End Sub


Sub MoveMINIPFBack
    MiniPFModel.visible = 1
    MiniPFAllOff
    MiniPFCoverShake
    pupfulldmdbase
    puptopperbase
    LeftFlipperTop.visible = 1
    LeftFlipperTopSkull.visible = 1
    LeftFlipper.visible = 1
    RightFlipperTop.visible = 1
    RightFlipperTopSkull.visible = 1
    RightFlipper.visible = 1
    PlaySound "Earthquake2"
    vpmtimer.addtimer 3000, "DropMiniPFBack '"
    vpmtimer.addtimer 5000, "RotMiniPFBack '"
    vpmtimer.addtimer 7000, "MiniPFAnimTimer001.Enabled = True '"
    vpmtimer.addtimer 14000, "StopMiniPFReturn '"
End Sub


'*********************************
' MiniPF Cover Shaking Animations
'*********************************

Dim MiniCoverPos

	Sub MiniPFCoverShake()
		MiniCoverPos = 3
        MiniPFCover001.visible = 1
        MiniPFCover002.visible = 1
        MiniPFCover003.visible = 1
        MiniPFCover004.visible = 1
		MiniPFCShakeTimer.Enabled = True
        MiniPFShakeRepeat001.Enabled = True
	End Sub

	Sub MiniPFCShakeTimer_Timer()
		MiniPFCover001.RotY = MiniCoverPos
        If MiniCoverPos <= 0.1 AND MiniCoverPos >= -0.1 Then Me.Enabled = False:Exit Sub
		If MiniCoverPos < 0 Then
			MiniCoverPos = ABS(MiniCoverPos)- 0.1
		Else
			MiniCoverPos = - MiniCoverPos + 0.1
		End If
	End Sub


Sub MiniPFShakeRepeat001_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    MiniPFShakeRepeat001.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    MiniPFCoverShake
End Sub


Sub MiniPFShakeRepeat002_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    MiniPFShakeRepeat002.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    MiniPFCoverShake
End Sub


'**********************
' MPF Cover Animations
'**********************
Dim i23
i23 = 0



Sub MPFAniTimer_timer
    MiniPFCover002.ImageA = "MINI PF CoverTorn"
    vpmtimer.addtimer 1500, "StopMPFAniTimer '"
    MiniPFCover001.ImageA = "MPNA" &i23
    i23 = (i23 + 1) MOD 8
End Sub


Sub StartMPFAniTimer
    MPFAniTimer.Enabled = True
    MiniPFCover002.ImageA = "MINI PF CoverTorn"
End Sub


Sub StopMPFAniTimer
    MPFAniTimer.Enabled = False
    vpmtimer.addtimer 6000, "MiniPFShakeRepeat001.Enabled = False '"
    vpmtimer.addtimer 6000, "MiniPFShakeRepeat002.Enabled = False '"
    MiniPFCover001.ImageA = "MINI PF CoverTorn"
End Sub






'*************************
' MPF Lightning Animation
'*************************
Dim i24, i30
i24 = 0
i30 = 0


Sub MPFLightningAniTimer_timer
    PLF.ImageA = "PL" &i24
    MiniPFElectroFlasher.ImageA = "EL" &i30
    i24 = (i24 + 1) MOD 8
    i30 = (i30 + 1) MOD 8
End Sub


Sub StartMPFLightningAniTimer
    MPFLightningAniTimer.Enabled = True
    PLF.visible = 1
    PlaySound "ThunderZap"
End Sub


Sub StopMPFLightningAniTimer
    MPFLightningAniTimer.Enabled = False
    PLF.visible = 0
    MiniPFElectroFlasher.visible = 0
End Sub




'**********************
' MPF Target Scoring
'**********************

Sub MiniPFTarget001_Hit
    PlaySoundAt SoundFXDOF("fx_target", 116, DOFPulse, DOFTargets), Target10
    'If Tilted Then Exit Sub
    MiniPFALight.State = 1
    AddScore 5000
    TargetBonus = TargetBonus + 1
    'End If
    If MiniPFALight.State = 1 And MiniPFFLight.State = 1 And MiniPFTLight.State = 1 And MiniPFELight001.State = 1 And MiniPFRLight.State = 1 And MiniPFLLight.State = 1 And MiniPFILight.State = 1 And MiniPFFLight002.State = 1 And MiniPFELight002.State = 1 Then
    MiniPFSJPLight.State = 2
    PopTheSJPT.Enabled = True
    End If
    if MiniPFSJPLight.State = 2 Then
    AddScore 500000
    End If
End Sub


Sub MiniPFTarget002_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 120, DOFPulse, DOFTargets)
    'If Tilted Then Exit Sub
    MiniPFFLight.State = 1
    AddScore 5000
    TargetBonus = TargetBonus + 1
    MiniPFTarget002.collidable=0
    MiniPFTarget007.collidable=1
    MiniPFTarget002.visible = 0
    MiniPFTarget007.visible = 1
    If MiniPFALight.State = 1 And MiniPFFLight.State = 1 And MiniPFTLight.State = 1 And MiniPFELight001.State = 1 And MiniPFRLight.State = 1 And MiniPFLLight.State = 1 And MiniPFILight.State = 1 And MiniPFFLight002.State = 1 And MiniPFELight002.State = 1 Then
    MiniPFSJPLight.State = 2
    PopTheSJPT.Enabled = True
    End If
End Sub


Sub MiniPFTarget003_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 120, DOFPulse, DOFTargets)
    'If Tilted Then Exit Sub
    MiniPFTLight.State = 1
    AddScore 5000
    TargetBonus = TargetBonus + 1
    MiniPFTarget003.collidable=0
    MiniPFTarget003.visible = 0
    MiniPFTarget008.visible = 1
    MiniPFTarget008.collidable=1
    If MiniPFALight.State = 1 And MiniPFFLight.State = 1 And MiniPFTLight.State = 1 And MiniPFELight001.State = 1 And MiniPFRLight.State = 1 And MiniPFLLight.State = 1 And MiniPFILight.State = 1 And MiniPFFLight002.State = 1 And MiniPFELight002.State = 1 Then
    MiniPFSJPLight.State = 2
    PopTheSJPT.Enabled = True
    End If
End Sub


Sub MiniPFTarget004_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 120, DOFPulse, DOFTargets)
    'If Tilted Then Exit Sub
    MiniPFELight001.State = 1
    AddScore 5000
    TargetBonus = TargetBonus + 1
    MiniPFTarget004.collidable=0
    MiniPFTarget004.visible = 0
    MiniPFTarget010.visible = 1
    MiniPFTarget010.collidable=1
    If MiniPFALight.State = 1 And MiniPFFLight.State = 1 And MiniPFTLight.State = 1 And MiniPFELight001.State = 1 And MiniPFRLight.State = 1 And MiniPFLLight.State = 1 And MiniPFILight.State = 1 And MiniPFFLight002.State = 1 And MiniPFELight002.State = 1 Then
    MiniPFSJPLight.State = 2
    PopTheSJPT.Enabled = True
    End If  
End Sub


Sub MiniPFTarget005_Hit
    PlaySoundAt SoundFXDOF("fx_target", 116, DOFPulse, DOFTargets), Target1
    'If Tilted Then Exit Sub
    MiniPFRLight.State = 1
    AddScore 5000
    TargetBonus = TargetBonus + 1
    'LastSwitchHit = "Target2"
    If MiniPFALight.State = 1 And MiniPFFLight.State = 1 And MiniPFTLight.State = 1 And MiniPFELight001.State = 1 And MiniPFRLight.State = 1 And MiniPFLLight.State = 1 And MiniPFILight.State = 1 And MiniPFFLight002.State = 1 And MiniPFELight002.State = 1 Then
    MiniPFSJPLight.State = 2
    PopTheSJPT.Enabled = True
    End If
    if MiniPFSJPLight.State = 2 Then
    AddScore 500000
    End If
End Sub


Sub MiniPFTarget007_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 120, DOFPulse, DOFTargets)
    'MiniPFTarget007.collidable=0
    MiniPFLLight.State = 1
    AddScore 5000
    TargetBonus = TargetBonus + 1
    If MiniPFALight.State = 1 And MiniPFFLight.State = 1 And MiniPFTLight.State = 1 And MiniPFELight001.State = 1 And MiniPFRLight.State = 1 And MiniPFLLight.State = 1 And MiniPFILight.State = 1 And MiniPFFLight002.State = 1 And MiniPFELight002.State = 1 Then
    MiniPFSJPLight.State = 2
    PopTheSJPT.Enabled = True
    End If
End Sub


Sub MiniPFTarget008_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 120, DOFPulse, DOFTargets)
    'MiniPFTarget007.collidable=0
    MiniPFILight.State = 1
    AddScore 5000
    TargetBonus = TargetBonus + 1
    MiniPFTarget008.collidable=0
    MiniPFTarget008.visible = 0
    MiniPFTarget009.visible = 1
    MiniPFTarget009.collidable=1
    If MiniPFALight.State = 1 And MiniPFFLight.State = 1 And MiniPFTLight.State = 1 And MiniPFELight001.State = 1 And MiniPFRLight.State = 1 And MiniPFLLight.State = 1 And MiniPFILight.State = 1 And MiniPFFLight002.State = 1 And MiniPFELight002.State = 1 Then
    MiniPFSJPLight.State = 2
    PopTheSJPT.Enabled = True
    End If
    if MiniPFSJPLight.State = 2 Then
    AddScore 500000
    End If
End Sub


Sub MiniPFTarget009_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 120, DOFPulse, DOFTargets)
    'MiniPFTarget007.collidable=0
    MiniPFELight002.State = 1
    AddScore 5000
    TargetBonus = TargetBonus + 1
    If MiniPFALight.State = 1 And MiniPFFLight.State = 1 And MiniPFTLight.State = 1 And MiniPFELight001.State = 1 And MiniPFRLight.State = 1 And MiniPFLLight.State = 1 And MiniPFILight.State = 1 And MiniPFFLight002.State = 1 And MiniPFELight002.State = 1 Then
    MiniPFSJPLight.State = 2
    PopTheSJPT.Enabled = True
    End If
    if MiniPFSJPLight.State = 2 Then
    AddScore 500000
    End If
End Sub


Sub MiniPFTarget010_Hit
    PlaySoundAtBall SoundFXDOF("fx_target", 120, DOFPulse, DOFTargets)
    'MiniPFTarget007.collidable=0
    MiniPFFLight002.State = 1
    AddScore 5000
    TargetBonus = TargetBonus + 1
    If MiniPFALight.State = 1 And MiniPFFLight.State = 1 And MiniPFTLight.State = 1 And MiniPFELight001.State = 1 And MiniPFRLight.State = 1 And MiniPFLLight.State = 1 And MiniPFILight.State = 1 And MiniPFFLight002.State = 1 And MiniPFELight002.State = 1 Then
    MiniPFSJPLight.State = 2
    PopTheSJPT.Enabled = True
    End If
    if MiniPFSJPLight.State = 2 Then
    AddScore 500000
    End If
End Sub



Sub MiniPFTarget006_Hit
    PlaySound "cartoon_9"
    SJPT_NotifyTrigger.Enabled = True
    MiniPFSJPLight.State = 0
    MiniPFTarget006.IsDropped = 1
    AddScore 5000000
    MiniPFALight.State = 0
    MiniPFFLight.State = 0
    MiniPFTLight.State = 0
    MiniPFELight001.State = 0
    MiniPFRLight.State = 0
    MiniPFLLight.State = 0
    MiniPFILight.State = 0
    MiniPFFLight002.State = 0
    MiniPFELight002.State = 0
    '
    MiniPFTarget007.collidable=0
    MiniPFTarget002.collidable=1
    MiniPFTarget002.visible = 1
    MiniPFTarget007.visible = 0
    MiniPFTarget008.collidable=0
    MiniPFTarget003.collidable=1
    MiniPFTarget008.visible = 0
    MiniPFTarget003.visible = 1
    MiniPFTarget009.collidable=0
    MiniPFTarget009.visible = 0
    MiniPFTarget010.visible = 0
    MiniPFTarget010.collidable=0
    MiniPFTarget004.collidable=1
    MiniPFTarget004.visible = 1
End Sub


Sub PopTheSJPT_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    PopTheSJPT.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    MiniPFTarget006.IsDropped = 0
End Sub


Sub SJPT_NotifyTrigger_Hit
    If MiniPFSJPLight.State = 2 Then
    PlaySound "cartoon_5"
    SJPT_NotifyTimer.Enabled = True
    End If
End Sub


Sub SJPT_NotifyTimer_Timer 'in timer options look at the interval, its 2500 2 1/2 seconds
    SJPT_NotifyTimer.Enabled = False 'after 2 1/2 seconds Timer1 stops and finishes the Sub
    SJPT_NotifyTrigger.Enabled = False
End Sub


'**********************
' MPF Spinner Scoring
'**********************

Sub MiniPFSpinner001_Spin
    'If Tilted Then Exit Sub
    Addscore spinnervalue(CurrentPlayer)
    PlaySoundAt "fx_spinner", spinner1
    DOF 136, DOFPulse
    If MiniPFSJPLight.State = 2 Then
    AddScore 2000000
    End If
End Sub


Sub MiniPFSpinner002_Spin
    'If Tilted Then Exit Sub
    Addscore spinnervalue(CurrentPlayer)
    PlaySoundAt "fx_spinner", spinner2
    DOF 124, DOFPulse
    If MiniPFSJPLight.State = 2 Then
    AddScore 2000000
    End If
End Sub    


'**********************
' MPF Bumper Scoring
'**********************

Sub MiniPFBumper001_Hit
    PlaySoundAt SoundFXDOF("fx_bumper", 109, DOFPulse, DOFContactors), Bumper1
    DOF 138, DOFPulse
    ' add some points
    AddScore BumperValue(CurrentPlayer)
    If MiniPFSJPLight.State = 2 Then
    AddScore 3000000
    End If
End Sub


Sub MiniPFBumper002_Hit
    PlaySoundAt SoundFXDOF("fx_bumper", 110, DOFPulse, DOFContactors), Bumper2
    DOF 138, DOFPulse
    ' add some points
    AddScore BumperValue(CurrentPlayer)
    If MiniPFSJPLight.State = 2 Then
    AddScore 3000000
    End If
End Sub


'**********************
' MPF Ramp Kickers
'********************** ' This is to ensure the ball dose not get stuck on the ramp


Sub MPF_Ramp_RKicker_Hit
    MPF_Ramp_RKicker.Kick 13,40
End Sub


Sub MPF_Ramp_LKicker_Hit
    MPF_Ramp_LKicker.Kick -12,40
End Sub


Sub MPF_Ramp_RTrigger_Hit
    MPF_Ramp_RKicker.Enabled = 1  
    MPF_Ramp_LKicker.Enabled = 0
End Sub


Sub MPF_Ramp_LTrigger_Hit
    MPF_Ramp_RKicker.Enabled = 0  
    MPF_Ramp_LKicker.Enabled = 1
End Sub 

'*********************************
' This Trigger Starts The Mini PF
'*********************************

Sub Trigger003_Hit
    MiniPFCoverShake
    ChangeGi green
    PlaySound "PRO"
    table1.ColorGradeImage = "LUT5"
    NoTiltLight.State = 1
    PortalLight.State = 2
    vpmtimer.addtimer 5000, "StartMPFAniTimer '"
    DisableFlippers True
    PlaySound "Earthquake"
    ByeByeBob
    LeftFlipperTop.visible = 0
    LeftFlipperTopSkull.visible = 0
    LeftFlipper.visible = 0
    RightFlipperTop.visible = 0
    RightFlipperTopSkull.visible = 0
    RightFlipper.visible = 0
End Sub



'****************************************************************************************
' For the grave kickout so it doesn't kick out the ball while mystery wheel is spinning
'****************************************************************************************

Sub KickTheB
    'If light38. State = 1 Then
    'vpmtimer.Addtimer 7500, "JackalExit '"
    'End If
    if light38. State = 0 and light32. State = 2 Then
    Stopit
    'vpmtimer.Addtimer 500, "Stopit '"
    'vpmtimer.Addtimer 600, "Stopit '"
    vpmtimer.Addtimer 700, "JackalExit '"
    End If
End Sub









