' ****************************************************************
'     _______.___________..______          _______   _______  __       __    __  ___   ___  _______ 
'    /       |           ||   _  \        |       \ |   ____||  |     |  |  |  | \  \ /  / |   ____|
'   |   (----`---|  |----`|  |_)  |       |  .--.  ||  |__   |  |     |  |  |  |  \  V  /  |  |__   
'    \   \       |  |     |      /        |  |  |  ||   __|  |  |     |  |  |  |   >   <   |   __|  
'.----)   |      |  |     |  |\  \----.   |  '--'  ||  |____ |  `----.|  `--'  |  /  .  \  |  |____ 
'|_______/       |__|     | _| `._____|   |_______/ |_______||_______| \______/  /__/ \__\ |_______|
'                                                                                                   
' ****************************************************************
'                       VISUAL PINBALL X
' ****************************************************************
SetLocale 1033
Randomize
'***********************************
' // User Settings in F12 menu //   
'***********************************
Dim ModeChangeBallActive
Dim ModeDifficulty
Dim RailChoice: RailChoice = Cabinet
Dim BorderFlipMulticolor
Dim ModeFlipGlowSelect
Dim BorderGlowPasticSelect
Dim BorderPasticMulticolor
Dim BorderGlowGlassSelect

'----- VR Room -----
Dim VRRoomChoice : VRRoomChoice = 3			  ' 1 - Cab Only, 2 - Minimal Room, 3 - MEGA room
Dim VRTest : VRTest = False
Dim MusicChoice

Sub Table1_OptionEvent(ByVal eventId)
	' -- pause processes not needed to run --
    If eventId = 1 Then DisableStaticPreRendering = True
	DMDTimer.Enabled = False ' stop FlexDMD timer
'	Controller.Pause = True

	ModeChangeBallActive = Table1.Option("ChangeColorBall(not used here)", 0, 1, 1, 0, 0, Array("Yes","No"))
	ModeDifficulty = Table1.Option("Mode Easy", 0, 1, 1, 0, 0, Array("Yes","No"))
	SetDifficulty ModeDifficulty
    MusicChoice = Table1.Option("Play Music", 0, 1, 1, 0, 0, Array("Yes","No"))
	LoadMusic

    VolumeDial = Table1.Option("Mech Volume", 0, 1, 0.01, 0.8, 1)
    BallRollVolume = Table1.Option("Ball Roll Volume", 0, 1, 0.01, 1, 1)
	GlassRollVolume = Table1.Option("Glass Roll Volume", 0, 1, 0.01, 1, 1)
    RampRollVolume = Table1.Option("Ramp Roll Volume", 0, 1, 0.01, 0.8, 1)

	' -- start paused processes --
	DMDTimer.Enabled = True
'	Controller.Pause = False
    If eventId = 3 Then DisableStaticPreRendering = False

    ' VRRoom
	VRRoomChoice = Table1.Option("VR Room", 1, 3, 1, 3, 0, Array("CabOnly", "Minimal", "MEGA"))
	LoadVRRoom

	ModeFlipGlowSelect = Table1.Option("FlipGlow Active", 0, 6, 1, 0, 0, Array("On Bleu","On Green","On Red","On Pink","On Yellow","On Multicolor","No"))
	SetFlipGlow ModeFlipGlowSelect

	BorderGlowPasticSelect = Table1.Option("PlasticBorder Glow", 0, 6, 1, 0, 0, Array("NoActive", "On Purple", "On Red", "On Yellow", "On Blue", "On Green", "On Multicolor"))
	SetBorderGlowPastic BorderGlowPasticSelect

	BorderGlowGlassSelect = Table1.Option("UpperGlass Glow", 0, 5, 1, 0, 0, Array("NoActive", "On Purple", "On Red", "On Yellow", "On Blue", "On Green"))
	SetBorderGlowGlass BorderGlowGlassSelect

    RailChoice = Table1.Option("Rails Visible", 0, 1, 1, 1, 0, Array("Cabinet", "SideRails (Default)"))
	SetRails RailChoice
    If eventId = 3 And dspTriggered Then dspTriggered = False : DisableStaticPreRendering = False : End If
	End Sub

Sub LoadMusic
	If musicchoice=1 Then
		StopSong
	end if
End Sub
	
Sub SetRails(Opt)
	Select Case Opt
		Case 0:
			Ramp15.Visible = 0
			Ramp16.Visible = 0
			Ramp17.Visible = 0
			PinCab_Blades.visible = 1
			Wall024.sidevisible = 0
			Primitive005.Visible = 0
		Case 1:
			If VRRoom = 0 Then
			Ramp15.Visible = 1
			Ramp16.Visible = 1
			Ramp17.Visible = 1
			End If
			PinCab_Blades.visible = 0
			Wall024.sidevisible = 1
			Primitive005.Visible = 1
	End Select
End Sub

Sub SetDifficulty(Opt)
	Select Case Opt
		Case 0:
			Primitive008.Visible = 1
			zCol_Rubber_Peg005.Collidable = 1
			Pin004.visible = 1
		Case 1:
			Primitive008.Visible = 0
			zCol_Rubber_Peg005.Collidable = 0
			Pin004.visible = 0
	End Select
End Sub

Sub SetFlipGlow(Opt)
	Select Case Opt
		Case 0:
			ChangePalmBlue
			BorderFlipMulticolor = 2
		Case 1:
			ChangePalmGreen
			BorderFlipMulticolor = 2
		Case 2:
			ChangePalmRed
			BorderFlipMulticolor = 2
		Case 3:
			ChangePalmPink
			BorderFlipMulticolor = 2
		Case 4:
			ChangePalmYel
			BorderFlipMulticolor = 2
		Case 5:
			ChangePalmBlue
			BorderFlipMulticolor = 1
		Case 6:
			ChangePalmOFF
			BorderFlipMulticolor = 0
	End Select
End Sub


Sub SetBorderGlowPastic(Opt)
    Select Case Opt
        Case 0 ' "NoActive"
            PlasticChanPrim.Visible = 0
			Rubber008.Visible = 1
			Rubber011.Visible = 1
			BorderPasticMulticolor = 0
        Case 1 ' "Borber Purple"
            PlasticChanPrim.Visible = 1
			Rubber008.Visible = 0
			Rubber011.Visible = 0
			BorderPasticMulticolor = 0
			PlasticChanPrim.Color = RGB(172,0,172) 'Violet
        Case 2 ' "Borber Red"
            PlasticChanPrim.Visible = 1
			Rubber008.Visible = 0
			Rubber011.Visible = 0
			BorderPasticMulticolor = 0
			PlasticChanPrim.Color = RGB(255,0,0) 'Rouge
		Case 3 ' "Borber Yellow"
            PlasticChanPrim.Visible = 1
			Rubber008.Visible = 0
			Rubber011.Visible = 0
			BorderPasticMulticolor = 0
			PlasticChanPrim.Color = RGB(245,175,10) 'Jaune/Orange
		Case 4 ' "Borber Blue"
            PlasticChanPrim.Visible = 1
			Rubber008.Visible = 0
			Rubber011.Visible = 0
			BorderPasticMulticolor = 0
			PlasticChanPrim.Color = RGB(0,128,255) 'Blue
		Case 5 ' "Borber Green"
            PlasticChanPrim.Visible = 1
			Rubber008.Visible = 0
			Rubber011.Visible = 0
			BorderPasticMulticolor = 0
			PlasticChanPrim.Color = RGB(0,255,0) 'vert
		Case 6 ' "Start Borber White"
            PlasticChanPrim.Visible = 1
			Rubber008.Visible = 0
			Rubber011.Visible = 0
			BorderPasticMulticolor = 1
			PlasticChanPrim.Color = RGB(255,255,255) 'white
    End Select
End Sub

Sub SetBorderGlowGlass(Opt)
    Select Case Opt
        Case 0 ' "NoActive"
            PFupBorderGlowPrim.Visible = 0
			PFupBorderMetalPrim1.Visible = 1
        Case 1 ' "Borber Purple"
            PFupBorderGlowPrim.Visible = 1
			PFupBorderMetalPrim1.Visible = 0
			PFupBorderGlowPrim.Color = RGB(172,0,172) 'Violet
        Case 2 ' "Borber Red"
            PFupBorderGlowPrim.Visible = 1
			PFupBorderMetalPrim1.Visible = 0
			PFupBorderGlowPrim.Color = RGB(255,0,0) 'Rouge
		Case 3 ' "Borber Yellow"
            PFupBorderGlowPrim.Visible = 1
			PFupBorderMetalPrim1.Visible = 0
			PFupBorderGlowPrim.Color = RGB(245,175,10) 'Jaune/Orange
		Case 4 ' "Borber Blue"
            PFupBorderGlowPrim.Visible = 1
			PFupBorderMetalPrim1.Visible = 0
			PFupBorderGlowPrim.Color = RGB(0,128,255) 'Blue
		Case 5 ' "Borber Green"
            PFupBorderGlowPrim.Visible = 1
			PFupBorderMetalPrim1.Visible = 0
			PFupBorderGlowPrim.Color = RGB(0,255,0) 'vert
    End Select
End Sub
'**************************
'DOF 
'**************************
'101 Left Flipper
'102 Right Flipper
'103 Left Slingshot
'104 Right Slingshot
'105 
'106 
'107 Bumper Right
'108 Bumper Center
'109 Bumper Left
'110 FX Left Slingshot
'111 FX Right Slingshot
'112 Kicker001_Timer
'113 Kicker002_Timer
'114 Kicker003_Timer
'115 Left Flipper - center
'116 Right Flipper - Upper
'117 Left Flipper - Upper
'118 
'119 
'120 
'121 
'122 Knocker
'123 Ball Release
'124 
'125 
'138 FX Bumper1
'139 FX Bumper2
'140 FX Bumper3
'144 
'145 
'146 
'147 
'>300 FX

Randomize

Const BallSize = 50    ' 50 is the normal size used in the core.vbs, VP kicker routines uses this value divided by 2
Const BallMass = 1
Const SongVolume = 0.5 ' 1 is full volume. Value is from 0 to 1

' Load the core.vbs for supporting Subs and functions

On Error Resume Next
ExecuteGlobal GetTextFile("core.vbs")
If Err Then MsgBox "Can't open core.vbs"
ExecuteGlobal GetTextFile("controller.vbs")
If Err Then MsgBox "Can't open controller.vbs"
On Error Goto 0


'----- Shadow Options -----
Const DynamicBallShadowsOn = 1		'0 = no dynamic ball shadow, 1 = enable dynamic ball shadow

'----- Others Options -----
Const UltraDMDUpdateTime	= 5000	'UltraDMD update time (msec).  Increase value if you encounter stutter with UltraDMD on
Const UseUltraDMD = 0				'0 = Don't use UltraDMD, 1=Use it
Const UseBGB2S = 0					'0 = Don't use B2S, 1=Use it (0 = Displaying Multiplayer Scores on the PUPDMD)

' Define any Constants
Const cGameName = "Shooting_The_Rapids"
Const TableName = "Shooting_The_Rapids"
Const typefont = "Ruben"
Const numberfont = "Ruben"
Const zoomfont = "Magic School One"
Const zoombgfont = "Magic School One" ' needs to be an outline of the zoomfont
Const myVersion = "1.0.0"
Const MaxPlayers = 4     ' from 1 to 4
Const BallSaverTime = 15 ' in seconds
Const MaxMultiplier = 3  ' limit to 3x in this game, both bonus multiplier and playfield multiplier
Const BallsPerGame = 3  ' usually 3 or 5
Const MaxMultiballs = 6  ' max number of balls during multiballs

Const Special1 = 50000000  ' High score to obtain an extra ball/game
Const Special2 = 100000000
Const Special3 = 200000000

' Use FlexDMD if in FS mode

' Define Global Variables
Dim PlayersPlayingGame
Dim CurrentPlayer
Dim Credits
Dim BonusPoints(4)
Dim BonusMultiplier
Dim PlayfieldMultiplier
Dim bBonusHeld
Dim BallsRemaining(4)
Dim BallinGame(4)
Dim ExtraBallsAwards(4)
Dim Special1Awarded(4)
Dim Special2Awarded(4)
Dim Special3Awarded(4)
Dim PlayerScore(4)
Dim HighScore(4)
Dim HighScoreName(4)
Dim CanoeState(4)
Dim RockState(4)
Dim Flow1State(4)
Dim Flow2State(4)
Dim Flow3State(4)
Dim Flow4State(4)
Dim FlowTotemActive(4)
Dim SpinLeftCount
Dim SpinRightCount
Dim SpinUPCount 'Moon
Dim RapidComboCount
Dim BonusNet(4)
Dim MiniGameSUN(4)
Dim MiniGameWIND(4)
Dim MiniGameMOON(4)
Dim RampWindCount
Dim TargetSunCount(4)
Dim TargetRiverCount(4)
Dim WeelUPcount
Dim Tilt
Dim TiltSensitivity
Dim Tilted
Dim TotalGamesPlayed
Dim bAttractMode
Dim mBalls2Eject
Dim bAutoPlunger
Dim OldScore, OldPlayer, OldBall, OldCredits
Dim OldMi1State, OldMi1Count, OldMi2State, OldMi2Count, OldMi3State, OldMi3Count
Dim OldMi4State, OldMi4LCount, OldMi4RCount, OldMi5State, OldMi5Count
Dim OldSunState, OldSunCount, OldWindState, OldWindCount, OldMoonState, OldMoonCount
Dim OldP1Score, OldP2Score, OldP3Score, OldP4Score, OldPlayersPlaying
' Variables pour optimiser MajBGXP et DebugDmdTimer
Dim OldMi1XPState, OldMi2XPState, OldMi3XPState, OldMi4XPState, OldMi5XPState
Dim OldEchoTotemState

' Define Game Control Variables
Dim BallsOnPlayfield
Dim BOT
Const TriggerScriptSize=10
Dim pReset(10)                 ' TriggerScriptSize
Dim pStatement(10)             ' TriggerScriptSize - holds future scripts
Dim FX

' Define Game Flags
Dim bFreePlay
Dim bGameInPlay
Dim bOnTheFirstBall
Dim bBallInPlungerLane
Dim bBallSaverActive
Dim bBallSaverReady
Dim bMultiBallMode
Dim MBLock_Sav(4)
Dim MissionActive
Dim Mission1_State(4) 'ARROW x6 LiRCombo004 ===> passé à x4 car trop difficile
Dim Mission2_State(4) 'AXE spinner G et L x40
Dim Mission3_State(4) 'BEAR Bumber Hits x10
Dim Mission4_State(4) 'HAWK x5 LiRCombo002 et 5x LiRCombo005
Dim Mission5_State(4) 'WOLF 4x LiThunder
Dim MI1Count 'Mi1
Dim MI2Count 'Mi2
Dim MI3Count 'Mi3
Dim MI4LCount 'Mi4
Dim MI4RCount 'Mi4
Dim MI5Count 'Mi5
Dim	RampCount
Dim ExtraBCount
Dim SlingCount(4)
Dim MBLockActive(4)
Dim JackpotMB
Dim KickBackActive(4)
Dim SkillShotState
Dim MysteryState(4)
Dim Bonus1Count
Dim Bonus2Count
Dim Bonus3Count
Dim Bonus4Count
Dim Bonus5Count
Dim Bonus6Count
Dim SeqBonusActive
Dim bMusicOn
Dim bJustStarted
Dim bJackpot
Dim plungerIM
Dim LastSwitchHit
Dim MusicActive : MusicActive = 1
Dim Song : Song = ""
Dim LastUpMusicTime : LastUpMusicTime = 0 
Const TOTAL_SONGS = 9
Const DEBOUNCE_DELAY = 250

'****************************************
'		USER OPTIONS
'****************************************

Dim VolumeDial : VolumeDial = 0.8           	' Overall Mechanical sound effect volume. Recommended values should be no greater than 1.
Dim BallRollVolume : BallRollVolume = 1   	' Level of ball rolling volume. Value between 0 and 1
Dim RampRollVolume : RampRollVolume = 0.8 		' Level of ramp rolling volume. Value between 0 and 1
Dim GlassRollVolume : GlassRollVolume = 1
Dim StagedFlippers : StagedFlippers = 0         ' Staged Flippers. 0 = Disabled, 1 = Enabled

Dim TableWidth: TableWidth = Table1.Width
Dim TableHeight: TableHeight = Table1.Height
'****************************************
' core.vbs variables
Dim cbRight

Sub startB2S(aB2S)
'    If B2SOn Then
'        Controller.B2SSetData 1, 0
'        Controller.B2SSetData 2, 0
'        Controller.B2SSetData 3, 0
'        Controller.B2SSetData 4, 0
'        Controller.B2SSetData 5, 0
'        Controller.B2SSetData 6, 0
'        Controller.B2SSetData 7, 0
'        Controller.B2SSetData 8, 0
'        Controller.B2SSetData aB2S, 1
'    End If
End Sub

Dim UltraDMD
Sub LoadUltraDMD
    Set UltraDMD = CreateObject("UltraDMD.DMDObject")
    UltraDMD.Init
	uDMDScoreTimer.Interval = UltraDMDUpdateTime
	uDMDScoreTimer.Enabled = 1
	uDMDScoreUpdate
End Sub

Sub uDMDScoreTimer_Timer
	uDMDScoreUpdate
	pUpdateScores
End Sub

Sub uDMDScoreUpdate
	If UseUltraDMD = 1 Then
		UltraDMD.DisplayScoreboard00 PlayersPlayingGame, CurrentPlayer, PlayerScore(1), PlayerScore(2), PlayerScore(3), PlayerScore(4), "Credits " & Credits, "Ball " & FormatNumber(BallinGame(CurrentPlayer), 0) & "/" & FormatNumber(BallsPerGame, 0)
	End If

End Sub
' *********************************************************************
'                Visual Pinball Defined Script Events
' *********************************************************************

Sub Table1_Init()
    LoadEM
'	Reseths
	Dim i
	'Randomize

	'Impulse Plunger as autoplunger
    Const IMPowerSetting = 36 ' Plunger Power
    Const IMTime = 1.1        ' Time in seconds for Full Plunge
    Set plungerIM = New cvpmImpulseP
    With plungerIM
        .InitImpulseP swplunger, IMPowerSetting, IMTime
        .Random 1.5
        .InitExitSnd SoundFXDOF("Stern_Release", 141, DOFPulse, DOFContactors), SoundFXDOF("fx_solenoid", 141, DOFPulse, DOFContactors)
        .CreateEvents "plungerIM"
    End With

    ' Misc. VP table objects Initialisation, droptargets, animations...
    VPObjects_Init

    ' load saved values, highscore, names, jackpot
    Loadhs
	
    'Init main variables
	InitSpotSystem
    For i = 1 To MaxPlayers
        PlayerScore(i) = 0
        BonusPoints(i) = 0
   '     BonusMultiplier(i) = 1
        BallsRemaining(i) = BallsPerGame
		BallinGame(i) = 1
        ExtraBallsAwards(i) = 0
    Next

	' FlexDMD
'	Flex_Init
'	ShowScene flexScenes(1), FlexDMD_RenderMode_DMD_RGB, 2
	If UseUltraDMD > 0 Then LoadUltraDMD

    ' freeplay or coins
    bFreePlay = True 'we want coins

    'if bFreePlay = false Then DOF 125, DOFOn

	' Turn off the bumper lights
'	FlBumperFadeTarget(1) = 0
'	FlBumperFadeTarget(2) = 0
'	FlBumperFadeTarget(3) = 0

    ' Init main variables and any other flags
    bAttractMode = False
    bOnTheFirstBall = False
    bBallInPlungerLane = False
    bBallSaverActive = False
    bBallSaverReady = False
    bGameInPlay = False
    bMusicOn = True
    BallsOnPlayfield = 0
	bMultiBallMode = False
	bAutoPlunger = False
	LastSwitchHit = ""
    Tilt = 0
    TiltSensitivity = 6
    Tilted = False
    bJustStarted = True
    ' set any lights for the attract mode
    GiOff
    StartAttractMode
	pAttractStart
	B2SGIOff
	If usePuPDMD = true Then PUPINIT
	
	'EndOfGame()
End Sub

'**********************************
' 	ZMAT: General Math Functions
'**********************************
' These get used throughout the script. 

Dim PI
PI = 4 * Atn(1)


'******************************************************
' 	ZRRL: RAMP ROLLING SFX
'******************************************************

'Ball tracking ramp SFX 1.0
'   Reqirements:
'          * Import A Sound File for each ball on the table for plastic ramps.  Call It RampLoop<Ball_Number> ex: RampLoop1, RampLoop2, ...
'          * Import a Sound File for each ball on the table for wire ramps. Call it WireLoop<Ball_Number> ex: WireLoop1, WireLoop2, ...
'          * Create a Timer called RampRoll, that is enabled, with a interval of 100
'          * Set RampBAlls and RampType variable to Total Number of Balls
'	Usage:
'          * Setup hit events and call WireRampOn True or WireRampOn False (True = Plastic ramp, False = Wire Ramp)
'          * To stop tracking ball
'                 * call WireRampOff
'                 * Otherwise, the ball will auto remove if it's below 30 vp units
'

dim RampMinLoops : RampMinLoops = 4

' RampBalls
'      Setup:        Set the array length of x in RampBalls(x,2) Total Number of Balls on table + 1:  if tnob = 5, then RammBalls(6,2)
'      Description:  
dim RampBalls(5,2)
'x,0 = ball x,1 = ID,	2 = Protection against ending early (minimum amount of updates)
'0,0 is boolean on/off, 0,1 unused for now
RampBalls(0,0) = False

' RampType
'     Setup: Set this array to the number Total number of balls that can be tracked at one time + 1.  5 ball multiball then set value to 6
'     Description: Array type indexed on BallId and a values used to deterimine what type of ramp the ball is on: False = Wire Ramp, True = Plastic Ramp
dim RampType(5)	

Sub WireRampOn(input)  : Waddball ActiveBall, input : RampRollUpdate: End Sub
Sub WireRampOff() : WRemoveBall ActiveBall.ID	: End Sub


' WaddBall (Active Ball, Boolean)
'     Description: This subroutine is called from WireRampOn to Add Balls to the RampBalls Array
Sub Waddball(input, RampInput)	'Add ball
	' This will loop through the RampBalls array checking each element of the array x, position 1
	' To see if the the ball was already added to the array.
	' If the ball is found then exit the subroutine
	dim x : for x = 1 to uBound(RampBalls)	'Check, don't add balls twice
		if RampBalls(x, 1) = input.id then 
			if Not IsEmpty(RampBalls(x,1) ) then Exit Sub	'Frustating issue with BallId 0. Empty variable = 0
		End If
	Next

	' This will itterate through the RampBalls Array.
	' The first time it comes to a element in the array where the Ball Id (Slot 1) is empty.  It will add the current ball to the array
	' The RampBalls assigns the ActiveBall to element x,0 and ball id of ActiveBall to 0,1
	' The RampType(BallId) is set to RampInput
	' RampBalls in 0,0 is set to True, this will enable the timer and the timer is also turned on
	For x = 1 to uBound(RampBalls)
		if IsEmpty(RampBalls(x, 1)) then 
			Set RampBalls(x, 0) = input
			RampBalls(x, 1)	= input.ID
			RampType(x) = RampInput
			RampBalls(x, 2)	= 0
			'exit For
			RampBalls(0,0) = True
			RampRoll.Enabled = 1	 'Turn on timer
			'RampRoll.Interval = RampRoll.Interval 'reset timer
			exit Sub
		End If
		if x = uBound(RampBalls) then 	'debug
			Debug.print "WireRampOn error, ball queue is full: " & vbnewline & _
			RampBalls(0, 0) & vbnewline & _
			Typename(RampBalls(1, 0)) & " ID:" & RampBalls(1, 1) & "type:" & RampType(1) & vbnewline & _
			Typename(RampBalls(2, 0)) & " ID:" & RampBalls(2, 1) & "type:" & RampType(2) & vbnewline & _
			Typename(RampBalls(3, 0)) & " ID:" & RampBalls(3, 1) & "type:" & RampType(3) & vbnewline & _
			Typename(RampBalls(4, 0)) & " ID:" & RampBalls(4, 1) & "type:" & RampType(4) & vbnewline & _
			Typename(RampBalls(5, 0)) & " ID:" & RampBalls(5, 1) & "type:" & RampType(5) & vbnewline & _
			" "
		End If
	next
End Sub

' WRemoveBall (BallId)
'    Description: This subroutine is called from the RampRollUpdate subroutine 
'                 and is used to remove and stop the ball rolling sounds
Sub WRemoveBall(ID)		'Remove ball
	'Debug.Print "In WRemoveBall() + Remove ball from loop array"
	dim ballcount : ballcount = 0
	dim x : for x = 1 to Ubound(RampBalls)
		if ID = RampBalls(x, 1) then 'remove ball
			Set RampBalls(x, 0) = Nothing
			RampBalls(x, 1) = Empty
			RampType(x) = Empty
			StopSound("RampLoop" & x)
			StopSound("wireloop" & x)
		end If
		'if RampBalls(x,1) = Not IsEmpty(Rampballs(x,1) then ballcount = ballcount + 1
		if not IsEmpty(Rampballs(x,1)) then ballcount = ballcount + 1
	next
	if BallCount = 0 then RampBalls(0,0) = False	'if no balls in queue, disable timer update
End Sub

Sub RampRoll_Timer():RampRollUpdate:End Sub

Sub RampRollUpdate()		'Timer update
	dim x : for x = 1 to uBound(RampBalls)
		if Not IsEmpty(RampBalls(x,1) ) then 
			if BallVel(RampBalls(x,0) ) > 1 then ' if ball is moving, play rolling sound
				If RampType(x) then 
					PlaySound("RampLoop" & x), -1, VolPlayfieldRoll(RampBalls(x,0)) * RampRollVolume * VolumeDial, AudioPan(RampBalls(x,0)), 0, BallPitchV(RampBalls(x,0)), 1, 0, AudioFade(RampBalls(x,0))				
					StopSound("wireloop" & x)
				Else
					StopSound("RampLoop" & x)
					PlaySound("wireloop" & x), -1, VolPlayfieldRoll(RampBalls(x,0)) * RampRollVolume * VolumeDial, AudioPan(RampBalls(x,0)), 0, BallPitch(RampBalls(x,0)), 1, 0, AudioFade(RampBalls(x,0))
				End If
				RampBalls(x, 2)	= RampBalls(x, 2) + 1
			Else
				StopSound("RampLoop" & x)
				StopSound("wireloop" & x)
			end if
			if RampBalls(x,0).Z < 30 and RampBalls(x, 2) > RampMinLoops then	'if ball is on the PF, remove  it
				StopSound("RampLoop" & x)
				StopSound("wireloop" & x)
				Wremoveball RampBalls(x,1)
			End If
		Else
			StopSound("RampLoop" & x)
			StopSound("wireloop" & x)
		end if
	next
	if not RampBalls(0,0) then RampRoll.enabled = 0

End Sub

' This can be used to debug the Ramp Roll time.  You need to enable the tbWR timer on the TextBox
Sub tbWR_Timer()	'debug textbox
	me.text =	"on? " & RampBalls(0, 0) & " timer: " & RampRoll.Enabled & vbnewline & _
	"1 " & Typename(RampBalls(1, 0)) & " ID:" & RampBalls(1, 1) & " type:" & RampType(1) & " Loops:" & RampBalls(1, 2) & vbnewline & _
	"2 " & Typename(RampBalls(2, 0)) & " ID:" & RampBalls(2, 1) & " type:" & RampType(2) & " Loops:" & RampBalls(2, 2) & vbnewline & _
	"3 " & Typename(RampBalls(3, 0)) & " ID:" & RampBalls(3, 1) & " type:" & RampType(3) & " Loops:" & RampBalls(3, 2) & vbnewline & _
	"4 " & Typename(RampBalls(4, 0)) & " ID:" & RampBalls(4, 1) & " type:" & RampType(4) & " Loops:" & RampBalls(4, 2) & vbnewline & _
	"5 " & Typename(RampBalls(5, 0)) & " ID:" & RampBalls(5, 1) & " type:" & RampType(5) & " Loops:" & RampBalls(5, 2) & vbnewline & _
	"6 " & Typename(RampBalls(6, 0)) & " ID:" & RampBalls(6, 1) & " type:" & RampType(6) & " Loops:" & RampBalls(6, 2) & vbnewline & _
	" "
End Sub


Function BallPitch(ball) ' Calculates the pitch of the sound based on the ball speed
    BallPitch = pSlope(BallVel(ball), 1, -1000, 60, 10000)
End Function

Function BallPitchV(ball) ' Calculates the pitch of the sound based on the ball speed Variation
	BallPitchV = pSlope(BallVel(ball), 1, -4000, 60, 7000)
End Function


'Ramp triggers


'Ramp triggers

Sub RampStart1_hit
        WireRampOn True           ' true means plastic ramp here
End Sub

Sub RampStart2_hit
        WireRampOn True           ' true means plastic ramp here
End Sub

Sub RampStart3_hit
        WireRampOn True           ' true means plastic ramp here
End Sub

Sub RampStart4_hit
        WireRampOn True           ' true means plastic ramp here
End Sub

Sub RampStart5_hit
        WireRampOn True           ' true means plastic ramp here
End Sub

Sub WireStart1_hit
        WireRampOn False           ' false means wire ramp
End Sub

Sub WireStart2_hit
        WireRampOn False           ' false means wire ramp
End Sub

Sub WireStart3_Hit()
    If ActiveBall.VelY < 0 Then
        ' moving up (away)
        WireRampOn False   ' plastic ramp behavior
    Else
        ' moving down
        WireRampOff
    End If
End Sub

Sub WireStart4_hit
        WireRampOn False           ' false means wire ramp
End Sub

Sub WireStart5_hit
        WireRampOn False           ' false means wire ramp
End Sub

Sub Switch2Wire1_hit
    WireRampOff
    ' optional "clunk" sound:
    RandomSoundRampStop Me
        WireRampOn False          ' wire
End Sub

Sub Switch2Wire2_hit
    WireRampOff
    ' optional "clunk" sound:
    RandomSoundRampStop Me
        WireRampOn False          ' wire
End Sub

Sub Switch2Wire3_hit
    WireRampOff
    ' optional "clunk" sound:
    RandomSoundRampStop Me
        WireRampOn False          ' wire
End Sub

Sub Switch2Flat1_hit
    If ActiveBall.VelY > 0 Then
    WireRampOff
	WireRampOn True
    End If
End Sub

Sub Switch2Flat2_hit
    WireRampOff
    ' optional "clunk" sound:
    RandomSoundRampStop Me
        WireRampOn True          ' wire
End Sub

Sub StopRamp1_hit
    WireRampOff
End sub


Sub RandomSoundRampStop(obj)
	Select Case Int(rnd*3)
		Case 0: PlaySoundAtVol "wireramp_stop1", obj, 0.02*volumedial:PlaySoundAtLevelActiveBall ("Rubber_Strong_1"), Vol(ActiveBall) * RubberStrongSoundFactor * 0.6
		Case 1: PlaySoundAtVol "wireramp_stop2", obj, 0.02*volumedial:PlaySoundAtLevelActiveBall ("Rubber_Strong_2"), Vol(ActiveBall) * RubberStrongSoundFactor * 0.6
		Case 2: PlaySoundAtVol "wireramp_stop3", obj, 0.02*volumedial:PlaySoundAtLevelActiveBall ("Rubber_1_Hard"), Vol(ActiveBall) * RubberStrongSoundFactor * 0.6
	End Select
End Sub


'******************************************************
'**** END RAMP ROLLING SFX
'******************************************************


'******************************************************
'  ZANI: Misc Animations
'******************************************************

Sub LeftFlipper_Animate
	dim a: a = LeftFlipper.CurrentAngle
	FlipperLSh.RotZ = a
	LFLogo.RotZ = a
	glowbatleft.objrotz = a
	'Add any left flipper related animations here
End Sub

Sub RightFlipper_Animate
	dim a: a = RightFlipper.CurrentAngle
	FlipperRSh.RotZ = a
	RFLogo.RotZ = a
	glowbatright.objrotz = a
	'Add any right flipper related animations here
End Sub

Sub LeftFlipper001_Animate
	dim a: a = LeftFlipper001.CurrentAngle
	FlipperULSh.RotZ = a
	LFLogo001.RotZ = a
	glowbatleft3.objrotz = a
	'Add any left flipper related animations here
End Sub

Sub LeftFlipper002_Animate 'up
	dim a: a = LeftFlipper002.CurrentAngle
	FlipperULSh001.RotZ = a
	LFLogo002.RotZ = a
	glowbatleft2.objrotz = a
	'Add any left flipper related animations here
End Sub

Sub RightFlipper001_Animate 'up
	dim a: a = RightFlipper001.CurrentAngle
	FlipperURSh.RotZ = a
	RFLogo001.RotZ = a
	glowbatright2.objrotz = a
	'Add any right flipper related animations here
End Sub



'****************************************
' Real Time updatess using the GameTimer
'****************************************
'used for all the real time updates

Dim gBOT

Sub GameTimer_Timer
	Cor.Update
    RollingUpdate
    ' add any other real time update subs, like gates or diverters
    FlipperLSh.Rotz = LeftFlipper.CurrentAngle
    FlipperRSh.Rotz = RightFlipper.CurrentAngle
	FlipperULSh.RotZ = LeftFlipper001.CurrentAngle
	FlipperURSh.RotZ = RightFlipper001.CurrentAngle
	FlipperULSh001.RotZ = LeftFlipper002.CurrentAngle
	LFLogo.RotZ = LeftFlipper.CurrentAngle
	LFLogo001.RotZ = LeftFlipper001.CurrentAngle
	LFLogo002.RotZ = LeftFlipper002.CurrentAngle
	RFlogo.RotZ = RightFlipper.CurrentAngle
	RFlogo001.RotZ = RightFlipper001.CurrentAngle
	GlowBatLightLeft.y = 1999 - 121 + LeftFlipper.CurrentAngle
	GlowBatLightRight.y = 1999 - 121 - RightFlipper.CurrentAngle
	GlowBatLightLeft3.y = 1300 - 153 + LeftFlipper001.CurrentAngle
	GlowBatLightLeft2.y = 995 - 120 + LeftFlipper002.CurrentAngle
	GlowBatLightRight2.y = 995 - 120 - RightFlipper001.CurrentAngle
End Sub

'******
' Keys
'******

Sub Table1_KeyDown(ByVal Keycode)
'    If keycode = RightMagnaSave Then 'halplay
'        halgame                       'halplay
'        timer067.enabled=1            'halplay
'    End If   
'	If keycode = LeftMagnaSave And halplay=1 Then halgameOFF 'halplay


    If Keycode = AddCreditKey Then
'		DOF 202, DOFPulse
        Credits = Credits + 1
		If pInAttract = True Then PuPlayer.LabelSet pDMD,"tmpCredits","Crédits "& Credits,1,""
		PlaySound "Coin_In_1"
'		pDMDStartGame
		'If B2SOn Then Controller.B2SSetscore 5, Credits
        if bFreePlay = False Then
'            DOF 125, DOFOn
            If(Tilted = False) Then
            End If
        End If
    End If

    If keycode = PlungerKey Then
        Plunger.Pullback
		SoundPlungerPull
        'PlaySoundAt "fx_plungerpull", plunger
        'PlaySoundAt "fx_reload", plunger
'		pDMDStartGame
    End If

    If hsbModeActive Then
        EnterHighScoreKey(keycode)
        Exit Sub
    End If

    ' Normal flipper action

    If bGameInPlay AND NOT Tilted Then

        If keycode = LeftTiltKey Then Nudge 90, 8:PlaySound "fx_nudge", 0, 1, -0.1, 0.25:CheckTilt
        If keycode = RightTiltKey Then Nudge 270, 8:PlaySound "fx_nudge", 0, 1, 0.1, 0.25:CheckTilt
        If keycode = CenterTiltKey Then Nudge 0, 9:PlaySound "fx_nudge", 0, 1, 1, 0.25:CheckTilt
	
'		If keycode = LeftMagnaSave Then
'		If keycode = RightMagnaSave Then
		Select Case Keycode
			Case RightMagnaSave: UpMusic
			Case LeftMagnaSave: DownMusic
		End Select

	
	If keycode = LeftFlipperKey Then
		SolLFlipper True	'This would be called by the solenoid callbacks if using a ROM
		SolULFlipper True
		If PFupActive = True Then SolULFlipper2 True
	End If
'PFupActive = False
'SolULFlipper2 0
'SolURFlipper 0	
	If keycode = RightFlipperKey Then
		SolRFlipper True	'This would be called by the solenoid callbacks if using a ROM
		If PFupActive = True Then SolURFlipper True
'		if PuPGameRunning Then PuPGameInfo= PuPlayer.GameUpdate("PupMiniGame", 1 , 87 , "")  'w
	End If

        If keycode = StartGameKey Then
            If((PlayersPlayingGame <MaxPlayers) AND(bOnTheFirstBall = True) ) Then

                If(bFreePlay = True) Then
                    PlayersPlayingGame = PlayersPlayingGame + 1
                    TotalGamesPlayed = TotalGamesPlayed + 1
                Else
                    If(Credits> 0) then
                        PlayersPlayingGame = PlayersPlayingGame + 1
                        TotalGamesPlayed = TotalGamesPlayed + 1
						'If B2SOn Then Controller.B2SSetscore 5, Credits
						PlaySound "Fx_BonusC1"
						pDMDStartGame
                        Credits = Credits - 1
						'If B2SOn Then Controller.B2SSetscore 5, Credits
                        If Credits <1 And bFreePlay = False Then DOF 125, DOFOff
                        Else
                            ' Not Enough Credits to start a game.
                    End If
                End If
            End If
        End If
        Else ' If (GameInPlay)

            If keycode = StartGameKey Then
                If(bFreePlay = True) Then
                    If(BallsOnPlayfield = 0) Then
                        ResetForNewGame()
'						UpdateMusicNow
                    End If
                Else
                    If(Credits> 0) Then
                        If(BallsOnPlayfield = 0) Then
                            Credits = Credits - 1
                            If Credits <1 And bFreePlay = False Then DOF 125, DOFOff
                            ResetForNewGame()
'							UpdateMusicNow
                        End If
                    Else
                        ' Not Enough Credits to start a game.
                    End If
                End If
            End If
    End If ' If (GameInPlay)

End Sub

Sub Table1_KeyUp(ByVal keycode)

    If keycode = PlungerKey Then
        Plunger.Fire
		SoundPlungerReleaseBall
        'PlaySoundAt "fx_plunger", plunger
        If bBallInPlungerLane Then PlaySoundAt "fx_fire", plunger
    End If

    If hsbModeActive Then
        Exit Sub
    End If

    ' Table specific
'	If keycode = LeftMagnaSave Then 
'	If keycode = RightMagnaSave Then 

    If bGameInPLay AND NOT Tilted Then
	pDMDStartGame
		If keycode = LeftFlipperKey Then
			SolLFlipper False   'This would be called by the solenoid callbacks if using a ROM
			SolULFlipper False
			SolULFlipper2 False
		End If
	
		If keycode = RightFlipperKey Then
			SolRFlipper False   'This would be called by the solenoid callbacks if using a ROM
			SolURFlipper False
		End If
    End If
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
'    If B2SOn Then Controller.Stop
	If UseUltraDMD > 0 Then UltraDMD.CancelRendering
End Sub

'*******************************************
'	ZFLP: Flippers
'*******************************************

Const ReflipAngle = 20

' Flipper Solenoid Callbacks (these subs mimics how you would handle flippers in ROM based tables)
Sub SolLFlipper(Enabled) 'Left flipper solenoid callback
	If Enabled Then
		PlaySoundAt SoundFXDOF("fx_flipperup", 101, DOFOn, DOFFlippers), LeftFlipper
		FlipperActivate LeftFlipper, LFPress
		LF.Fire  'leftflipper.rotatetoend
		RotateRiverLightsLeftUp
		RotateLaneLightsLeftUp
		
		If leftflipper.currentangle < leftflipper.endangle + ReflipAngle Then
			RandomSoundReflipUpLeft LeftFlipper
		Else
			SoundFlipperUpAttackLeft LeftFlipper
			RandomSoundFlipperUpLeft LeftFlipper
		End If
	Else
		PlaySoundAt SoundFXDOF("fx_flipperdown", 101, DOFOff, DOFFlippers), LeftFlipper
		FlipperDeActivate LeftFlipper, LFPress
		LeftFlipper.RotateToStart
		If LeftFlipper.currentangle < LeftFlipper.startAngle - 5 Then
			RandomSoundFlipperDownLeft LeftFlipper
		End If
		FlipperLeftHitParm = FlipperUpSoundLevel
	End If
End Sub


Sub SolRFlipper(Enabled) 'Right flipper solenoid callback
	If Enabled Then
		PlaySoundAt SoundFXDOF("fx_flipperup", 102, DOFOn, DOFFlippers), RightFlipper
		FlipperActivate RightFlipper, RFPress
		RF.Fire 'rightflipper.rotatetoend
		RotateRiverLightsRightUp
		RotateLaneLightsRightUp
		
		If rightflipper.currentangle > rightflipper.endangle - ReflipAngle Then
			RandomSoundReflipUpRight RightFlipper
		Else
			SoundFlipperUpAttackRight RightFlipper
			RandomSoundFlipperUpRight RightFlipper
		End If
	Else
		PlaySoundAt SoundFXDOF("fx_flipperdown", 102, DOFOff, DOFFlippers), RightFlipper
		FlipperDeActivate RightFlipper, RFPress
		RightFlipper.RotateToStart
		If RightFlipper.currentangle > RightFlipper.startAngle + 5 Then
			RandomSoundFlipperDownRight RightFlipper
		End If
		FlipperRightHitParm = FlipperUpSoundLevel
	End If
End Sub

Sub SolURFlipper(Enabled)
	If Enabled Then
		PlaySoundAt SoundFXDOF("fx_flipperup", 116, DOFOn, DOFFlippers), RightFlipper
		RightFlipper001.rotatetoend

		If RightFlipper001.currentangle > RightFlipper001.endangle - ReflipAngle Then
			RandomSoundReflipUpRight RightFlipper001
		Else 
			SoundFlipperUpAttackRight RightFlipper001
			RandomSoundFlipperUpRight RightFlipper001
		End If
	Else
		PlaySoundAt SoundFXDOF("fx_flipperdown", 116, DOFOff, DOFFlippers), RightFlipper
		RightFlipper001.RotateToStart
		If RightFlipper001.currentangle > RightFlipper001.startAngle + 5 Then
			RandomSoundFlipperDownRight RightFlipper001
		End If	
		FlipperRightHitParm = FlipperUpSoundLevel
	End If
End Sub

Sub SolULFlipper(Enabled)
	If Enabled Then
		PlaySoundAt SoundFXDOF("fx_flipperup", 117, DOFOn, DOFFlippers), LeftFlipper
		LeftFlipper001.rotatetoend

		If LeftFlipper001.currentangle > LeftFlipper001.endangle - ReflipAngle Then
			RandomSoundReflipUpRight LeftFlipper001
		Else 
			SoundFlipperUpAttackRight LeftFlipper001
			RandomSoundFlipperUpRight LeftFlipper001
		End If
	Else
		PlaySoundAt SoundFXDOF("fx_flipperdown", 117, DOFOff, DOFFlippers), LeftFlipper
		LeftFlipper001.RotateToStart
		If LeftFlipper001.currentangle > LeftFlipper001.startAngle + 5 Then
			RandomSoundFlipperDownRight LeftFlipper001
		End If	
		FlipperRightHitParm = FlipperUpSoundLevel
	End If
End Sub

Sub SolULFlipper2(Enabled)
	If Enabled Then
		PlaySoundAt SoundFXDOF("fx_flipperup", 115, DOFOn, DOFFlippers), LeftFlipper
		LeftFlipper002.rotatetoend

		If LeftFlipper002.currentangle > LeftFlipper002.endangle - ReflipAngle Then
			RandomSoundReflipUpRight LeftFlipper002
		Else 
			SoundFlipperUpAttackRight LeftFlipper002
			RandomSoundFlipperUpRight LeftFlipper002
		End If
	Else
		PlaySoundAt SoundFXDOF("fx_flipperdown", 115, DOFOff, DOFFlippers), LeftFlipper
		LeftFlipper002.RotateToStart
		If LeftFlipper002.currentangle > LeftFlipper002.startAngle + 5 Then
			RandomSoundFlipperDownRight LeftFlipper002
		End If	
		FlipperRightHitParm = FlipperUpSoundLevel
	End If
End Sub

' Flipper collide subs
Sub LeftFlipper_Collide(parm)
	CheckLiveCatch ActiveBall, LeftFlipper, LFCount, parm
	LF.ReProcessBalls ActiveBall
	LeftFlipperCollide parm
End Sub

Sub RightFlipper_Collide(parm)
	CheckLiveCatch ActiveBall, RightFlipper, RFCount, parm
	RF.ReProcessBalls ActiveBall
	RightFlipperCollide parm
End Sub

Sub LeftFlipper001_Collide(parm)
	LeftFlipperCollide parm
End Sub

Sub LeftFlipper002_Collide(parm)
	LeftFlipperCollide parm
End Sub

Sub RightFlipper001_Collide(parm)
	RightFlipperCollide parm
End Sub


'******************************************************
'	ZNFF:  FLIPPER CORRECTIONS by nFozzy
'******************************************************
'
' There are several steps for taking advantage of nFozzy's flipper solution.  At a high level we'll need the following:
'	1. flippers with specific physics settings
'	2. custom triggers for each flipper (TriggerLF, TriggerRF)
'	3. and, special scripting
'
' TriggerLF and RF should now be 27 vp units from the flippers. In addition, 3 degrees should be added to the end angle
' when creating these triggers.
'
' RF.ReProcessBalls Activeball and LF.ReProcessBalls Activeball must be added the flipper_collide subs.
'
' A common mistake is incorrect flipper length.  A 3-inch flipper with rubbers will be about 3.125 inches long.
' This translates to about 147 vp units.  Therefore, the flipper start radius + the flipper length + the flipper end
' radius should  equal approximately 147 vp units. Another common mistake is is that sometimes the right flipper
' angle was set with a large postive value (like 238 or something). It should be using negative value (like -122).
'
' The following settings are a solid starting point for various eras of pinballs.
' |                    | EM's           | late 70's to mid 80's | mid 80's to early 90's | mid 90's and later |
' | ------------------ | -------------- | --------------------- | ---------------------- | ------------------ |
' | Mass               | 1              | 1                     | 1                      | 1                  |
' | Strength           | 500-1000 (750) | 1400-1600 (1500)      | 2000-2600              | 3200-3300 (3250)   |
' | Elasticity         | 0.88           | 0.88                  | 0.88                   | 0.88               |
' | Elasticity Falloff | 0.15           | 0.15                  | 0.15                   | 0.15               |
' | Fricition          | 0.8-0.9        | 0.9                   | 0.9                    | 0.9                |
' | Return Strength    | 0.11           | 0.09                  | 0.07                   | 0.055              |
' | Coil Ramp Up       | 2.5            | 2.5                   | 2.5                    | 2.5                |
' | Scatter Angle      | 0              | 0                     | 0                      | 0                  |
' | EOS Torque         | 0.4            | 0.4                   | 0.375                  | 0.375              |
' | EOS Torque Angle   | 4              | 4                     | 6                      | 6                  |
'

'******************************************************
' Flippers Polarity (Select appropriate sub based on era)
'******************************************************

Dim LF : Set LF = New FlipperPolarity
Dim RF : Set RF = New FlipperPolarity

InitPolarity

'*******************************************
' Early 90's and after

Sub InitPolarity()
	Dim x, a
	a = Array(LF, RF)
	For Each x In a
		x.AddPt "Ycoef", 0, RightFlipper.Y-65, 1 'disabled
		x.AddPt "Ycoef", 1, RightFlipper.Y-11, 1
		x.enabled = True
		x.TimeDelay = 60
		x.DebugOn=False ' prints some info in debugger

		x.AddPt "Polarity", 0, 0, 0
		x.AddPt "Polarity", 1, 0.05, - 5.5
		x.AddPt "Polarity", 2, 0.16, - 5.5
		x.AddPt "Polarity", 3, 0.20, - 0.75
		x.AddPt "Polarity", 4, 0.25, - 1.25
		x.AddPt "Polarity", 5, 0.3, - 1.75
		x.AddPt "Polarity", 6, 0.4, - 3.5
		x.AddPt "Polarity", 7, 0.5, - 5.25
		x.AddPt "Polarity", 8, 0.7, - 4.0
		x.AddPt "Polarity", 9, 0.75, - 3.5
		x.AddPt "Polarity", 10, 0.8, - 3.0
		x.AddPt "Polarity", 11, 0.85, - 2.5
		x.AddPt "Polarity", 12, 0.9, - 2.0
		x.AddPt "Polarity", 13, 0.95, - 1.5
		x.AddPt "Polarity", 14, 1, - 1.0
		x.AddPt "Polarity", 15, 1.05, -0.5
		x.AddPt "Polarity", 16, 1.1, 0
		x.AddPt "Polarity", 17, 1.3, 0

		x.AddPt "Velocity", 0, 0, 0.85
		x.AddPt "Velocity", 1, 0.23, 0.85
		x.AddPt "Velocity", 2, 0.27, 1
		x.AddPt "Velocity", 3, 0.3, 1
		x.AddPt "Velocity", 4, 0.35, 1
		x.AddPt "Velocity", 5, 0.6, 1 '0.982
		x.AddPt "Velocity", 6, 0.62, 1.0
		x.AddPt "Velocity", 7, 0.702, 0.968
		x.AddPt "Velocity", 8, 0.95,  0.968
		x.AddPt "Velocity", 9, 1.03,  0.945
		x.AddPt "Velocity", 10, 1.5,  0.945

	Next
	
	' SetObjects arguments: 1: name of object 2: flipper object: 3: Trigger object around flipper
	LF.SetObjects "LF", LeftFlipper, TriggerLF
	RF.SetObjects "RF", RightFlipper, TriggerRF
End Sub

'******************************************************
'  FLIPPER CORRECTION FUNCTIONS
'******************************************************

' modified 2023 by nFozzy
' Removed need for 'endpoint' objects
' Added 'createvents' type thing for TriggerLF / TriggerRF triggers.
' Removed AddPt function which complicated setup imo
' made DebugOn do something (prints some stuff in debugger)
'   Otherwise it should function exactly the same as before\
' modified 2024 by rothbauerw
' Added Reprocessballs for flipper collisions (LF.Reprocessballs Activeball and RF.Reprocessballs Activeball must be added to the flipper collide subs
' Improved handling to remove correction for backhand shots when the flipper is raised

Class FlipperPolarity
	Public DebugOn, Enabled
	Private FlipAt		'Timer variable (IE 'flip at 723,530ms...)
	Public TimeDelay		'delay before trigger turns off and polarity is disabled
	Private Flipper, FlipperStart, FlipperEnd, FlipperEndY, LR, PartialFlipCoef, FlipStartAngle
	Private Balls(20), balldata(20)
	Private Name
	
	Dim PolarityIn, PolarityOut
	Dim VelocityIn, VelocityOut
	Dim YcoefIn, YcoefOut
	Public Sub Class_Initialize
		ReDim PolarityIn(0)
		ReDim PolarityOut(0)
		ReDim VelocityIn(0)
		ReDim VelocityOut(0)
		ReDim YcoefIn(0)
		ReDim YcoefOut(0)
		Enabled = True
		TimeDelay = 50
		LR = 1
		Dim x
		For x = 0 To UBound(balls)
			balls(x) = Empty
			Set Balldata(x) = new SpoofBall
		Next
	End Sub
	
	Public Sub SetObjects(aName, aFlipper, aTrigger)
		
		If TypeName(aName) <> "String" Then MsgBox "FlipperPolarity: .SetObjects error: first argument must be a String (And name of Object). Found:" & TypeName(aName) End If
		If TypeName(aFlipper) <> "Flipper" Then MsgBox "FlipperPolarity: .SetObjects error: Second argument must be a flipper. Found:" & TypeName(aFlipper) End If
		If TypeName(aTrigger) <> "Trigger" Then MsgBox "FlipperPolarity: .SetObjects error: third argument must be a trigger. Found:" & TypeName(aTrigger) End If
		If aFlipper.EndAngle > aFlipper.StartAngle Then LR = -1 Else LR = 1 End If
		Name = aName
		Set Flipper = aFlipper
		FlipperStart = aFlipper.x
		FlipperEnd = Flipper.Length * Sin((Flipper.StartAngle / 57.295779513082320876798154814105)) + Flipper.X ' big floats for degree to rad conversion
		FlipperEndY = Flipper.Length * Cos(Flipper.StartAngle / 57.295779513082320876798154814105)*-1 + Flipper.Y
		
		Dim str
		str = "Sub " & aTrigger.name & "_Hit() : " & aName & ".AddBall ActiveBall : End Sub'"
		ExecuteGlobal(str)
		str = "Sub " & aTrigger.name & "_UnHit() : " & aName & ".PolarityCorrect ActiveBall : End Sub'"
		ExecuteGlobal(str)
		
	End Sub
	
	' Legacy: just no op
	Public Property Let EndPoint(aInput)
		
	End Property
	
	Public Sub AddPt(aChooseArray, aIDX, aX, aY) 'Index #, X position, (in) y Position (out)
		Select Case aChooseArray
			Case "Polarity"
				ShuffleArrays PolarityIn, PolarityOut, 1
				PolarityIn(aIDX) = aX
				PolarityOut(aIDX) = aY
				ShuffleArrays PolarityIn, PolarityOut, 0
			Case "Velocity"
				ShuffleArrays VelocityIn, VelocityOut, 1
				VelocityIn(aIDX) = aX
				VelocityOut(aIDX) = aY
				ShuffleArrays VelocityIn, VelocityOut, 0
			Case "Ycoef"
				ShuffleArrays YcoefIn, YcoefOut, 1
				YcoefIn(aIDX) = aX
				YcoefOut(aIDX) = aY
				ShuffleArrays YcoefIn, YcoefOut, 0
		End Select
	End Sub
	
	Public Sub AddBall(aBall)
		Dim x
		For x = 0 To UBound(balls)
			If IsEmpty(balls(x)) Then
				Set balls(x) = aBall
				Exit Sub
			End If
		Next
	End Sub
	
	Private Sub RemoveBall(aBall)
		Dim x
		For x = 0 To UBound(balls)
			If TypeName(balls(x) ) = "IBall" Then
				If aBall.ID = Balls(x).ID Then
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
	
	Public Property Get Pos 'returns % position a ball. For debug stuff.
		Dim x
		For x = 0 To UBound(balls)
			If Not IsEmpty(balls(x)) Then
				pos = pSlope(Balls(x).x, FlipperStart, 0, FlipperEnd, 1)
			End If
		Next
	End Property
	
	Public Sub ProcessBalls() 'save data of balls in flipper range
		FlipAt = GameTime
		Dim x
		For x = 0 To UBound(balls)
			If Not IsEmpty(balls(x)) Then
				balldata(x).Data = balls(x)
			End If
		Next
		FlipStartAngle = Flipper.currentangle
		PartialFlipCoef = ((Flipper.StartAngle - Flipper.CurrentAngle) / (Flipper.StartAngle - Flipper.EndAngle))
		PartialFlipCoef = abs(PartialFlipCoef-1)
	End Sub

	Public Sub ReProcessBalls(aBall) 'save data of balls in flipper range
		If FlipperOn() Then
			Dim x
			For x = 0 To UBound(balls)
				If Not IsEmpty(balls(x)) Then
					if balls(x).ID = aBall.ID Then
						If isempty(balldata(x).ID) Then
							balldata(x).Data = balls(x)
						End If
					End If
				End If
			Next
		End If
	End Sub

	'Timer shutoff for polaritycorrect
	Private Function FlipperOn()
		If GameTime < FlipAt+TimeDelay Then
			FlipperOn = True
		End If
	End Function
	
	Public Sub PolarityCorrect(aBall)
		If FlipperOn() Then
			Dim tmp, BallPos, x, IDX, Ycoef, BalltoFlip, BalltoBase, NoCorrection, checkHit
			Ycoef = 1
			
			'y safety Exit
			If aBall.VelY > -8 Then 'ball going down
				RemoveBall aBall
				Exit Sub
			End If
			
			'Find balldata. BallPos = % on Flipper
			For x = 0 To UBound(Balls)
				If aBall.id = BallData(x).id And Not IsEmpty(BallData(x).id) Then
					idx = x
					BallPos = PSlope(BallData(x).x, FlipperStart, 0, FlipperEnd, 1)
					BalltoFlip = DistanceFromFlipperAngle(BallData(x).x, BallData(x).y, Flipper, FlipStartAngle)
					If ballpos > 0.65 Then  Ycoef = LinearEnvelope(BallData(x).Y, YcoefIn, YcoefOut)								'find safety coefficient 'ycoef' data
				End If
			Next
			
			If BallPos = 0 Then 'no ball data meaning the ball is entering and exiting pretty close to the same position, use current values.
				BallPos = PSlope(aBall.x, FlipperStart, 0, FlipperEnd, 1)
				If ballpos > 0.65 Then  Ycoef = LinearEnvelope(aBall.Y, YcoefIn, YcoefOut)												'find safety coefficient 'ycoef' data
				NoCorrection = 1
			Else
				checkHit = 50 + (20 * BallPos) 

				If BalltoFlip > checkHit or (PartialFlipCoef < 0.5 and BallPos > 0.22) Then
					NoCorrection = 1
				Else
					NoCorrection = 0
				End If
			End If
			
			'Velocity correction
			If Not IsEmpty(VelocityIn(0) ) Then
				Dim VelCoef
				VelCoef = LinearEnvelope(BallPos, VelocityIn, VelocityOut)
				
				'If partialflipcoef < 1 Then VelCoef = PSlope(partialflipcoef, 0, 1, 1, VelCoef)
				
				If Enabled Then aBall.Velx = aBall.Velx*VelCoef
				If Enabled Then aBall.Vely = aBall.Vely*VelCoef
			End If
			
			'Polarity Correction (optional now)
			If Not IsEmpty(PolarityIn(0) ) Then
				Dim AddX
				AddX = LinearEnvelope(BallPos, PolarityIn, PolarityOut) * LR
				
				If Enabled and NoCorrection = 0 Then aBall.VelX = aBall.VelX + 1 * (AddX*ycoef*PartialFlipcoef*VelCoef)
			End If
			If DebugOn Then debug.print "PolarityCorrect" & " " & Name & " @ " & GameTime & " " & Round(BallPos*100) & "%" & " AddX:" & Round(AddX,2) & " Vel%:" & Round(VelCoef*100)
		End If
		RemoveBall aBall
	End Sub
End Class

'******************************************************
'  FLIPPER POLARITY AND RUBBER DAMPENER SUPPORTING FUNCTIONS
'******************************************************

' Used for flipper correction and rubber dampeners
Sub ShuffleArray(ByRef aArray, byVal offset) 'shuffle 1d array
	Dim x, aCount
	aCount = 0
	ReDim a(UBound(aArray) )
	For x = 0 To UBound(aArray)		'Shuffle objects in a temp array
		If Not IsEmpty(aArray(x) ) Then
			If IsObject(aArray(x)) Then
				Set a(aCount) = aArray(x)
			Else
				a(aCount) = aArray(x)
			End If
			aCount = aCount + 1
		End If
	Next
	If offset < 0 Then offset = 0
	ReDim aArray(aCount-1+offset)		'Resize original array
	For x = 0 To aCount-1				'set objects back into original array
		If IsObject(a(x)) Then
			Set aArray(x) = a(x)
		Else
			aArray(x) = a(x)
		End If
	Next
End Sub

' Used for flipper correction and rubber dampeners
Sub ShuffleArrays(aArray1, aArray2, offset)
	ShuffleArray aArray1, offset
	ShuffleArray aArray2, offset
End Sub

' Used for flipper correction, rubber dampeners, and drop targets
Function BallSpeed(ball) 'Calculates the ball speed
	BallSpeed = Sqr(ball.VelX^2 + ball.VelY^2 + ball.VelZ^2)
End Function

' Used for flipper correction and rubber dampeners
Function PSlope(Input, X1, Y1, X2, Y2)		'Set up line via two points, no clamping. Input X, output Y
	Dim x, y, b, m
	x = input
	m = (Y2 - Y1) / (X2 - X1)
	b = Y2 - m*X2
	Y = M*x+b
	PSlope = Y
End Function

' Used for flipper correction
Class spoofball
	Public X, Y, Z, VelX, VelY, VelZ, ID, Mass, Radius
	Public Property Let Data(aBall)
		With aBall
			x = .x
			y = .y
			z = .z
			velx = .velx
			vely = .vely
			velz = .velz
			id = .ID
			mass = .mass
			radius = .radius
		End With
	End Property
	Public Sub Reset()
		x = Empty
		y = Empty
		z = Empty
		velx = Empty
		vely = Empty
		velz = Empty
		id = Empty
		mass = Empty
		radius = Empty
	End Sub
End Class

' Used for flipper correction and rubber dampeners
Function LinearEnvelope(xInput, xKeyFrame, yLvl)
	Dim y 'Y output
	Dim L 'Line
	'find active line
	Dim ii
	For ii = 1 To UBound(xKeyFrame)
		If xInput <= xKeyFrame(ii) Then
			L = ii
			Exit For
		End If
	Next
	If xInput > xKeyFrame(UBound(xKeyFrame) ) Then L = UBound(xKeyFrame)		'catch line overrun
	Y = pSlope(xInput, xKeyFrame(L-1), yLvl(L-1), xKeyFrame(L), yLvl(L) )
	
	If xInput <= xKeyFrame(LBound(xKeyFrame) ) Then Y = yLvl(LBound(xKeyFrame) )		 'Clamp lower
	If xInput >= xKeyFrame(UBound(xKeyFrame) ) Then Y = yLvl(UBound(xKeyFrame) )		'Clamp upper
	
	LinearEnvelope = Y
End Function

'******************************************************
'  FLIPPER TRICKS
'******************************************************
' To add the flipper tricks you must
'	 - Include a call to FlipperCradleCollision from within OnBallBallCollision subroutine
'	 - Include a call the CheckLiveCatch from the LeftFlipper_Collide and RightFlipper_Collide subroutines
'	 - Include FlipperActivate and FlipperDeactivate in the Flipper solenoid subs

RightFlipper.timerinterval = 1
Rightflipper.timerenabled = True

Sub RightFlipper_timer()
	FlipperTricks LeftFlipper, LFPress, LFCount, LFEndAngle, LFState
	FlipperTricks RightFlipper, RFPress, RFCount, RFEndAngle, RFState
	FlipperNudge RightFlipper, RFEndAngle, RFEOSNudge, LeftFlipper, LFEndAngle
	FlipperNudge LeftFlipper, LFEndAngle, LFEOSNudge,  RightFlipper, RFEndAngle
End Sub

Dim LFEOSNudge, RFEOSNudge

Sub FlipperNudge(Flipper1, Endangle1, EOSNudge1, Flipper2, EndAngle2)
	Dim b
	Dim BOT
	BOT = GetBalls
	
	If Flipper1.currentangle = Endangle1 And EOSNudge1 <> 1 Then
		EOSNudge1 = 1
		'   debug.print Flipper1.currentangle &" = "& Endangle1 &"--"& Flipper2.currentangle &" = "& EndAngle2
		If Flipper2.currentangle = EndAngle2 Then
			For b = 0 To UBound(BOT)
				If FlipperTrigger(BOT(b).x, BOT(b).y, Flipper1) Then
					'Debug.Print "ball in flip1. exit"
					Exit Sub
				End If
			Next
			For b = 0 To UBound(BOT)
				If FlipperTrigger(BOT(b).x, BOT(b).y, Flipper2) Then
					BOT(b).velx = BOT(b).velx / 1.3
					BOT(b).vely = BOT(b).vely - 0.5
				End If
			Next
		End If
	Else
		If Abs(Flipper1.currentangle) > Abs(EndAngle1) + 30 Then EOSNudge1 = 0
	End If
End Sub


Dim FCCDamping: FCCDamping = 0.4

Sub FlipperCradleCollision(ball1, ball2, velocity)
	if velocity < 0.7 then exit sub		'filter out gentle collisions
    Dim DoDamping, coef
    DoDamping = false
    'Check left flipper
    If LeftFlipper.currentangle = LFEndAngle Then
		If FlipperTrigger(ball1.x, ball1.y, LeftFlipper) OR FlipperTrigger(ball2.x, ball2.y, LeftFlipper) Then DoDamping = true
    End If
    'Check right flipper
    If RightFlipper.currentangle = RFEndAngle Then
		If FlipperTrigger(ball1.x, ball1.y, RightFlipper) OR FlipperTrigger(ball2.x, ball2.y, RightFlipper) Then DoDamping = true
    End If
    If DoDamping Then
		coef = FCCDamping
        ball1.velx = ball1.velx * coef: ball1.vely = ball1.vely * coef: ball1.velz = ball1.velz * coef
        ball2.velx = ball2.velx * coef: ball2.vely = ball2.vely * coef: ball2.velz = ball2.velz * coef
    End If
End Sub

'*************************************************
'  Check ball distance from Flipper for Rem
'*************************************************

Function Distance(ax,ay,bx,by)
	Distance = Sqr((ax - bx) ^ 2 + (ay - by) ^ 2)
End Function

Function DistancePL(px,py,ax,ay,bx,by) 'Distance between a point and a line where point Is px,py
	DistancePL = Abs((by - ay) * px - (bx - ax) * py + bx * ay - by * ax) / Distance(ax,ay,bx,by)
End Function

Function Radians(Degrees)
	Radians = Degrees * PI / 180
End Function

Function AnglePP(ax,ay,bx,by)
	AnglePP = Atn2((by - ay),(bx - ax)) * 180 / PI
End Function

Function DistanceFromFlipper(ballx, bally, Flipper)
	DistanceFromFlipper = DistancePL(ballx, bally, Flipper.x, Flipper.y, Cos(Radians(Flipper.currentangle + 90)) + Flipper.x, Sin(Radians(Flipper.currentangle + 90)) + Flipper.y)
End Function

Function DistanceFromFlipperAngle(ballx, bally, Flipper, Angle)
	DistanceFromFlipperAngle = DistancePL(ballx, bally, Flipper.x, Flipper.y, Cos(Radians(Angle + 90)) + Flipper.x, Sin(Radians(angle + 90)) + Flipper.y)
End Function

Function FlipperTrigger(ballx, bally, Flipper)
	Dim DiffAngle
	DiffAngle = Abs(Flipper.currentangle - AnglePP(Flipper.x, Flipper.y, ballx, bally) - 90)
	If DiffAngle > 180 Then DiffAngle = DiffAngle - 360
	
	If DistanceFromFlipper(ballx,bally,Flipper) < 48 And DiffAngle <= 90 And Distance(ballx,bally,Flipper.x,Flipper.y) < Flipper.Length Then
		FlipperTrigger = True
	Else
		FlipperTrigger = False
	End If
End Function

'*************************************************
'  End - Check ball distance from Flipper for Rem
'*************************************************

Dim LFPress, RFPress, LFCount, RFCount
Dim LFState, RFState
Dim EOST, EOSA,Frampup, FElasticity,FReturn
Dim RFEndAngle, LFEndAngle

Const FlipperCoilRampupMode = 0 '0 = fast, 1 = medium, 2 = slow (tap passes should work)

LFState = 1
RFState = 1
EOST = leftflipper.eostorque
EOSA = leftflipper.eostorqueangle
Frampup = LeftFlipper.rampup
FElasticity = LeftFlipper.elasticity
FReturn = LeftFlipper.return
'Const EOSTnew = 1.5 'EM's to late 80's - new recommendation by rothbauerw (previously 1)
Const EOSTnew = 1.2 '90's and later - new recommendation by rothbauerw (previously 0.8)
Const EOSAnew = 1
Const EOSRampup = 0
Dim SOSRampup
Select Case FlipperCoilRampupMode
	Case 0
		SOSRampup = 2.5
	Case 1
		SOSRampup = 6
	Case 2
		SOSRampup = 8.5
End Select

Const LiveCatch = 16
Const LiveElasticity = 0.45
Const SOSEM = 0.815
'   Const EOSReturn = 0.055  'EM's
'   Const EOSReturn = 0.045  'late 70's to mid 80's
Const EOSReturn = 0.035  'mid 80's to early 90's
'   Const EOSReturn = 0.025  'mid 90's and later

LFEndAngle = Leftflipper.endangle
RFEndAngle = RightFlipper.endangle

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
		Dim b, BOT
		BOT = GetBalls
		
		For b = 0 To UBound(BOT)
			If Distance(BOT(b).x, BOT(b).y, Flipper.x, Flipper.y) < 55 Then 'check for cradle
				If BOT(b).vely >= - 0.4 Then BOT(b).vely =  - 0.4
			End If
		Next
	End If
End Sub

Sub FlipperTricks (Flipper, FlipperPress, FCount, FEndAngle, FState)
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

Const LiveDistanceMin = 5  'minimum distance In vp units from flipper base live catch dampening will occur
Const LiveDistanceMax = 114 'maximum distance in vp units from flipper base live catch dampening will occur (tip protection)
Const BaseDampen = 0.55

Sub CheckLiveCatch(ball, Flipper, FCount, parm) 'Experimental new live catch
    Dim Dir, LiveDist
    Dir = Flipper.startangle / Abs(Flipper.startangle)    '-1 for Right Flipper
    Dim LiveCatchBounce   'If live catch is not perfect, it won't freeze ball totally
    Dim CatchTime
    CatchTime = GameTime - FCount
    LiveDist = Abs(Flipper.x - ball.x)

    If CatchTime <= LiveCatch And parm > 3 And LiveDist > LiveDistanceMin And LiveDist < LiveDistanceMax Then
        If CatchTime <= LiveCatch * 0.5 Then   'Perfect catch only when catch time happens in the beginning of the window
            LiveCatchBounce = 0
        Else
            LiveCatchBounce = Abs((LiveCatch / 2) - CatchTime)  'Partial catch when catch happens a bit late
        End If
        
        If LiveCatchBounce = 0 And ball.velx * Dir > 0 And LiveDist > 30 Then ball.velx = 0

        If ball.velx * Dir > 0 And LiveDist < 30 Then
            ball.velx = BaseDampen * ball.velx
            ball.vely = BaseDampen * ball.vely
            ball.angmomx = BaseDampen * ball.angmomx
            ball.angmomy = BaseDampen * ball.angmomy
            ball.angmomz = BaseDampen * ball.angmomz
        Elseif LiveDist > 30 Then
            ball.vely = LiveCatchBounce * (32 / LiveCatch) ' Multiplier for inaccuracy bounce
            ball.angmomx = 0
            ball.angmomy = 0
            ball.angmomz = 0
        End If
    Else
        If Abs(Flipper.currentangle) <= Abs(Flipper.endangle) + 1 Then FlippersD.Dampenf ActiveBall, parm
    End If
End Sub

'******************************************************
'****  END FLIPPER CORRECTIONS
'******************************************************
Sub leftInlaneSpeedLimit
	'Wylte's implementation
'    debug.print "Spin in: "& activeball.AngMomZ
'    debug.print "Speed in: "& activeball.vely
	if activeball.vely < 0 then exit sub 							'don't affect upwards movement
    activeball.AngMomZ = -abs(activeball.AngMomZ) * RndNum(3,6)
    If abs(activeball.AngMomZ) > 60 Then activeball.AngMomZ = 0.8 * activeball.AngMomZ
    If abs(activeball.AngMomZ) > 80 Then activeball.AngMomZ = 0.8 * activeball.AngMomZ
    If activeball.AngMomZ > 100 Then activeball.AngMomZ = RndNum(80,100)
    If activeball.AngMomZ < -100 Then activeball.AngMomZ = RndNum(-80,-100)

    if abs(activeball.vely) > 5 then activeball.vely = 0.8 * activeball.vely
    if abs(activeball.vely) > 10 then activeball.vely = 0.8 * activeball.vely
    if abs(activeball.vely) > 15 then activeball.vely = 0.8 * activeball.vely
    if activeball.vely > 16 then activeball.vely = RndNum(14,16)
    if activeball.vely < -16 then activeball.vely = RndNum(-14,-16)
'    debug.print "Spin out: "& activeball.AngMomZ
'    debug.print "Speed out: "& activeball.vely
End Sub


Sub rightInlaneSpeedLimit
	'Wylte's implementation
'    debug.print "Spin in: "& activeball.AngMomZ
'    debug.print "Speed in: "& activeball.vely
	if activeball.vely < 0 then exit sub 							'don't affect upwards movement
    activeball.AngMomZ = abs(activeball.AngMomZ) * RndNum(2,4)
    If abs(activeball.AngMomZ) > 60 Then activeball.AngMomZ = 0.8 * activeball.AngMomZ
    If abs(activeball.AngMomZ) > 80 Then activeball.AngMomZ = 0.8 * activeball.AngMomZ
    If activeball.AngMomZ > 100 Then activeball.AngMomZ = RndNum(80,100)
    If activeball.AngMomZ < -100 Then activeball.AngMomZ = RndNum(-80,-100)

	if abs(activeball.vely) > 5 then activeball.vely = 0.8 * activeball.vely
    if abs(activeball.vely) > 10 then activeball.vely = 0.8 * activeball.vely
    if abs(activeball.vely) > 15 then activeball.vely = 0.8 * activeball.vely
    if activeball.vely > 16 then activeball.vely = RndNum(14,16)
    if activeball.vely < -16 then activeball.vely = RndNum(-14,-16)
'    debug.print "Spin out: "& activeball.AngMomZ
'    debug.print "Speed out: "& activeball.vely
End Sub
'******************************************************
' 	ZDMP:  RUBBER  DAMPENERS
'******************************************************
' These are data mined bounce curves,
' dialed in with the in-game elasticity as much as possible to prevent angle / spin issues.
' Requires tracking ballspeed to calculate COR

Sub dPosts_Hit(idx)
	RubbersD.dampen ActiveBall
	TargetBouncer ActiveBall, 1
End Sub

Sub dSleeves_Hit(idx)
	SleevesD.Dampen ActiveBall
	TargetBouncer ActiveBall, 0.7
End Sub

Sub zCol_Rubber_leftsling
	RubbersD.dampen Activeball
End Sub

Sub zCol_Rubber_rightsling
	RubbersD.dampen Activeball
End Sub

Sub zCol_Rubber_Peg024
	RubbersD.dampen Activeball
End Sub

Dim RubbersD				'frubber
Set RubbersD = New Dampener
RubbersD.name = "Rubbers"
RubbersD.debugOn = False	'shows info in textbox "TBPout"
RubbersD.Print = False	  'debug, reports In debugger (In vel, out cor); cor bounce curve (linear)

'for best results, try to match in-game velocity as closely as possible to the desired curve
'   RubbersD.addpoint 0, 0, 0.935   'point# (keep sequential), ballspeed, CoR (elasticity)
RubbersD.addpoint 0, 0, 1.1		 'point# (keep sequential), ballspeed, CoR (elasticity)
RubbersD.addpoint 1, 3.77, 0.97
RubbersD.addpoint 2, 5.76, 0.967	'dont take this as gospel. if you can data mine rubber elasticitiy, please help!
RubbersD.addpoint 3, 15.84, 0.874
RubbersD.addpoint 4, 56, 0.64	   'there's clamping so interpolate up to 56 at least

Dim SleevesD	'this is just rubber but cut down to 85%...
Set SleevesD = New Dampener
SleevesD.name = "Sleeves"
SleevesD.debugOn = False	'shows info in textbox "TBPout"
SleevesD.Print = False	  'debug, reports In debugger (In vel, out cor)
SleevesD.CopyCoef RubbersD, 0.85

'######################### Add new FlippersD Profile
'######################### Adjust these values to increase or lessen the elasticity

Dim FlippersD
Set FlippersD = New Dampener
FlippersD.name = "Flippers"
FlippersD.debugOn = False
FlippersD.Print = False
FlippersD.addpoint 0, 0, 1.1
FlippersD.addpoint 1, 3.77, 0.99
FlippersD.addpoint 2, 6, 0.99

Class Dampener
	Public Print, debugOn   'tbpOut.text
	Public name, Threshold  'Minimum threshold. Useful for Flippers, which don't have a hit threshold.
	Public ModIn, ModOut
	Private Sub Class_Initialize
		ReDim ModIn(0)
		ReDim Modout(0)
	End Sub
	
	Public Sub AddPoint(aIdx, aX, aY)
		ShuffleArrays ModIn, ModOut, 1
		ModIn(aIDX) = aX
		ModOut(aIDX) = aY
		ShuffleArrays ModIn, ModOut, 0
		If GameTime > 100 Then Report
	End Sub
	
	Public Sub Dampen(aBall)
		If threshold Then
			If BallSpeed(aBall) < threshold Then Exit Sub
		End If
		Dim RealCOR, DesiredCOR, str, coef
		DesiredCor = LinearEnvelope(cor.ballvel(aBall.id), ModIn, ModOut )
		RealCOR = BallSpeed(aBall) / (cor.ballvel(aBall.id) + 0.0001)
		coef = desiredcor / realcor
		If debugOn Then str = name & " In vel:" & Round(cor.ballvel(aBall.id),2 ) & vbNewLine & "desired cor: " & Round(desiredcor,4) & vbNewLine & _
		"actual cor: " & Round(realCOR,4) & vbNewLine & "ballspeed coef: " & Round(coef, 3) & vbNewLine
		If Print Then Debug.print Round(cor.ballvel(aBall.id),2) & ", " & Round(desiredcor,3)
		
		aBall.velx = aBall.velx * coef
		aBall.vely = aBall.vely * coef
		aBall.velz = aBall.velz * coef
		If debugOn Then TBPout.text = str
	End Sub
	
	Public Sub Dampenf(aBall, parm) 'Rubberizer is handle here
		Dim RealCOR, DesiredCOR, str, coef
		DesiredCor = LinearEnvelope(cor.ballvel(aBall.id), ModIn, ModOut )
		RealCOR = BallSpeed(aBall) / (cor.ballvel(aBall.id) + 0.0001)
		coef = desiredcor / realcor
		If Abs(aball.velx) < 2 And aball.vely < 0 And aball.vely >  - 3.75 Then
			aBall.velx = aBall.velx * coef
			aBall.vely = aBall.vely * coef
			aBall.velz = aBall.velz * coef
		End If
	End Sub
	
	Public Sub CopyCoef(aObj, aCoef) 'alternative addpoints, copy with coef
		Dim x
		For x = 0 To UBound(aObj.ModIn)
			addpoint x, aObj.ModIn(x), aObj.ModOut(x) * aCoef
		Next
	End Sub
	
	Public Sub Report() 'debug, reports all coords in tbPL.text
		If Not debugOn Then Exit Sub
		Dim a1, a2
		a1 = ModIn
		a2 = ModOut
		Dim str, x
		For x = 0 To UBound(a1)
			str = str & x & ": " & Round(a1(x),4) & ", " & Round(a2(x),4) & vbNewLine
		Next
		TBPout.text = str
	End Sub
End Class

'******************************************************
'  TRACK ALL BALL VELOCITIES
'  FOR RUBBER DAMPENER AND DROP TARGETS
'******************************************************

'Dim cor
'Set cor = New CoRTracker

'Class CoRTracker
'	Public ballvel, ballvelx, ballvely
'	
'	Private Sub Class_Initialize
'		ReDim ballvel(0)
'		ReDim ballvelx(0)
'		ReDim ballvely(0)
'	End Sub
'	
'	Public Sub Update()	'tracks in-ball-velocity
'		Dim str, b, AllBalls, highestID
'		allBalls = GetBalls
'		
'		For Each b In allballs
'			If b.id >= HighestID Then highestID = b.id
'		Next
'		
'		If UBound(ballvel) < highestID Then ReDim ballvel(highestID)	'set bounds
'		If UBound(ballvelx) < highestID Then ReDim ballvelx(highestID)	'set bounds
'		If UBound(ballvely) < highestID Then ReDim ballvely(highestID)	'set bounds
'		
'		For Each b In allballs
'			ballvel(b.id) = BallSpeed(b)
'			ballvelx(b.id) = b.velx
'			ballvely(b.id) = b.vely
'		Next
'	End Sub
'End Class

dim cor : set cor = New CoRTracker

Class CoRTracker
        public ballvel, ballvelx, ballvely

        Private Sub Class_Initialize : redim ballvel(0) : redim ballvelx(0): redim ballvely(0) : End Sub 

        Public Sub Update()        'tracks in-ball-velocity
                dim str, b, AllBalls, highestID : allBalls = getballs

                for each b in allballs
                        if b.id >= HighestID then highestID = b.id
                Next

                if uBound(ballvel) < highestID then redim ballvel(highestID)        'set bounds
                if uBound(ballvelx) < highestID then redim ballvelx(highestID)        'set bounds
                if uBound(ballvely) < highestID then redim ballvely(highestID)        'set bounds

                for each b in allballs
                        ballvel(b.id) = BallSpeed(b)
                        ballvelx(b.id) = b.velx
                        ballvely(b.id) = b.vely
                Next
        End Sub
End Class
' Note, cor.update must be called in a 10 ms timer. The example table uses the GameTimer for this purpose, but sometimes a dedicated timer call RDampen is used.
'Sub RDampen_Timer
'	Cor.Update
'End Sub
'

'******************************************************
'****  END PHYSICS DAMPENERS
'******************************************************

'******************************************************
' 	ZBOU: VPW TargetBouncer for targets and posts by Iaakki, Wrd1972, Apophis
'******************************************************

Const TargetBouncerEnabled = 1	  '0 = normal standup targets, 1 = bouncy targets
Const TargetBouncerFactor = 0.9	 'Level of bounces. Recommmended value of 0.7-1

Sub TargetBouncer(aBall,defvalue)
	Dim zMultiplier, vel, vratio
	If TargetBouncerEnabled = 1 And aball.z < 30 Then
		'   debug.print "velx: " & aball.velx & " vely: " & aball.vely & " velz: " & aball.velz
		vel = BallSpeed(aBall)
		If aBall.velx = 0 Then vratio = 1 Else vratio = aBall.vely / aBall.velx
		Select Case Int(Rnd * 6) + 1
			Case 1
				zMultiplier = 0.2 * defvalue
			Case 2
				zMultiplier = 0.25 * defvalue
			Case 3
				zMultiplier = 0.3 * defvalue
			Case 4
				zMultiplier = 0.4 * defvalue
			Case 5
				zMultiplier = 0.45 * defvalue
			Case 6
				zMultiplier = 0.5 * defvalue
		End Select
		aBall.velz = Abs(vel * zMultiplier * TargetBouncerFactor)
		aBall.velx = Sgn(aBall.velx) * Sqr(Abs((vel ^ 2 - aBall.velz ^ 2) / (1 + vratio ^ 2)))
		aBall.vely = aBall.velx * vratio
		'   debug.print "---> velx: " & aball.velx & " vely: " & aball.vely & " velz: " & aball.velz
		'   debug.print "conservation check: " & BallSpeed(aBall)/vel
	End If
End Sub

'Add targets or posts to the TargetBounce collection if you want to activate the targetbouncer code from them
Sub TargetBounce_Hit(idx)
	TargetBouncer ActiveBall, 1
End Sub

'******************************************************
'	ZSSC: SLINGSHOT CORRECTION FUNCTIONS by apophis
'******************************************************
' To add these slingshot corrections:
'	 - On the table, add the endpoint primitives that define the two ends of the Slingshot
'	 - Initialize the SlingshotCorrection objects in InitSlingCorrection
'	 - Call the .VelocityCorrect methods from the respective _Slingshot event sub

Dim LS
Set LS = New SlingshotCorrection
Dim RS
Set RS = New SlingshotCorrection

InitSlingCorrection

Sub InitSlingCorrection
	LS.Object = LeftSlingshot
	LS.EndPoint1 = EndPoint1LS
	LS.EndPoint2 = EndPoint2LS
	
	RS.Object = RightSlingshot
	RS.EndPoint1 = EndPoint1RS
	RS.EndPoint2 = EndPoint2RS
	
	'Slingshot angle corrections (pt, BallPos in %, Angle in deg)
	' These values are best guesses. Retune them if needed based on specific table research.
	AddSlingsPt 0, 0.00, - 4
	AddSlingsPt 1, 0.45, - 7
	AddSlingsPt 2, 0.48,	0
	AddSlingsPt 3, 0.52,	0
	AddSlingsPt 4, 0.55,	7
	AddSlingsPt 5, 1.00,	4
End Sub

Sub AddSlingsPt(idx, aX, aY)		'debugger wrapper for adjusting flipper script In-game
	Dim a
	a = Array(LS, RS)
	Dim x
	For Each x In a
		x.addpoint idx, aX, aY
	Next
End Sub

Class SlingshotCorrection
	Public DebugOn, Enabled
	Private Slingshot, SlingX1, SlingX2, SlingY1, SlingY2
	
	Public ModIn, ModOut
	
	Private Sub Class_Initialize
		ReDim ModIn(0)
		ReDim Modout(0)
		Enabled = True
	End Sub
	
	Public Property Let Object(aInput)
		Set Slingshot = aInput
	End Property
	
	Public Property Let EndPoint1(aInput)
		SlingX1 = aInput.x
		SlingY1 = aInput.y
	End Property
	
	Public Property Let EndPoint2(aInput)
		SlingX2 = aInput.x
		SlingY2 = aInput.y
	End Property
	
	Public Sub AddPoint(aIdx, aX, aY)
		ShuffleArrays ModIn, ModOut, 1
		ModIn(aIDX) = aX
		ModOut(aIDX) = aY
		ShuffleArrays ModIn, ModOut, 0
		If GameTime > 100 Then Report
	End Sub
	
	Public Sub Report() 'debug, reports all coords in tbPL.text
		If Not debugOn Then Exit Sub
		Dim a1, a2
		a1 = ModIn
		a2 = ModOut
		Dim str, x
		For x = 0 To UBound(a1)
			str = str & x & ": " & Round(a1(x),4) & ", " & Round(a2(x),4) & vbNewLine
		Next
		TBPout.text = str
	End Sub
	
	
	Public Sub VelocityCorrect(aBall)
		Dim BallPos, XL, XR, YL, YR
		
		'Assign right and left end points
		If SlingX1 < SlingX2 Then
			XL = SlingX1
			YL = SlingY1
			XR = SlingX2
			YR = SlingY2
		Else
			XL = SlingX2
			YL = SlingY2
			XR = SlingX1
			YR = SlingY1
		End If
		
		'Find BallPos = % on Slingshot
		If Not IsEmpty(aBall.id) Then
			If Abs(XR - XL) > Abs(YR - YL) Then
				BallPos = PSlope(aBall.x, XL, 0, XR, 1)
			Else
				BallPos = PSlope(aBall.y, YL, 0, YR, 1)
			End If
			If BallPos < 0 Then BallPos = 0
			If BallPos > 1 Then BallPos = 1
		End If
		
		'Velocity angle correction
		If Not IsEmpty(ModIn(0) ) Then
			Dim Angle, RotVxVy
			Angle = LinearEnvelope(BallPos, ModIn, ModOut)
			'   debug.print " BallPos=" & BallPos &" Angle=" & Angle
			'   debug.print " BEFORE: aBall.Velx=" & aBall.Velx &" aBall.Vely" & aBall.Vely
			RotVxVy = RotPoint(aBall.Velx,aBall.Vely,Angle)
			If Enabled Then aBall.Velx = RotVxVy(0)
			If Enabled Then aBall.Vely = RotVxVy(1)
			'   debug.print " AFTER: aBall.Velx=" & aBall.Velx &" aBall.Vely" & aBall.Vely
			'   debug.print " "
		End If
	End Sub
End Class


'******************************************************
' 	ZFLE:  FLEEP MECHANICAL SOUNDS
'******************************************************

' This part in the script is an entire block that is dedicated to the physics sound system.
' Various scripts and sounds that may be pretty generic and could suit other WPC systems, but the most are tailored specifically for the TOM table

' Many of the sounds in this package can be added by creating collections and adding the appropriate objects to those collections.
' Create the following new collections:
'	 Metals (all metal objects, metal walls, metal posts, metal wire guides)
'	 Apron (the apron walls and plunger wall)
'	 Walls (all wood or plastic walls)
'	 Rollovers (wire rollover triggers, star triggers, or button triggers)
'	 Targets (standup or drop targets, these are hit sounds only ... you will want to add separate dropping sounds for drop targets)
'	 Gates (plate gates)
'	 GatesWire (wire gates)
'	 Rubbers (all rubbers including posts, sleeves, pegs, and bands)
' When creating the collections, make sure "Fire events for this collection" is checked.
' You'll also need to make sure "Has Hit Event" is checked for each object placed in these collections (not necessary for gates and triggers).
' Once the collections and objects are added, the save, close, and restart VPX.
'
' Many places in the script need to be modified to include the correct sound effect subroutine calls. The tutorial videos linked below demonstrate
' how to make these updates. But in summary the following needs to be updated:
'	- Nudging, plunger, coin-in, start button sounds will be added to the keydown and keyup subs.
'	- Flipper sounds in the flipper solenoid subs. Flipper collision sounds in the flipper collide subs.
'	- Bumpers, slingshots, drain, ball release, knocker, spinner, and saucers in their respective subs
'	- Ball rolling sounds sub
'
' Tutorial videos by Apophis
' Audio : Adding Fleep Part 1					https://youtu.be/rG35JVHxtx4?si=zdN9W4cZWEyXbOz_
' Audio : Adding Fleep Part 2					https://youtu.be/dk110pWMxGo?si=2iGMImXXZ0SFKVCh
' Audio : Adding Fleep Part 3					https://youtu.be/ESXWGJZY_EI?si=6D20E2nUM-xAw7xy


'///////////////////////////////  SOUNDS PARAMETERS  //////////////////////////////
Dim GlobalSoundLevel, CoinSoundLevel, PlungerReleaseSoundLevel, PlungerPullSoundLevel, NudgeLeftSoundLevel
Dim NudgeRightSoundLevel, NudgeCenterSoundLevel, StartButtonSoundLevel, RollingSoundFactor

CoinSoundLevel = 1					  'volume level; range [0, 1]
NudgeLeftSoundLevel = 1				 'volume level; range [0, 1]
NudgeRightSoundLevel = 1				'volume level; range [0, 1]
NudgeCenterSoundLevel = 1			   'volume level; range [0, 1]
StartButtonSoundLevel = 0.1			 'volume level; range [0, 1]
PlungerReleaseSoundLevel = 0.8 '1 wjr   'volume level; range [0, 1]
PlungerPullSoundLevel = 1			   'volume level; range [0, 1]
RollingSoundFactor = 1.1 / 5

'///////////////////////-----Solenoids, Kickers and Flash Relays-----///////////////////////
Dim FlipperUpAttackMinimumSoundLevel, FlipperUpAttackMaximumSoundLevel, FlipperUpAttackLeftSoundLevel, FlipperUpAttackRightSoundLevel
Dim FlipperUpSoundLevel, FlipperDownSoundLevel, FlipperLeftHitParm, FlipperRightHitParm
Dim SlingshotSoundLevel, BumperSoundFactor, KnockerSoundLevel

FlipperUpAttackMinimumSoundLevel = 0.010		'volume level; range [0, 1]
FlipperUpAttackMaximumSoundLevel = 0.635		'volume level; range [0, 1]
FlipperUpSoundLevel = 1.0					   'volume level; range [0, 1]
FlipperDownSoundLevel = 0.45					'volume level; range [0, 1]
FlipperLeftHitParm = FlipperUpSoundLevel		'sound helper; not configurable
FlipperRightHitParm = FlipperUpSoundLevel	   'sound helper; not configurable
SlingshotSoundLevel = 0.95					  'volume level; range [0, 1]
BumperSoundFactor = 4.25						'volume multiplier; must not be zero
KnockerSoundLevel = 1						   'volume level; range [0, 1]

'///////////////////////-----Ball Drops, Bumps and Collisions-----///////////////////////
Dim RubberStrongSoundFactor, RubberWeakSoundFactor, RubberFlipperSoundFactor,BallWithBallCollisionSoundFactor
Dim BallBouncePlayfieldSoftFactor, BallBouncePlayfieldHardFactor, PlasticRampDropToPlayfieldSoundLevel, WireRampDropToPlayfieldSoundLevel, DelayedBallDropOnPlayfieldSoundLevel
Dim WallImpactSoundFactor, MetalImpactSoundFactor, SubwaySoundLevel, SubwayEntrySoundLevel, ScoopEntrySoundLevel
Dim SaucerLockSoundLevel, SaucerKickSoundLevel

BallWithBallCollisionSoundFactor = 3.2		  'volume multiplier; must not be zero
RubberStrongSoundFactor = 0.055 / 5			 'volume multiplier; must not be zero
RubberWeakSoundFactor = 0.075 / 5			   'volume multiplier; must not be zero
RubberFlipperSoundFactor = 0.075 / 5			'volume multiplier; must not be zero
BallBouncePlayfieldSoftFactor = 0.025		   'volume multiplier; must not be zero
BallBouncePlayfieldHardFactor = 0.025		   'volume multiplier; must not be zero
DelayedBallDropOnPlayfieldSoundLevel = 0.8	  'volume level; range [0, 1]
WallImpactSoundFactor = 0.075				   'volume multiplier; must not be zero
MetalImpactSoundFactor = 0.075 / 3
SaucerLockSoundLevel = 0.8
SaucerKickSoundLevel = 0.8

'///////////////////////-----Gates, Spinners, Rollovers and Targets-----///////////////////////

Dim GateSoundLevel, TargetSoundFactor, SpinnerSoundLevel, RolloverSoundLevel, DTSoundLevel

GateSoundLevel = 0.5 / 5			'volume level; range [0, 1]
TargetSoundFactor = 0.0025 * 10	 'volume multiplier; must not be zero
DTSoundLevel = 0.25				 'volume multiplier; must not be zero
RolloverSoundLevel = 0.25		   'volume level; range [0, 1]
SpinnerSoundLevel = 0.5			 'volume level; range [0, 1]

'///////////////////////-----Ball Release, Guides and Drain-----///////////////////////
Dim DrainSoundLevel, BallReleaseSoundLevel, BottomArchBallGuideSoundFactor, FlipperBallGuideSoundFactor

DrainSoundLevel = 0.8				   'volume level; range [0, 1]
BallReleaseSoundLevel = 1			   'volume level; range [0, 1]
BottomArchBallGuideSoundFactor = 0.2	'volume multiplier; must not be zero
FlipperBallGuideSoundFactor = 0.015	 'volume multiplier; must not be zero

'///////////////////////-----Loops and Lanes-----///////////////////////
Dim ArchSoundFactor
ArchSoundFactor = 0.025 / 5			 'volume multiplier; must not be zero

'/////////////////////////////  SOUND PLAYBACK FUNCTIONS  ////////////////////////////
'/////////////////////////////  POSITIONAL SOUND PLAYBACK METHODS  ////////////////////////////
' Positional sound playback methods will play a sound, depending on the X,Y position of the table element or depending on ActiveBall object position
' These are similar subroutines that are less complicated to use (e.g. simply use standard parameters for the PlaySound call)
' For surround setup - positional sound playback functions will fade between front and rear surround channels and pan between left and right channels
' For stereo setup - positional sound playback functions will only pan between left and right channels
' For mono setup - positional sound playback functions will not pan between left and right channels and will not fade between front and rear channels

' PlaySound full syntax - PlaySound(string, int loopcount, float volume, float pan, float randompitch, int pitch, bool useexisting, bool restart, float front_rear_fade)
' Note - These functions will not work (currently) for walls/slingshots as these do not feature a simple, single X,Y position
Sub PlaySoundAtLevelStatic(playsoundparams, aVol, tableobj)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(tableobj), 0, 0, 0, 0, AudioFade(tableobj)
End Sub

Sub PlaySoundAtLevelExistingStatic(playsoundparams, aVol, tableobj)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(tableobj), 0, 0, 1, 0, AudioFade(tableobj)
End Sub

Sub PlaySoundAtLevelStaticLoop(playsoundparams, aVol, tableobj)
	PlaySound playsoundparams, - 1, min(aVol,1) * VolumeDial, AudioPan(tableobj), 0, 0, 0, 0, AudioFade(tableobj)
End Sub

Sub PlaySoundAtLevelStaticRandomPitch(playsoundparams, aVol, randomPitch, tableobj)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(tableobj), randomPitch, 0, 0, 0, AudioFade(tableobj)
End Sub

Sub PlaySoundAtLevelActiveBall(playsoundparams, aVol)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(ActiveBall), 0, 0, 0, 0, AudioFade(ActiveBall)
End Sub

Sub PlaySoundAtLevelExistingActiveBall(playsoundparams, aVol)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(ActiveBall), 0, 0, 1, 0, AudioFade(ActiveBall)
End Sub

Sub PlaySoundAtLeveTimerActiveBall(playsoundparams, aVol, ballvariable)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(ballvariable), 0, 0, 0, 0, AudioFade(ballvariable)
End Sub

Sub PlaySoundAtLevelTimerExistingActiveBall(playsoundparams, aVol, ballvariable)
	PlaySound playsoundparams, 0, min(aVol,1) * VolumeDial, AudioPan(ballvariable), 0, 0, 1, 0, AudioFade(ballvariable)
End Sub

Sub PlaySoundAtLevelRoll(playsoundparams, aVol, pitch)
	PlaySound playsoundparams, - 1, min(aVol,1) * VolumeDial, AudioPan(tableobj), randomPitch, 0, 0, 0, AudioFade(tableobj)
End Sub

' Previous Positional Sound Subs

Sub PlaySoundAt(soundname, tableobj)
	PlaySound soundname, 1, 1 * VolumeDial, AudioPan(tableobj), 0,0,0, 1, AudioFade(tableobj)
End Sub

Sub PlaySoundAtVol(soundname, tableobj, aVol)
	PlaySound soundname, 1, min(aVol,1) * VolumeDial, AudioPan(tableobj), 0,0,0, 1, AudioFade(tableobj)
End Sub

Sub PlaySoundAtBall(soundname)
	PlaySoundAt soundname, ActiveBall
End Sub

Sub PlaySoundAtBallVol (Soundname, aVol)
	PlaySound soundname, 1,min(aVol,1) * VolumeDial, AudioPan(ActiveBall), 0,0,0, 1, AudioFade(ActiveBall)
End Sub

Sub PlaySoundAtBallVolM (Soundname, aVol)
	PlaySound soundname, 1,min(aVol,1) * VolumeDial, AudioPan(ActiveBall), 0,0,0, 0, AudioFade(ActiveBall)
End Sub

Sub PlaySoundAtVolLoops(sound, tableobj, Vol, Loops)
	PlaySound sound, Loops, Vol * VolumeDial, AudioPan(tableobj), 0,0,0, 1, AudioFade(tableobj)
End Sub

'******************************************************
'  Fleep  Supporting Ball & Sound Functions
'******************************************************

Function AudioFade(tableobj) ' Fades between front and back of the table (for surround systems or 2x2 speakers, etc), depending on the Y position on the table. "table1" is the name of the table
	Dim tmp
	tmp = tableobj.y * 2 / tableheight - 1
	
	If tmp > 7000 Then
		tmp = 7000
	ElseIf tmp <  - 7000 Then
		tmp =  - 7000
	End If
	
	If tmp > 0 Then
		AudioFade = CSng(tmp ^ 10)
	Else
		AudioFade = CSng( - (( - tmp) ^ 10) )
	End If
End Function

Function AudioPan(tableobj) ' Calculates the pan for a tableobj based on the X position on the table. "table1" is the name of the table
	Dim tmp
	tmp = tableobj.x * 2 / tablewidth - 1
	
	If tmp > 7000 Then
		tmp = 7000
	ElseIf tmp <  - 7000 Then
		tmp =  - 7000
	End If
	
	If tmp > 0 Then
		AudioPan = CSng(tmp ^ 10)
	Else
		AudioPan = CSng( - (( - tmp) ^ 10) )
	End If
End Function

Function Vol(ball) ' Calculates the volume of the sound based on the ball speed
	Vol = CSng(BallVel(ball) ^ 2)
End Function

Function Volz(ball) ' Calculates the volume of the sound based on the ball speed
	Volz = CSng((ball.velz) ^ 2)
End Function

Function Pitch(ball) ' Calculates the pitch of the sound based on the ball speed
	Pitch = BallVel(ball) * 20
End Function

Function BallVel(ball) 'Calculates the ball speed
	BallVel = Int(Sqr((ball.VelX ^ 2) + (ball.VelY ^ 2) ) )

End Function

Function VolPlayfieldRoll(ball) ' Calculates the roll volume of the sound based on the ball speed
	VolPlayfieldRoll = RollingSoundFactor * 0.0005 * CSng(BallVel(ball) ^ 3)
End Function

Function PitchPlayfieldRoll(ball) ' Calculates the roll pitch of the sound based on the ball speed
	PitchPlayfieldRoll = BallVel(ball) ^ 2 * 15
End Function

Function RndInt(min, max) ' Sets a random number integer between min and max
	RndInt = Int(Rnd() * (max - min + 1) + min)
End Function

Function RndNum(min, max) ' Sets a random number between min and max
	RndNum = Rnd() * (max - min) + min
End Function

'/////////////////////////////  GENERAL SOUND SUBROUTINES  ////////////////////////////

Sub SoundStartButton()
	PlaySound ("Start_Button"), 0, StartButtonSoundLevel, 0, 0.25
End Sub

Sub SoundNudgeLeft()
	PlaySound ("Nudge_" & Int(Rnd * 2) + 1), 0, NudgeLeftSoundLevel * VolumeDial, - 0.1, 0.25
End Sub

Sub SoundNudgeRight()
	PlaySound ("Nudge_" & Int(Rnd * 2) + 1), 0, NudgeRightSoundLevel * VolumeDial, 0.1, 0.25
End Sub

Sub SoundNudgeCenter()
	PlaySound ("Nudge_" & Int(Rnd * 2) + 1), 0, NudgeCenterSoundLevel * VolumeDial, 0, 0.25
End Sub

Sub SoundPlungerPull()
	PlaySoundAtLevelStatic ("Plunger_Pull_1"), PlungerPullSoundLevel, Plunger
End Sub

Sub SoundPlungerReleaseBall()
	PlaySoundAtLevelStatic ("Plunger_Release_Ball"), PlungerReleaseSoundLevel, Plunger
End Sub

Sub SoundPlungerReleaseBall2()
	PlaySoundAtLevelStatic ("Plunger_Release_Ball"), PlungerReleaseSoundLevel, kickback
End Sub

Sub SoundPlungerReleaseNoBall()
	PlaySoundAtLevelStatic ("Plunger_Release_No_Ball"), PlungerReleaseSoundLevel, Plunger
End Sub

'/////////////////////////////  KNOCKER SOLENOID  ////////////////////////////

Sub KnockerSolenoid()
	PlaySoundAtLevelStatic SoundFX("Knocker_1",DOFKnocker), KnockerSoundLevel, KnockerPosition
End Sub

'/////////////////////////////  DRAIN SOUNDS  ////////////////////////////

Sub RandomSoundDrain(drainswitch)
	PlaySoundAtLevelStatic ("Drain_" & Int(Rnd * 11) + 1), DrainSoundLevel, drainswitch
End Sub

'/////////////////////////////  TROUGH BALL RELEASE SOLENOID SOUNDS  ////////////////////////////

Sub RandomSoundBallRelease(drainswitch)
	PlaySoundAtLevelStatic SoundFX("BallRelease" & Int(Rnd * 7) + 1,DOFContactors), BallReleaseSoundLevel, drainswitch
End Sub

'/////////////////////////////  SLINGSHOT SOLENOID SOUNDS  ////////////////////////////

Sub RandomSoundSlingshotLeft(sling)
	PlaySoundAtLevelStatic SoundFX("Sling_L" & Int(Rnd * 10) + 1,DOFContactors), SlingshotSoundLevel, Sling
End Sub

Sub RandomSoundSlingshotRight(sling)
	PlaySoundAtLevelStatic SoundFX("Sling_R" & Int(Rnd * 8) + 1,DOFContactors), SlingshotSoundLevel, Sling
End Sub

'/////////////////////////////  BUMPER SOLENOID SOUNDS  ////////////////////////////

Sub RandomSoundBumperTop(Bump)
	PlaySoundAtLevelStatic SoundFX("Bumpers_Top_" & Int(Rnd * 5) + 1,DOFContactors), Vol(ActiveBall) * BumperSoundFactor, Bump
End Sub

Sub RandomSoundBumperMiddle(Bump)
	PlaySoundAtLevelStatic SoundFX("Bumpers_Middle_" & Int(Rnd * 5) + 1,DOFContactors), Vol(ActiveBall) * BumperSoundFactor, Bump
End Sub

Sub RandomSoundBumperBottom(Bump)
	PlaySoundAtLevelStatic SoundFX("Bumpers_Bottom_" & Int(Rnd * 5) + 1,DOFContactors), Vol(ActiveBall) * BumperSoundFactor, Bump
End Sub

Sub RandomSoundBumperLeft(Bump)
	PlaySoundAtLevelStatic SoundFX("Bumpers_Left_" & Int(Rnd * 5) + 1,DOFContactors), Vol(ActiveBall) * BumperSoundFactor, Bump
End Sub

'/////////////////////////////  SPINNER SOUNDS  ////////////////////////////

Sub SoundSpinner(spinnerswitch)
	PlaySoundAtLevelStatic ("Spinner"), SpinnerSoundLevel, spinnerswitch
End Sub

'/////////////////////////////  FLIPPER BATS SOUND SUBROUTINES  ////////////////////////////
'/////////////////////////////  FLIPPER BATS SOLENOID ATTACK SOUND  ////////////////////////////

Sub SoundFlipperUpAttackLeft(flipper)
	FlipperUpAttackLeftSoundLevel = RndNum(FlipperUpAttackMinimumSoundLevel, FlipperUpAttackMaximumSoundLevel)
	PlaySoundAtLevelStatic SoundFX("Flipper_Attack-L01",DOFFlippers), FlipperUpAttackLeftSoundLevel, flipper
End Sub

Sub SoundFlipperUpAttackRight(flipper)
	FlipperUpAttackRightSoundLevel = RndNum(FlipperUpAttackMinimumSoundLevel, FlipperUpAttackMaximumSoundLevel)
	PlaySoundAtLevelStatic SoundFX("Flipper_Attack-R01",DOFFlippers), FlipperUpAttackLeftSoundLevel, flipper
End Sub

'/////////////////////////////  FLIPPER BATS SOLENOID CORE SOUND  ////////////////////////////

Sub RandomSoundFlipperUpLeft(flipper)
	PlaySoundAtLevelStatic SoundFX("Flipper_L0" & Int(Rnd * 9) + 1,DOFFlippers), FlipperLeftHitParm, Flipper
End Sub

Sub RandomSoundFlipperUpRight(flipper)
	PlaySoundAtLevelStatic SoundFX("Flipper_R0" & Int(Rnd * 9) + 1,DOFFlippers), FlipperRightHitParm, Flipper
End Sub

Sub RandomSoundReflipUpLeft(flipper)
	PlaySoundAtLevelStatic SoundFX("Flipper_ReFlip_L0" & Int(Rnd * 3) + 1,DOFFlippers), (RndNum(0.8, 1)) * FlipperUpSoundLevel, Flipper
End Sub

Sub RandomSoundReflipUpRight(flipper)
	PlaySoundAtLevelStatic SoundFX("Flipper_ReFlip_R0" & Int(Rnd * 3) + 1,DOFFlippers), (RndNum(0.8, 1)) * FlipperUpSoundLevel, Flipper
End Sub

Sub RandomSoundFlipperDownLeft(flipper)
	PlaySoundAtLevelStatic SoundFX("Flipper_Left_Down_" & Int(Rnd * 7) + 1,DOFFlippers), FlipperDownSoundLevel, Flipper
End Sub

Sub RandomSoundFlipperDownRight(flipper)
	PlaySoundAtLevelStatic SoundFX("Flipper_Right_Down_" & Int(Rnd * 8) + 1,DOFFlippers), FlipperDownSoundLevel, Flipper
End Sub

'/////////////////////////////  FLIPPER BATS BALL COLLIDE SOUND  ////////////////////////////

Sub LeftFlipperCollide(parm)
	FlipperLeftHitParm = parm / 10
	If FlipperLeftHitParm > 1 Then
		FlipperLeftHitParm = 1
	End If
	FlipperLeftHitParm = FlipperUpSoundLevel * FlipperLeftHitParm
	RandomSoundRubberFlipper(parm)
End Sub

Sub RightFlipperCollide(parm)
	FlipperRightHitParm = parm / 10
	If FlipperRightHitParm > 1 Then
		FlipperRightHitParm = 1
	End If
	FlipperRightHitParm = FlipperUpSoundLevel * FlipperRightHitParm
	RandomSoundRubberFlipper(parm)
End Sub

Sub RandomSoundRubberFlipper(parm)
	PlaySoundAtLevelActiveBall ("Flipper_Rubber_" & Int(Rnd * 7) + 1), parm * RubberFlipperSoundFactor
End Sub

'/////////////////////////////  ROLLOVER SOUNDS  ////////////////////////////

Sub RandomSoundRollover()
	PlaySoundAtLevelActiveBall ("Rollover_" & Int(Rnd * 4) + 1), RolloverSoundLevel
End Sub

Sub Rollovers_Hit(idx)
	RandomSoundRollover
End Sub

'/////////////////////////////  VARIOUS PLAYFIELD SOUND SUBROUTINES  ////////////////////////////
'/////////////////////////////  RUBBERS AND POSTS  ////////////////////////////
'/////////////////////////////  RUBBERS - EVENTS  ////////////////////////////

Sub Rubbers_Hit(idx)
	Dim finalspeed
	finalspeed = Sqr(ActiveBall.velx * ActiveBall.velx + ActiveBall.vely * ActiveBall.vely)
	If finalspeed > 5 Then
		RandomSoundRubberStrong 1
	End If
	If finalspeed <= 5 Then
		RandomSoundRubberWeak()
	End If
End Sub

Sub Posts_Hit(idx)
	Dim finalspeed
	finalspeed = Sqr(ActiveBall.velx * ActiveBall.velx + ActiveBall.vely * ActiveBall.vely)
	If finalspeed > 5 Then
		RandomSoundRubberStrong 1
	End If
	If finalspeed <= 5 Then
		RandomSoundRubberWeak()
	End If
End Sub

'/////////////////////////////  RUBBERS AND POSTS - STRONG IMPACTS  ////////////////////////////

Sub RandomSoundRubberStrong(voladj)
	Select Case Int(Rnd * 10) + 1
		Case 1
			PlaySoundAtLevelActiveBall ("Rubber_Strong_1"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 2
			PlaySoundAtLevelActiveBall ("Rubber_Strong_2"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 3
			PlaySoundAtLevelActiveBall ("Rubber_Strong_3"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 4
			PlaySoundAtLevelActiveBall ("Rubber_Strong_4"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 5
			PlaySoundAtLevelActiveBall ("Rubber_Strong_5"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 6
			PlaySoundAtLevelActiveBall ("Rubber_Strong_6"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 7
			PlaySoundAtLevelActiveBall ("Rubber_Strong_7"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 8
			PlaySoundAtLevelActiveBall ("Rubber_Strong_8"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 9
			PlaySoundAtLevelActiveBall ("Rubber_Strong_9"), Vol(ActiveBall) * RubberStrongSoundFactor * voladj
		Case 10
			PlaySoundAtLevelActiveBall ("Rubber_1_Hard"), Vol(ActiveBall) * RubberStrongSoundFactor * 0.6 * voladj
	End Select
End Sub

'/////////////////////////////  RUBBERS AND POSTS - WEAK IMPACTS  ////////////////////////////

Sub RandomSoundRubberWeak()
	PlaySoundAtLevelActiveBall ("Rubber_" & Int(Rnd * 9) + 1), Vol(ActiveBall) * RubberWeakSoundFactor
End Sub

'/////////////////////////////  WALL IMPACTS  ////////////////////////////

Sub Walls_Hit(idx)
	RandomSoundWall()
End Sub

Sub RandomSoundWall()
	Dim finalspeed
	finalspeed = Sqr(ActiveBall.velx * ActiveBall.velx + ActiveBall.vely * ActiveBall.vely)
	If finalspeed > 16 Then
		Select Case Int(Rnd * 5) + 1
			Case 1
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_1"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 2
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_2"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 3
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_5"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 4
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_7"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 5
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_9"), Vol(ActiveBall) * WallImpactSoundFactor
		End Select
	End If
	If finalspeed >= 6 And finalspeed <= 16 Then
		Select Case Int(Rnd * 4) + 1
			Case 1
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_3"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 2
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_4"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 3
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_6"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 4
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_8"), Vol(ActiveBall) * WallImpactSoundFactor
		End Select
	End If
	If finalspeed < 6 Then
		Select Case Int(Rnd * 3) + 1
			Case 1
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_4"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 2
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_6"), Vol(ActiveBall) * WallImpactSoundFactor
			Case 3
				PlaySoundAtLevelExistingActiveBall ("Wall_Hit_8"), Vol(ActiveBall) * WallImpactSoundFactor
		End Select
	End If
End Sub

'/////////////////////////////  METAL TOUCH SOUNDS  ////////////////////////////

Sub RandomSoundMetal()
	PlaySoundAtLevelActiveBall ("Metal_Touch_" & Int(Rnd * 13) + 1), Vol(ActiveBall) * MetalImpactSoundFactor
End Sub

'/////////////////////////////  METAL - EVENTS  ////////////////////////////

Sub Metals_Hit (idx)
	RandomSoundMetal
End Sub

Sub ShooterDiverter_collide(idx)
	RandomSoundMetal
End Sub

'/////////////////////////////  BOTTOM ARCH BALL GUIDE  ////////////////////////////
'/////////////////////////////  BOTTOM ARCH BALL GUIDE - SOFT BOUNCES  ////////////////////////////

Sub RandomSoundBottomArchBallGuide()
	Dim finalspeed
	finalspeed = Sqr(ActiveBall.velx * ActiveBall.velx + ActiveBall.vely * ActiveBall.vely)
	If finalspeed > 16 Then
		PlaySoundAtLevelActiveBall ("Apron_Bounce_" & Int(Rnd * 2) + 1), Vol(ActiveBall) * BottomArchBallGuideSoundFactor
	End If
	If finalspeed >= 6 And finalspeed <= 16 Then
		Select Case Int(Rnd * 2) + 1
			Case 1
				PlaySoundAtLevelActiveBall ("Apron_Bounce_1"), Vol(ActiveBall) * BottomArchBallGuideSoundFactor
			Case 2
				PlaySoundAtLevelActiveBall ("Apron_Bounce_Soft_1"), Vol(ActiveBall) * BottomArchBallGuideSoundFactor
		End Select
	End If
	If finalspeed < 6 Then
		Select Case Int(Rnd * 2) + 1
			Case 1
				PlaySoundAtLevelActiveBall ("Apron_Bounce_Soft_1"), Vol(ActiveBall) * BottomArchBallGuideSoundFactor
			Case 2
				PlaySoundAtLevelActiveBall ("Apron_Medium_3"), Vol(ActiveBall) * BottomArchBallGuideSoundFactor
		End Select
	End If
End Sub

'/////////////////////////////  BOTTOM ARCH BALL GUIDE - HARD HITS  ////////////////////////////

Sub RandomSoundBottomArchBallGuideHardHit()
	PlaySoundAtLevelActiveBall ("Apron_Hard_Hit_" & Int(Rnd * 3) + 1), BottomArchBallGuideSoundFactor * 0.25
End Sub

Sub Apron_Hit (idx)
	If Abs(cor.ballvelx(ActiveBall.id) < 4) And cor.ballvely(ActiveBall.id) > 7 Then
		RandomSoundBottomArchBallGuideHardHit()
	Else
		RandomSoundBottomArchBallGuide
	End If
End Sub

'/////////////////////////////  FLIPPER BALL GUIDE  ////////////////////////////

Sub RandomSoundFlipperBallGuide()
	Dim finalspeed
	finalspeed = Sqr(ActiveBall.velx * ActiveBall.velx + ActiveBall.vely * ActiveBall.vely)
	If finalspeed > 16 Then
		Select Case Int(Rnd * 2) + 1
			Case 1
				PlaySoundAtLevelActiveBall ("Apron_Hard_1"),  Vol(ActiveBall) * FlipperBallGuideSoundFactor
			Case 2
				PlaySoundAtLevelActiveBall ("Apron_Hard_2"),  Vol(ActiveBall) * 0.8 * FlipperBallGuideSoundFactor
		End Select
	End If
	If finalspeed >= 6 And finalspeed <= 16 Then
		PlaySoundAtLevelActiveBall ("Apron_Medium_" & Int(Rnd * 3) + 1),  Vol(ActiveBall) * FlipperBallGuideSoundFactor
	End If
	If finalspeed < 6 Then
		PlaySoundAtLevelActiveBall ("Apron_Soft_" & Int(Rnd * 7) + 1),  Vol(ActiveBall) * FlipperBallGuideSoundFactor
	End If
End Sub

'/////////////////////////////  TARGET HIT SOUNDS  ////////////////////////////

Sub RandomSoundTargetHitStrong()
	PlaySoundAtLevelActiveBall SoundFX("Target_Hit_" & Int(Rnd * 4) + 5,DOFTargets), Vol(ActiveBall) * 0.45 * TargetSoundFactor
End Sub

Sub RandomSoundTargetHitWeak()
	PlaySoundAtLevelActiveBall SoundFX("Target_Hit_" & Int(Rnd * 4) + 1,DOFTargets), Vol(ActiveBall) * TargetSoundFactor
End Sub

Sub PlayTargetSound()
	Dim finalspeed
	finalspeed = Sqr(ActiveBall.velx * ActiveBall.velx + ActiveBall.vely * ActiveBall.vely)
	If finalspeed > 10 Then
		RandomSoundTargetHitStrong()
		RandomSoundBallBouncePlayfieldSoft ActiveBall
	Else
		RandomSoundTargetHitWeak()
	End If
End Sub

Sub Targets_Hit (idx)
	PlayTargetSound
End Sub

'/////////////////////////////  BALL BOUNCE SOUNDS  ////////////////////////////

Sub RandomSoundBallBouncePlayfieldSoft(aBall)
	Select Case Int(Rnd * 9) + 1
		Case 1
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Soft_1"), volz(aBall) * BallBouncePlayfieldSoftFactor, aBall
		Case 2
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Soft_2"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.5, aBall
		Case 3
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Soft_3"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.8, aBall
		Case 4
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Soft_4"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.5, aBall
		Case 5
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Soft_5"), volz(aBall) * BallBouncePlayfieldSoftFactor, aBall
		Case 6
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Hard_1"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.2, aBall
		Case 7
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Hard_2"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.2, aBall
		Case 8
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Hard_5"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.2, aBall
		Case 9
			PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Hard_7"), volz(aBall) * BallBouncePlayfieldSoftFactor * 0.3, aBall
	End Select
End Sub

Sub RandomSoundBallBouncePlayfieldHard(aBall)
	PlaySoundAtLevelStatic ("Ball_Bounce_Playfield_Hard_" & Int(Rnd * 7) + 1), volz(aBall) * BallBouncePlayfieldHardFactor, aBall
End Sub

'/////////////////////////////  DELAYED DROP - TO PLAYFIELD - SOUND  ////////////////////////////

Sub RandomSoundDelayedBallDropOnPlayfield(aBall)
	Select Case Int(Rnd * 5) + 1
		Case 1
			PlaySoundAtLevelStatic ("Ball_Drop_Playfield_1_Delayed"), DelayedBallDropOnPlayfieldSoundLevel, aBall
		Case 2
			PlaySoundAtLevelStatic ("Ball_Drop_Playfield_2_Delayed"), DelayedBallDropOnPlayfieldSoundLevel, aBall
		Case 3
			PlaySoundAtLevelStatic ("Ball_Drop_Playfield_3_Delayed"), DelayedBallDropOnPlayfieldSoundLevel, aBall
		Case 4
			PlaySoundAtLevelStatic ("Ball_Drop_Playfield_4_Delayed"), DelayedBallDropOnPlayfieldSoundLevel, aBall
		Case 5
			PlaySoundAtLevelStatic ("Ball_Drop_Playfield_5_Delayed"), DelayedBallDropOnPlayfieldSoundLevel, aBall
	End Select
End Sub

'/////////////////////////////  BALL GATES AND BRACKET GATES SOUNDS  ////////////////////////////

Sub SoundPlayfieldGate()
	PlaySoundAtLevelStatic ("Gate_FastTrigger_" & Int(Rnd * 2) + 1), GateSoundLevel, ActiveBall
End Sub

Sub SoundHeavyGate()
	PlaySoundAtLevelStatic ("Gate_2"), GateSoundLevel, ActiveBall
End Sub

Sub Gates_hit(idx)
	SoundHeavyGate
End Sub

Sub GatesWire_hit(idx)
	SoundPlayfieldGate
End Sub

'/////////////////////////////  LEFT LANE ENTRANCE - SOUNDS  ////////////////////////////

Sub RandomSoundLeftArch()
	PlaySoundAtLevelActiveBall ("Arch_L" & Int(Rnd * 4) + 1), Vol(ActiveBall) * ArchSoundFactor
End Sub

Sub RandomSoundRightArch()
	PlaySoundAtLevelActiveBall ("Arch_R" & Int(Rnd * 4) + 1), Vol(ActiveBall) * ArchSoundFactor
End Sub

Sub Arch1_hit()
	If ActiveBall.velx > 1 Then SoundPlayfieldGate
	StopSound "Arch_L1"
	StopSound "Arch_L2"
	StopSound "Arch_L3"
	StopSound "Arch_L4"
End Sub

Sub Arch1_unhit()
	If ActiveBall.velx <  - 8 Then
		RandomSoundRightArch
	End If
End Sub

Sub Arch2_hit()
	If ActiveBall.velx < 1 Then SoundPlayfieldGate
	StopSound "Arch_R1"
	StopSound "Arch_R2"
	StopSound "Arch_R3"
	StopSound "Arch_R4"
End Sub

Sub Arch2_unhit()
	If ActiveBall.velx > 10 Then
		RandomSoundLeftArch
	End If
End Sub

'/////////////////////////////  SAUCERS (KICKER HOLES)  ////////////////////////////

Sub SoundSaucerLock()
	PlaySoundAtLevelStatic ("Saucer_Enter_" & Int(Rnd * 2) + 1), SaucerLockSoundLevel, ActiveBall
End Sub

Sub SoundSaucerKick(scenario, saucer)
	Select Case scenario
		Case 0
			PlaySoundAtLevelStatic SoundFX("Saucer_Empty", DOFContactors), SaucerKickSoundLevel, saucer
		Case 1
			PlaySoundAtLevelStatic SoundFX("Saucer_Kick", DOFContactors), SaucerKickSoundLevel, saucer
	End Select
End Sub

'/////////////////////////////  BALL COLLISION SOUND  ////////////////////////////

Sub OnBallBallCollision(ball1, ball2, velocity)

	FlipperCradleCollision ball1, ball2, velocity

	Dim snd
	Select Case Int(Rnd * 7) + 1
		Case 1
			snd = "Ball_Collide_1"
		Case 2
			snd = "Ball_Collide_2"
		Case 3
			snd = "Ball_Collide_3"
		Case 4
			snd = "Ball_Collide_4"
		Case 5
			snd = "Ball_Collide_5"
		Case 6
			snd = "Ball_Collide_6"
		Case 7
			snd = "Ball_Collide_7"
	End Select
	
	PlaySound (snd), 0, CSng(velocity) ^ 2 / 200 * BallWithBallCollisionSoundFactor * VolumeDial, AudioPan(ball1), 0, Pitch(ball1), 0, 0, AudioFade(ball1)
End Sub

'///////////////////////////  DROP TARGET HIT SOUNDS  ///////////////////////////

Sub RandomSoundDropTargetReset(obj)
	PlaySoundAtLevelStatic SoundFX("Drop_Target_Reset_" & Int(Rnd * 6) + 1,DOFContactors), 1, obj
End Sub

Sub SoundDropTargetDrop(obj)
	PlaySoundAtLevelStatic ("Drop_Target_Down_" & Int(Rnd * 6) + 1), 200, obj
End Sub

'/////////////////////////////  GI AND FLASHER   ////////////////////////////

Const RelayFlashSoundLevel = 0.315  'volume level; range [0, 1];
Const RelayGISoundLevel = 1.05	  'volume level; range [0, 1];

Sub Sound_GI_Relay(toggle, obj)
	Select Case toggle
		Case 1
			PlaySoundAtLevelStatic ("Relay_GI_On"), 0.025 * RelayGISoundLevel, obj
		Case 0
			PlaySoundAtLevelStatic ("Relay_GI_Off"), 0.025 * RelayGISoundLevel, obj
	End Select
End Sub

Sub Sound_Flash_Relay(toggle, obj)
	Select Case toggle
		Case 1
			PlaySoundAtLevelStatic ("Relay_Flash_On"), 0.025 * RelayFlashSoundLevel, obj
		Case 0
			PlaySoundAtLevelStatic ("Relay_Flash_Off"), 0.025 * RelayFlashSoundLevel, obj
	End Select
End Sub

'/////////////////////////////////////////////////////////////////
'					End Mechanical Sounds
'/////////////////////////////////////////////////////////////////


'******************************************************
'****  END FLEEP MECHANICAL SOUNDS
'******************************************************

'**********************************
' 	ZMAT: General Math Functions
'**********************************
' These get used throughout the script.

Function dSin(degrees)
	dsin = Sin(degrees * Pi / 180)
End Function

Function dCos(degrees)
	dcos = Cos(degrees * Pi / 180)
End Function

Function Atn2(dy, dx)
	If dx > 0 Then
		Atn2 = Atn(dy / dx)
	ElseIf dx < 0 Then
		If dy = 0 Then
			Atn2 = pi
		Else
			Atn2 = Sgn(dy) * (pi - Atn(Abs(dy / dx)))
		End If
	ElseIf dx = 0 Then
		If dy = 0 Then
			Atn2 = 0
		Else
			Atn2 = Sgn(dy) * pi / 2
		End If
	End If
End Function

Function ArcCos(x)
	If x = 1 Then
		ArcCos = 0/180*PI
	ElseIf x = -1 Then
		ArcCos = 180/180*PI
	Else
		ArcCos = Atn(-x/Sqr(-x * x + 1)) + 2 * Atn(1)
	End If
End Function

Function max(a,b)
	If a > b Then
		max = a
	Else
		max = b
	End If
End Function

Function min(a,b)
	If a > b Then
		min = b
	Else
		min = a
	End If
End Function

' Used for drop targets
Function InRect(px,py,ax,ay,bx,by,cx,cy,dx,dy) 'Determines if a Points (px,py) is inside a 4 point polygon A-D in Clockwise/CCW order
	Dim AB, BC, CD, DA
	AB = (bx * py) - (by * px) - (ax * py) + (ay * px) + (ax * by) - (ay * bx)
	BC = (cx * py) - (cy * px) - (bx * py) + (by * px) + (bx * cy) - (by * cx)
	CD = (dx * py) - (dy * px) - (cx * py) + (cy * px) + (cx * dy) - (cy * dx)
	DA = (ax * py) - (ay * px) - (dx * py) + (dy * px) + (dx * ay) - (dy * ax)
	
	If (AB <= 0 And BC <= 0 And CD <= 0 And DA <= 0) Or (AB >= 0 And BC >= 0 And CD >= 0 And DA >= 0) Then
		InRect = True
	Else
		InRect = False
	End If
End Function

Function InRotRect(ballx,bally,px,py,angle,ax,ay,bx,by,cx,cy,dx,dy)
	Dim rax,ray,rbx,rby,rcx,rcy,rdx,rdy
	Dim rotxy
	rotxy = RotPoint(ax,ay,angle)
	rax = rotxy(0) + px
	ray = rotxy(1) + py
	rotxy = RotPoint(bx,by,angle)
	rbx = rotxy(0) + px
	rby = rotxy(1) + py
	rotxy = RotPoint(cx,cy,angle)
	rcx = rotxy(0) + px
	rcy = rotxy(1) + py
	rotxy = RotPoint(dx,dy,angle)
	rdx = rotxy(0) + px
	rdy = rotxy(1) + py
	
	InRotRect = InRect(ballx,bally,rax,ray,rbx,rby,rcx,rcy,rdx,rdy)
End Function

Function RotPoint(x,y,angle)
	Dim rx, ry
	rx = x * dCos(angle) - y * dSin(angle)
	ry = x * dSin(angle) + y * dCos(angle)
	RotPoint = Array(rx,ry)
End Function



'*********
' TILT
'*********

'NOTE: The TiltDecreaseTimer Subtracts .01 from the "Tilt" variable every round

Sub CheckTilt                                    'Called when table is nudged
    Tilt = Tilt + TiltSensitivity                'Add to tilt count
    TiltDecreaseTimer.Enabled = True
    If(Tilt> TiltSensitivity) AND(Tilt <15) Then 'show a warning
		pDMDmessage1L "!CAREFUL!",1
		pDMDLabelFadePulse "Texte1a", 2500, clRed
		if UseUltraDMD = 1 then UDMD "!CAREFUL!", "", 3000
    End if
    If Tilt> 15 Then 'If more that 15 then TILT the table
        Tilted = True
        'display Tilt
        'DMDFlush
		DOF 400, DOFPulse
        pDMDmessage1L "TILT",1
		if UseUltraDMD = 1 then UDMD "TILT", "", 3000
        DisableTable True
        TiltRecoveryTimer.Enabled = True 'start the Tilt delay to check for all the balls to be drained
    End If
End Sub

Sub TiltDecreaseTimer_Timer
    ' DecreaseTilt
    If Tilt> 0 Then
        Tilt = Tilt - 0.1
    Else
        TiltDecreaseTimer.Enabled = False
    End If
End Sub

Sub DisableTable(Enabled)
    If Enabled Then
        'turn off GI and turn off all the lights
        GiOff
		B2SGIOff
        LightSeqTilt.Play SeqAllOff
        'Disable slings, bumpers etc
        LeftFlipper.RotateToStart
        RightFlipper.RotateToStart
        LeftSlingshot.Disabled = 1
        RightSlingshot.Disabled = 1
    Else
        'turn back on GI and the lights
        GiOn
		B2SGIOn
        LightSeqTilt.StopPlay
        LeftSlingshot.Disabled = 0
        RightSlingshot.Disabled = 0
        'clean up the buffer display
        'DMDFlush
    End If
End Sub

Sub TiltRecoveryTimer_Timer()
    ' if all the balls have been drained then..
    If(BallsOnPlayfield = 0) Then
        ' do the normal end of ball thing (this doesn't give a bonus if the table is tilted)
        EndOfBall()
        TiltRecoveryTimer.Enabled = False
    End If
' else retry (checks again in another second or so)
End Sub

'*****************************
' Music as wav/mp3/ogg sounds
'*****************************
Dim SongDurations
SongDurations = Array(0, 237, 327, 265, 117, 305, 194, 174, 136, 264) '9 musics

Sub PlaySong(name)
    ' On arrête proprement la musique précédente
    StopSound Song
    
    ' On définit la nouvelle
    Song = name
    PlaySound Song, 0, SongVolume ' 0 = pas de boucle / -1 Loop / 1 play x2
    
    ' On règle le Timer sur la durée prévue dans l'Array
	If MusicActive >= 1 Then
    MusicTimer.Interval = SongDurations(MusicActive) * 1000
    MusicTimer.Enabled = True 
    Debug.Print "Lecture : " & Song & " (Suivant dans " & SongDurations(MusicActive) & "s)"
	End If
End Sub

Sub StopSong
    If Song <> "" Then
        StopSound Song
        Song = ""
    End If
End Sub

Sub ChangeSong
	If musicchoice=0 Then
'    If BallsOnPlayfield = 0 Then
'        PlaySong "m_end"
'		StopSong
'        MusicActive = 0
'        Exit Sub
'    End If
    
    If bAttractMode Then
'       PlaySong "m_Attrack"
		StopSong
        MusicActive = 0
        Exit Sub
    End If

	If bMultiBallMode = True Then
		Playsong "Mu_MB"
		MusicActive = 0
        Exit Sub
	End If
    ' Sélection aléatoire entre 1 et TOTAL_SONGS
    MusicActive = Int(Rnd * TOTAL_SONGS) + 1
    PlaySong "Mu_" & MusicActive
	End If 
End Sub

Sub MusicTimer_Timer()
        Debug.Print "Fin de durée : Passage auto."
        UpMusic
End Sub

Sub UpMusic 
	If musicchoice=0 Then
    If (GameTime - LastUpMusicTime) < DEBOUNCE_DELAY Then Exit Sub
    LastUpMusicTime = GameTime

    If BallsOnPlayfield >= 1 And bMultiBallMode = False Then  
        MusicActive = MusicActive + 1
        If MusicActive > TOTAL_SONGS Then MusicActive = 1      
        Debug.Print "Action : Monter Musique"
        PlaySong "Mu_" & MusicActive ' On appelle PlaySong avec un G
    End If
	End If 
End Sub

Sub DownMusic 
	If musicchoice=0 Then
    If (GameTime - LastUpMusicTime) < DEBOUNCE_DELAY Then Exit Sub
    LastUpMusicTime = GameTime

    If BallsOnPlayfield >= 1 And bMultiBallMode = False Then  
        MusicActive = MusicActive - 1
        If MusicActive < 1 Then MusicActive = TOTAL_SONGS     
        Debug.Print "Action : Descendre Musique"
        PlaySong "Mu_" & MusicActive ' On appelle PlaySong avec un G
    End If
	End If
End Sub
'********************
' Music as wav sounds
'********************

'Dim Song, UpdateMusic
'Song = ""

'Sub PlaySong(name)
'    If bMusicOn Then
'        If Song <> name Then
'            StopSound Song
'            Song = name
'            PlaySound Song, -1, SongVolume
'        End If
'    End If
'End Sub
'
'Sub StopSong
'    If bMusicOn Then
'        StopSound Song
'        Song = ""
'    End If
'End Sub
'
'Sub ChangeSong
'    If(BallsOnPlayfield = 0)Then
'        If musicchoice=0 Then PlaySong ""'"Mu_end"
'        Exit Sub
'    End If
'
'    If bAttractMode Then
'        If musicchoice=0 Then PlaySong ""'"Mu_end"
'        Exit Sub
'    End If
'    If bMultiBallMode Then
'        If musicchoice=0 Then PlaySong "" '"Mu_MB"
'    Else
'        UpdateMusicNow
'    end if
'End Sub

'if you add more balls to the game use changesong then if bMultiBallMode = true, your multiball song will be played.

'Sub UpdateMusicNow
'If musicchoice=0 Then 
'    Select Case UpdateMusic
'        Case 0:PlaySong "Mu_1"
'        Case 1:PlaySong "Mu_2"
'        Case 2:PlaySong "Mu_3"
'		Case 3:PlaySong "Mu_1"
'        Case 4:PlaySong "Mu_2"
'        Case 5:PlaySong "Mu_3"
'		Case 6:PlaySong "Mu_1"
'        Case 7:PlaySong "Mu_2"
'        Case 8:PlaySong "Mu_3"
'		Case 9:PlaySong "Mu_1"
'        Case 10:PlaySong "Mu_2"
'        Case 11:PlaySong "Mu_3"
'    End Select
'End if
'end sub

'********************
' Play random quotes
'********************

Sub PlayQuote
    Dim tmp
    tmp = INT(RND * 123) + 1
    PlaySound "HIT_" &tmp
End Sub

'******************************************
' Change light color - simulate color leds
' changes the light color and state
' 10 colors: red, orange, amber, yellow...
'******************************************
' in this table this colors are use to keep track of the progress during the acts and battles

'colors
Dim red, orange, amber, yellow, darkgreen, green, blue, darkblue, purple, white, base, baseLB, baseLH

red = 10
orange = 9
amber = 8
yellow = 7
darkgreen = 6
green = 5
blue = 4
darkblue = 3
purple = 2
white = 1
base = 11
baseLB = 12
baseLH = 13

Sub SetLightColor(n, col, stat)
	Select Case col
		Case red
			n.color = RGB(255, 0, 0)
			n.colorfull = RGB(255, 0, 0)
'			n.color = RGB(18, 0, 0)
'			n.colorfull = RGB(255, 0, 0)
		Case orange
			n.color = RGB(255, 64, 0)
			n.colorfull = RGB(255, 64, 0)
'			n.color = RGB(18, 3, 0)
'			n.colorfull = RGB(255, 64, 0)
		Case amber
			n.color = RGB(193, 49, 0)
			n.colorfull = RGB(255, 153, 0)
		Case yellow
'			n.color = RGB(18, 18, 0)
			n.color = RGB(255, 255, 0)
			n.colorfull = RGB(255, 255, 0)
		Case darkgreen
			n.color = RGB(0, 8, 0)
			n.colorfull = RGB(0, 64, 0)
		Case green
			n.color = RGB(0, 255, 0)
'			n.color = RGB(0, 18, 0)
			n.colorfull = RGB(0, 255, 0)
		Case blue
			n.color = RGB(0, 18, 18)
			n.colorfull = RGB(0, 255, 255)
		Case darkblue
			n.color = RGB(0, 8, 8)
			n.colorfull = RGB(0, 64, 64)
		Case purple
			n.color = RGB(128, 0, 128)
			n.colorfull = RGB(255, 0, 255)
		Case white
			n.color = RGB(255, 252, 224)
			n.colorfull = RGB(193, 91, 0)
'		Case white
'			n.color = RGB(255, 252, 224)
'			n.colorfull = RGB(193, 91, 0)
		Case base
			n.color = RGB(255, 197, 143)
			n.colorfull = RGB(255, 255, 236)
		Case baseLB
			n.color = RGB(0, 0, 160)
			n.colorfull = RGB(0, 0, 160)
		Case baseLH
			n.color = RGB(34, 100, 255)
			n.colorfull = RGB(34, 100, 255)
	End Select
	If stat <> -1 Then
		n.State = 0
		n.State = stat
	End If
End Sub
'**********************
'     GI effects
' independent routine
' it turns on the gi
' when there is a ball
' in play
'**********************
'B2S GI On and Off support
Sub B2SGIOn
'	If B2SOn Then Controller.B2SSetData 1,1
End Sub
Sub B2SGIOff
'	If B2SOn Then Controller.B2SSetData 1,0
End Sub

Dim OldGiState
OldGiState = -1   'start witht the Gi off

Sub ChangeGi(col) 'changes the gi color
    Dim bulb
    For each bulb in aGILights
        SetLightColor bulb, col, -1
    Next
End Sub

Sub ChangeGiLogo(col) 'changes the gi color
    Dim bulb
    For each bulb in aGILightsLogo
        SetLightColor bulb, col, -1
    Next
End Sub

Sub GIUpdateTimer_Timer
    Dim tmp, obj
    tmp = Getballs
    If UBound(tmp) <> OldGiState Then
        OldGiState = Ubound(tmp)
        If UBound(tmp) = -1 Then 'we have 2 captive balls on the table (-1 means no balls, 0 is the first ball, 1 is the second..)
            GiOff               ' turn off the gi if no active balls on the table, we could also have used the variable ballsonplayfield.
        Else
            Gion
        End If
    End If
End Sub

Sub GiOn
'    DOF 127, DOFOn
    Dim bulb
    For each bulb in aGiLights
        bulb.State = 1
    Next
    For each bulb in aBumperLights
        bulb.State = 1
    Next
	table1.ColorGradeImage = "ColorGradeLUT256x16_1to2"
End Sub

Sub GiOff
'    DOF 127, DOFOff
    Dim bulb
    For each bulb in aGiLights
        bulb.State = 0
    Next
    For each bulb in aBumperLights
        bulb.State = 0
    Next
	table1.ColorGradeImage = "ColorGradeLUT256x16_1to3"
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
        Case 4 'all blink once
            LightSeqGi.UpdateInterval = 10
            LightSeqGi.Play SeqBlinking, , 4, 1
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
        Case 4 'up 1 time
            LightSeqInserts.UpdateInterval = 4
            LightSeqInserts.Play SeqUpOn, 8, 1
        Case 5 'up 2 times
            LightSeqInserts.UpdateInterval = 4
            LightSeqInserts.Play SeqUpOn, 8, 2
        Case 6 'down 1 time
            LightSeqInserts.UpdateInterval = 4
            LightSeqInserts.Play SeqDownOn, 8, 1
        Case 7 'down 2 times
            LightSeqInserts.UpdateInterval = 4
            LightSeqInserts.Play SeqDownOn, 8, 2
    End Select
End Sub

Sub ChangeGILogoNow
	Select Case Int(Rnd * 6) + 1
		Case 1
			ChangeGiLogo red
			If BorderPasticMulticolor = 1 Then PlasticChanPrim.Color = RGB(255,0,0) 'Rouge
			If BorderFlipMulticolor = 1 Then ChangePalmRed
		Case 2
			ChangeGiLogo green
			If BorderPasticMulticolor = 1 Then PlasticChanPrim.Color = RGB(0,255,0) 'vert
			If BorderFlipMulticolor = 1 Then ChangePalmGreen
		Case 3
			ChangeGiLogo purple
			If BorderPasticMulticolor = 1 Then PlasticChanPrim.Color = RGB(172,0,172) 'Violet
			If BorderFlipMulticolor = 1 Then ChangePalmPink
		Case 4
			ChangeGiLogo blue
			If BorderPasticMulticolor = 1 Then PlasticChanPrim.Color = RGB(0,128,255) 'Blue
			If BorderFlipMulticolor = 1 Then ChangePalmBlue
		Case 5
			ChangeGiLogo yellow
			If BorderPasticMulticolor = 1 Then PlasticChanPrim.Color = RGB(245,175,10) 'Jaune/Orange
			If BorderFlipMulticolor = 1 Then ChangePalmYel
		Case 6
			ChangeGiLogo white
			If BorderPasticMulticolor = 1 Then PlasticChanPrim.Color = RGB(255,255,255) 'white
			If BorderFlipMulticolor = 1 Then ChangePalmBlue
	End Select
End Sub
		
Function Pan(ball) ' Calculates the pan for a ball based on the X position on the table. "table1" is the name of the table
    Dim tmp
    tmp = ball.x * 2 / table1.width-1
    If tmp > 0 Then
        Pan = Csng(tmp ^10)
    Else
        Pan = Csng(-((- tmp) ^10))
    End If
End Function


'******************************************************
'	ZBRL: BALL ROLLING AND DROP SOUNDS
'******************************************************
'
' Be sure to call RollingUpdate in a timer with a 10ms interval see the GameTimer_Timer() sub
Dim tnob
tnob=11

ReDim rolling(tnob)
InitRolling

Dim DropCount
ReDim DropCount(tnob)

Sub InitRolling
	Dim i
	For i = 0 to tnob
		rolling(i) = False
	Next
End Sub

Sub RollingUpdate_old()
	Dim b
    gBOT = GetBalls
	' stop the sound of deleted balls
	For b = UBound(gBOT) + 1 to tnob - 1
		rolling(b) = False
		StopSound("BallRoll_" & b)
	Next

	' exit the sub if no balls on the table
	If UBound(gBOT) = -1 Then Exit Sub

	' play the rolling sound for each ball

	For b = 0 to UBound(gBOT)
		If BallVel(gBOT(b)) > 1 AND gBOT(b).z < 30 Then
			rolling(b) = True
			PlaySound ("BallRoll_" & b), -1, VolPlayfieldRoll(gBOT(b)) * BallRollVolume * VolumeDial, AudioPan(gBOT(b)), 0, PitchPlayfieldRoll(gBOT(b)), 1, 0, AudioFade(gBOT(b))

		Else
			If rolling(b) = True Then
				StopSound("BallRoll_" & b)
				rolling(b) = False
			End If
		End If

		' Ball Drop Sounds
		If gBOT(b).VelZ < -1 and gBOT(b).z < 55 and gBOT(b).z > 27 Then 'height adjust for ball drop sounds
			If DropCount(b) >= 5 Then
				DropCount(b) = 0
				If gBOT(b).velz > -7 Then
					RandomSoundBallBouncePlayfieldSoft gBOT(b)
				Else
					RandomSoundBallBouncePlayfieldHard gBOT(b)
				End If				
			End If
		End If
		If DropCount(b) < 5 Then

			DropCount(b) = DropCount(b) + 1
		End If
	Next
End Sub

Sub RollingUpdate()
	Dim b
    gBOT = GetBalls

	' stop the sound of deleted balls
	For b = UBound(gBOT) + 1 to tnob - 1
		rolling(b) = False
		StopSound("BallRoll_" & b)
		StopSound("glassroll_" & b)
	Next

	' exit the sub if no balls on the table
	If UBound(gBOT) = -1 Then Exit Sub

	' play the rolling sound for each ball
	For b = 0 to UBound(gBOT)

		' GLASS PLATFORM (219–221)
		If BallVel(gBOT(b)) > 1 AND gBOT(b).z >= 196 AND gBOT(b).z <= 225 Then
			rolling(b) = True

			StopSound("BallRoll_" & b) ' make sure normal roll is off
			if glassrollvolume > 0 then
			PlaySound ("glassroll_" & b), -1, VolPlayfieldRoll(gBOT(b)) * BallRollVolume * GlassRollVolume * VolumeDial, AudioPan(gBOT(b)), 0, PitchPlayfieldRoll(gBOT(b)), 1, 0, AudioFade(gBOT(b))
			End if 
		' NORMAL PLAYFIELD
		ElseIf BallVel(gBOT(b)) > 1 AND gBOT(b).z < 30 Then
			rolling(b) = True

			StopSound("glassroll_" & b) ' make sure glass roll is off
			PlaySound ("BallRoll_" & b), -1, VolPlayfieldRoll(gBOT(b)) * BallRollVolume * VolumeDial, AudioPan(gBOT(b)), 0, PitchPlayfieldRoll(gBOT(b)), 1, 0, AudioFade(gBOT(b))

		Else
			If rolling(b) = True Then
				StopSound("BallRoll_" & b)
				StopSound("glassroll_" & b)
				rolling(b) = False
			End If
		End If

		' Ball Drop Sounds
		If gBOT(b).VelZ < -1 and gBOT(b).z < 55 and gBOT(b).z > 27 Then
			If DropCount(b) >= 5 Then
				DropCount(b) = 0
				If gBOT(b).velz > -7 Then
					RandomSoundBallBouncePlayfieldSoft gBOT(b)
				Else
					RandomSoundBallBouncePlayfieldHard gBOT(b)
				End If				
			End If
		End If

		If DropCount(b) < 5 Then
			DropCount(b) = DropCount(b) + 1
		End If

	Next
End Sub

Sub SoundOnOrbCollision()
	Dim snd
	Select Case Int(Rnd*7)+1
		Case 1 : snd = "Ball_Collide_1"
		Case 2 : snd = "Ball_Collide_2"
		Case 3 : snd = "Ball_Collide_3"
		Case 4 : snd = "Ball_Collide_4"
		Case 5 : snd = "Ball_Collide_5"
		Case 6 : snd = "Ball_Collide_6"
		Case 7 : snd = "Ball_Collide_7"
	End Select
	On error Resume Next 
	PlaySoundAtLevelActiveBall snd, Vol(ActiveBall) * BallWithBallCollisionSoundFactor
	On Error goto 0
End Sub

'Sub OnBallBallCollision(ball1, ball2, velocity)
'    PlaySound "fx_collide", 0, Csng(velocity) ^2 / 2000, Pan(ball1), 0, Pitch(ball1), 0, 0, AudioFade(ball1)
'End Sub

'******************************
' Diverse Collection Hit Sounds
'******************************

'Sub aMetals_Hit(idx):PlaySoundAtBall "fx_MetalHit":End Sub
'Sub aRubber_Bands_Hit(idx):PlaySoundAtBall "fx_rubber_band":End Sub
'Sub aRubber_Posts_Hit(idx):PlaySoundAtBall "fx_rubber_post":End Sub
'Sub aRubber_Pins_Hit(idx):PlaySoundAtBall "fx_rubber_pin":End Sub
'Sub aPlastics_Hit(idx):PlaySoundAtBall "fx_PlasticHit":End Sub
'Sub aGates_Hit(idx):PlaySoundAtBall "fx_Gate":End Sub
'Sub aWoods_Hit(idx):PlaySoundAtBall "fx_Woodhit":End Sub

Sub RHelp1_Hit()
    StopSound "fx_metalrolling"
    PlaySoundAtBall "fx_ballrampdrop"
End Sub

Sub RHelp2_Hit()
    StopSound "fx_metalrolling"
    PlaySoundAtBall"fx_ballrampdrop"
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
	ResetEvents
    GiOn
	B2SGIOn

    TotalGamesPlayed = TotalGamesPlayed + 1
    CurrentPlayer = 1
    PlayersPlayingGame = 1
    bOnTheFirstBall = True
	'Multiball=false	
    For i = 1 To MaxPlayers
        PlayerScore(i) = 0
        BonusPoints(i) = 0
		'BonusHeldPoints(i) = 0
  '      BonusMultiplier(i) = 1
        BallsRemaining(i) = BallsPerGame
		BallinGame(i) = 1
        ExtraBallsAwards(i) = 0
        Special1Awarded(i) = False
        Special2Awarded(i) = False
        Special3Awarded(i) = False
    Next
'	If B2SOn Then Controller.B2SSetScorePlayer 1, 0

    ' initialise any other flags
    Tilt = 0

	'reset variables
	bumperHits = 100
'    UpdateMusic = 0
    'UpdateMusic = UpdateMusic + 6
'    UpdateMusicNow

    ' initialise Game variables
    Game_Init()
	
    ' you may wish to start some music, play a sound, do whatever at this point
	StopSong


    vpmtimer.addtimer 1500, "FirstBall '"
End Sub

' This is used to delay the start of a game to allow any attract sequence to

' complete.  When it expires it creates a ball for the player to start playing with

Sub FirstBall
	ResetEvents
'	PlaySound "Vo_Start"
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
    BonusMultiplier = 1
	PlayfieldMultiplier = 1
    'UpdateBonusXLights
	
' reset any drop targets, lights, game Mode etc..
	CheckEventPlayer

   'This is a new ball, so activate the ballsaver
    bBallSaverReady = True

    'Reset any table specific
'	BumperBonus = 0
	JackpotsBonus = 0
'	MulitballBonus = 0
    ResetNewBallVariables
    ResetNewBallLights()
	'Multiball=false	
End Sub

' Create a new ball on the Playfield

Sub CreateNewBall()
    
	LightSeqAttract.StopPlay

	' create a ball in the plunger lane kicker.
    BallRelease.CreateSizedBallWithMass BallSize / 2, BallMass

    ' There is a (or another) ball on the playfield
    BallsOnPlayfield = BallsOnPlayfield + 1
	RandomSoundBallRelease Ballrelease

    ' kick it out..
    'PlaySoundAt SoundFXDOF("fx_Ballrel", 123, DOFPulse, DOFContactors), BallRelease
    PlaySoundAt SoundFXDOF("", 123, DOFPulse, DOFContactors), BallRelease
    BallRelease.Kick 90, 4

	'only this tableDrain / Plunger Functions
	'ChangeBallImage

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
	Dim BonusDelayTime
	' the first ball has been lost. From this point on no new players can join in
    bOnTheFirstBall = False

    ' only process any of this if the table is not tilted.  (the tilt recovery
    ' mechanism will handle any extra balls or end of game)

	'LightSeqAttract.Play SeqBlinking, , 5, 150

	StopSong

'bonuscheckie

    Dim AwardPoints, TotalBonus, ii
	AwardPoints = 0
    TotalBonus = 0

    'If NOT Tilted Then
	If(Tilted = False) Then
		PuPEvent 802
        'Bonus
'		PuPlayer.LabelShowPage pDMD,1,0,""
	
'		PuPlayer.LabelSet pBackglass,"Bonus1", FormatNumber(JackpotsBonus,0),1,"{'mt':2,'color':13264128, 'size': 4 }"
'		AwardPoints = JackpotsBonus * 5000
'       TotalBonus = TotalBonus + AwardPoints

'		PuPlayer.LabelSet pBackglass,"Bonus2", FormatNumber(RaiderBonus,0),1,"{'mt':2,'color':55660, 'size': 4 }"
'		AwardPoints = RaiderBonus * 2000
'       TotalBonus = TotalBonus + AwardPoints

'		PuPlayer.LabelSet pBackglass,"Bonus3", FormatNumber(CroftBonus,0),1,"{'mt':2,'color':3739322, 'size': 4 }"
'		AwardPoints = CroftBonus * 2000
'       TotalBonus = TotalBonus + AwardPoints

'		PuPlayer.LabelSet pBackglass,"Bonus4", FormatNumber(RelicsBonus,0),1,"{'mt':2,'color':25542, 'size': 4 }"
'		AwardPoints = RelicsBonus * 15000
'       TotalBonus = TotalBonus + AwardPoints

'		PuPlayer.LabelSet pBackglass,"Bonus5", FormatNumber(ArtefactsBonus,0),1,"{'mt':2,'color':5602052, 'size': 4 }"
'		AwardPoints = ArtefactsBonus * 10000
        TotalBonus = TotalBonus + AwardPoints
        
'		PuPlayer.LabelSet pBackglass,"BonusTotal", FormatNumber(TotalBonus,0),1,"{'mt':2,'color':16777215, 'size': 4 }"	
        TotalBonus = TotalBonus * BonusMultiplier
       
		SeqBonus

'		vpmtimer.addtimer 2500, "AddScore TotalBonus '"
'		AddScore TotalBonus

		' add a bit of a delay to allow for the bonus points to be shown & added up
		vpmtimer.addtimer 6000, "resetbackglassOFFScore '"
		vpmtimer.addtimer 6000, "EndOfBall2 '"
    Else 'Si hay falta simplemente espera un momento y va directo a la segunta parte después de perder la bola
		BonusDelayTime = 100
		EndOfBall2
    End If
	'vpmtimer.addtimer BonusDelayTime, "EndOfBall2 '"
End Sub

' The Timer which delays the machine to allow any bonus points to be added up
' has expired.  Check to see if there are any extra balls for this player.
' if not, then check to see if this was the last ball (of the CurrentPlayer)
'
Sub EndOfBall2()
    ' if were tilted, reset the internal tilted flag (this will also
    ' set TiltWarnings back to zero) which is useful if we are changing player LOL
'    UpdateMusic = UpdateMusic + 1
'	UpdateMusicNow	
    Tilted = False
    Tilt = 0
    DisableTable False 'enable again bumpers and slingshots

    ' has the player won an extra-ball ? (might be multiple outstanding)
    If(ExtraBallsAwards(CurrentPlayer) <> 0) Then
        'debug.print "Extra Ball"

        ' yep got to give it to them
        ExtraBallsAwards(CurrentPlayer) = ExtraBallsAwards(CurrentPlayer) - 1

        ' if no more EB's then turn off any shoot again light
        If(ExtraBallsAwards(CurrentPlayer) = 0) Then
 '          LiExtra.State = 0
        End If

        ' You may wish to do a bit of a song AND dance at this point
        'DMD CL(0, "EXTRA BALL"), CL(1, "SHOOT AGAIN"), "", eNone, eNone, eBlink, 1000, True, "vo_extraball"

'		UpdateMusic = UpdateMusic - 1
'		UpdateMusicNow

        ' reset the playfield for the new ball
        ResetForNewPlayerBall()
		
		' set the dropped wall for bonus

		
        ' Create a new ball in the shooters lane
        CreateNewBall()
    Else ' no extra balls

        BallsRemaining(CurrentPlayer) = BallsRemaining(CurrentPlayer) - 1
		BallinGame(CurrentPlayer) = BallinGame(CurrentPlayer) + 1

        ' was that the last ball ?
        If(BallsRemaining(CurrentPlayer) <= 0) Then
			BallinGame(CurrentPlayer) = BallsPerGame
            'debug.print "No More Balls, High Score Entry"

            ' Submit the CurrentPlayers score to the High Score system
            CheckHighScore()
        ' you may wish to play some music at this point

        Else

            ' not the last ball (for that player)
            ' if multiple players are playing then move onto the next one
            EndOfBallComplete()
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
    If(PlayersPlayingGame> 1) Then
        ' then move to the next player
        NextPlayer = CurrentPlayer + 1
        ' are we going from the last player back to the first
        ' (ie say from player 4 back to player 1)
        If(NextPlayer> PlayersPlayingGame) Then
            NextPlayer = 1
        End If
    Else
        NextPlayer = CurrentPlayer
    End If

    'debug.print "Next Player = " & NextPlayer

    ' is it the end of the game ? (all balls been lost for all players)
    If((BallsRemaining(CurrentPlayer) <= 0) AND(BallsRemaining(NextPlayer) <= 0) ) Then
        ' you may wish to do some sort of Point Match free game award here
        ' generally only done when not in free play mode
		StopSong
		'DMD CL(0, "GAME OVER") "", eNone, 13000, True, ""
		'DMD "", CL(1, "GAME OVER"), "", eNone, eNone, eNone, 13000, False, ""
'		PuPEvent 818
        ' set the machine into game over mode
        vpmtimer.addtimer 4000, "EndOfGame() '"
		vpmtimer.addtimer 6800, "pDMDGameOver '"
		
    ' you may wish to put a Game Over message on the desktop/backglass

    Else
        ' set the next player
        CurrentPlayer = NextPlayer

        ' make sure the correct display is up to date
        'DMDScoreNow

        ' reset the playfield for the new player (or new ball)
        ResetForNewPlayerBall()

        ' AND create a new ball
        CreateNewBall()

        ' play a sound if more than 1 player
        If PlayersPlayingGame> 1 Then
            PlaySound "vo_player" &CurrentPlayer
            'DMD "_", CL(1, "PLAYER " &CurrentPlayer), "", eNone, eNone, eNone, 800, True, ""
        End If
    End If
End Sub

' This function is called at the End of the Game, it should reset all
' Drop targets, AND eject any 'held' balls, start any attract sequences etc..

Sub EndOfGame()
    LightSeqAttract.StopPlay
	'debug.print "End Of Game"
    bGameInPLay = False
    ' just ended your game then play the end of game tune
    If NOT bJustStarted Then
        ChangeSong
    End If

    bJustStarted = False
    ' ensure that the flippers are down
    SolLFlipper 0
    SolRFlipper 0
	SolURFlipper 0
	SolULFlipper 0
	SolULFlipper2 0
	

    ' terminate all Mode - eject locked balls
    ' most of the Mode/timers terminate at the end of the ball

    ' set any lights for the attract mode
    GiOff
	B2SGIOff
    StartAttractMode
	ResetEvents
' you may wish to light any Game Over Light you may have
End Sub

Function BallsFunc
    Dim tmp
    tmp = BallsPerGame - BallsRemaining(CurrentPlayer) + 1
    If tmp> BallsPerGame Then
        BallsFunc = BallsPerGame
    Else
        BallsFunc = tmp
    End If
End Function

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
    BallsOnPlayfield = BallsOnPlayfield - 1 
	'If BallsOnPlayfield<2 Then
	'Multiball=false
	'end if
	
    ' pretend to knock the ball into the ball storage mech
    'PlaySoundAt "fx_drain", Drain
	RandomSoundDrain Drain
    'if Tilted then end Ball Mode
    If Tilted Then
        StopEndOfBallMode
    End If

    ' if there is a game in progress AND it is not Tilted
    If(bGameInPLay = True) AND(Tilted = False) Then

        ' is the ball saver active,
        If(bBallSaverActive = True) Then
	AddMultiball 1
	Playsound "Fx_SaveBall"
	DOF 132, DOFPulse
	pDMDLabelPulseImage "BallSaved",3000,0
	if UseUltraDMD = 1 then UDMD "BALL", "SAVED", 3000
	PuPEvent 808
'	pDMDmessage2L "Ball","SAVED",1
'	pDMDLabelFadePulse "Texte2a", 2500, clRed
 '   pDMDLabelFadePulse "Texte2b", 2500, clNavy
	if UseUltraDMD = 1 then UDMD "BALL SAVED", "", 3000
	bAutoPlunger = True
            ' yep, create a new ball in the shooters lane
            ' we use the Addmultiball in case the multiballs are being ejected
    'vpmtimer.addtimer 1250, "CreateNewBall() '"

           ' you may wish to put something on a display or play a sound at this point

            
        Else

			If(BallsOnPlayfield = 1)Then
                ' AND in a multi-ball??
                If(bMultiBallMode = True)then
                    ' not in multiball mode any more
					End_Mode_Multiball
                    bMultiBallMode = False		
                    ' you may wish to change any music over at this point and
                    ' turn off any multiball specific lights
'					StopSong
'					ChangeSong
                End If
            End If
            ' was that the last ball on the playfield
            If(BallsOnPlayfield = 0) Then
                   if halplay=1 Then 'halplay
                   kicker025.enabled=1'halplay
                   end If'halplay
                ' End Mode and timers
				StopSong
				PlaySoundEND
				StopMi1
				StopMi2
				StopMi3
				StopMi4
				StopMi5
                StopEndOfBallMode
                vpmtimer.addtimer 200, "EndOfBall '" 'the delay is depending of the animation of the end of ball, since there is no animation then move to the end of ball
            End If
        End If
    End If
End Sub



' The Ball has rolled out of the Plunger Lane and it is pressing down the trigger in the shooters lane
' Check to see if a ball saver mechanism is needed and if so fire it up.

Sub Trigger1_Hit()
If bAutoPlunger Then
        'debug.print "autofire the ball"
        PlungerIM.AutoFire
        DOF 132, DOFPulse
        PlaySoundAt "fx_fire", Trigger1
        bAutoPlunger = False
    End If	
'StopSong

    bBallInPlungerLane = True
    If(bBallSaverReady = True) AND(BallSaverTime <> 0) And(bBallSaverActive = False) Then
'        EnableBallSaver BallSaverTime
		 DOF 310, DOFon
'        Else
'        ' show the message to shoot the ball in case the player has fallen sleep
'        Trigger1.TimerEnabled = 1
    End If
	If SkillShotState = 0 Then LiMB.state = 2 : LiRCombo003.state = 2 : LiRCombo004.state = 2 : LiThunder.state = 2 : DOF 310, DOFoff
End Sub

Sub Gate001_Hit()
	AddScore 500
	DOF 310, DOFoff
'	FlashForMs F1A003, 1000, 50, 0
	ChangeGILogoNow
'	CheckSkillShot
	If(bBallSaverReady = True) AND(BallSaverTime <> 0) And(bBallSaverActive = False) Then 
        EnableBallSaver BallSaverTime
		If SkillShotState = 0 Then SkillShotLoserTimer.Enabled = True : LiMB.state = 2 : LiRCombo003.state = 2 : LiRCombo004.state = 2 : LiThunder.state = 2 : SkillShotState = 1
        Else
        ' show the message to shoot the ball in case the player has fallen sleep
        Trigger1.TimerEnabled = 1
    End If
'	If MBLockActive(CurrentPlayer) = False Then pupDMDDisplay "Splash4","Hit Ramp Multiball^Unlock KAORI","",4,0,9
End Sub
' The ball is released from the plunger

Sub Trigger1_UnHit()
    bBallInPlungerLane = False
    'LightEffect 4
'	ChangeSong
End Sub


Sub Trigger1_Timer
    trigger1.TimerEnabled = 0
End Sub

Sub EnableBallSaver(seconds)
    'debug.print "Ballsaver started"
    ' set our game flag
    bBallSaverActive = True
    bBallSaverReady = False
    ' start the timer
    BallSaverTimer.Interval = 1000 * seconds
    BallSaverTimer.Enabled = True
    BallSaverSpeedUpTimer.Interval = 1000 * seconds -(1000 * seconds) / 3
    BallSaverSpeedUpTimer.Enabled = True
    ' if you have a ball saver light you might want to turn it on at this point (or make it flash)
    LightShootAgain.BlinkInterval = 160
    LightShootAgain.State = 2
End Sub

' The ball saver timer has expired.  Turn it off AND reset the game flag
'
Sub BallSaverTimer_Timer()
    'debug.print "Ballsaver ended"
    BallSaverTimer.Enabled = False
    ' clear the flag
    bBallSaverActive = False
    ' if you have a ball saver light then turn it off at this point
   LightShootAgain.State = 0
End Sub
Sub BallSaverEnd
	BallSaverTimer.Enabled = False
    bBallSaverActive = False
    LightShootAgain.State = 0
End Sub

Sub BallSaverSpeedUpTimer_Timer()
    'debug.print "Ballsaver Speed Up Light"
    BallSaverSpeedUpTimer.Enabled = False
    ' Speed up the blinking
    LightShootAgain.BlinkInterval = 80
    LightShootAgain.State = 2
End Sub

Sub SkillShotLoserTimer_Timer()
	If SkillShotState = 1 Then
'		pupDMDDisplay "Splash4","BAD SHOT You Lost^SkillShot and BallSave","",5,0,11
		SkillShotLoserTimer.Enabled = False
		SkillShotState = 2
		LiMB.state = 0 'Si MB non actif
		CheckLightMB
		LiRCombo003.state = 0
		LiRCombo004.state = 0
'		CheckLightCanoe
		LiThunder.state = 0
'		CheckLightStart
	End If
End Sub

Sub AwardSuperSkillShot 'Add 1 ball
	AddScore2 1000000
	SkillShotLoserTimer.Enabled = False
	Playsound "Vo_NiceShot"
	pDMDLabelPulseImage "SuperSkillShot",3000,0
	pDMDmessage3L "","","ADD 1 BALL",1
	if UseUltraDMD = 1 then UDMD "SUPER SKILL SHOT", "ADD 1 BALL", 3000
	SkillShotState = 2
	LiMB.state = 0 'Si MB non actif
	CheckLightMB
	LiRCombo003.state = 0
	LiRCombo004.state = 0
	AddMB2
	LiThunder.state = 0
End Sub 

Sub AwardSkillShot 'Acitve KickBack
	AddScore2 500000
	DOF 455, DOFPulse ' lettre Skill
	Playsound "Vo_NiceShot"
	SkillShotLoserTimer.Enabled = False
	pDMDmessage3L "","","KICKBACK ACTIVE",1
	if UseUltraDMD = 1 then UDMD "SKILL SHOT", "KICK BACK ACTIVE", 3000
	pDMDLabelPulseImage "SkillShot",3000,0
	SkillShotState = 2
	LiMB.state = 0 'Si MB non actif
	CheckLightMB
	LiRCombo003.state = 0
	LiRCombo004.state = 0
	CanoeState(CurrentPlayer) = 5
	CheckLightCanoe
	LiThunder.state = 0
End Sub 

Sub AwardSkillShot2 'StartMission Ready
	AddScore2 500000
	DOF 455, DOFPulse ' lettre Skill
	Playsound "Vo_NiceShot"
	SkillShotLoserTimer.Enabled = False
	pDMDmessage3L "","","START Mission Ready",1
	if UseUltraDMD = 1 then UDMD "SKILL SHOT", "START MISSION READY", 3000
	pDMDLabelPulseImage "SkillShot",3000,0
	SkillShotState = 2
	LiMB.state = 0 'Si MB non actif
	CheckLightMB
	LiRCombo003.state = 0
	LiRCombo004.state = 0
	LiThunder.state = 0
	TargetRiverCount(CurrentPlayer) = 5
	CheckLightStart
End Sub 

Sub AwardSkillShot3 'ActiveRock SPIRIT RAPIDS bumpers
	AddScore2 500000
	DOF 455, DOFPulse ' lettre Skill
	Playsound "Vo_NiceShot"
	SkillShotLoserTimer.Enabled = False
	if UseUltraDMD = 1 then UDMD "SKILL SHOT", "SPIRIT RAPID ACTIVE", 3000
	pDMDLabelPulseImage "SkillShot",3000,0
	SkillShotState = 2
	LiMB.state = 0 'Si MB non actif
	CheckLightMB
	LiRCombo003.state = 0
	LiRCombo004.state = 0
	LiThunder.state = 0
	SpiritBumperTimer.Enabled = True
	StartCountTimerSpirit
	LiRock001.state=1
	LiRock002.state=1
	LiRock003.state=1
	LiRock004.state=1
End Sub 

' *********************************************************************
'                      Supporting Score Functions
' *********************************************************************

' Add points to the score AND update the score board
Sub AddScore(points)
    If Tilted Then Exit Sub

    ' add the points to the current players score variable
 '   PlayerScore(CurrentPlayer) = PlayerScore(CurrentPlayer) + points
	PlayerScore(CurrentPlayer) = PlayerScore(CurrentPlayer) + (points * PlayfieldMultiplier)

    ' you may wish to check to see if the player has gotten an extra ball by a high score
    If PlayerScore(CurrentPlayer) >= Special1 AND Special1Awarded(CurrentPlayer) = False Then
        AwardExtraBall
        Special1Awarded(CurrentPlayer) = True
    End If
    If PlayerScore(CurrentPlayer) >= Special2 AND Special2Awarded(CurrentPlayer) = False Then
        AwardExtraBall
        Special2Awarded(CurrentPlayer) = True
    End If
    If PlayerScore(CurrentPlayer) >= Special3 AND Special3Awarded(CurrentPlayer) = False Then
        AwardExtraBall
        Special3Awarded(CurrentPlayer) = True
    End If
End Sub

Sub AddScore2(points)
	PlayerScore(CurrentPlayer) = PlayerScore(CurrentPlayer) + points
End Sub
' Add bonus to the bonuspoints AND update the score board
Sub AddBonus(points) 'not used in this table, since there are many different bonus items.
    If(Tilted = False) Then
        ' add the bonus to the current players bonus variable
        BonusPoints(CurrentPlayer) = BonusPoints(CurrentPlayer) + points
    End if
End Sub

Sub AwardExtraBall()
    ExtraBallsAwards(CurrentPlayer) = ExtraBallsAwards(CurrentPlayer) + 1
	PlaySound SoundFXDOF("knocker_1", 122, DOFPulse, DOFKnocker)
	pDMDmessage2L "EXTRABALL","",1
	if UseUltraDMD = 1 then UDMD "EXTRABALL", "", 3000
	DOF 451, DOFPulse
'	PuPEvent 835
'	LiExtra.state = 1 
'    LightShootAgain.State = 1
    LightEffect 2
End Sub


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


'********************************************************************************************
' FlashPrims : Supporte plusieurs primitives simultanément via un tableau dynamique
' FinalState : 0 = Éteint (BlendDisableLighting = 0)
'              1 = Allumé (BlendDisableLighting = 2)
'              2 = Retour à l'état précédent
'********************************************************************************************
Dim FlashPrimsList()
Dim FlashPrimsCount
FlashPrimsCount = 0

Sub FlashPrims(MyPrim, TotalPeriod, BlinkPeriod, FinalState)
    Dim steps
    
    MyPrim.Visible = True
    
    If FinalState = 2 Then
        If MyPrim.BlendDisableLighting >= 2 Then FinalState = 1 Else FinalState = 0
    End If
    
    steps = Int(TotalPeriod / BlinkPeriod + 0.5)
    
    ' Stocke les infos dans UserValue de la primitive
    MyPrim.UserValue = steps * 10 + FinalState
    
    ' Ajoute la primitive dans notre liste d'animation si elle n'y est pas déjà
    Dim i, exists
    exists = False
    For i = 0 To FlashPrimsCount - 1
        If FlashPrimsList(i) Is MyPrim Then
            exists = True
            Exit For
        End If
    Next
    
    If Not exists Then
        ReDim Preserve FlashPrimsList(FlashPrimsCount)
        Set FlashPrimsList(FlashPrimsCount) = MyPrim
        FlashPrimsCount = FlashPrimsCount + 1
    End If
    
    ' Active le timer (ajuster l'intervalle si besoin)
    PrimFlashTimer.Interval = BlinkPeriod
    PrimFlashTimer.Enabled = True
End Sub

Sub PrimFlashTimer_Timer()
    Dim i, prim, tmp, steps, fstate
    
    If FlashPrimsCount = 0 Then
        PrimFlashTimer.Enabled = False
        Exit Sub
    End If
    
    ' Parcourt uniquement les primitives enregistrées
    For i = FlashPrimsCount - 1 To 0 Step -1
        Set prim = FlashPrimsList(i)
        tmp = prim.UserValue
        
        If tmp > 0 Then
            fstate = tmp Mod 10
            steps = (tmp \ 10) - 1
            
            If steps <= 0 Then
                ' Fin du clignotement pour cette primitive
                If fstate = 1 Then 
                    prim.BlendDisableLighting = 2 
                Else 
                    prim.BlendDisableLighting = 0 
                End If
                prim.UserValue = 0
                
                ' Retire la primitive du tableau
                RemovePrimAt i
            Else
                ' Alternance
                If (steps Mod 2) = 1 Then
                    prim.BlendDisableLighting = 2
                Else
                    prim.BlendDisableLighting = 0
                End If
                prim.UserValue = steps * 10 + fstate
            End If
        Else
            RemovePrimAt i
        End If
    Next
    
    If FlashPrimsCount = 0 Then PrimFlashTimer.Enabled = False
End Sub

' Procédure utilitaire pour nettoyer le tableau
Sub RemovePrimAt(index)
    Dim j
    For j = index To FlashPrimsCount - 2
        Set FlashPrimsList(j) = FlashPrimsList(j + 1)
    Next
    FlashPrimsCount = FlashPrimsCount - 1
    If FlashPrimsCount > 0 Then
        ReDim Preserve FlashPrimsList(FlashPrimsCount - 1)
    Else
        Erase FlashPrimsList
    End If
End Sub
' ********************************
'   Table info & Attract Mode
' ********************************

Sub StartLightSeq()
    'lights sequences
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

'***********************************************************************
' *********************************************************************
'                     Table Specific Script Starts Here
' *********************************************************************
'***********************************************************************

' droptargets, animations, etc
Sub VPObjects_Init
End Sub

' tables variables and Mode init
'Dim HoleBonus, BumperBonus, ALLRampBonus, RampBonus1, RampBonus2, RampBonus3, MulitballBonus, TargetBonus    
Dim JackpotsBonus, RaiderBonus, CroftBonus, RelicsBonus, ArtefactsBonus

Sub Game_Init() 'called at the start of a new game
	playclear pBackglass
    Dim i, j
    ChangeSong
	ResetEvents
'	TargetBonus = 0
	'bumperHits = 100
'	BumperBonus = 0
'	MulitballBonus = 0
	'BallInHole = 0
    TurnOffPlayfieldLights()
End Sub

Sub StopEndOfBallMode()     'this sub is called after the last ball is drained
End Sub

Sub ResetNewBallVariables() 'reset variables for a new ball or player
Dim i
TargetBonus = 0
bBallSaverReady = True
End Sub

Sub ResetNewBallLights()    'turn on or off the needed lights before a new ball is released
	gi1.state = 1
	gi2.state = 1
	gi3.state = 1
	gi4.state = 1
End Sub

Sub TurnOffPlayfieldLights()
    Dim a
    For each a in aLights
        a.State = 0
    Next
End Sub

' *********************************************************************
'                        Table Object Hit Events
'
' Any target hit Sub should do something like this:
' - play a sound
' - do some physical movement
' - add a score, bonus
' - check some variables/Mode this trigger is a member of
' - set the "LastSwitchHit" variable in case it is needed later
' *********************************************************************


'****************************************************************
'	ZSLG: Slingshots
'****************************************************************

' RStep and LStep are the variables that increment the animation
Dim RStep, LStep

Sub RightSlingShot_Slingshot
	PlaySoundAt SoundFXDOF("Sling_L", 104, DOFPulse, DOFcontactors), Sling1
    DOF 111, DOFPulse
	Addscore 520
	RS.VelocityCorrect(ActiveBall)
	If TomahawkSpinRTimer.Enabled = True Then Addscore2 100000 : EndTomahawkR  : Playsound "Fx_BonusC2": pDMDmessage2L "Tomahawk ","Women 100 k",1
	If bMultiBallMode = False Then
		SlingCount(CurrentPlayer) = SlingCount(CurrentPlayer) + 1
		If SlingCount(CurrentPlayer) = 10 Then MBLock_Sav(CurrentPlayer) = MBLock_Sav(CurrentPlayer) + 1
		CheckLightMB
	End If
	FlashForMs F1A004, 500, 250, 0
	RSling1.Visible = 1
	Sling1.TransY =  - 20   'Sling Metal Bracket
	RStep = 0
	RightSlingShot.TimerEnabled = 1
	RightSlingShot.TimerInterval = 10
	'   vpmTimer.PulseSw 52	'Slingshot Rom Switch
	RandomSoundSlingshotRight Sling1
End Sub

Sub RightSlingShot_Timer
	Select Case RStep
		Case 3
			RSLing1.Visible = 0
			RSLing2.Visible = 1
			Sling1.TransY =  - 10
		Case 4
			RSLing2.Visible = 0
			Sling1.TransY = 0
			RightSlingShot.TimerEnabled = 0
	End Select
	RStep = RStep + 1
End Sub

Sub LeftSlingShot_Slingshot
	PlaySoundAt SoundFXDOF("Sling_R", 103, DOFPulse, DOFcontactors), Sling2
    DOF 110, DOFPulse
	Addscore 520
	LS.VelocityCorrect(ActiveBall)
	If TomahawkSpinLTimer.Enabled = True Then Addscore2 100000 : EndTomahawkL : Playsound "Fx_BonusC2" : pDMDmessage2L "Tomahawk ","Men 100 k",1
	If bMultiBallMode = False Then
		SlingCount(CurrentPlayer) = SlingCount(CurrentPlayer) + 1
		If SlingCount(CurrentPlayer) = 10 Then MBLock_Sav(CurrentPlayer) = MBLock_Sav(CurrentPlayer) + 1
		CheckLightMB
	End If
'	FlashForMs F1A001, 1000, 50, 0
	FlashForMs F1A001, 500, 250, 0
	LSling1.Visible = 1
	Sling2.TransY =  - 20   'Sling Metal Bracket
	LStep = 0
	LeftSlingShot.TimerEnabled = 1
	LeftSlingShot.TimerInterval = 10
	'   vpmTimer.PulseSw 51	'Slingshot Rom Switch
	RandomSoundSlingshotLeft Sling2
End Sub

Sub LeftSlingShot_Timer
	Select Case LStep
		Case 3
			LSLing1.Visible = 0
			LSLing2.Visible = 1
			Sling2.TransY =  - 10
		Case 4
			LSLing2.Visible = 0
			Sling2.TransY = 0
			LeftSlingShot.TimerEnabled = 0
	End Select
	LStep = LStep + 1
End Sub

Sub TestSlingShot_Slingshot
	TS.VelocityCorrect(ActiveBall)
End Sub

'**************************
'Flupper bumpers
'**************************

Dim DayNightAdjust , DNA30, DNA45, DNA90
If NightDay < 10 Then
	DNA30 = 0 : DNA45 = (NightDay-10)/20 : DNA90 = 0 : DayNightAdjust = 0.4
Else
	DNA30 = (NightDay-10)/30 : DNA45 = (NightDay-10)/45 : DNA90 = (NightDay-10)/90 : DayNightAdjust = NightDay/25
End If

Dim FlBumperFadeActual(6), FlBumperFadeTarget(6), FlBumperColor(6), FlBumperTop(6), FlBumperSmallLight(6), Flbumperbiglight(6)
Dim FlBumperDisk(6), FlBumperBase(6), FlBumperBulb(6), FlBumperscrews(6), FlBumperActive(6), FlBumperHighlight(6)
Dim cnt : For cnt = 1 to 6 : FlBumperActive(cnt) = False : Next

' colors available are red, white, blue, orange, yellow, green, purple and blacklight

FlInitBumper 1, "red"
FlInitBumper 2, "red"
FlInitBumper 3, "red"

' ### uncomment the statement below to change the color for all bumpers ###
' Dim ind : For ind = 1 to 5 : FlInitBumper ind, "green" : next

Sub FlInitBumper(nr, col)
	FlBumperActive(nr) = True
	' store all objects in an array for use in FlFadeBumper subroutine
	FlBumperFadeActual(nr) = 1 : FlBumperFadeTarget(nr) = 1.1: FlBumperColor(nr) = col
	Set FlBumperTop(nr) = Eval("bumpertop" & nr) : FlBumperTop(nr).material = "bumpertopmat" & nr
	Set FlBumperSmallLight(nr) = Eval("bumpersmalllight" & nr) : Set Flbumperbiglight(nr) = Eval("bumperbiglight" & nr)
	Set FlBumperDisk(nr) = Eval("bumperdisk" & nr) : Set FlBumperBase(nr) = Eval("bumperbase" & nr)
	Set FlBumperBulb(nr) = Eval("bumperbulb" & nr) : FlBumperBulb(nr).material = "bumperbulbmat" & nr
	Set FlBumperscrews(nr) = Eval("bumperscrews" & nr): FlBumperscrews(nr).material = "bumperscrew" & col
	Set FlBumperHighlight(nr) = Eval("bumperhighlight" & nr)
	' set the color for the two VPX lights
	select case col
		Case "red"
			FlBumperSmallLight(nr).color = RGB(255,4,0) : FlBumperSmallLight(nr).colorfull = RGB(255,24,0)
			FlBumperBigLight(nr).color = RGB(255,32,0) : FlBumperBigLight(nr).colorfull = RGB(255,32,0)
			FlBumperHighlight(nr).color = RGB(64,255,0)
			FlBumperSmallLight(nr).BulbModulateVsAdd = 0.98
			FlBumperSmallLight(nr).TransmissionScale = 0
		Case "blue"
			FlBumperBigLight(nr).color = RGB(32,80,255) : FlBumperBigLight(nr).colorfull = RGB(32,80,255)
			FlBumperSmallLight(nr).color = RGB(0,80,255) : FlBumperSmallLight(nr).colorfull = RGB(0,80,255)
			FlBumperSmallLight(nr).TransmissionScale = 0 : MaterialColor "bumpertopmat" & nr, RGB(8,120,255)
			FlBumperHighlight(nr).color = RGB(255,16,8)
			FlBumperSmallLight(nr).BulbModulateVsAdd = 1
		Case "green"
			FlBumperSmallLight(nr).color = RGB(8,255,8) : FlBumperSmallLight(nr).colorfull = RGB(8,255,8)
			FlBumperBigLight(nr).color = RGB(32,255,32) : FlBumperBigLight(nr).colorfull = RGB(32,255,32)
			FlBumperHighlight(nr).color = RGB(255,32,255) : MaterialColor "bumpertopmat" & nr, RGB(16,255,16) 
			FlBumperSmallLight(nr).TransmissionScale = 0.005
			FlBumperSmallLight(nr).BulbModulateVsAdd = 1
		Case "orange"
			FlBumperHighlight(nr).color = RGB(255,130,255)
			FlBumperSmallLight(nr).BulbModulateVsAdd = 1 
			FlBumperSmallLight(nr).TransmissionScale = 0
			FlBumperSmallLight(nr).color = RGB(255,130,0) : FlBumperSmallLight(nr).colorfull = RGB (255,90,0)
			FlBumperBigLight(nr).color = RGB(255,190,8) : FlBumperBigLight(nr).colorfull = RGB(255,190,8)
		Case "white"
			FlBumperBigLight(nr).color = RGB(255,230,190) : FlBumperBigLight(nr).colorfull = RGB(255,230,190)
			FlBumperHighlight(nr).color = RGB(255,180,100) : 
			FlBumperSmallLight(nr).TransmissionScale = 0
			FlBumperSmallLight(nr).BulbModulateVsAdd = 0.99
		Case "blacklight"
			FlBumperBigLight(nr).color = RGB(32,32,255) : FlBumperBigLight(nr).colorfull = RGB(32,32,255)
			FlBumperHighlight(nr).color = RGB(48,8,255) : 
			FlBumperSmallLight(nr).TransmissionScale = 0
			FlBumperSmallLight(nr).BulbModulateVsAdd = 1
		Case "yellow"
			FlBumperSmallLight(nr).color = RGB(255,230,4) : FlBumperSmallLight(nr).colorfull = RGB(255,230,4)
			FlBumperBigLight(nr).color = RGB(255,240,50) : FlBumperBigLight(nr).colorfull = RGB(255,240,50)
			FlBumperHighlight(nr).color = RGB(255,255,220)
			FlBumperSmallLight(nr).BulbModulateVsAdd = 1 
			FlBumperSmallLight(nr).TransmissionScale = 0
		Case "purple"
			FlBumperBigLight(nr).color = RGB(80,32,255) : FlBumperBigLight(nr).colorfull = RGB(80,32,255)
			FlBumperSmallLight(nr).color = RGB(80,32,255) : FlBumperSmallLight(nr).colorfull = RGB(80,32,255)
			FlBumperSmallLight(nr).TransmissionScale = 0 : 
			FlBumperHighlight(nr).color = RGB(32,64,255)
			FlBumperSmallLight(nr).BulbModulateVsAdd = 1
	end select
End Sub

Sub FlFadeBumper(nr, Z)
	FlBumperBase(nr).BlendDisableLighting = 0.5 * DayNightAdjust
'	UpdateMaterial(string, float wrapLighting, float roughness, float glossyImageLerp, float thickness, float edge, float edgeAlpha, float opacity,
'               OLE_COLOR base, OLE_COLOR glossy, OLE_COLOR clearcoat, VARIANT_BOOL isMetal, VARIANT_BOOL opacityActive,
'               float elasticity, float elasticityFalloff, float friction, float scatterAngle) - updates all parameters of a material
	FlBumperDisk(nr).BlendDisableLighting = (0.5 - Z * 0.3 )* DayNightAdjust	

	select case FlBumperColor(nr)

		Case "blue" :
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1-Z, 1-Z, 1-Z, 0.9999, RGB(38-24*Z,130 - 98*Z,255), RGB(255,255,255), RGB(32,32,32), false, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 20  + 500 * Z / (0.5 + DNA30)
			FlBumperTop(nr).BlendDisableLighting = 3 * DayNightAdjust + 50 * Z
			FlBumperBulb(nr).BlendDisableLighting = 12 * DayNightAdjust + 5000 * (0.03 * Z +0.97 * Z^3)
			Flbumperbiglight(nr).intensity = 45 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 10000 * (Z^3) / (0.5 + DNA90)

		Case "green"	
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1-Z, 1-Z, 1-Z, 0.9999, RGB(16 + 16 * sin(Z*3.14),255,16 + 16 * sin(Z*3.14)), RGB(255,255,255), RGB(32,32,32), false, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 10 + 150 * Z / (1 + DNA30)
			FlBumperTop(nr).BlendDisableLighting = 2 * DayNightAdjust + 20 * Z
			FlBumperBulb(nr).BlendDisableLighting = 7 * DayNightAdjust + 6000 * (0.03 * Z +0.97 * Z^10)
			Flbumperbiglight(nr).intensity = 20 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 6000 * (Z^3) / (1 + DNA90)
		
		Case "red" 
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1-Z, 1-Z, 1-Z, 0.9999, RGB(255, 16 - 11*Z + 16 * sin(Z*3.14),0), RGB(255,255,255), RGB(32,32,32), false, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 17 + 100 * Z / (1 + DNA30^2)
			FlBumperTop(nr).BlendDisableLighting = 3 * DayNightAdjust + 18 * Z / (1 + DNA90)
			FlBumperBulb(nr).BlendDisableLighting = 20 * DayNightAdjust + 9000 * (0.03 * Z +0.97 * Z^10)
			Flbumperbiglight(nr).intensity = 20 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 2000 * (Z^3) / (1 + DNA90)
			MaterialColor "bumpertopmat" & nr, RGB(255,20 + Z*4,8-Z*8)
		
		Case "orange"
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1-Z, 1-Z, 1-Z, 0.9999, RGB(255, 100 - 22*z  + 16 * sin(Z*3.14),Z*32), RGB(255,255,255), RGB(32,32,32), false, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 17 + 250 * Z / (1 + DNA30^2)
			FlBumperTop(nr).BlendDisableLighting = 3 * DayNightAdjust + 50 * Z / (1 + DNA90)
			FlBumperBulb(nr).BlendDisableLighting = 15 * DayNightAdjust + 2500 * (0.03 * Z +0.97 * Z^10)
			Flbumperbiglight(nr).intensity = 20 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 4000 * (Z^3) / (1 + DNA90)
			MaterialColor "bumpertopmat" & nr, RGB(255,100 + Z*50, 0)

		Case "white"
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1-Z, 1-Z, 1-Z, 0.9999, RGB(255,230 - 100 * Z, 200 - 150 * Z), RGB(255,255,255), RGB(32,32,32), false, true, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 20 + 180 * Z / (1 + DNA30)
			FlBumperTop(nr).BlendDisableLighting = 5 * DayNightAdjust + 30 * Z
			FlBumperBulb(nr).BlendDisableLighting = 18 * DayNightAdjust + 3000 * (0.03 * Z +0.97 * Z^10)
			Flbumperbiglight(nr).intensity = 14 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 1000 * (Z^3) / (1 + DNA90)
			FlBumperSmallLight(nr).color = RGB(255,255 - 20*Z,255-65*Z) : FlBumperSmallLight(nr).colorfull = RGB(255,255 - 20*Z,255-65*Z)
			MaterialColor "bumpertopmat" & nr, RGB(255,235 - z*36,220 - Z*90)

		Case "blacklight"
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1-Z, 1-Z, 1-Z, 1, RGB(30-27*Z^0.03,30-28*Z^0.01, 255), RGB(255,255,255), RGB(32,32,32), false, true, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 20 + 900 * Z / (1 + DNA30)
			FlBumperTop(nr).BlendDisableLighting = 3 * DayNightAdjust + 60 * Z
			FlBumperBulb(nr).BlendDisableLighting = 15 * DayNightAdjust + 30000 * Z^3
			Flbumperbiglight(nr).intensity = 40 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 2000 * (Z^3) / (1 + DNA90)
			FlBumperSmallLight(nr).color = RGB(255-240*(Z^0.1),255 - 240*(Z^0.1),255) : FlBumperSmallLight(nr).colorfull = RGB(255-200*z,255 - 200*Z,255)
			MaterialColor "bumpertopmat" & nr, RGB(255-190*Z,235 - z*180,220 + 35*Z)

		Case "yellow"
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1-Z, 1-Z, 1-Z, 0.9999, RGB(255, 180 + 40*z, 48* Z), RGB(255,255,255), RGB(32,32,32), false, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 17 + 200 * Z / (1 + DNA30^2)
			FlBumperTop(nr).BlendDisableLighting = 3 * DayNightAdjust + 40 * Z / (1 + DNA90)
			FlBumperBulb(nr).BlendDisableLighting = 12 * DayNightAdjust + 2000 * (0.03 * Z +0.97 * Z^10)
			Flbumperbiglight(nr).intensity = 20 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 1000 * (Z^3) / (1 + DNA90)
			MaterialColor "bumpertopmat" & nr, RGB(255,200, 24 - 24 * z)

		Case "purple" :
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1-Z, 1-Z, 1-Z, 0.9999, RGB(128-118*Z - 32 * sin(Z*3.14), 32-26*Z ,255), RGB(255,255,255), RGB(32,32,32), false, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 15  + 200 * Z / (0.5 + DNA30) 
			FlBumperTop(nr).BlendDisableLighting = 3 * DayNightAdjust + 50 * Z
			FlBumperBulb(nr).BlendDisableLighting = 15 * DayNightAdjust + 10000 * (0.03 * Z +0.97 * Z^3)
			Flbumperbiglight(nr).intensity = 50 * Z / (1 + DNA45) 
			FlBumperHighlight(nr).opacity = 4000 * (Z^3) / (0.5 + DNA90)
			MaterialColor "bumpertopmat" & nr, RGB(128-60*Z,32,255)


	end select
End Sub

Sub BumperTimer_Timer
	dim nr
	For nr = 1 to 6
		If FlBumperFadeActual(nr) < FlBumperFadeTarget(nr) and FlBumperActive(nr)  Then
			FlBumperFadeActual(nr) = FlBumperFadeActual(nr) + (FlBumperFadeTarget(nr) - FlBumperFadeActual(nr)) * 0.8
			If FlBumperFadeActual(nr) > 0.99 Then FlBumperFadeActual(nr) = 1 : End If
			FlFadeBumper nr, FlBumperFadeActual(nr)
		End If
		If FlBumperFadeActual(nr) > FlBumperFadeTarget(nr) and FlBumperActive(nr)  Then
			FlBumperFadeActual(nr) = FlBumperFadeActual(nr) + (FlBumperFadeTarget(nr) - FlBumperFadeActual(nr)) * 0.4 / (FlBumperFadeActual(nr) + 0.1)
			If FlBumperFadeActual(nr) < 0.01 Then FlBumperFadeActual(nr) = 0 : End If
			FlFadeBumper nr, FlBumperFadeActual(nr)
		End If
	next
End Sub

'************************** 
'Bumpers 
'************************** 
Dim bumperHits

Sub Bumper1_Hit()
'	CheckBumpers
	Bonus4Count = Bonus4Count + 1
	RotateMission
	If NOT Tilted Then
		RandomSoundBumperTop Bumper1
        'PlaySoundAt SoundFXDOF("fx_bumper", 109, DOFPulse, DOFContactors), Bumper1
        PlaySoundAt SoundFXDOF("", 109, DOFPulse, DOFContactors), Bumper1
        DOF 138, DOFPulse
		GiEffect 4
		If RockState(CurrentPlayer) = 4 And SpiritBumperTimer.Enabled = True Then AddScore 200000 Else AddScore 2250
		If Mission3_State(CurrentPlayer) = 2 Then MI3Count = MI3Count + 1 : AwardMi3
		FlBumperFadeTarget(1) = 0
		bumper1.timerinterval = 100
		Bumper1.timerenabled = True
	End If
End Sub

Sub Bumper2_Hit()
'	CheckBumpers
	Bonus4Count = Bonus4Count + 1
	RotateMission
	If NOT Tilted Then
		RandomSoundBumperMiddle Bumper2
        'PlaySoundAt SoundFXDOF("fx_bumper", 107, DOFPulse, DOFContactors), Bumper2
        PlaySoundAt SoundFXDOF("", 107, DOFPulse, DOFContactors), Bumper2
        DOF 139, DOFPulse
		GiEffect 4
		If RockState(CurrentPlayer) = 4 And SpiritBumperTimer.Enabled = True  Then AddScore 200000 Else AddScore 2250
		If Mission3_State(CurrentPlayer) = 2 Then MI3Count = MI3Count + 1 : AwardMi3
		FlBumperFadeTarget(2) = 0
		bumper2.timerinterval = 100
		Bumper2.timerenabled = True
	End If
End Sub

Sub Bumper3_Hit()
'	CheckBumpers
	Bonus4Count = Bonus4Count + 1
	RotateMission
	If NOT Tilted Then
			RandomSoundBumperBottom Bumper3
        'PlaySoundAt SoundFXDOF("fx_bumper", 108, DOFPulse, DOFContactors), Bumper3
        PlaySoundAt SoundFXDOF("", 108, DOFPulse, DOFContactors), Bumper3
        DOF 140, DOFPulse
		GiEffect 4
		If RockState(CurrentPlayer) = 4 And SpiritBumperTimer.Enabled = True  Then AddScore 200000 Else AddScore 2250
		If Mission3_State(CurrentPlayer) = 2 Then MI3Count = MI3Count + 1 : AwardMi3
		FlBumperFadeTarget(3) = 0
		bumper3.timerinterval = 100
		Bumper3.timerenabled = True
	End If
End Sub

Sub Bumper1_Timer()
	FlBumperFadeTarget(1) = 1
End Sub

Sub Bumper2_Timer()
	FlBumperFadeTarget(2) = 1
End Sub

Sub Bumper3_Timer()
	FlBumperFadeTarget(3) = 1
End Sub
' Bumper Bonus
' 100000 i bonus after each 100 hits

Sub CheckBumpers()
	If bumperHits <= 0 Then
	BumperBonus = BumperBonus + 1
	DMD "_", CL(1, "BUMPERS BONUS " & BumperBonus), "_", eNone, eBlink, eNone, 500, True, ""
	bumperHits = 100
	End If
End Sub

Sub ResetBumpers()
    bumperHits = 100
End Sub


'' ###################################
'' ###### copy script until here #####
'' ###################################

'*****************
'Gates
'*****************
sub Gate_Hit()
End Sub

'*****************
'Kickers
'*****************
Dim PFupActive
Sub ActivePFup
	If PFupActive = False Then 
		PFupActive = True
		FlashPrims PFupPlateauPrim2, 500, 50, 1
		PFupPlateauPrim.visible = 0
		If BorderFlipMulticolor >= 1 Then	
			GlowBatLightLeft2.state = 1
			GlowBatLightRight2.state = 1
			FlipperULSh001.visible = 0
			FlipperURSh.visible = 0
			FlashPrims glowbatleft2, 500, 50, 1
			FlashPrims glowbatright2, 500, 50, 1
			LFLogo002.visible=0 
			RFLogo001.visible=0
		End If 
	End If 
End Sub 

Sub EndPFupActive
	PFupActive = False
	FlashPrims PFupPlateauPrim2, 200, 50, 0
	PFupPlateauPrim.visible = 1
	If BorderFlipMulticolor >= 1 Then 	
		GlowBatLightLeft2.state = 0
		GlowBatLightRight2.state = 0
		FlipperULSh001.visible = 1
		FlipperURSh.visible = 1
'		FlashPrims glowbatleft2, 200, 50, 0
'		FlashPrims glowbatright2, 200, 50, 0
		glowbatleft2.visible=0 
		glowbatright2.visible=0
		LFLogo002.visible=1 
		RFLogo001.visible=1
	End If 
End Sub 

sub kicker001_hit()
	SoundSaucerLock
	'PlaySoundAt "fx_kicker_enter", kicker003
	ActivePFup
	If SkillShotState = 1 And SkillShotLoserTimer.Enabled = True Then AwardSkillShot2
	If Mission5_State(CurrentPlayer) = 2 Then MI5Count = MI5Count + 1 : AwardMi5
	StartDropAnimation ActiveBall
'	kicker001.DestroyBall
	OpenDoors
	Playsound "Fx_MetalDoor"
	Kicker001.timerinterval = 3000
	kicker001.timerenabled = True
end Sub
Sub Kicker001_Timer()
	kicker001.DestroyBall
	Kicker007.CreateSizedBallWithMass BallSize / 2, BallMass
	kicker007.timerenabled = True
	kicker001.timerenabled = False
End Sub

sub kicker002_hit()
	FlashForMs F1A006, 1000, 50, 0
	EndPFupActive
	CheckAwardBonusNet
	playsoundat"drop", kicker002
	pDMDLabelHide "MiniGame000"
	Addscore 4510
	kicker002.kick 1, 2, -0.1
	kicker002.timerenabled = True
end Sub

sub kicker003_hit()
	FlashForMs F1A007, 1000, 50, 0
	EndPFupActive
	CheckAwardBonusNet
	playsoundat"drop", kicker003
	pDMDLabelHide "MiniGame000"
	Addscore 4510
	kicker003.kick 1, 2, -0.1
	kicker003.timerenabled = True
end Sub
sub kicker004_hit()
	FlashForMs F1A010, 1000, 50, 0
	EndPFupActive
	CheckAwardBonusNet
	playsoundat"drop", kicker004
	pDMDLabelHide "MiniGame000"
	Addscore 4510
	kicker004.kick 1, 2, -0.1
	kicker004.timerenabled = True
end Sub

Sub Trigger013_Hit()
	EndPFupActive
	pDMDLabelHide "MiniGame000"
End Sub

sub kicker005_hit()
	SoundSaucerLock
	'PlaySoundAt "fx_kicker_enter", kicker003
	Addscore 1530
	If SkillShotState = 1 And SkillShotLoserTimer.Enabled = True Then AwardSuperSkillShot
	If MBLockActive(CurrentPlayer) = True And MBLock_Sav(CurrentPlayer) = 5 Then
		MBLock_Sav(CurrentPlayer) = MBLock_Sav(CurrentPlayer) + 1
		Start_Mode_Multiball
	Else
		DMDinfoMB
	End If	
	Kicker005.timerinterval = 2000
	kicker005.timerenabled = True
end Sub
Sub Kicker005_Timer()
	SoundSaucerKick 1, Kicker005
	'PlaySoundAt "fx_kicker", kicker002
	kicker005.kick 210, 15
	kicker005.timerenabled = False
End Sub

sub kicker006_hit()
	SoundSaucerLock
	'PlaySoundAt "fx_kicker_enter", kicker003
	Addscore 4500
	If MBLockActive(CurrentPlayer) = True And (MBLock_Sav(CurrentPlayer) = 1 or MBLock_Sav(CurrentPlayer) = 3) Then
		MBLock_Sav(CurrentPlayer) = MBLock_Sav(CurrentPlayer) + 1
		AddMB1
		Kicker006.Destroyball
		EndPFupActive
		CheckLightMB
		If MBLock_Sav(CurrentPlayer) = 2 Then PlaySound "Vo_B1lock" : SlingCount(CurrentPlayer) = 0 : Addscore2 55000 : DOF 452, DOFPulse : if UseUltraDMD = 1 then UDMD "BALL 1", "LOCK", 3000
		If MBLock_Sav(CurrentPlayer) = 4 Then PlaySound "Vo_B2lock" : SlingCount(CurrentPlayer) = 0 : Addscore2 55000 : DOF 453, DOFPulse : if UseUltraDMD = 1 then UDMD "BALL 2", "LOCK", 3000
		MBLockActive(CurrentPlayer) = False
		kicker006.timerenabled = False
	Else
		DMDinfoMB
		PlaySoundBear
		BearHeadAnimation
		Kicker006.timerinterval = 2000
		kicker006.timerenabled = True
	End If
end Sub

Sub Kicker006_Timer()
'	kicker006.DestroyBall
	kicker006.kick 145, 5
'	Kicker007.CreateSizedBallWithMass BallSize / 2, BallMass
'	kicker007.timerenabled = True
	kicker006.timerenabled = False
End Sub

'sub kicker007_hit()
'	Addscore 250
'	kicker007.kick 180, 2
'	kicker007.timerenabled = False
'end Sub
Sub Kicker007_Timer()
	SoundSaucerKick 1, Kicker007
	'PlaySoundAt "fx_kicker", kicker002
	kicker007.kick 180, 2
	CloseDoors
	Playsound "Fx_MetalDoor"
	kicker007.timerenabled = False
End Sub

Sub KickBackL_Hit
	If CanoeState(CurrentPlayer) = 5 Then
	KickBackL.Kick -1, 45
	PlaySoundAt "popper", KickBackL
	Addscore 155
	pDMDmessage3L "","","KICKBACK USED",1
	DOF 133, DOFPulse
	ResetLightCanoe
	Gate001.collidable = True
	KickBackR.Enabled = False
	Else
	KickBackL.Kick 90, 1
	End If
End Sub

Sub KickBackR_Hit
	If CanoeState(CurrentPlayer) = 5 Then
	KickBackR.Kick -1, 45
	'PlaySound "fx_kicker"
	PlaySoundAt "popper", KickBackR
	Addscore 155
	pDMDmessage3L "","","KICKBACK USED",1
	DOF 132, DOFPulse
	ResetLightCanoe
'	Else	
	Gate001.collidable = True
	KickBackR.Enabled = False
	End If	
End Sub
'	Gate001.collidable = False
'***********
' Target
'***********

Sub Target001_Hit()
	AddScore 256
	PlayTargetSound
	Bonus3Count = Bonus3Count + 1
'	If LiRiver001.state=0 Then 
'		LiRiver001.state=2
'	Elseif LiRiver001.state=2 Then
	If LiRiver001.state=2 Then
		LiRiver001.state=1
		DMDinfoRIVER
		PlaySoundArrow
		TargetRiverCount(CurrentPlayer) = TargetRiverCount(CurrentPlayer) + 1
		CheckLightStart
	End If
End Sub
Sub Target002_Hit()
	AddScore 256
	PlayTargetSound
	Bonus3Count = Bonus3Count + 1
'	If LiRiver002.state=0 Then 
'		LiRiver002.state=2
'	Elseif LiRiver002.state=2 Then
	If LiRiver002.state=2 Then
		LiRiver002.state=1
		DMDinfoRIVER
		PlaySoundArrow
		TargetRiverCount(CurrentPlayer) = TargetRiverCount(CurrentPlayer) + 1
		CheckLightStart
	End If
End Sub
Sub Target003_Hit()
	AddScore 256
	PlayTargetSound
	Bonus3Count = Bonus3Count + 1
'	If LiRiver003.state=0 Then 
'		LiRiver003.state=2
'	Elseif LiRiver003.state=2 Then
	If LiRiver003.state=2 Then
		LiRiver003.state=1
		PlaySoundArrow
		DMDinfoRIVER
		TargetRiverCount(CurrentPlayer) = TargetRiverCount(CurrentPlayer) + 1
		CheckLightStart
	End If
End Sub
Sub Target004_Hit()
	AddScore 256
	PlayTargetSound
	Bonus3Count = Bonus3Count + 1
'	If LiRiver004.state=0 Then 
'		LiRiver004.state=2
'	Elseif LiRiver004.state=2 Then
	If LiRiver004.state=2 Then
		LiRiver004.state=1
		PlaySoundArrow
		DMDinfoRIVER
		TargetRiverCount(CurrentPlayer) = TargetRiverCount(CurrentPlayer) + 1
		CheckLightStart
	End If
End Sub
Sub Target005_Hit()
	AddScore 256
	PlayTargetSound
	Bonus3Count = Bonus3Count + 1
'	If LiRiver005.state=0 Then 
'		LiRiver005.state=2
'	Elseif LiRiver005.state=2 Then
	If LiRiver005.state=2 Then
		LiRiver005.state=1
		PlaySoundArrow
		DMDinfoRIVER
		TargetRiverCount(CurrentPlayer) = TargetRiverCount(CurrentPlayer) + 1
		CheckLightStart
	End If
End Sub

Sub ResetTargetRiver
	LiRiver001.state=2
	LiRiver002.state=2
	LiRiver003.state=2
	LiRiver004.state=2
	LiRiver005.state=2
	LiStart001.state=0
	LiStart002.state=0
End Sub

Sub CheckLightStart
	If TargetRiverCount(CurrentPlayer) = 0 Then
		LiRiver001.state=2
		LiRiver002.state=2
		LiRiver003.state=2
		LiRiver004.state=2
		LiRiver005.state=2
		LiStart001.state=0
		LiStart002.state=0
	Elseif TargetRiverCount(CurrentPlayer) = 1 Then
		LiRiver001.state=1
		LiRiver002.state=2
		LiRiver003.state=2
		LiRiver004.state=2
		LiRiver005.state=2
		LiStart001.state=0
		LiStart002.state=0
	Elseif TargetRiverCount(CurrentPlayer) = 2 Then
		LiRiver001.state=1
		LiRiver002.state=1
		LiRiver003.state=2
		LiRiver004.state=2
		LiRiver005.state=2
		LiStart001.state=0
		LiStart002.state=0
	Elseif TargetRiverCount(CurrentPlayer) = 3 Then
		LiRiver001.state=1
		LiRiver002.state=1
		LiRiver003.state=1
		LiRiver004.state=2
		LiRiver005.state=2
		LiStart001.state=0
		LiStart002.state=0
	Elseif TargetRiverCount(CurrentPlayer) = 4 Then
		LiRiver001.state=1
		LiRiver002.state=1
		LiRiver003.state=1
		LiRiver004.state=1
		LiRiver005.state=2
		LiStart001.state=0
		LiStart002.state=0
	Elseif TargetRiverCount(CurrentPlayer) >= 5 Then
		LiRiver001.state=1
		LiRiver002.state=1
		LiRiver003.state=1
		LiRiver004.state=1
		LiRiver005.state=1
		LiStart001.state=2
		LiStart002.state=2
		If SkillShotState = 2 Then DOF 337, DOFPulse 'Lettre RIVER
	End If 
End Sub

Sub Target006_Hit
	AddScore 320
	PlayTargetSound
	Bonus3Count = Bonus3Count + 1
	If LiStart001.state=2 Then LiStart001.state=0 : CheckStartMission
	If LiStart002.state=2 Then Playsound "Fx_Intrigue"
End Sub
Sub Target007_Hit
	AddScore 320
	PlayTargetSound
	Bonus3Count = Bonus3Count + 1
	If LiStart002.state=2 Then LiStart002.state=0 : CheckStartMission
'	If LiStart001.state=2 Then Playsound "Fx_Intrigue"
End Sub

Sub Target008_Hit
	AddScore 250
	Bonus3Count = Bonus3Count + 1
	If LiBow001.state=0 Then 
		LiBow001.state=1
		CheckBonusX
	Else 
		Playsound "fx_Target004"
	End If 
End Sub
Sub Target009_Hit
	AddScore 250
	Bonus3Count = Bonus3Count + 1
	If LiBow002.state=0 Then 
		LiBow002.state=1
		CheckBonusX
	Else 
		Playsound "fx_Target004"
	End If 
End Sub
Sub Target010_Hit
	AddScore 250
	Bonus3Count = Bonus3Count + 1
	If LiBow003.state=0 Then
		LiBow003.state=1
		CheckBonusX
	Else 
		Playsound "fx_Target004"
	End If 
End Sub

Sub ResetLightBow
	LiBow001.state=0
	LiBow002.state=0
	LiBow003.state=0
End Sub
Sub CheckBonusX
	DMDinfoBOW
	If LiBow001.state=1 And LiBow002.state=1 And LiBow002.state=1 Then 
		If BonusMultiplier = 1 Then 
			BonusMultiplier = BonusMultiplier + 1 : CheckLightBonusX
		Elseif BonusMultiplier = 2 Then 
			BonusMultiplier = BonusMultiplier + 2 : CheckLightBonusX
		Elseif BonusMultiplier = 4 Then 
			BonusMultiplier = BonusMultiplier + 2 : CheckLightBonusX
		Elseif BonusMultiplier = 6 Then 
			BonusMultiplier = BonusMultiplier + 2 : CheckLightBonusX
		Elseif BonusMultiplier = 8 Then 
			BonusMultiplier = BonusMultiplier + 2 : CheckLightBonusX
		Elseif BonusMultiplier = 10 Then 
			AddMultiball 1 : CheckLightBonusX
		End If 
		ResetLightBow
		pDMDLabelPulseImage "BonusXup",3000,0
		if UseUltraDMD = 1 then UDMD "BONUS", "MULTIPLIER", 3000
		Playsound "Fx_BonusX"
		LightEffect 2
	Else 
		PlaySoundTargetsBonus
	End If 
End Sub

Sub CheckLightBonusX
	If BonusMultiplier = 1 Then LiBonusX2.state=0 : LiBonusX4.state=0 : LiBonusX6.state=0 : LiBonusX8.state=0 : LiBonusX10.state=0
	If BonusMultiplier = 2 Then LiBonusX2.state=1 : LiBonusX4.state=0 : LiBonusX6.state=0 : LiBonusX8.state=0 : LiBonusX10.state=0  
	If BonusMultiplier = 4 Then LiBonusX2.state=1 : LiBonusX4.state=1 : LiBonusX6.state=0 : LiBonusX8.state=0 : LiBonusX10.state=0  
	If BonusMultiplier = 6 Then LiBonusX2.state=1 : LiBonusX4.state=1 : LiBonusX6.state=1 : LiBonusX8.state=0 : LiBonusX10.state=0  
	If BonusMultiplier = 8 Then LiBonusX2.state=1 : LiBonusX4.state=1 : LiBonusX6.state=1 : LiBonusX8.state=1 : LiBonusX10.state=0  
	If BonusMultiplier = 10 Then LiBonusX2.state=1 : LiBonusX4.state=1 : LiBonusX6.state=1 : LiBonusX8.state=1 : LiBonusX10.state=1  
End Sub 

Sub Target011_Hit()
	Addscore 6530
	PlayTargetSound
	Bonus3Count = Bonus3Count + 1
	If LiNet001.state=0 Then
		DMDinfoNET
		LiNet001.state=2
	Elseif LiNet001.state=2 Then
		LiNet001.state=1
		PlaySoundArrow
		CkeckBonusNet
	End If
End Sub
Sub Target012_Hit()
	Addscore 6530
	PlayTargetSound
	Bonus3Count = Bonus3Count + 1
	If LiNet002.state=0 Then
		DMDinfoNET
		LiNet002.state=2
	Elseif LiNet002.state=2 Then
		LiNet002.state=1
		PlaySoundArrow
		CkeckBonusNet
	End If
End Sub
Sub CkeckBonusNet
	If LiNet001.state=1 And LiNet002.state=1 Then 
		If BonusNet(CurrentPlayer) = 0 Then BonusNet(CurrentPlayer) = 1 : CheckLightNet
		If BonusNet(CurrentPlayer) = 2 Then BonusNet(CurrentPlayer) = 3 : CheckLightNet
		If BonusNet(CurrentPlayer) = 4 Then BonusNet(CurrentPlayer) = 5 : CheckLightNet
		If BonusNet(CurrentPlayer) = 6 Then CheckLightNet
	End If 
End Sub
Sub CheckLightNet
	If BonusNet(CurrentPlayer) = 0 or BonusNet(CurrentPlayer) = 2 or BonusNet(CurrentPlayer) = 4 or BonusNet(CurrentPlayer) = 6 Then LiNet001.state=0 : LiNet002.state=0 : LiCapZize001.state=0 : LiCapZize002.state=0 : LiCapZize003.state=0 : LiWaterCombo.state=0
	If BonusNet(CurrentPlayer) = 1 or BonusNet(CurrentPlayer) = 3 Then LiNet001.state=1 : LiNet002.state=1 : LiCapZize001.state=2 : LiCapZize002.state=2 : LiCapZize003.state=2 : LiWaterCombo.state=0
	If BonusNet(CurrentPlayer) = 5 Then LiNet001.state=1 : LiNet002.state=1 : LiCapZize001.state=0 : LiCapZize002.state=0 : LiCapZize003.state=0 : LiWaterCombo.state=2
End Sub
Sub ResetLightNet
	BonusNet(CurrentPlayer) = 0
	LiNet001.state=0
	LiNet002.state=0
	LiCapZize001.state=0
	LiCapZize002.state=0
	LiCapZize003.state=0
	LiWaterCombo.state=0
End Sub

Sub CheckAwardBonusNet
	If LiCapZize001.state=2 And LiCapZize002.state=2 And LiCapZize003.state=2 Then
		If BonusNet(CurrentPlayer) = 1 Then pDMDLabelPulseImage "NetBonus1M",3000,0 : BonusNet(CurrentPlayer) = 2 : Addscore2 1000000 : Playsound "Fx_BonusC3" : if UseUltraDMD = 1 then UDMD "NET BONUS", "1 M", 3000
		If BonusNet(CurrentPlayer) = 3 Then pDMDLabelPulseImage "NetBonus1M",3000,0 : BonusNet(CurrentPlayer) = 4 : Addscore2 1000000 : Playsound "Fx_BonusC3" : if UseUltraDMD = 1 then UDMD "NET BONUS", "1 M", 3000
	CheckLightNet
	End If
End Sub
Sub CheckAwardBonusNet2
	If LiWaterCombo.state=2 And BonusNet(CurrentPlayer) = 5 Then
		BonusNet(CurrentPlayer) = 6
		Addscore2 3000000
		pDMDLabelPulseImage "NetBonus3M",3000,0
		Playsound "Fx_BonusC4"
		if UseUltraDMD = 1 then UDMD "WATER BONUS", "3 M", 3000
		ResetLightNet
	End If
End Sub

Sub Target013_Hit()
	AddScore 1750
	PlayTargetSound
	Bonus3Count = Bonus3Count + 1
	If MiniGameSUN(CurrentPlayer) = 1 Then
		If LiSun001.state = 2 Then LiSun001.state = 1 : TargetSunCount(CurrentPlayer) = TargetSunCount(CurrentPlayer) + 1 : AwardMinigameSUN : PlaySoundArrow
	End If 
End Sub
Sub Target014_Hit()
	AddScore 1750
	PlayTargetSound
	Bonus3Count = Bonus3Count + 1
	If MiniGameSUN(CurrentPlayer) = 1 Then
		If LiSun002.state = 2 Then LiSun002.state = 1 : TargetSunCount(CurrentPlayer) = TargetSunCount(CurrentPlayer) + 1 : AwardMinigameSUN : PlaySoundArrow
	End If
End Sub
Sub Target015_Hit()
	AddScore 1750
	PlayTargetSound
	Bonus3Count = Bonus3Count + 1
	If MiniGameSUN(CurrentPlayer) = 1 Then
		If LiSun003.state = 2 Then LiSun003.state = 1 : TargetSunCount(CurrentPlayer) = TargetSunCount(CurrentPlayer) + 1 : AwardMinigameSUN : PlaySoundArrow
	End If
End Sub
'*****************
'Spinner
'*****************
Sub Spinner003_Spin 'spinner PF UP MOON
	soundspinner Spinner003
    If Tilted Then Exit Sub
	AddScore 150
	If MiniGameMOON(CurrentPlayer) = 1 Then SpinUPCount = SpinUPCount + 1  : AwardMinigameMOON
End Sub
Sub Spinner002_Spin 'spinner L
	soundspinner Spinner002
    If Tilted Then Exit Sub
	AddScore 350
	If Mission2_State(CurrentPlayer) = 2 Then MI2Count = MI2Count + 1 : AwardMi2
	If SpinLeftCount = 10 Then DMDinfoTOMAHAWK
	If SpinLeftCount < 30 Then SpinLeftCount = SpinLeftCount + 1
	If SpinLeftCount = 30 Then SpinLeftCount = SpinLeftCount + 1 : StartTomahawkL : FlashForMs F1A002, 1000, 50, 0 : pDMDmessage3L "","","Bonus Sling L Actived ",1
End Sub

Sub Spinner001_Spin 'spinner R
	Soundspinner Spinner001
    If Tilted Then Exit Sub
	AddScore 350
	If Mission2_State(CurrentPlayer) = 2 Then MI2Count = MI2Count + 1 : AwardMi2
	If SpinRightCount = 10 Then DMDinfoTOMAHAWK
	If SpinRightCount < 30 Then SpinRightCount = SpinRightCount + 1
	If SpinRightCount = 30 Then SpinRightCount = SpinRightCount + 1 : StartTomahawkR : FlashForMs F1A003, 1000, 50, 0 : pDMDmessage3L "","","Bonus Sling R Actived ",1
End Sub


Dim CountTimerTHRValue, CountTimerTHLValue

Sub CountTHRValueTimer_Timer()
	CountTimerTHRValue = CountTimerTHRValue - 1
	puPlayer.LabelSet pDMD,"CountTimerTHR","" & FormatNumber(CountTimerTHRValue, 0),1,""
End Sub 
Sub StartCountTimerTHR
	CountTimerTHRValue = 40
	CountTHRValueTimer.Enabled = True
	pDMDLabelShow "TimerTHR"
	puPlayer.LabelSet pDMD,"CountTimerTHR","" & FormatNumber(CountTimerTHRValue, 0),1,""
End Sub
Sub EndCountTimerTHR
	CountTimerTHRValue = 0
	CountTHRValueTimer.Enabled = False
	pDMDLabelHide "TimerTHR"
	puPlayer.LabelSet pDMD,"CountTimerTHR","" & FormatNumber(CountTimerTHRValue, 0),0,""
End Sub

Sub CountTHLValueTimer_Timer()
	CountTimerTHLValue = CountTimerTHLValue - 1
	puPlayer.LabelSet pDMD,"CountTimerTHL","" & FormatNumber(CountTimerTHLValue, 0),1,""
End Sub 
Sub StartCountTimerTHL
	CountTimerTHLValue = 40
	CountTHLValueTimer.Enabled = True
	pDMDLabelShow "TimerTHL"
	puPlayer.LabelSet pDMD,"CountTimerTHL","" & FormatNumber(CountTimerTHLValue, 0),1,""
End Sub
Sub EndCountTimerTHL
	CountTimerTHLValue = 0
	CountTHLValueTimer.Enabled = False
	pDMDLabelHide "TimerTHL"
	puPlayer.LabelSet pDMD,"CountTimerTHL","" & FormatNumber(CountTimerTHLValue, 0),0,""
End Sub

Sub StartTomahawkL
	Bonus6Count = Bonus6Count + 1
	StartCountTimerTHL
	AddScore 15000
	gi1.state = 2
	gi2.state = 2
	TomahawkSpinLTimer.Enabled = True
	pDMDmessage3L "","","Go Slingshot Left",1
'	Playsound "Vo_TomahawkStart"
End Sub
Sub StartTomahawkR
	Bonus6Count = Bonus6Count + 1
	StartCountTimerTHR
	AddScore 15000
	gi3.state = 2
	gi4.state = 2
	TomahawkSpinRTimer.Enabled = True
	pDMDmessage3L "","","Go Slingshot Right",1
'	Playsound "Vo_TomahawkStart"
End Sub

Sub EndTomahawkL
	EndCountTimerTHL
	SpinLeftCount = 0
	gi1.state = 1
	gi2.state = 1
	TomahawkSpinLTimer.Enabled = False
End Sub
Sub EndTomahawkR
	EndCountTimerTHR
	gi3.state = 1
	gi4.state = 1
	SpinRightCount = 0
	TomahawkSpinRTimer.Enabled = False
End Sub

Sub TomahawkSpinLTimer_Timer()
	EndTomahawkL
End Sub
Sub TomahawkSpinRTimer_Timer()
	EndTomahawkR
End Sub
'*****************
'Triggers
'*****************
Sub StartRapidCombo
	If bMultiBallMode = False Then
		LiRCombo001.state = 2
		LiRCombo002.state = 2
		LiRCombo003.state = 2
		LiRCombo004.state = 2
		LiRCombo005.state = 2
		LiRCombo006.state = 2
		RapidComboTimer.Enabled = True
	End If
End Sub
Sub ResetRapidCombo
	RapidComboCount = 0
	If Mission2_State(CurrentPlayer) = 2 Then 
		LiRCombo001.state = 2
		LiRCombo006.state = 2
	Else 
		LiRCombo001.state = 0
		LiRCombo006.state = 0
	End If 
	If Mission4_State(CurrentPlayer) = 2 Then 
		If MI4LCount < 5 Then LiRCombo002.state = 2 Else LiRCombo002.state = 0
		If MI4RCount < 5 Then LiRCombo005.state = 2 Else LiRCombo005.state = 0
	Else 
		LiRCombo002.state = 0
		LiRCombo005.state = 0
	End If 
	LiRCombo003.state = 0
	If Mission1_State(CurrentPlayer) = 2 Then LiRCombo004.state = 2 Else LiRCombo004.state = 0
	RapidComboTimer.Enabled = False
End Sub
Sub RapidComboTimer_Timer()
	ResetRapidCombo
End Sub 
Sub CheckAwardRapidCombo
	If bMultiBallMode = False Then 
		If RapidComboTimer.Enabled = False And bMultiBallMode = False Then 'And MissionActive = False Then 
			StartRapidCombo
		Elseif RapidComboTimer.Enabled = True And bMultiBallMode = False Then
			RapidComboTimer.Enabled = False
			RapidComboCount = RapidComboCount + 1
			If RapidComboCount = 1 Then AddScore 1000000 : Bonus5Count = Bonus5Count + 1 : pDMDLabelPulseImage "Combo001",2000,0 : Playsound "Vo_Combo" : RapidComboTimer.Enabled = True : if UseUltraDMD = 1 then UDMD "COMBO", "1 M", 3000
			If RapidComboCount = 2 Then AddScore 2000000 : Bonus5Count = Bonus5Count + 1 : pDMDLabelPulseImage "Combo002",2000,0 : Playsound "Vo_DoubleCombo" : RapidComboTimer.Enabled = True : if UseUltraDMD = 1 then UDMD "DOUBLE COMBO", "2 M", 3000
			If RapidComboCount = 3 Then AddScore 3000000 : Bonus5Count = Bonus5Count + 1 : pDMDLabelPulseImage "Combo003",2000,0 : Playsound "Vo_TripleCombo" : RapidComboTimer.Enabled = True : if UseUltraDMD = 1 then UDMD "TRIPLE COMBO", "3 M", 3000
			If RapidComboCount = 4 Then AddScore 5000000 : Bonus5Count = Bonus5Count + 1 : pDMDLabelPulseImage "Combo005",2000,0 : Playsound "Vo_SuperCombo" : ResetRapidCombo :if UseUltraDMD = 1 then UDMD "SUPER COMBO", "5 M", 3000
		End If 
	Else
		If JackpotMB < 5 Then
			RapidComboTimer.Enabled = False
			RapidComboCount = 0
		Else
			StartRapidCombo
		End If
	End If
End Sub 

Sub TLaneLeft_Hit()
	DOF 480, DOFPulse 'effet
	TLaneLeftTimer.Enabled = True
End Sub 
Sub TLaneRight_Hit()
	DOF 481, DOFPulse 'effet
	TLaneRightTimer.Enabled = True
End Sub
Sub TLaneLeftTimer_Timer()
	TLaneLeftTimer.Enabled = False
End Sub
Sub TLaneRightTimer_Timer()
	TLaneRightTimer.Enabled = False
End Sub

Sub Trigger004_hit() 'LeftLane
	If TLaneLeftTimer.Enabled = True Then
		Bonus2Count = Bonus2Count + 1
		CheckAwardRapidCombo
		If bMultiBallMode = True And LiRCombo006.state = 2 Then LiRCombo006.state = 0 : JackpotMB = JackpotMB + 1 : AwardJackpotMB
		If Flow1State(CurrentPlayer) < 2 Then 
			DMDinfoFLOW
			If LiFlow001.state = 2 Then DOF 339, DOFPulse 'lettre F
			Flow1State(CurrentPlayer) = Flow1State(CurrentPlayer) + 1
			StartFlowTotem
		End If 
		TLaneLeftTimer.Enabled = False
	End If 
End Sub
Sub Trigger005_hit() 'RightLane
	If TLaneRightTimer.Enabled = True Then 
		Bonus2Count = Bonus2Count + 1
		CheckAwardRapidCombo
		If bMultiBallMode = True And LiRCombo001.state = 2 Then LiRCombo001.state = 0 : JackpotMB = JackpotMB + 1 : AwardJackpotMB
		If Flow4State(CurrentPlayer) < 2 Then 
			DMDinfoFLOW
			If LiFlow004.state = 2 Then DOF 342, DOFPulse 'lettre w
			Flow4State(CurrentPlayer) = Flow4State(CurrentPlayer) + 1
			StartFlowTotem
		End If 
		TLaneRightTimer.Enabled = False
	End If 
End Sub
Sub Trigger002_hit() 'RampL
	CheckAwardRapidCombo
	Bonus1Count = Bonus1Count + 1
	If Mission4_State(CurrentPlayer) = 2 Then MI4LCount = MI4LCount + 1 : AwardMi4
	If bMultiBallMode = True And LiRCombo002.state = 2 Then LiRCombo002.state = 0 : JackpotMB = JackpotMB + 1 : AwardJackpotMB
	If Flow2State(CurrentPlayer) < 2 Then 
		DMDinfoFLOW
		If LiFlow002.state = 2 Then DOF 340, DOFPulse 'lettre L
		Flow2State(CurrentPlayer) = Flow2State(CurrentPlayer) + 1
		StartFlowTotem
	End If
End Sub
Sub Trigger003_hit() 'RampR Enter
	TRampLTimer.Enabled = True
End Sub
Sub TRampLTimer_Timer()
	TRampLTimer.Enabled = False
End Sub
Sub Trigger007_hit() 'RampR
	If TRampLTimer.Enabled = True Then
		CheckAwardRapidCombo
		Bonus1Count = Bonus1Count + 1
		If Mission4_State(CurrentPlayer) = 2 Then MI4RCount = MI4RCount + 1 : AwardMi4
		If bMultiBallMode = True And LiRCombo005.state = 2 Then LiRCombo005.state = 0 : JackpotMB = JackpotMB + 1 : AwardJackpotMB
		If Flow3State(CurrentPlayer) < 2 Then 
			DMDinfoFLOW
			If LiFlow003.state = 2 Then DOF 341, DOFPulse 'lettre O
			Flow3State(CurrentPlayer) = Flow3State(CurrentPlayer) + 1
			StartFlowTotem
		End If 
		TRampLTimer.Enabled = False
	End If 
End Sub

Sub Trigger008_Hit()
	Addscore 1550
	DOF 483, DOFPulse 'effet
	FlashForMs F1A012, 1000, 50, 0
	Bonus2Count = Bonus2Count + 1
	CheckAwardBonusNet2
End Sub 

Sub Trigger009_Hit() 'MiniGame
	AddScore 5150
	DOF 482, DOFPulse 'effet
	FlashForMs F1A011, 1000, 50, 0
	Bonus2Count = Bonus2Count + 1
	If LiLoop.state=0 Then 
		DMDinfoMiniGame
		PlaySound "Vo_HitLoop"
		LiLoop.state=2
	Elseif LiLoop.state=2 Then
		LiLoop.state=1
		StartMinigame
	End If 
End Sub 

Sub Trigger010_Hit() 'RampUp
	Addscore 25500
	DOF 442, DOFPulse 'effet
	FlashForMs F1A008, 1000, 50, 0
	Bonus1Count = Bonus1Count + 1
	If MiniGameWIND(CurrentPlayer) = 1 Then RampWindCount = RampWindCount + 1 : AwardMinigameWIND
End Sub 
Sub Trigger011_Hit() 
	FlashForMs F1A, 1000, 300, 0
	DOF 440, DOFPulse 'effet
End Sub
Sub Trigger012_Hit() 
	FlashForMs F2A, 1000, 300, 0
	DOF 441, DOFPulse 'effet
End Sub

Sub ResetAllMiniGames
	MiniGameSUN(CurrentPlayer) = 0
	MiniGameWIND(CurrentPlayer) = 0
	MiniGameMOON(CurrentPlayer) = 0
	ResetLightSUN
	ResetLightWIND
	ResetLightMOON
	LiSun000.state = 0
	LiWind000.state = 0
	LiMoon000.state = 0
End Sub 

Sub ResetLightSUN '3 Tagets
	TargetSunCount(CurrentPlayer) = 0
	LiSun001.state = 0
	LiSun002.state = 0
	LiSun003.state = 0
	LiLoop.state=0
End Sub

Sub ResetLightWIND '5 Ramps 
	RampWindCount = 0
	LiWind001.state = 0
	LiLoop.state=0
End Sub
Sub ResetLightMOON '20 Spinner
	SpinUPCount = 0
	LiMoon001.state = 0
	LiLoop.state=0
End Sub

Sub StartMinigame
	If MiniGameSUN(CurrentPlayer) = 0 And MiniGameWIND(CurrentPlayer) = 0 And MiniGameMOON(CurrentPlayer) = 0 Then
		MiniGameSUN(CurrentPlayer) = 1
		Bonus6Count = Bonus6Count + 1
		Playsound "Vo_SunStart"
		LiSun000.state = 2
		LiSun001.state = 2
		LiSun002.state = 2
		LiSun003.state = 2
		LiLoop.state=1
	Elseif MiniGameSUN(CurrentPlayer) = 2 And MiniGameWIND(CurrentPlayer) = 0 And MiniGameMOON(CurrentPlayer) = 0 Then
		MiniGameWIND(CurrentPlayer) = 1
		Bonus6Count = Bonus6Count + 1
		Playsound "Vo_WindStart"
		LiWind000.state = 2
		LiWind001.state = 2
		LiLoop.state=1
	Elseif MiniGameSUN(CurrentPlayer) = 2 And MiniGameWIND(CurrentPlayer) = 2 And MiniGameMOON(CurrentPlayer) = 0 Then
		MiniGameMOON(CurrentPlayer) = 1
		Bonus6Count = Bonus6Count + 1
		Playsound "Vo_MoonStart"
		LiMoon001.state = 0
		LiMoon001.state = 2
		LiLoop.state=1
	End If
End Sub

Sub CheckLightSun
	If TargetSunCount(CurrentPlayer) = 0 Then 
		If MiniGameSUN(CurrentPlayer) = 1 Then
			LiSun001.state = 2
			LiSun002.state = 2
			LiSun003.state = 2
		Else 
			LiSun001.state = 0
			LiSun002.state = 0
			LiSun003.state = 0
		End If 
	Elseif TargetSunCount(CurrentPlayer) = 1 Then
		LiSun001.state = 1
		LiSun002.state = 2
		LiSun003.state = 2
	Elseif TargetSunCount(CurrentPlayer) = 2 Then
		LiSun001.state = 1
		LiSun002.state = 1
		LiSun003.state = 2
	Elseif TargetSunCount(CurrentPlayer) >= 3 Then
		LiSun001.state = 1
		LiSun002.state = 1
		LiSun003.state = 1
	End If 
End Sub

Sub CheckMiniGameActive
'	ResetLightSUN
	ResetLightWIND
	ResetLightMOON
	If MiniGameSUN(CurrentPlayer) = 1 Then 
		CheckLightSun
		LiSun000.state = 2
'		LiLoop.state=1
	Else
		If MiniGameSUN(CurrentPlayer) = 2 Then LiSun000.state = 1 Else LiSun000.state = 0
		LiSun001.state = 0
		LiSun002.state = 0
		LiSun003.state = 0
'		LiLoop.state = 0
	End If
	If MiniGameWIND(CurrentPlayer) = 1 Then
		LiWind000.state = 2
		LiWind001.state = 2
'		LiLoop.state = 1
	Else 
		If MiniGameWIND(CurrentPlayer) = 2 Then LiWind000.state = 1 Else LiWind000.state = 0
		LiWind001.state = 0
'		LiLoop.state = 0
	End If
	If MiniGameMOON(CurrentPlayer) = 1 Then 
		LiMoon000.state = 2
		LiMoon001.state = 2
'		LiLoop.state = 1
	Else 
		If MiniGameMOON(CurrentPlayer) = 2 Then LiMoon000.state = 1 Else LiMoon000.state = 0
		LiMoon001.state = 0
'		LiLoop.state = 0
	End If
	If MiniGameSUN(CurrentPlayer) = 1 or MiniGameWIND(CurrentPlayer) = 1 or MiniGameMOON(CurrentPlayer) = 1 Then LiLoop.state = 1 Else LiLoop.state = 0
End Sub

Sub AwardMinigameSUN
	If TargetSunCount(CurrentPlayer) >= 3 Then
'	If LiSun001.state = 1 And LiSun002.state = 1 And LiSun003.state = 1 Then
		AddScore2 500000
		Playsound "Fx_BonusL1"
		pDMDmessage2L "MiniGame SUN","500 K",1
		if UseUltraDMD = 1 then UDMD "MINI GAME", "SUN 500K", 3000
		ResetLightSUN
		vpmtimer.addtimer 3500, "CheckAwardAllMinigames '"
		MiniGameSUN(CurrentPlayer) = 2
		LiSun000.state = 1
	End If
End Sub
Sub AwardMinigameWIND
	If RampWindCount >= 5 Then 
		AddScore2 500000
		Playsound "Fx_BonusL1"
		pDMDmessage2L "MiniGame WIND","500 K",1
		if UseUltraDMD = 1 then UDMD "MINI GAME", "WIND 500K", 3000
		ResetLightWIND
		vpmtimer.addtimer 3500, "CheckAwardAllMinigames '"
		MiniGameWIND(CurrentPlayer) = 2
		LiWind000.state = 1
	End If
End Sub
Sub AwardMinigameMoon
	If SpinUPCount >= 20 Then 
		AddScore2 500000
		Playsound "Fx_BonusL1"
		pDMDmessage2L "MiniGame MOON","500 K",1
		if UseUltraDMD = 1 then UDMD "MINI GAME", "MOON 500K", 3000
		ResetLightMOON
		vpmtimer.addtimer 3500, "CheckAwardAllMinigames '"		
		MiniGameMOON(CurrentPlayer) = 2
		LiMoon000.state = 1
	End If
End Sub

Sub CheckAwardAllMinigames
	If MiniGameSUN(CurrentPlayer) = 2 And MiniGameWIND(CurrentPlayer) = 2 And MiniGameMOON(CurrentPlayer) = 2 Then
		AddScore2 1000000
		Playsound "Fx_BonusL2"
		pDMDmessage2L "All MiniGame","1 Million",1
		if UseUltraDMD = 1 then UDMD "ALL GAMES", "WIN 1 M", 3000
		ResetAllMiniGames
	End If
End Sub 

Sub TriggerDebug_Hit()
	If BallsOnPlayfield = 0 Then TriggerDebug.DestroyBall
End Sub

Sub TriggerTEST_Hit()	
'	AddScore 2000000
'	FlashPrims PFupPlateauPrim2, 500, 100, 1
'	StartMi1
'	pDMDmessage3L "","","KICKBACK ACTIVE",1
'	pDMDLabelPulseImage "SkillShot",3000,0
'	pDMDmessage2L "Mission Arrow","FAILED",1
'	pDMDmessage3L "","","Time Is Up",1
'	pDMDLabelShow "EchoTotem"
'    pDMDLabelPulseImage2 "EchoTotem",1200,1 'Effet de haut vers bas
'	pDMDLabelShow "TimerMI"
'	pDMDLabelShow "TimerSpirit"
'	pDMDLabelShow "TimerTHL"
'	pDMDLabelShow "TimerTHR"
'	puPlayer.LabelSet pDMD,"CountTimerMI","" & 120,1,""	
'	puPlayer.LabelSet pDMD,"CountTimerSpirit","" & 60,1,""
'	puPlayer.LabelSet pDMD,"CountTimerTHL","" & 40,1,""
'	puPlayer.LabelSet pDMD,"CountTimerTHR","" & 40,1,""	

'	pDMDLabelPulseImage "BonusXup",3000,0
'	PuPlayer.LabelSet pDMD,"HighScore","Enter Your Name :",1,""
'	PuPlayer.LabelSet pDMD,"HighScoreL1","A",1,""
'	PuPlayer.LabelSet pDMD,"HighScoreL2","A",1,""
'	PuPlayer.LabelSet pDMD,"HighScoreL3","A",1,""
'	LightCityON
'	GiEffect 4
'	LightEffect 2
End Sub

Sub TLeftOutlane_Hit()
	AddScore 155
	DOF 300, DOFPulse
	If LeftOutlane.state=0 Then LeftOutlane.state=1
	CkeckLightLane
End Sub
Sub TLeftInlane_Hit()
	AddScore 155
	If LeftInlane.state=0 Then DMDinfoRETURN : LeftInlane.state=1
	CkeckLightLane
End Sub
Sub TLeftInlane001_Hit()
	AddScore 155
	pDMDLabelHide "MiniGame000"
	If LeftInlane001.state=0 Then LeftInlane001.state=1
	CkeckLightLane
End Sub
Sub TRightOutlane_Hit()
	AddScore 155
	DOF 309, DOFPulse
	If RightOutlane.state=0 Then RightOutlane.state=1
	CkeckLightLane
End Sub
Sub TRightInlane_Hit()
	AddScore 155
	pDMDLabelHide "MiniGame000"
	If RightInlane.state=0 Then RightInlane.state=1
	CkeckLightLane
End Sub
Sub TRightInlane001_Hit()
	AddScore 155
	If RightInlane001.state=0 Then DMDinfoRETURN : RightInlane001.state=1
	CkeckLightLane
End Sub

Sub CkeckLightLane
	If LeftOutlane.state=1 And LeftInlane.state=1 And LeftInlane001.state=1 And RightOutlane.state=1 And RightInlane.state=1 And RightInlane001.state=1 Then
	AddScore 15500
	DOF 344, DOFPulse 'lettre RETURN
	Playsound "Fx_BonusC2"
		If BallSaverTimer.Enabled = True Then 
			AddScore2 3000000 
			pDMDmessage2L "RETURN","3 Million",1
		Else 
			EnableBallSaver 25
			pDMDmessage3L "","","Ball Save Actived",1
		End If 
	ResetLightLane
	End If
End Sub

Sub ResetLightLane
	LeftOutlane.state=0
	LeftInlane.state=0 
	LeftInlane001.state=0 
	RightOutlane.state=0
	RightInlane.state=0
	RightInlane001.state=0
End Sub

Sub TLaneCenter_Hit()
	TLaneCenterTimer.Enabled = True
End Sub

Sub TLaneCenterTimer_Timer()
	TLaneCenterTimer.Enabled = False
End Sub
 
Sub Trigger006_Hit() 'Lane Center
	If TLaneCenterTimer.Enabled = True Then
		If SkillShotState = 1 And SkillShotLoserTimer.Enabled = True Then AwardSkillShot
		Bonus2Count = Bonus2Count + 1
		CheckAwardRapidCombo
		AddScore 12555
		If Mission1_State(CurrentPlayer) = 2 Then MI1Count = MI1Count + 1 : AwardMi1
		If bMultiBallMode = True And LiRCombo004.state = 2 Then LiRCombo004.state = 0 : JackpotMB = JackpotMB + 1 : AwardJackpotMB
		If CanoeState(CurrentPlayer) <5 Then 
			DMDinfoCANOE
			If LiCanoe001.state=2 Then DOF 345, DOFPulse 'lettre C
			If LiCanoe002.state=2 Then DOF 346, DOFPulse 'a
			If LiCanoe003.state=2 Then DOF 347, DOFPulse 'n
			If LiCanoe004.state=2 Then DOF 348, DOFPulse 'o
			If LiCanoe005.state=2 Then DOF 349, DOFPulse 'e
			CanoeState(CurrentPlayer) = CanoeState(CurrentPlayer) + 1
		End If
		CheckLightCanoe
		TLaneCenterTimer.Enabled = False
	End If
End Sub
Sub CheckLightCanoe
	If CanoeState(CurrentPlayer) = 0 Then LiCanoe001.state=2 : LiCanoe002.state=0 : LiCanoe003.state=0 : LiCanoe004.state=0 : LiCanoe005.state=0 
	If CanoeState(CurrentPlayer) = 1 Then LiCanoe001.state=1 : LiCanoe002.state=2 : LiCanoe003.state=0 : LiCanoe004.state=0 : LiCanoe005.state=0 
	If CanoeState(CurrentPlayer) = 2 Then LiCanoe001.state=1 : LiCanoe002.state=1 : LiCanoe003.state=2 : LiCanoe004.state=0 : LiCanoe005.state=0 
	If CanoeState(CurrentPlayer) = 3 Then LiCanoe001.state=1 : LiCanoe002.state=1 : LiCanoe003.state=1 : LiCanoe004.state=2 : LiCanoe005.state=0 
	If CanoeState(CurrentPlayer) = 4 Then LiCanoe001.state=1 : LiCanoe002.state=1 : LiCanoe003.state=1 : LiCanoe004.state=1 : LiCanoe005.state=2
	If CanoeState(CurrentPlayer) = 5 Then LiCanoe001.state=1 : LiCanoe002.state=1 : LiCanoe003.state=1 : LiCanoe004.state=1 : LiCanoe005.state=1 : StartKickBack
End Sub

Sub StartKickBack
	Bonus6Count = Bonus6Count + 1
	DOF 350, DOFPulse
	KickBackActive(CurrentPlayer) = True
	Gate001.collidable = False
	KickBackR.Enabled = True
End Sub 

Sub ResetLightCanoe
	KickBackActive(CurrentPlayer) = False
	Gate001.collidable = True
	KickBackR.Enabled = False
	LiCanoe001.state=2
	LiCanoe002.state=0
	LiCanoe003.state=0
	LiCanoe004.state=0
	LiCanoe005.state=0
	CanoeState(CurrentPlayer) = 0
	CheckLightCanoe
End Sub 

Sub Trigger001_Hit() 'mini ramp center loop
	Bonus1Count = Bonus1Count + 1
	CheckAwardRapidCombo
	AddScore 1550
'	If SkillShotState = 1 And SkillShotLoserTimer.Enabled = True Then AwardSkillShot3
	If bMultiBallMode = True And LiRCombo003.state = 2 Then LiRCombo003.state = 0 : JackpotMB = JackpotMB + 1 : AwardJackpotMB
	If RockState(CurrentPlayer) <4 Then DMDinfoROCK : RockState(CurrentPlayer) = RockState(CurrentPlayer) + 1
	CheckLightRock
End Sub 

Sub CheckLightRock
	If RockState(CurrentPlayer) = 0 Then LiRock001.state=2 : LiRock002.state=0 : LiRock003.state=0 : LiRock004.state=0 
	If RockState(CurrentPlayer) = 1 Then LiRock001.state=1 : LiRock002.state=2 : LiRock003.state=0 : LiRock004.state=0 
	If RockState(CurrentPlayer) = 2 Then LiRock001.state=1 : LiRock002.state=1 : LiRock003.state=2 : LiRock004.state=0
	If RockState(CurrentPlayer) = 3 Then LiRock001.state=1 : LiRock002.state=1 : LiRock003.state=1 : LiRock004.state=2 
	If RockState(CurrentPlayer) = 4 And SpiritBumperTimer.Enabled = False Then StartSpiritBumper
End Sub

Sub StartSpiritBumper
	Addscore 12000
	Playsound "Vo_SpiritRapidStart"
	DOF 338, DOFPulse
	pDMDmessage3L "","","Bonus Bumper Actived ",1
	Bonus6Count = Bonus6Count + 1
	StartCountTimerSpirit
	SpiritBumperTimer.Enabled = True
	LiRock001.state=1
	LiRock002.state=1
	LiRock003.state=1
	LiRock004.state=1
	FlInitBumper 1, "blacklight"
	FlInitBumper 2, "blacklight"
	FlInitBumper 3, "blacklight"
End Sub

Sub SpiritBumperTimer_Timer()
	ResetLightRock
End Sub 

Dim CountTimerSpiritValue

Sub CountSpiritValueTimer_Timer()
	CountTimerSpiritValue = CountTimerSpiritValue - 1
	puPlayer.LabelSet pDMD,"CountTimerSpirit","" & FormatNumber(CountTimerSpiritValue, 0),1,""
End Sub 

Sub StartCountTimerSpirit
	CountTimerSpiritValue = 60
	CountSpiritValueTimer.Enabled = True
	pDMDLabelShow "TimerSpirit"
	puPlayer.LabelSet pDMD,"CountTimerSpirit","" & FormatNumber(CountTimerSpiritValue, 0),1,""
End Sub

Sub EndCountTimerSpirit
	CountTimerSpiritValue = 0
	CountSpiritValueTimer.Enabled = False
	pDMDLabelHide "TimerSpirit"
	puPlayer.LabelSet pDMD,"CountTimerSpirit","" & FormatNumber(CountTimerSpiritValue, 0),0,""
End Sub

Sub ResetLightRock
	LiRock001.state=2
	LiRock002.state=0
	LiRock003.state=0
	LiRock004.state=0
	RockState(CurrentPlayer) = 0
	CheckLightRock
	EndCountTimerSpirit
	FlInitBumper 1, "red"
	FlInitBumper 2, "red"
	FlInitBumper 3, "red"
	SpiritBumperTimer.Enabled = False
End Sub 

Sub StartFlowTotem
	If Flow1State(CurrentPlayer) = 2 And Flow2State(CurrentPlayer) = 2 And Flow3State(CurrentPlayer) = 2 And Flow4State(CurrentPlayer) = 2 And FlowTotemActive(CurrentPlayer) = False Then
		FlowTotemActive(CurrentPlayer) = True
		StartSpotSweep
		Bonus6Count = Bonus6Count + 1
		Addscore 3400
		pDMDLabelPulseImage2 "EchoTotem",1200,1
		Playsound "Vo_TotemStart"
		Playsound "fx_TotemUP"
		DOF 343, DOFPulse 'lettre flow
		Flow1MooveOnTimer.enabled=True
		Flow2MooveOnTimer.enabled=True
		Flow3MooveOnTimer.enabled=True
		Flow4MooveOnTimer.enabled=True
	End If
	CheckLightFlow
End Sub 
Sub CheckLightFlow
	If Flow1State(CurrentPlayer) = 0 Then LiFlow001.state=0 'Rien
	If Flow1State(CurrentPlayer) = 1 Then LiFlow001.state=2 'Prêt
	If Flow1State(CurrentPlayer) = 2 Then LiFlow001.state=1 'Target Totem Active
	If Flow1State(CurrentPlayer) = 3 Then LiFlow001.state=0 'Tagret Totem Win
	If Flow2State(CurrentPlayer) = 0 Then LiFlow002.state=0 'Rien
	If Flow2State(CurrentPlayer) = 1 Then LiFlow002.state=2 'Prêt
	If Flow2State(CurrentPlayer) = 2 Then LiFlow002.state=1 'Target Totem Active
	If Flow2State(CurrentPlayer) = 3 Then LiFlow002.state=0 'Tagret Totem Win
	If Flow3State(CurrentPlayer) = 0 Then LiFlow003.state=0 'Rien
	If Flow3State(CurrentPlayer) = 1 Then LiFlow003.state=2 'Prêt
	If Flow3State(CurrentPlayer) = 2 Then LiFlow003.state=1 'Target Totem Active
	If Flow3State(CurrentPlayer) = 3 Then LiFlow003.state=0 'Tagret Totem Win
	If Flow4State(CurrentPlayer) = 0 Then LiFlow004.state=0 'Rien
	If Flow4State(CurrentPlayer) = 1 Then LiFlow004.state=2 'Prêt
	If Flow4State(CurrentPlayer) = 2 Then LiFlow004.state=1 'Target Totem Active
	If Flow4State(CurrentPlayer) = 3 Then LiFlow004.state=0 'Tagret Totem Win
End Sub
Sub ResetAllFlow
	FlowTotemActive(CurrentPlayer) = False
	pDMDLabelHide "EchoTotem"
	Flow1State(CurrentPlayer) = 0
	Flow2State(CurrentPlayer) = 0
	Flow3State(CurrentPlayer) = 0
	Flow4State(CurrentPlayer) = 0
	TargetTotem001b.collidable = 0
	TargetTotem002b.collidable = 0
	TargetTotem003b.collidable = 0
	TargetTotem004b.collidable = 0
	If Flow1MooveON=True Then Flow1MooveOnTimer.enabled=True
	If Flow2MooveON=True Then Flow2MooveOnTimer.enabled=True
	If Flow3MooveON=True Then Flow3MooveOnTimer.enabled=True
	If Flow4MooveON=True Then Flow4MooveOnTimer.enabled=True
	CheckLightFlow
End Sub

Sub CheckAwardALLflow
	If FlowTotemActive(CurrentPlayer) = True And Flow1State(CurrentPlayer) = 3 And Flow2State(CurrentPlayer) = 3 And Flow3State(CurrentPlayer) = 3 And Flow4State(CurrentPlayer) = 3 Then
	Addscore2 5000000
	StopSpotSweep
	Playsound "Fx_BonusL3"
	pDMDmessage2L "TTOTEM","5 Million",1
	if UseUltraDMD = 1 then UDMD "ALL TOTEM", "WIN 5 M", 3000
	ResetAllFlow
	End If
End Sub

Sub TargetTotem001b_Hit()
	If Flow1State(CurrentPlayer) = 2 Then 
		Flow1State(CurrentPlayer) = 3 
		Playsound "fx_TotemDown"
		Flow1MooveOnTimer.enabled=True 
		Addscore 1000000
		pDMDmessage2L "TOTEM","1 Million",1
		CheckAwardALLflow
	End If
End Sub
Sub TargetTotem002b_Hit()
	If Flow2State(CurrentPlayer) = 2 Then 
		Flow2State(CurrentPlayer) = 3 
		Playsound "fx_TotemDown"
		Flow2MooveOnTimer.enabled=True 
		Addscore 1000000
		pDMDmessage2L "TOTEM","1 Million",1
		CheckAwardALLflow
	End If
End Sub
Sub TargetTotem003b_Hit()
	If Flow3State(CurrentPlayer) = 2 Then 
		Flow3State(CurrentPlayer) = 3 
		Playsound "fx_TotemDown"
		Flow3MooveOnTimer.enabled=True 
		Addscore 1000000
		pDMDmessage2L "TOTEM","1 Million",1
		CheckAwardALLflow
	End If
End Sub
Sub TargetTotem004b_Hit()
	If Flow4State(CurrentPlayer) = 2 Then 
		Flow4State(CurrentPlayer) = 3 
		Playsound "fx_TotemDown"
		Flow4MooveOnTimer.enabled=True 
		Addscore 1000000
		pDMDmessage2L "TOTEM","1 Million",1
		CheckAwardALLflow
	End If
End Sub

'-----Animation Totem Target
Dim Flow1MooveOn
Dim Flow2MooveOn
Dim Flow3MooveOn
Dim Flow4MooveOn
Flow1MooveOn = False
Flow2MooveOn = False
Flow3MooveOn = False
Flow4MooveOn = False
'TargetTotem001b.collidable = 0
'TargetTotem002b.collidable = 0
'TargetTotem003b.collidable = 0
'TargetTotem004b.collidable = 0

Sub Flow1MooveOnTimer_Timer()
If not Flow1MooveON Then
	TargetTotem001.TransY = TargetTotem001.TransY +5
	If TargetTotem001.TransY = 0 Then
		TargetTotem001b.collidable = 1
		Flow1MooveOnTimer.enabled=False
		Flow1MooveON=True
	End IF
Else	
	If TargetTotem001.TransY = -105 Then
		TargetTotem001b.collidable = 0
		Flow1MooveOnTimer.enabled=False
		Flow1MooveON=False
	Else
	TargetTotem001.TransY = TargetTotem001.TransY -10.5
	End IF
End If
End Sub

Sub Flow2MooveOnTimer_Timer()
If not Flow2MooveON Then
	TargetTotem002.TransY = TargetTotem002.TransY +5
	If TargetTotem002.TransY = 0 Then
		TargetTotem002b.collidable = 1
		Flow2MooveOnTimer.enabled=False
		Flow2MooveON=True
	End IF
Else	
	If TargetTotem002.TransY = -105 Then
		TargetTotem002b.collidable = 0
		Flow2MooveOnTimer.enabled=False
		Flow2MooveON=False
	Else
	TargetTotem002.TransY = TargetTotem002.TransY -10.5
	End IF
End If
End Sub

Sub Flow3MooveOnTimer_Timer()
If not Flow3MooveON Then
	TargetTotem003.TransY = TargetTotem003.TransY +5
	If TargetTotem003.TransY = 0 Then
		TargetTotem003b.collidable = 1
		Flow3MooveOnTimer.enabled=False
		Flow3MooveON=True
	End IF
Else	
	If TargetTotem003.TransY = -105 Then
		TargetTotem003b.collidable = 0
		Flow3MooveOnTimer.enabled=False
		Flow3MooveON=False
	Else
	TargetTotem003.TransY = TargetTotem003.TransY -10.5
	End IF
End If
End Sub

Sub Flow4MooveOnTimer_Timer()
If not Flow4MooveON Then
	TargetTotem004.TransY = TargetTotem004.TransY +5
	If TargetTotem004.TransY = 0 Then
		TargetTotem004b.collidable = 1
		Flow4MooveOnTimer.enabled=False
		Flow4MooveON=True
	End IF
Else	
	If TargetTotem004.TransY = -105 Then
		TargetTotem004b.collidable = 0
		Flow4MooveOnTimer.enabled=False
		Flow4MooveON=False
	Else
	TargetTotem004.TransY = TargetTotem004.TransY -10.5
	End IF
End If
End Sub
'--------------------------

'#################################
'FX SOUND
'#################################

Sub PlaySoundEND 
	Select Case Int(Rnd * 4) + 1
		Case 1
			PlaySound "Vo_End1"
		Case 2
			PlaySound "Vo_End2"
		Case 3
			PlaySound "Vo_End3"
		Case 4
			PlaySound "Vo_End4"
	End Select
End Sub

Sub PlaySoundseqBonus
	Select Case Int(Rnd * 4) + 1
		Case 1
			PlaySound "Fx_EndOfBall001"
		Case 2
			PlaySound "Fx_EndOfBall002"
		Case 3
			PlaySound "Fx_EndOfBall003"
		Case 4
			PlaySound "Fx_EndOfBall004"
	End Select
End Sub


Sub PlaySoundTarget
	Select Case Int(Rnd * 3) + 1
		Case 1
			PlaySound "fx_Target001"
		Case 2
			PlaySound "fx_Target002"
		Case 3
			PlaySound "fx_Target003"
	End Select
End Sub

Sub PlaySoundArrow
	Select Case Int(Rnd * 3) + 1
		Case 1
			PlaySound "Fx_Arrow1"
		Case 2
			PlaySound "Fx_Arrow2"
		Case 3
			PlaySound "Fx_Arrow3"
	End Select
End Sub

Sub PlaySoundBear
	Select Case Int(Rnd * 8) + 1
		Case 1
			PlaySound "fx_Bear001"
		Case 2
			PlaySound "fx_Bear002"
		Case 3
			PlaySound "fx_Bear003"
		Case 4
			PlaySound "fx_Bear004"
		Case 5
			PlaySound "fx_Bear005"
		Case 6
			PlaySound "fx_Bear006"
		Case 7
			PlaySound "fx_Bear007"
		Case 8
			PlaySound "fx_Bear008"
	End Select
End Sub

Sub PlaySoundTargetsBonus
	Select Case Int(Rnd * 3) + 1
		Case 1
			PlaySound "Fx_Shiny001"
		Case 2
			PlaySound "Fx_Shiny002"
		Case 3
			PlaySound "Fx_Shiny003"
	End Select
End Sub

'*************
' Save CurrentPlayer
'*************
Sub ResetEvents
	ResetLightBow
	CheckLightBonusX
	ResetLightLane
	ResetLightCanoe
	ResetLightRock
	EndTomahawkL
	EndTomahawkR
	TargetRiverCount(CurrentPlayer) = 0
	ResetTargetRiver
	ResetAllFlow
	FlowTotemActive(CurrentPlayer) = False
	SpinLeftCount = 0
	SpinRightCount = 0
	ResetRapidCombo
	ResetLightNet
	ResetAllMiniGames
	MissionActive = False
	Mission1_State(CurrentPlayer) = 0
	Mi1Count = 0
	Mission2_State(CurrentPlayer) = 0
	Mi2Count = 0
	Mission3_State(CurrentPlayer) = 0
	Mi3Count = 0
	Mission4_State(CurrentPlayer) = 0
	Mi4LCount = 0
	Mi4RCount = 0
	Mission5_State(CurrentPlayer) = 0
	Mi5Count = 0
	RotateMission
	MBLock_Sav(CurrentPlayer) = 0
	SlingCount(CurrentPlayer) = 0
	MBLockActive(CurrentPlayer) = False
	CheckLightMB
	WeelUPcount = 0
	SkillShotState = 0
	table1.ColorGradeImage = "ColorGradeLUT256x16_1to2"
'	If B2SOn Then Controller.B2SSetscore 6, BallinGame(CurrentPlayer)
	Bonus1Count = 0
	Bonus2Count = 0
	Bonus3Count = 0
	Bonus4Count = 0
	Bonus5Count = 0
	Bonus6Count = 0
	SeqBonusActive = False
	PFupActive = False
	SolULFlipper2 0
	SolURFlipper 0
	PFupPlateauPrim2.visible = 0
	PFupPlateauPrim.visible = 1
	FlipperULSh001.visible = 1
	FlipperURSh.visible = 1
	glowbatleft2.visible = 0
	glowbatright2.visible = 0
	LFLogo002.visible=1 
	RFLogo001.visible=1
End Sub
	
Sub CheckEventPlayer
	SkillShotState = 0
	ChangeSong
	CheckLightStart
	ResetLightBow
	CheckLightBonusX
	ResetLightLane
	CheckLightFlow
	CheckFlowEvent
	SpinLeftCount = 0
	SpinRightCount = 0
	WeelUPcount = 0
	ResetRapidCombo
	ChecklightNet
	CheckMiniGameActive
	RotateMission
	CheckLightMB
	EndTomahawkL
	EndTomahawkR
	If RockState(CurrentPlayer) = 4 Then 
		ResetLightRock 
	Else 
		CheckLightRock
	End If
	If CanoeState(CurrentPlayer) = 5 Then 
		ResetLightCanoe 
	Else 
		CheckLightCanoe
	End If
'	If B2SOn Then Controller.B2SSetscore 6, BallinGame(CurrentPlayer)
	Bonus1Count = 0
	Bonus2Count = 0
	Bonus3Count = 0
	Bonus4Count = 0
	Bonus5Count = 0
	Bonus6Count = 0
	SeqBonusActive = False
	If FlowTotemActive(CurrentPlayer) = True Then StartSpotSweep : pDMDLabelPulseImage2 "EchoTotem",1200,1
	PFupActive = False
	SolULFlipper2 0
	SolURFlipper 0
	PFupPlateauPrim2.visible = 0
	PFupPlateauPrim.visible = 1
	FlipperULSh001.visible = 1
	FlipperURSh.visible = 1
	glowbatleft2.visible = 0
	glowbatright2.visible = 0
	LFLogo002.visible=1 
	RFLogo001.visible=1
End Sub

Sub CheckFlowEvent
	If FlowTotemActive(CurrentPlayer) = True Then
		If Flow1State(CurrentPlayer) = 2 And Flow1MooveON=False Then Flow1MooveOnTimer.enabled=True
		If (Flow1State(CurrentPlayer) < 2 or Flow1State(CurrentPlayer) = 3) And Flow1MooveON=True Then Flow1MooveOnTimer.enabled=True
		If Flow2State(CurrentPlayer) = 2 And Flow2MooveON=False Then Flow2MooveOnTimer.enabled=True
		If (Flow2State(CurrentPlayer) < 2 or Flow2State(CurrentPlayer) = 3) And Flow2MooveON=True Then Flow2MooveOnTimer.enabled=True
		If Flow3State(CurrentPlayer) = 2 And Flow3MooveON=False Then Flow3MooveOnTimer.enabled=True
		If (Flow3State(CurrentPlayer) < 2 or Flow3State(CurrentPlayer) = 3) And Flow3MooveON=True Then Flow3MooveOnTimer.enabled=True
		If Flow4State(CurrentPlayer) = 2 And Flow4MooveON=False Then Flow4MooveOnTimer.enabled=True
		If (Flow4State(CurrentPlayer) < 2 or Flow4State(CurrentPlayer) = 3) And Flow4MooveON=True Then Flow4MooveOnTimer.enabled=True
	Else
		If Flow1MooveON=True Then Flow1MooveOnTimer.enabled=True
		If Flow2MooveON=True Then Flow2MooveOnTimer.enabled=True
		If Flow3MooveON=True Then Flow3MooveOnTimer.enabled=True
		If Flow4MooveON=True Then Flow4MooveOnTimer.enabled=True
	End If 
End Sub

'******************
' Captive Ball Subs
'******************
Sub CapTrigger1_Hit : cbRight.TrigHit ActiveBall : End Sub
Sub CapTrigger1_UnHit : cbRight.TrigHit 0 : End Sub
Sub CapWall1_Hit : cbRight.BallHit ActiveBall : End Sub
Sub CapKicker1a_Hit : cbRight.BallReturn Me : SoundOnOrbCollision : End Sub
Sub CapKicker1_Hit : SoundOnOrbCollision : End Sub

'***********************
' Glowball Section 
'***********************
Dim GlowBall, CustomBulbIntensity(4)
Dim  GBred(4)
Dim GBgreen(4)
Dim GBblue(4)
Dim CustomBallImage(4), CustomBallLogoMode(4), CustomBallDecal(4), CustomBallGlow(4)
Dim GlowAura,GlowIntensity,ChooseBall

GlowAura=230 'GlowBlob Auroa radius
GlowIntensity=25'Glowblob intensity

' blue GlowBall
CustomBallGlow(1) = 		True
GBred(1) = 1 : GBgreen(1)	= 33 : GBblue(1) = 105
' Vert GlowBall
CustomBallGlow(2) = 		True
GBred(2) = 1 : GBgreen(2)	= 33 : GBblue(2) = 5
' Rouge GlowBall
CustomBallGlow(3) = 		True
GBred(3) = 130 : GBgreen(3)	= 1 : GBblue(3) = 1
' Orange GlowBall
CustomBallGlow(4) = 		True
GBred(4) = 250 : GBgreen(4)	= 130 : GBblue(4) = 1

Dim Glowing(10)
Set Glowing(0) = Glowball1 : Set Glowing(1) = Glowball2 : Set Glowing(2) = Glowball3 : Set Glowing(3) = Glowball4 : Set Glowing(4) = Glowball4

'*** change ball appearance ***

Sub ChangeBall(ballnr)
	If ModeChangeBallActive = 0 Then
	Dim BOT, ii, col
	GlowBall = CustomBallGlow(ballnr)
	For ii = 0 to 4
		col = RGB(GBred(ballnr), GBgreen(ballnr), GBblue(ballnr))
		Glowing(ii).color = col : Glowing(ii).colorfull = col 
	Next
	End If
End Sub

' *** Ball Shadow code / Glow Ball code / Primitive Flipper Update ***

Dim BallShadowArray
BallShadowArray = Array (BallShadow1, BallShadow2, BallShadow3,BallShadow4,BallShadow5)

Sub GraphicsTimer_Timer()
	Dim BOT, b
	BOT = Getballs
	' switch off glowlight for removed Balls
	IF GlowBall Then
		For b = UBound(BOT) + 1 to 3
			If GlowBall and Glowing(b).state = 1 Then Glowing(b).state = 0 End If
		Next
	End If

    For b = 0 to UBound(BOT)
		If GlowBall and b < 4 Then
			If Glowing(b).state = 0 Then Glowing(b).state = 1 end if
			Glowing(b).BulbHaloHeight = BOT(b).z + 32
			Glowing(b).x = BOT(b).x
			Glowing(b).y = BOT(b).Y+10
			Glowing(b).falloff=GlowAura 'GlowBlob Auroa radius
			Glowing(b).intensity=GlowIntensity 'Glowblob intensity
		End If
	Next
End Sub

'************
' Rotation Light RIVER and LANE
'************
Sub RotateRiverLightsLeftUp
	If ModeDifficulty = 1 Then
		Dim TempState
		TempState = LiRiver001.State
		LiRiver001.State = LiRiver002.State
		LiRiver002.State = LiRiver003.State
		LiRiver003.State = LiRiver004.State
		LiRiver004.State = LiRiver005.State
		LiRiver005.State = TempState
	End If 
End Sub

Sub RotateRiverLightsRightUp
	If ModeDifficulty = 1 Then
		Dim TempState
		TempState = LiRiver005.State
		LiRiver005.State = LiRiver004.State
		LiRiver004.State = LiRiver003.State
		LiRiver003.State = LiRiver002.State
		LiRiver002.State = LiRiver001.State
		LiRiver001.State = TempState
	End If
End Sub

Sub RotateLaneLightsLeftUp
    Dim TempState
	TempState = LeftOutlane.State
    LeftOutlane.State = LeftInlane.State
	LeftInlane.State = LeftInlane001.State
	LeftInlane001.State = RightInlane001.State
	RightInlane001.State = RightInlane.State
	RightInlane.State = RightOutlane.State
    RightOutlane.State = TempState
End Sub

Sub RotateLaneLightsRightUp
	Dim TempState
    TempState = RightOutlane.State
    RightOutlane.State = RightInlane.State
	RightInlane.State = RightInlane001.State
	RightInlane001.State = LeftInlane001.State
	LeftInlane001.State = LeftInlane.State
	LeftInlane.State = LeftOutlane.State
	LeftOutlane.State = TempState
End Sub

Sub UDMD (toptext, bottomtext, utime)
	If UseUltraDMD > 0 Then UltraDMD.DisplayScene00Ex "", toptext, 8, 14, bottomtext, 8,14, 14, utime, 14
End Sub

'XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
'/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/
'\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
'/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/
'  High Scores
'\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
'/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/
'\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  

	' load em up


	Dim hschecker:hschecker = 0

	Sub Loadhs
		Dim x
		x = LoadValue(TableName, "HighScore1")
		If(x <> "") Then HighScore(0) = CDbl(x) Else HighScore(0) = 4000000 End If

		x = LoadValue(TableName, "HighScore1Name")
		If(x <> "") Then HighScoreName(0) = x Else HighScoreName(0) = "TOM" End If

		x = LoadValue(TableName, "HighScore2")
		If(x <> "") then HighScore(1) = CDbl(x) Else HighScore(1) = 2500000 End If

		x = LoadValue(TableName, "HighScore2Name")
		If(x <> "") then HighScoreName(1) = x Else HighScoreName(1) = "AMA" End If

		x = LoadValue(TableName, "HighScore3")
		If(x <> "") then HighScore(2) = CDbl(x) Else HighScore(2) = 1500000 End If

		x = LoadValue(TableName, "HighScore3Name")
		If(x <> "") then HighScoreName(2) = x Else HighScoreName(2) = "LIA" End If

		x = LoadValue(TableName, "HighScore4")
		If(x <> "") then HighScore(3) = CDbl(x) Else HighScore(3) = 1000000 End If

		x = LoadValue(TableName, "HighScore4Name")
		If(x <> "") then HighScoreName(3) = x Else HighScoreName(3) = "EMI" End If

		x = LoadValue(TableName, "Credits")
		If(x <> "") then Credits = CInt(x) Else Credits = 0 End If

		x = LoadValue(TableName, "TotalGamesPlayed")
		If(x <> "") then TotalGamesPlayed = CInt(x) Else TotalGamesPlayed = 0 End If

	'	If hschecker = 0 Then
	'	checkorder
	'	End If
	End Sub

	Dim hs3,hs2,hs1,hs0,hsn3,hsn2,hsn1,hsn0


	Sub checkorder
		hschecker = 1
		hs3 = HighScore(3)
		hs2 = HighScore(2)
		hs1 = HighScore(1)
		hs0 = HighScore(0)
		hsn3 = HighScoreName(3)
		hsn2 = HighScoreName(2)
		hsn1 = HighScoreName(1)
		hsn0 = HighScoreName(0)
		If hs3 > hs0 Then
			HighScore(0) = hs3
			HighScoreName(0) = hsn3	
			HighScore(1) = hs0
			HighScoreName(1) = hsn0	
			HighScore(2) = hs1
			HighScoreName(2) = hsn1	
			HighScore(3) = hs2
			HighScoreName(3) = hsn2

		ElseIf hs3 > hs1 Then
			HighScore(0) = hs0
			HighScoreName(0) = hsn0	
			HighScore(1) = hs3
			HighScoreName(1) = hsn3	
			HighScore(2) = hs1
			HighScoreName(2) = hsn1	
			HighScore(3) = hs2
			HighScoreName(3) = hsn2
		ElseIf hs3 > hs2 Then
			HighScore(0) = hs0
			HighScoreName(0) = hsn0	
			HighScore(1) = hs1
			HighScoreName(1) = hsn1	
			HighScore(2) = hs3
			HighScoreName(2) = hsn3	
			HighScore(3) = hs2
			HighScoreName(3) = hsn2
		ElseIf hs3 < hs2 Then
			HighScore(0) = hs0
			HighScoreName(0) = hsn0	
			HighScore(1) = hs1
			HighScoreName(1) = hsn1	
			HighScore(2) = hs2
			HighScoreName(2) = hsn2	
			HighScore(3) = hs3
			HighScoreName(3) = hsn3
		End If

		savehs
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
	End Sub

Sub Reseths
    HighScoreName(0) = "TOM"
    HighScoreName(1) = "LIA"
    HighScoreName(2) = "AMA"
    HighScoreName(3) = "DDD"
    HighScore(0) = 80000000
    HighScore(1) = 60000000
    HighScore(2) = 50000000
    HighScore(3) = 30000000
    Savehs
End Sub

	Sub Savegp
		SaveValue TableName, "TotalGamesPlayed", TotalGamesPlayed
		vpmtimer.addtimer 1000, "Loadhs'"
	End Sub


	' Initials

	Dim hsbModeActive:hsbModeActive = False
	Dim hsEnteredName
	Dim hsEnteredDigits(3)
	Dim hsCurrentDigit
	Dim hsValidLetters
	Dim hsCurrentLetter
	Dim hsLetterFlash

	' Check the scores to see if you got one

	Sub CheckHighscore()
	If halplay=0 Then
		Dim tmp
		tmp = PlayerScore(CurrentPlayer)
'		osbtempscore = Score(CurrentPlayer)

		If tmp > HighScore(0)Then 'add 1 credit for beating the highscore
			Credits = Credits + 1
'			DOF 125, DOFOn
		End If

		If tmp > HighScore(3) Then
			PlaySound SoundFXDOF("fx_Knocker", 122, DOFPulse, DOFKnocker)
			DOF 454, DOFPulse
			vpmtimer.addtimer 2000, "PlaySound ""vo_contratulationsgreatscore"" '"
			HighScore(3) = tmp
			'enter player's name
			HighScoreEntryInit()
		Else

			EndOfBallComplete()
		End If
	Else
		EndOfBallComplete()
		End If
	End Sub





	Sub HighScoreEntryInit()
		hsbModeActive = True
		PlaySound "vo_enteryourinitials"

		hsEnteredDigits(1) = "A"
		hsEnteredDigits(2) = " "
		hsEnteredDigits(3) = " "

		hsCurrentDigit = 1
'		pDMDmessage2L "You Got a","High Score",1
		pDMDLabelPulseImage "HighScoreIMG",2000,1
		Playsound "knocker"
		HighScoreDisplayName()
		HighScorelabels	
	End Sub

	' flipper moving around the letters

	Sub EnterHighScoreKey(keycode)
		If keycode = LeftFlipperKey Then
			Playsound "fx_Previous"
				If hsletter = 0 Then
					hsletter = 26
				Else
					hsLetter = hsLetter - 1
				End If
				HighScoreDisplayName()
		End If

		If keycode = RightFlipperKey Then
			Playsound "fx_Next"
				If hsletter = 26 Then
					hsletter = 0
				Else
					hsLetter = hsLetter + 1
				End If
				HighScoreDisplayName()
		End If

		If keycode = StartGameKey or keycode = PlungerKey Then
			PlaySound "success"
				If hsCurrentDigit = 3 Then
					If hsletter = 0 Then
						hsCurrentDigit = hsCurrentDigit -1
					Else
						assignletter
						vpmtimer.addtimer 700, "HighScoreCommitName()'"
						playclear pDMD
					End If
				End If
				If hsCurrentDigit < 3 Then
					If hsletter = 0 Then
						If hsCurrentDigit = 1 Then
						Else
							hsCurrentDigit = hsCurrentDigit -1
						End If
					Else
						assignletter
						hsCurrentDigit = hsCurrentDigit + 1
						HighScoreDisplayName()

					End If
				End If
		End if
	End Sub

	Dim hsletter
	hsletter = 1

	dim hsdigit:hsdigit = 1

	Sub assignletter
		if hscurrentdigit = 1 Then
			hsdigit = 1
		End If
		if hscurrentdigit = 2 Then
			hsdigit = 2
		End If
		if hscurrentdigit = 3 Then
			hsdigit = 3
		End If
		If hsletter = 1 Then 
			hsEnteredDigits(hsdigit) = "A"
		End If
		If hsletter = 2 Then 
			hsEnteredDigits(hsdigit) = "B"
		End If
		If hsletter = 3 Then 
			hsEnteredDigits(hsdigit) = "C"
		End If
		If hsletter = 4 Then 
			hsEnteredDigits(hsdigit) = "D"
		End If
		If hsletter = 5 Then 
			hsEnteredDigits(hsdigit) = "E"
		End If
		If hsletter = 6 Then 
			hsEnteredDigits(hsdigit) = "F"
		End If
		If hsletter = 7 Then 
			hsEnteredDigits(hsdigit) = "G"
		End If
		If hsletter = 8 Then 
			hsEnteredDigits(hsdigit) = "H"
		End If
		If hsletter = 9 Then 
			hsEnteredDigits(hsdigit) = "I"
		End If
		If hsletter = 10 Then 
			hsEnteredDigits(hsdigit) = "J"
		End If
		If hsletter = 11 Then 
			hsEnteredDigits(hsdigit) = "K"
		End If
		If hsletter = 12 Then 
			hsEnteredDigits(hsdigit) = "L"
		End If
		If hsletter = 13 Then 
			hsEnteredDigits(hsdigit) = "M"
		End If
		If hsletter = 14 Then 
			hsEnteredDigits(hsdigit) = "N"
		End If
		If hsletter = 15 Then 
			hsEnteredDigits(hsdigit) = "O"
		End If
		If hsletter = 16 Then 
			hsEnteredDigits(hsdigit) = "P"
		End If
		If hsletter = 17 Then 
			hsEnteredDigits(hsdigit) = "Q"
		End If
		If hsletter = 18 Then 
			hsEnteredDigits(hsdigit) = "R"
		End If
		If hsletter = 19 Then 
			hsEnteredDigits(hsdigit) = "S"
		End If
		If hsletter = 20 Then 
			hsEnteredDigits(hsdigit) = "T"
		End If
		If hsletter = 21 Then 
			hsEnteredDigits(hsdigit) = "U"
		End If
		If hsletter = 22 Then 
			hsEnteredDigits(hsdigit) = "V"
		End If
		If hsletter = 23 Then 
			hsEnteredDigits(hsdigit) = "W"
		End If
		If hsletter = 24 Then 
			hsEnteredDigits(hsdigit) = "X"
		End If
		If hsletter = 25 Then 
			hsEnteredDigits(hsdigit) = "Y"
		End If
		If hsletter = 26 Then 
			hsEnteredDigits(hsdigit) = "Z"
		End If

	End Sub

	Sub HighScorelabels
		PuPlayer.LabelSet pDMD,"HighScore","Enter Your Name :",1,""
		PuPlayer.LabelSet pDMD,"HighScoreL1","A",1,""
		PuPlayer.LabelSet pDMD,"HighScoreL2","",1,""
		PuPlayer.LabelSet pDMD,"HighScoreL3","",1,""
'		PuPlayer.LabelSet pDMD,"HighScoreL4",PlayerScore(CurrentPlayer),1,""
		hsletter = 1
	End Sub

	Sub HighScoreDisplayName()

		Select case hsLetter
		Case 0
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","<",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","<",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","<",1,""
		Case 1
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","A",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","A",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","A",1,""
		Case 2
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","B",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","B",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","B",1,""
		Case 3
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","C",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","C",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","C",1,""
		Case 4
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","D",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","D",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","D",1,""
		Case 5
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","E",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","E",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","E",1,""
		Case 6
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","F",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","F",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","F",1,""
		Case 7
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","G",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","G",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","G",1,""
		Case 8
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","H",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","H",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","H",1,""
		Case 9
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","I",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","I",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","I",1,""
		Case 10
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","J",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","J",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","J",1,""
		Case 11
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","K",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","K",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","K",1,""
		Case 12
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","L",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","L",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","L",1,""
		Case 13
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","M",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","M",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","M",1,""
		Case 14
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","N",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","N",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","N",1,""
		Case 15
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","O",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","O",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","O",1,""
		Case 16
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","P",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","P",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","P",1,""
		Case 17
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","Q",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","Q",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","Q",1,""
		Case 18
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","R",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","R",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","R",1,""
		Case 19
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","S",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","S",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","S",1,""
		Case 20
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","T",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","T",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","T",1,""
		Case 21
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","U",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","U",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","U",1,""
		Case 22
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","V",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","V",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","V",1,""
		Case 23
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","W",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","W",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","W",1,""
		Case 24
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","X",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","X",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","X",1,""
		Case 25
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","Y",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","Y",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","Y",1,""
		Case 26
			if(hsCurrentDigit = 1) then PuPlayer.LabelSet pDMD,"HighScoreL1","Z",1,""
			if(hsCurrentDigit = 2) then PuPlayer.LabelSet pDMD,"HighScoreL2","Z",1,""
			if(hsCurrentDigit = 3) then PuPlayer.LabelSet pDMD,"HighScoreL3","Z",1,""
		End Select
	End Sub

	' post the high score letters


	Sub HighScoreCommitName()
		playclear pDMD
		PuPlayer.SetLoop 2,0
		PuPlayer.SetLoop 7,0
		hsEnteredName = hsEnteredDigits(1) & hsEnteredDigits(2) & hsEnteredDigits(3)
		HighScoreName(3) = hsEnteredName
		checkorder
		osbtemp = hsEnteredName
		if osbkey="" Then
		Else
		SubmitOSBScore
		end If
		pDMDLabelHide "HighScoreIMG"
		EndOfBallComplete()
		PuPlayer.LabelSet pDMD,"HighScore","",1,""
		PuPlayer.LabelSet pDMD,"HighScoreL1","",1,""
		PuPlayer.LabelSet pDMD,"HighScoreL2"," ",1,""
		PuPlayer.LabelSet pDMD,"HighScoreL3"," ",1,""
'		PuPlayer.LabelSet pDMD,"HighScoreL4"," ",1,""
		hsbModeActive = False
	End Sub

sub playclear(chan)
		debug.print "play clear'd " & chan

		if chan = pMusic Then
			PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 4, ""FN"":11, ""VL"":0 }"
		End If

		if chan = pBackglass Then
			PuPlayer.playstop pDMD
		End If
	end Sub


'XXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXXX
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
'/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/
'\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
'/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/
'  ATTRACT MODE
'\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
'/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/ \/
'\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\ /\
' X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  X  
' 

	Sub StartAttractMode()
		DOF 323, DOFOn   'DOF MX - Attract Mode ON
		bAttractMode = True
		ChangeSong
		StartLightSeq
	End Sub

	Sub StopAttractMode()
		pDMDStartGame
		DOF 323, DOFOff   'DOF MX - Attract Mode Off
		bAttractMode = False
		LightSeqAttract.StopPlay		
	'StopSong
	End Sub

'--------------------------
'----------VR ROOM
'------------------------
DIM VRThings
DIM VRRoom

Sub LoadVRRoom
	for each VRThings in VR_Cab:VRThings.visible = 0:Next
	for each VRThings in VR_Min:VRThings.visible = 0:Next
	for each VRThings in VR_Mega:VRThings.visible = 0:Next

	If RenderingMode = 2 or VRTest Then
		VRRoom = VRRoomChoice
		'disable table objects that should not be visible
		ramp17.visible = 0
		Wall001.sidevisible = 0
		Wall002.sidevisible = 0
		ramp16.visible = 0
		ramp15.visible = 0
	Else
		VRRoom = 0
	End If
	If VRRoom = 1 Then
		for each VRThings in VR_Cab:VRThings.visible = 1:Next
		for each VRThings in VR_Min:VRThings.visible = 0:Next
		for each VRThings in VR_Mega:VRThings.visible = 0:Next
	End If
	If VRRoom = 2 Then
		for each VRThings in VR_Cab:VRThings.visible = 1:Next
		for each VRThings in VR_Min:VRThings.visible = 1:Next
		for each VRThings in VR_Mega:VRThings.visible = 0:Next
	End If
	If VRRoom = 3 Then
		for each VRThings in VR_Cab:VRThings.visible = 1:Next
		for each VRThings in VR_Min:VRThings.visible = 0:Next
		for each VRThings in VR_Mega:VRThings.visible = 1:Next
	End If
End Sub


'*****begin HAL playing against himself************

sub trigger018_hit	
If Activeball.VelY < -5 Then Exit Sub
        Trigger020.Enabled = True
        Trigger023.Enabled = True
LeftFlipper.RotateToEnd
LeftFlipper001.RotateToEnd
' Flipper Sound Trigger 1
Dim flipSounds1, flipPick1
flipSounds1 = Array("flipper_l01", "flipper_l02", "flipper_l03", "flipper_l04", "flipper_l05", "flipper_l06", "flipper_l07", "flipper_l08", "flipper_l09", "flipper_l10", "flipper_l11")
flipPick1 = Int(Rnd * (UBound(flipSounds1) + 1))
PlaySound flipSounds1(flipPick1)
timer065.enabled=1
end Sub

sub timer065_timer
LeftFlipper.RotateToStart
LeftFlipper001.RotateToStart
if ballsonplayfield > 1 Then
Timer065.interval=35
end if
if ballsonplayfield = 1 Then
Timer065.interval=100
end if
PlaySound SoundFX("fx_flipperdown",DOFFlippers), 0, 1, AudioPan(LeftFlipper), 0.05,0,0,1,AudioFade(LeftFlipper)
timer065.enabled=0
end Sub

sub trigger023_hit	
trigger018.enabled=1
Trigger019.enabled=1
Trigger023.enabled=0	
LeftFlipper.RotateToEnd
LeftFlipper001.RotateToEnd
' Flipper Sound Trigger 2
Dim flipSounds2, flipPick2
flipSounds2 = Array("flipper_l01", "flipper_l02", "flipper_l03", "flipper_l04", "flipper_l05", "flipper_l06", "flipper_l07", "flipper_l08", "flipper_l09", "flipper_l10", "flipper_l11")
flipPick2 = Int(Rnd * (UBound(flipSounds2) + 1))
PlaySound flipSounds2(flipPick2)

timer065.enabled=1
end Sub

sub trigger020_hit		
trigger018.enabled=1
Trigger019.enabled=1
trigger020.enabled=0
LeftFlipper.RotateToEnd
LeftFlipper001.RotateToEnd
' Flipper Sound Trigger 3
Dim flipSounds3, flipPick3
flipSounds3 = Array("flipper_l01", "flipper_l02", "flipper_l03", "flipper_l04", "flipper_l05", "flipper_l06", "flipper_l07", "flipper_l08", "flipper_l09", "flipper_l10", "flipper_l11")
flipPick3 = Int(Rnd * (UBound(flipSounds3) + 1))
PlaySound flipSounds3(flipPick3)

timer065.enabled=1
end Sub

sub trigger024_hit		
LeftFlipper.RotateToEnd
LeftFlipper001.RotateToEnd
' Flipper Sound Trigger 4
Dim flipSounds4, flipPick4
flipSounds4 = Array("flipper_l01", "flipper_l02", "flipper_l03", "flipper_l04", "flipper_l05", "flipper_l06", "flipper_l07", "flipper_l08", "flipper_l09", "flipper_l10", "flipper_l11")
flipPick4 = Int(Rnd * (UBound(flipSounds4) + 1))
PlaySound flipSounds4(flipPick4)

timer065.enabled=1
end Sub

sub trigger019_hit	
If Activeball.VelY < -5 Then Exit Sub
        Trigger022.Enabled = True
        Trigger021.Enabled = True
       RightFlipper.RotateToEnd
RightFlipper001.RotateToEnd
' Flipper Sound Trigger 5
Dim flipSounds5, flipPick5
flipSounds5 = Array("flipper_l01", "flipper_l02", "flipper_l03", "flipper_l04", "flipper_l05", "flipper_l06", "flipper_l07", "flipper_l08", "flipper_l09", "flipper_l10", "flipper_l11")
flipPick5 = Int(Rnd * (UBound(flipSounds5) + 1))
PlaySound flipSounds5(flipPick5)

Timer066.enabled=1
end Sub

sub trigger022_hit	
trigger018.Enabled=1
Trigger019.Enabled=1	
trigger022.enabled=0
RightFlipper.RotateToEnd
RightFlipper001.RotateToEnd
' Flipper Sound Trigger 6
Dim flipSounds6, flipPick6
flipSounds6 = Array("flipper_r01", "flipper_r02", "flipper_r03", "flipper_r04", "flipper_r05", "flipper_r06", "flipper_r07", "flipper_r08", "flipper_r09", "flipper_r10", "flipper_r11")
flipPick6 = Int(Rnd * (UBound(flipSounds6) + 1))
PlaySound flipSounds6(flipPick6)

Timer066.enabled=1
end Sub

sub trigger021_hit	
trigger018.enabled=1
Trigger019.enabled=1	
trigger021.enabled=0
RightFlipper.RotateToEnd
RightFlipper001.RotateToEnd
' Flipper Sound Trigger 7
Dim flipSounds7, flipPick7
flipSounds7 = Array("flipper_r01", "flipper_r02", "flipper_r03", "flipper_r04", "flipper_r05", "flipper_r06", "flipper_r07", "flipper_r08", "flipper_r09", "flipper_r10", "flipper_r11")
flipPick7 = Int(Rnd * (UBound(flipSounds7) + 1))
PlaySound flipSounds7(flipPick7)

Timer066.enabled=1
end Sub

sub trigger025_hit		
RightFlipper.RotateToEnd
RightFlipper001.RotateToEnd
Dim flipSounds8, flipPick8
flipSounds8 = Array("flipper_r01", "flipper_r02", "flipper_r03", "flipper_r04", "flipper_r05", "flipper_r06", "flipper_r07", "flipper_r08", "flipper_r09", "flipper_r10", "flipper_r11")
flipPick8 = Int(Rnd * (UBound(flipSounds8) + 1))
PlaySound flipSounds8(flipPick8)
Timer066.enabled=1
end Sub

sub Timer066_timer
RightFlipper.RotateToStart
RightFlipper001.RotateToStart
if ballsonplayfield > 1 Then
timer066.interval=35
end if
if ballsonplayfield = 1 Then
timer066.interval=100
end if
PlaySound SoundFX("fx_flipperdown",DOFFlippers), 0, 1, AudioPan(LeftFlipper), 0.05,0,0,1,AudioFade(LeftFlipper)
Timer066.enabled=0
end Sub

sub Kicker025_Hit 'hal kicker for autoplay
Plunger.AutoPlunger = True
kicker025.timerenabled=1
end sub

sub kicker025_timer 'hal kicker for autoplay
kicker025.kick 0, 40
'playsound "fx_kicker"
playsound "Plunger"
plunger.fire
Plunger.AutoPlunger = False
kicker025.enabled=0
kicker025.timerenabled=0
end Sub

Sub Trigger029_Hit()
BumperLactive
End Sub
Sub Trigger030_Hit()
BumperRactive
End Sub

Sub halgame
	If bGameInPLay = False Then
		trigger018.enabled=1
		Trigger019.enabled=1
		Trigger020.enabled=1
		Trigger021.enabled=1
		Trigger022.enabled=1
		Trigger023.enabled=1
		Trigger024.enabled=1
		Trigger025.enabled=1
		Trigger029.enabled=1
		Trigger030.enabled=1
		Trigger026.enabled=1
		Kicker025.enabled=1
		Wall053.collidable = 1
		halplay=1
		ResetForNewGame()	
	End If
End sub

Sub HalgameOFF
	Trigger018.enabled=0
	Trigger019.enabled=0
	Trigger020.enabled=0
	Trigger021.enabled=0
	Trigger022.enabled=0
	Trigger023.enabled=0
	Trigger024.enabled=0
	Trigger025.enabled=0
	Trigger029.enabled=0
	Trigger030.enabled=0
	Trigger026.enabled=0
	kicker025.enabled=0
	kicker025.timerenabled=0
	Wall053.collidable = 0
	Plunger.AutoPlunger = False
	halplay=0
	EndOfGame()
	timer067.enabled=0
End Sub

Sub timer067_timer
halgame
End Sub


Sub Trigger026_Hit  'when hal is playing and a ball doesnt clear the launch lane, this will shoot it back out
if halplay=1 then
    activeball.VelY = -60
    PlaySound "fx_kicker"
end if
End Sub

'*****end HAL playing against himself************

dim halplay
halplay = 0

'*****AnimBallScoop
Dim DropStep2, DropTimer2, vanishBall
DropStep2 = 0


Sub DropBallTimer_Timer()
    On Error Resume Next

    If DropStep2 < 2 Then
        If vanishBall Is Nothing Then
            DropBallTimer.Enabled = False
            Exit Sub
        End If

        vanishBall.Z = vanishBall.Z - 20
        DropStep2 = DropStep2 + 1
    Else
        If Not vanishBall Is Nothing Then vanishBall.Visible = False
        DropBallTimer.Enabled = False
        Set vanishBall = Nothing     ' <-- Clear reference here
    End If
End Sub


Sub StartDropAnimation(ball)
    Set vanishBall = ball
    DropStep2 = 0
    DropBallTimer.Enabled = True
End Sub

'--------------
Dim WheelAngle : WheelAngle = 0 
Dim WheelVel : WheelVel = 0     
Dim Friction : Friction = 0.92  ' Sensation de poids lourd

' --- ÉVÉNEMENTS DES 16 TRIGGERS ---
Sub T0_Hit(): WheelCollision(0)     : End Sub
Sub T1_Hit(): WheelCollision(22.5)  : End Sub
Sub T2_Hit(): WheelCollision(45)    : End Sub
Sub T3_Hit(): WheelCollision(67.5)  : End Sub
Sub T4_Hit(): WheelCollision(90)    : End Sub
Sub T5_Hit(): WheelCollision(112.5) : End Sub
Sub T6_Hit(): WheelCollision(135)   : End Sub
Sub T7_Hit(): WheelCollision(157.5) : End Sub
Sub T8_Hit(): WheelCollision(180)   : End Sub
Sub T9_Hit(): WheelCollision(202.5) : End Sub
Sub T10_Hit(): WheelCollision(225)   : End Sub
Sub T11_Hit(): WheelCollision(247.5) : End Sub
Sub T12_Hit(): WheelCollision(270)   : End Sub
Sub T13_Hit(): WheelCollision(292.5) : End Sub
Sub T14_Hit(): WheelCollision(315)   : End Sub
Sub T15_Hit(): WheelCollision(337.5) : End Sub

Sub WheelCollision(TriggerAngle)
    Dim Diff
    Diff = Abs(WheelAngle - TriggerAngle)
    If Diff > 180 Then Diff = 360 - Diff 

    ' Précision accrue : On ne déclenche que si la primitive est vraiment là
    If Diff < 15 Then 
        Dim Force
        ' Calcul de la force (poids lourd)
        Force = ((Abs(ActiveBall.VelX) + Abs(ActiveBall.VelY)) / 2) * 0.9
'		Force = ((Abs(ActiveBall.VelX) + Abs(ActiveBall.VelY)) / 2) * 1.2
'		Force = (Abs(ActiveBall.VelX) + Abs(ActiveBall.VelY)) * 0.8
        
        ' Limitation de la vitesse max
'        If Force > 8 Then Force = 8 
		If Force > 13 Then Force = 13 
        
        ' Sens de rotation selon l'arrivée de la bille
        If ActiveBall.VelX > 0 Then WheelVel = Force Else WheelVel = -Force
        
        WheelTimer.Enabled = True
        PlaySound "fx_rubber2" 
		WeelUPcount = WeelUPcount + 1
		AwardBonusWeelUP
    End If
End Sub

Sub WheelTimer_Timer()
    WheelAngle = WheelAngle + WheelVel
    
    ' Boucle d'angle propre
    WheelAngle = WheelAngle Mod 360
    If WheelAngle < 0 Then WheelAngle = WheelAngle + 360
    
    ' Mise à jour de ta petite primitive
    Primitive036.ObjRotZ = WheelAngle
	Primitive037.ObjRotZ = WheelAngle
    
    ' Friction pour effet de masse
    WheelVel = WheelVel * Friction
    
    ' Arrêt net
    If Abs(WheelVel) < 0.1 Then
        WheelVel = 0
        WheelTimer.Enabled = False
        CheckFinalPosition ' Pour tes 8 zones de bonus
    End If
End Sub

Sub CheckFinalPosition()
    ' Chaque zone fait 45 degrés
    Dim Zone
    Zone = Int(WheelAngle / 45) ' Donne un chiffre entre 0 et 7

    Select Case Zone
        Case 0 : ' Zone 1 (0 à 44°)
        Case 1 : ' Zone 2 (45 à 89°)
        Case 2 : ' Zone 3 (90 à 134°)
        Case 3 : ' Zone 4 (135 à 179°)
        Case 4 : ' Zone 5 (180 à 224°)
        Case 5 : ' Zone 6 (225 à 269°)
        Case 6 : ' Zone 7 (270 à 314°)
        Case 7 : ' Zone 8 (315 à 359°)
    End Select
End Sub

Sub AwardBonusWeelUP
	If WeelUPcount >= 10 Then
		WeelUPcount = 0
		AddScore2 160000
		AddMB2
		Playsound "Fx_BonusC2"
		pDMDmessage2L "Special Bonus","Add 1 Ball",1
		if UseUltraDMD = 1 then UDMD "SPECIAL BONUS", "ADD 1 BALL", 3000
		EnableBallSaver 15
	Else 
		AddScore2 16000
	End If 
End Sub 
'----------------------

Sub Start_Mode_Multiball
	DOF 482, DOFOn
	bMultiBallMode = True
	RapidComboTimer.Enabled = False
	StopMi1
	StopMi2
	StopMi3
	StopMi4
	StopMi5
	LiRiver001.state = 0
	LiRiver002.state = 0
	LiRiver003.state = 0
	LiRiver004.state = 0
	LiRiver005.state = 0
	LiStart001.state = 0
	LiStart002.state = 0
	PuPEvent 809
	ChangeSong
'	Playsound "Vo_MBstart"
	pDMDLabelPulseImage "Multiball",3000,0
	pDMDmessage3L "","","Indian JACKPOT Enabled",1
	if UseUltraDMD = 1 then UDMD "START", "MULTIBALL", 3000
	MBLock_Sav(CurrentPlayer) = 6
	StartJackpotMB
	ChangeSong
	AddScore2 35000
	EnableBallSaver 15
	vpmtimer.addtimer 3000, "AddMB2 '"
	vpmtimer.addtimer 6000, "AddMB2 '"
	CheckLightMB
End Sub

Sub End_Mode_Multiball
	DOF 482, DOFOff
	bMultiBallMode = False
	MusicActive = 0
	ChangeSong
	MBLock_Sav(CurrentPlayer) = 0
	SlingCount(CurrentPlayer) = 0
	MBLockActive(CurrentPlayer) = False
	CheckLightMB
	CheckLightStart
	EndJackpotMB
	If JackpotMB <= 5 Then ResetRapidCombo 
End Sub

Sub CheckLightMB
	If MBLock_Sav(CurrentPlayer) = 0 Then LiLock001.State = 0 : LiLock002.State = 0 : LiMB.State = 0 : MBLockActive(CurrentPlayer) = False
	If MBLock_Sav(CurrentPlayer) = 1 Then LiLock001.State = 2 : LiLock002.State = 0 : LiMB.State = 0 : MBLockActive(CurrentPlayer) = True
	If MBLock_Sav(CurrentPlayer) = 2 Then LiLock001.State = 1 : LiLock002.State = 0 : LiMB.State = 0 : MBLockActive(CurrentPlayer) = False
	If MBLock_Sav(CurrentPlayer) = 3 Then LiLock001.State = 1 : LiLock002.State = 2 : LiMB.State = 0 : MBLockActive(CurrentPlayer) = True
	If MBLock_Sav(CurrentPlayer) = 4 Then LiLock001.State = 1 : LiLock002.State = 1 : LiMB.State = 0 : MBLockActive(CurrentPlayer) = False
	If MBLock_Sav(CurrentPlayer) = 5 Then LiLock001.State = 0 : LiLock002.State = 0 : LiMB.State = 2 : MBLockActive(CurrentPlayer) = True 
	If MBLock_Sav(CurrentPlayer) = 6 Then LiLock001.State = 1 : LiLock002.State = 1 : LiMB.State = 1 : MBLockActive(CurrentPlayer) = False
': Playsound "Vo_MBisLit"
End Sub

Sub AwardJackpotMB
	If JackpotMB = 1 Then PlaySound "Vo_Jackpot" : Addscore2 1000000 : DOF 450, DOFPulse : pDMDmessage2L "JACKPOT","1 Million",1 : if UseUltraDMD = 1 then UDMD "JACKPOT", "1 M", 3000
	If JackpotMB = 2 Then PlaySound "Vo_Jackpot" : Addscore2 1000000 : DOF 450, DOFPulse : pDMDmessage2L "JACKPOT","1 Million",1 : if UseUltraDMD = 1 then UDMD "JACKPOT", "1 M", 3000
	If JackpotMB = 3 Then PlaySound "Vo_Jackpot" : Addscore2 2000000 : DOF 450, DOFPulse : pDMDmessage2L "JACKPOT","2 Million",1 : if UseUltraDMD = 1 then UDMD "JACKPOT X2", "2 M", 3000
	If JackpotMB = 4 Then PlaySound "Vo_Jackpot" : Addscore2 2000000 : DOF 450, DOFPulse : pDMDmessage2L "JACKPOT","2 Million",1 : if UseUltraDMD = 1 then UDMD "JACKPOT X2", "2 M", 3000
	If JackpotMB = 5 Then ResetRapidCombo : PlaySound "Vo_Jackpot" : Addscore2 5000000 : DOF 450, DOFPulse : pDMDmessage2L "SUPER JACKPOT","5 Million",1 : if UseUltraDMD = 1 then UDMD "SUPER JACKPOT", "5 M", 3000
End Sub
Sub StartJackpotMB
	JackpotMB = 0
	LiRCombo001.state = 2
	LiRCombo002.state = 2
	LiRCombo003.state = 2
	LiRCombo004.state = 2
	LiRCombo005.state = 2
	LiRCombo006.state = 2
End Sub

Sub EndJackpotMB
	JackpotMB = 0
	LiRCombo001.state = 0
	LiRCombo002.state = 0
	LiRCombo003.state = 0
	LiRCombo004.state = 0
	LiRCombo005.state = 0
	LiRCombo006.state = 0
End Sub

Sub AddMB1
	PlaySoundAt SoundFXDOF("fx_Ballrel", 123, DOFPulse, DOFContactors), BallRelease
	DOF 132, DOFPulse 
	bAutoPlunger = True
	LightEffect 4
	KickerAuto.CreateSizedBallWithMass BallSize / 2, BallMass
	KickerAuto.Kick 10, 1
	EnableBallSaver 15 
End Sub

Sub AddMB2
	PlaySoundAt SoundFXDOF("fx_Ballrel", 123, DOFPulse, DOFContactors), BallRelease
	DOF 132, DOFPulse
	bAutoPlunger = True
	LightEffect 4
'	EnableBallSaver 15
	KickerAuto.CreateSizedBallWithMass BallSize / 2, BallMass
	KickerAuto.Kick 10, 1
    BallsOnPlayfield = BallsOnPlayfield + 1  
End Sub

'------------ MISSIONS
'Dim Mission1_State(4) 'ARROW x6 LiRCombo004 ===> passé à x4 car trop difficile
'Dim Mission2_State(4) 'AXE spinner G et L x40
'Dim Mission3_State(4) 'BEAR Bumber Hits x10
'Dim Mission4_State(4) 'HAWK x5 LiRCombo002 et 5x LiRCombo005
'Dim Mission5_State(4) 'WOLF 4x LiThunder
'Dim MI1Count 'Mi1
'Dim MI2Count 'Mi2
'Dim MI3Count 'Mi3
'Dim MI4LCount 'Mi4
'Dim MI4RCount 'Mi4
'Dim MI5Count 'Mi5

Dim CountTimerMIValue

Sub CountTimerMIValueTimer_Timer()
	CountTimerMIValue = CountTimerMIValue - 1
	puPlayer.LabelSet pDMD,"CountTimerMI","" & FormatNumber(CountTimerMIValue, 0),1,""
End Sub 

Sub StartCountTimerMission
	CountTimerMIValue = 120
	CountTimerMIValueTimer.Enabled = True
	pDMDLabelShow "TimerMI"
	puPlayer.LabelSet pDMD,"CountTimerMI","" & FormatNumber(CountTimerMIValue, 0),1,""
End Sub

Sub EndCountTimerMission
	CountTimerMIValue = 0
	CountTimerMIValueTimer.Enabled = False
	pDMDLabelHide "TimerMI"
	puPlayer.LabelSet pDMD,"CountTimerMI","" & FormatNumber(CountTimerMIValue, 0),0,""
End Sub

Sub MissionsTimer_Timer()
	If Mission1_State(CurrentPlayer) = 2 Then LoseMi1
	If Mission2_State(CurrentPlayer) = 2 Then LoseMi2
	If Mission3_State(CurrentPlayer) = 2 Then LoseMi3
	If Mission4_State(CurrentPlayer) = 2 Then LoseMi4
	If Mission5_State(CurrentPlayer) = 2 Then LoseMi5
	pDMDmessage3L "","","Time is Up",1
	MissionsTimer.Enabled = False
	MissionActive = False
End Sub

Sub StartMi1
	Pupevent 803
	DOF 351, DOFPulse 'lettre ARROW
	DOF 356, DOFPulse 'fx L et R
	Bonus6Count = Bonus6Count + 1
	StartCountTimerMission
	MissionsTimer.Enabled = True
	Flasher004.ImageA = "FlasherArrow"
	Flasher006.ImageA = "RulesArrow"
	MissionActive = True
	Mission1_State(CurrentPlayer) = 2
	LiMiss001.State = 2
	Mi1Count = 0
	LiRCombo004.State = 2
	Playsound "Vo_ArrowStart"
'	pDMDmessage2L "Mission Arrow","Ramp Canoe x5",1
	if UseUltraDMD = 1 then UDMD "MISSION ARROW", "CANOE RAMP X5", 3000
End Sub
Sub StopMi1
	EndCountTimerMission
	MissionsTimer.Enabled = False
	If Mission1_State(CurrentPlayer) >= 3 Then 
		LiMiss001.State = 1 
	Else 
		LiMiss001.State = 0
		Mission1_State(CurrentPlayer) = 0
	End If 
	Mi1Count = 0
	LiRCombo004.State = 0
	ResetTargetRiver
	MissionActive = False
	RotateMission
	Flasher004.ImageA = "FlasherNeutre"
	Flasher006.ImageA = "Rules"
End Sub
Sub AwardMi1
	If Mi1Count >= 4 Then
		AddScore2 10000000
		TargetRiverCount(CurrentPlayer) = 0
		Mission1_State(CurrentPlayer) = 3
		LiMiss001.State = 1
		Playsound"Vo_SuccessMission"
		pDMDmessage2L "Mission Arrow","Award 10 M",1
		if UseUltraDMD = 1 then UDMD "ARROW SUCCESS", "10 M", 3000
		'PUPEVENT
		StopMi1
		vpmtimer.addtimer 3500, "AwardAllMissions '"
	End If
End Sub
Sub LoseMi1
	AddScore2 5000
	TargetRiverCount(CurrentPlayer) = 0
	Playsound "Vo_TimeOut"
	pDMDmessage2L "Mission Arrow","FAILED",1
	if UseUltraDMD = 1 then UDMD "MISSION ARROW", "FAILED", 3000
	StopMi1
End Sub
'---
Sub StartMi2
	Pupevent 804
	DOF 355, DOFPulse 'lettre -axe-
	DOF 356, DOFPulse 'fx L et R
	Bonus6Count = Bonus6Count + 1
	StartCountTimerMission
	MissionsTimer.Enabled = True
	Flasher004.ImageA = "FlasherAxe"
	Flasher006.ImageA = "RulesAXE"
	MissionActive = True
	Mission2_State(CurrentPlayer) = 2
	LiMiss002.State = 2
	Mi2Count = 0
	LiRCombo001.State = 2
	LiRCombo006.State = 2
	Playsound "Vo_AxeStart"
'	pDMDmessage2L "Mission Axe","Spinner LR x40",1
	if UseUltraDMD = 1 then UDMD "MISSION AXE", "SPINNER LR X40", 3000
End Sub
Sub StopMi2
	EndCountTimerMission
	MissionsTimer.Enabled = False
	If Mission2_State(CurrentPlayer) >= 3 Then 
		LiMiss002.State = 1 
	Else 
		LiMiss002.State = 0
		Mission2_State(CurrentPlayer) = 0
	End If 
	Mi2Count = 0
	LiRCombo001.State = 0
	LiRCombo006.State = 0
	ResetTargetRiver
	MissionActive = False
	RotateMission
	Flasher004.ImageA = "FlasherNeutre"
	Flasher006.ImageA = "Rules"
End Sub
Sub AwardMi2
	If Mi2Count >= 40 Then
		AddScore2 10000000
		TargetRiverCount(CurrentPlayer) = 0
		Mission2_State(CurrentPlayer) = 3
		LiMiss002.State = 1
		Playsound"Vo_SuccessMission"
		pDMDmessage2L "Mission Axe","Award 10 M",1
		if UseUltraDMD = 1 then UDMD "AXE SUCCESS", "10 M", 3000
		'PUPEVENT
		StopMi2
		vpmtimer.addtimer 3500, "AwardAllMissions '"
	End If
End Sub
Sub LoseMi2
	AddScore2 5000
	TargetRiverCount(CurrentPlayer) = 0
	Playsound "Vo_TimeOut"
	pDMDmessage2L "Mission Axe","FAILED",1
	if UseUltraDMD = 1 then UDMD "MISSION AXE", "FAILED", 3000
	StopMi2
End Sub
'-----
Sub StartMi3
	Pupevent 805
	DOF 352, DOFPulse 'lettre bear
	DOF 356, DOFPulse 'fx L et R
	Bonus6Count = Bonus6Count + 1
	StartCountTimerMission
	MissionsTimer.Enabled = True
	Flasher004.ImageA = "FlasherBear"
	Flasher006.ImageA = "RulesBEAR"
	MissionActive = True
	Mission3_State(CurrentPlayer) = 2
	LiMiss003.State = 2
	Mi3Count = 0
	bumpersmalllight1.State = 2
	bumpersmalllight2.State = 2
	bumpersmalllight3.State = 2
	FlInitBumper 1, "green"
	FlInitBumper 2, "green"
	FlInitBumper 3, "green"
	Playsound "Vo_BearStart"
'	pDMDmessage2L "Mission Bear","Bumper Hit",1
	if UseUltraDMD = 1 then UDMD "MISSION BEAR", "BUMPER HIT", 3000
End Sub
Sub StopMi3
	EndCountTimerMission
	MissionsTimer.Enabled = False	
	If Mission3_State(CurrentPlayer) >= 3 Then 
		LiMiss003.State = 1 
	Else 
		LiMiss003.State = 0
		Mission3_State(CurrentPlayer) = 0
	End If 
	Mi3Count = 0
	bumpersmalllight1.State = 1
	bumpersmalllight2.State = 1
	bumpersmalllight3.State = 1
	ResetTargetRiver
	FlInitBumper 1, "red"
	FlInitBumper 2, "red"
	FlInitBumper 3, "red"
	MissionActive = False	
	RotateMission
	Flasher004.ImageA = "FlasherNeutre"
	Flasher006.ImageA = "Rules"
End Sub
Sub AwardMi3
	If Mi3Count >= 10 Then
		AddScore2 10000000
		TargetRiverCount(CurrentPlayer) = 0
		Mission3_State(CurrentPlayer) = 3
		LiMiss003.State = 1
		Playsound"Vo_SuccessMission"
		pDMDmessage2L "Mission Bear","Award 10 M",1
		if UseUltraDMD = 1 then UDMD "BEAR SUCCESS", "10 M", 3000
		'PUPEVENT
		StopMi3
		vpmtimer.addtimer 3500, "AwardAllMissions '"
	End If
End Sub
Sub LoseMi3
	AddScore2 5000
	TargetRiverCount(CurrentPlayer) = 0
	Playsound "Vo_TimeOut"
	pDMDmessage2L "Mission Bear","FAILED",1
	if UseUltraDMD = 1 then UDMD "MISSION BEAR", "FAILED", 3000
	StopMi3
End Sub
'-----
Sub StartMi4
	Pupevent 806
	DOF 353, DOFPulse 'lettre HAWK
	DOF 356, DOFPulse 'fx L et R
	Bonus6Count = Bonus6Count + 1
	StartCountTimerMission
	MissionsTimer.Enabled = True
	Flasher004.ImageA = "FlasherHawk"
	Flasher006.ImageA = "RulesHAWK"
	MissionActive = True
	Mission4_State(CurrentPlayer) = 2
	LiMiss004.State = 2
	Mi4LCount = 0
	Mi4RCount = 0
	LiRCombo002.State = 2
	LiRCombo005.State = 2
	Playsound "Vo_HawkStart"
'	pDMDmessage2L "Mission Hawk","Shoot RAMPS",1
	if UseUltraDMD = 1 then UDMD "MISSION HAWK", "HIT RAMPS", 3000
End Sub
Sub StopMi4
	EndCountTimerMission
	MissionsTimer.Enabled = False
	If Mission4_State(CurrentPlayer) >= 3 Then 
		LiMiss004.State = 1 
	Else 
		LiMiss004.State = 0
		Mission4_State(CurrentPlayer) = 0
	End If 
	Mi4LCount = 0
	Mi4RCount = 0
	LiRCombo002.State = 0
	LiRCombo005.State = 0
	ResetTargetRiver
	MissionActive = False
	RotateMission
	Flasher004.ImageA = "FlasherNeutre"
	Flasher006.ImageA = "RulesAXE"
End Sub
Sub AwardMi4
	If Mi4LCount >= 5 Then Mi4LCount = 5 : LiRCombo002.State = 0
	If Mi4RCount >= 5 Then Mi4RCount = 5 : LiRCombo005.State = 0
	If Mi4LCount >= 5 And Mi4RCount >= 5 Then
		AddScore2 10000000
		TargetRiverCount(CurrentPlayer) = 0
		Mission4_State(CurrentPlayer) = 3
		LiMiss004.State = 1
		Playsound"Vo_SuccessMission"
		pDMDmessage2L "Mission Hawk","Award 10 M",1
		if UseUltraDMD = 1 then UDMD "HAWK SUCCESS", "10 M", 3000
		'PUPEVENT
		StopMi4
		vpmtimer.addtimer 3500, "AwardAllMissions '"
	End If
End Sub
Sub LoseMi4
	AddScore2 5000
	TargetRiverCount(CurrentPlayer) = 0
	Playsound "Vo_TimeOut"
	pDMDmessage2L "Mission Hawk","FAILED",1
	if UseUltraDMD = 1 then UDMD "MISSION HAWK", "FAILED", 3000
	StopMi4
End Sub
'---
Sub StartMi5
	Pupevent 807
	DOF 354, DOFPulse 'lettre wolf
	DOF 356, DOFPulse 'fx L et R
	Bonus6Count = Bonus6Count + 1
	StartCountTimerMission
	MissionsTimer.Enabled = True
	Flasher004.ImageA = "FlasherWolf"
	Flasher006.ImageA = "RulesWOLF"
	MissionActive = True
	Mission5_State(CurrentPlayer) = 2
	LiMiss005.State = 2
	Mi5Count = 0
	LiThunder.State = 2
	Playsound "Vo_WolfStart"
'	pDMDmessage2L "Mission Wolf","Thunder x4",1
	if UseUltraDMD = 1 then UDMD "MISSION WOLF", "THUNDER X4", 3000
End Sub
Sub StopMi5
	EndCountTimerMission
	MissionsTimer.Enabled = False
	If Mission5_State(CurrentPlayer) >= 3 Then 
		LiMiss005.State = 1 
	Else 
		LiMiss005.State = 0
		Mission5_State(CurrentPlayer) = 0
	End If 
	Mi5Count = 0
	LiThunder.State = 0
	ResetTargetRiver
	MissionActive = False
	RotateMission
	Flasher004.ImageA = "FlasherNeutre"
	Flasher006.ImageA = "Rules"
End Sub
Sub AwardMi5
	If Mi5Count >= 4 Then
		AddScore2 10000000
		TargetRiverCount(CurrentPlayer) = 0
		Mission5_State(CurrentPlayer) = 3
		LiMiss005.State = 1
		Playsound"Vo_SuccessMission"
		pDMDmessage2L "Mission Wolf","Award 10 M",1
		if UseUltraDMD = 1 then UDMD "WOLF SUCCESS", "10 M", 3000
		'PUPEVENT
		StopMi5
		vpmtimer.addtimer 3500, "AwardAllMissions '"
	End If
End Sub
Sub LoseMi5
	AddScore2 5000
	TargetRiverCount(CurrentPlayer) = 0
	Playsound "Vo_TimeOut"
	pDMDmessage2L "Mission Wolf","FAILED",1
	if UseUltraDMD = 1 then UDMD "MISSION WOLF", "FAILED", 3000
	StopMi5
End Sub

Sub CheckStartMission
	If LiStart001.state=0 And LiStart002.state=0 Then
		RapidComboTimer.Enabled = False
		If LiMiss001.state = 2 Then
			StartMi1
		Elseif LiMiss002.state = 2 Then 
			StartMi2
		Elseif LiMiss003.state = 2 Then 
			StartMi3
		Elseif LiMiss004.state = 2 Then 
			StartMi4
		Elseif LiMiss005.state = 2 Then 
			StartMi5
		End If
	End If
End Sub

Sub AwardAllMissions
	If Mission1_State(CurrentPlayer) = 3 And Mission2_State(CurrentPlayer) = 3 And Mission3_State(CurrentPlayer) = 3 And Mission4_State(CurrentPlayer) = 3 And Mission5_State(CurrentPlayer) = 3 Then 
		Addscore2 20000000
		pDMDmessage2L "All Mission","Award 20M",1
		if UseUltraDMD = 1 then UDMD "ALL MISSION", "AWARD 20M", 3000
		ResetAllMissions
	End If 
End Sub
'0=Mission Off / 1= Mission pré-sellection / 2 = Mission en cours / 3= Mission réussi
Sub ResetAllMissions
	Mission1_State(CurrentPlayer) = 0 
	Mission2_State(CurrentPlayer) = 0
	Mission3_State(CurrentPlayer) = 0
	Mission4_State(CurrentPlayer) = 0
	Mission5_State(CurrentPlayer) = 0
	StopMi1
	StopMi2
	StopMi3
	StopMi4
	StopMi5
End Sub

' --- VARIABLES DE SÉLECTION ---
Dim CurrentSelection : CurrentSelection = 1 ' Pointeur de mission (1 à 5)

' --- FONCTION DE ROTATION (MODE 360) ---
Sub RotateMission()
    ' 1. VERROU : On vérifie si une mission est déjà en cours (Statut 2)
    ' Si oui, on sort de la fonction sans rien changer.
    If Mission1_State(CurrentPlayer) = 2 Then Exit Sub
    If Mission2_State(CurrentPlayer) = 2 Then Exit Sub
    If Mission3_State(CurrentPlayer) = 2 Then Exit Sub
    If Mission4_State(CurrentPlayer) = 2 Then Exit Sub
    If Mission5_State(CurrentPlayer) = 2 Then Exit Sub

    Dim Found : Found = False
    Dim Safety : Safety = 0
    Dim CheckState

    ' 2. Boucle pour chercher la prochaine mission disponible (Statut 0 ou 1)
    Do While Not Found And Safety < 5
        CurrentSelection = CurrentSelection + 1
        If CurrentSelection > 5 Then CurrentSelection = 1 
        
        CheckState = GetMissionState(CurrentSelection)
        
        ' On ne sélectionne que si la mission est libre (0)
        ' On saute si elle est réussie (3)
        If CheckState = 0 Then 
            Found = True
        End If
        Safety = Safety + 1
    Loop

    ' 3. Mise à jour si une nouvelle mission libre est trouvée
    If Found Then
        UpdateMissionStatusVariables
        UpdateMissionVisuals
        PlaySound "fx_scroll" 
    End If
End Sub

' --- SYNCHRONISATION DES VARIABLES ---
Sub UpdateMissionStatusVariables()
    ' On remet à 0 toutes les missions qui étaient en "pré-sélection" (1)
    If Mission1_State(CurrentPlayer) = 1 Then Mission1_State(CurrentPlayer) = 0
    If Mission2_State(CurrentPlayer) = 1 Then Mission2_State(CurrentPlayer) = 0
    If Mission3_State(CurrentPlayer) = 1 Then Mission3_State(CurrentPlayer) = 0
    If Mission4_State(CurrentPlayer) = 1 Then Mission4_State(CurrentPlayer) = 0
    If Mission5_State(CurrentPlayer) = 1 Then Mission5_State(CurrentPlayer) = 0

    ' On passe la nouvelle sélection au statut 1 (Pré-sélectionnée)
    Select Case CurrentSelection
        Case 1: Mission1_State(CurrentPlayer) = 1
        Case 2: Mission2_State(CurrentPlayer) = 1
        Case 3: Mission3_State(CurrentPlayer) = 1
        Case 4: Mission4_State(CurrentPlayer) = 1
        Case 5: Mission5_State(CurrentPlayer) = 1
    End Select
End Sub

' --- GESTION DES LUMIÈRES (LiMiss001 à LiMiss005) ---
Sub UpdateMissionVisuals()
    ' Mission 1
    UpdateSingleLight LiMiss001, Mission1_State(CurrentPlayer)
    ' Mission 2
    UpdateSingleLight LiMiss002, Mission2_State(CurrentPlayer)
    ' Mission 3
    UpdateSingleLight LiMiss003, Mission3_State(CurrentPlayer)
    ' Mission 4
    UpdateSingleLight LiMiss004, Mission4_State(CurrentPlayer)
    ' Mission 5
    UpdateSingleLight LiMiss005, Mission5_State(CurrentPlayer)
End Sub

' Sub utilitaire pour éviter de répéter le code des lumières
Sub UpdateSingleLight(LightObj, StateVariable)
    Select Case StateVariable
        Case 0: LightObj.State = 0 ' Éteint (Off)
        Case 1: LightObj.State = 2 ' Clignotant (Pré-sélection)
        Case 2: LightObj.State = 2 ' Clignotant (En cours)
        Case 3: LightObj.State = 1 ' Fixe (Réussi)
    End Select
End Sub

' --- LECTURE DES ÉTATS ---
Function GetMissionState(Index)
    Select Case Index
        Case 1: GetMissionState = Mission1_State(CurrentPlayer)
        Case 2: GetMissionState = Mission2_State(CurrentPlayer)
        Case 3: GetMissionState = Mission3_State(CurrentPlayer)
        Case 4: GetMissionState = Mission4_State(CurrentPlayer)
        Case 5: GetMissionState = Mission5_State(CurrentPlayer)
    End Select
End Function

Sub CheckPalmUPvisible
	If PFupActive = True Then
		GlowBatLightLeft2.State = 1
		GlowBatLightRight2.State = 1
		FlipperULSh001.visible = 0
		FlipperURSh.visible = 0
		glowbatleft2.visible = 1
		glowbatright2.visible = 1
		LFLogo002.visible = 0 
		RFLogo001.visible = 0
	Else 
		GlowBatLightLeft2.State = 0
		GlowBatLightRight2.State = 0
		FlipperULSh001.visible = 1
		FlipperURSh.visible = 1
		glowbatleft2.visible = 0
		glowbatright2.visible = 0
		LFLogo002.visible = 1
		RFLogo001.visible = 1
	End If
End Sub 

Sub ChangePalmOFF
	CheckPalmUPvisible
	LFLogo.visible=1 : RFLogo.visible=1 : LFLogo001.visible=1
	FlipperLSh.visible = 1 : FlipperRSh.visible = 1 : FlipperULSh.visible = 1
	glowbatleft.visible = 0 : glowbatleft3.visible = 0 : glowbatright.visible = 0 : GlowBatLightLeft.state = 0 : GlowBatLightRight.state = 0 : GlowBatLightLeft3.state = 0
	glowbatleft.image = "glowbat Blue"
	glowbatright.image = "glowbat Blue" 
	glowbatleft3.image = "glowbat Blue"
	glowbatleft2.image = "glowbat Blue"
	glowbatright2.image = "glowbat Blue" 
	PFupPlateauPrim2.material = "AcrylicBLTopsBlue"
	GlowBatLightLeft.color = RGB(0,128,255) : GlowBatLightLeft.colorfull = RGB(0,128,255)
	GlowBatLightRight.color = RGB(0,128,255): GlowBatLightRight.colorfull = RGB(0,128,255)
	GlowBatLightLeft3.color = RGB(0,128,255) : GlowBatLightLeft3.colorfull = RGB(0,128,255)
	GlowBatLightLeft2.color = RGB(0,128,255) : GlowBatLightLeft2.colorfull = RGB(0,128,255)
	GlowBatLightRight2.color = RGB(0,128,255): GlowBatLightRight2.colorfull = RGB(0,128,255)
End Sub
Sub ChangePalmGreen
'	If BorderFlipMulticolor >= 1 Then
	CheckPalmUPvisible
	LFLogo.visible=0 : RFLogo.visible=0 : LFLogo001.visible=0
	FlipperLSh.visible = 0 : FlipperRSh.visible = 0 : FlipperULSh.visible = 0
	glowbatleft.visible = 1 : glowbatleft3.visible = 1 : glowbatright.visible = 1 : GlowBatLightLeft.state = 1 : GlowBatLightRight.state = 1 : GlowBatLightLeft3.state = 1
	glowbatleft.image = "glowbat green"
	glowbatright.image = "glowbat green" 
	glowbatleft3.image = "glowbat green"
	glowbatleft2.image = "glowbat green"
	glowbatright2.image = "glowbat green"
	PFupPlateauPrim2.material = "AcrylicBLTopsGreen"
	GlowBatLightLeft.color = RGB(0,255,0) : GlowBatLightLeft.colorfull = RGB(0,255,0)
	GlowBatLightRight.color = RGB(0,255,0): GlowBatLightRight.colorfull = RGB(0,255,0)
	GlowBatLightLeft3.color = RGB(0,255,0) : GlowBatLightLeft3.colorfull = RGB(0,255,0)
	GlowBatLightLeft2.color = RGB(0,255,0) : GlowBatLightLeft.colorfull = RGB(0,255,0)
	GlowBatLightRight2.color = RGB(0,255,0): GlowBatLightRight.colorfull = RGB(0,255,0)
'	End If
End Sub
Sub ChangePalmRed
'	If BorderFlipMulticolor >= 1 Then
	CheckPalmUPvisible
	LFLogo.visible=0 : RFLogo.visible=0 : LFLogo001.visible=0
	FlipperLSh.visible = 0 : FlipperRSh.visible = 0 : FlipperULSh.visible = 0
	glowbatleft.visible = 1 : glowbatleft3.visible = 1 : glowbatright.visible = 1 : GlowBatLightLeft.state = 1 : GlowBatLightRight.state = 1 : GlowBatLightLeft3.state = 1
	glowbatleft.image = "glowbat Red"
	glowbatright.image = "glowbat Red" 
	glowbatleft3.image = "glowbat Red"
	glowbatleft2.image = "glowbat Red"
	glowbatright2.image = "glowbat Red" 
	PFupPlateauPrim2.material = "AcrylicBLTopsRed"
	GlowBatLightLeft.color = RGB(255,0,0) : GlowBatLightLeft.colorfull = RGB(255,0,0)
	GlowBatLightRight.color = RGB(255,0,0): GlowBatLightRight.colorfull = RGB(255,0,0)
	GlowBatLightLeft3.color = RGB(255,0,0) : GlowBatLightLeft3.colorfull = RGB(255,0,0)
	GlowBatLightLeft2.color = RGB(255,0,0) : GlowBatLightLeft2.colorfull = RGB(255,0,0)
	GlowBatLightRight2.color = RGB(255,0,0): GlowBatLightRight2.colorfull = RGB(255,0,0)
'	End If
End Sub
Sub ChangePalmBlue
'	If BorderFlipMulticolor >= 1 Then
	CheckPalmUPvisible
	LFLogo.visible=0 : RFLogo.visible=0 : LFLogo001.visible=0
	FlipperLSh.visible = 0 : FlipperRSh.visible = 0 : FlipperULSh.visible = 0
	glowbatleft.visible = 1 : glowbatleft3.visible = 1 : glowbatright.visible = 1 : GlowBatLightLeft.state = 1 : GlowBatLightRight.state = 1 : GlowBatLightLeft3.state = 1
	glowbatleft.image = "glowbat Blue"
	glowbatright.image = "glowbat Blue" 
	glowbatleft3.image = "glowbat Blue"
	glowbatleft2.image = "glowbat Blue"
	glowbatright2.image = "glowbat Blue" 
	PFupPlateauPrim2.material = "AcrylicBLTopsBlue"
	GlowBatLightLeft.color = RGB(0,128,255) : GlowBatLightLeft.colorfull = RGB(0,128,255)
	GlowBatLightRight.color = RGB(0,128,255): GlowBatLightRight.colorfull = RGB(0,128,255)
	GlowBatLightLeft3.color = RGB(0,128,255) : GlowBatLightLeft3.colorfull = RGB(0,128,255)
	GlowBatLightLeft2.color = RGB(0,128,255) : GlowBatLightLeft2.colorfull = RGB(0,128,255)
	GlowBatLightRight2.color = RGB(0,128,255): GlowBatLightRight2.colorfull = RGB(0,128,255)
'	End If
End Sub
Sub ChangePalmPink
'	If BorderFlipMulticolor >= 1 Then
	CheckPalmUPvisible
	LFLogo.visible=0 : RFLogo.visible=0 : LFLogo001.visible=0
	FlipperLSh.visible = 0 : FlipperRSh.visible = 0 : FlipperULSh.visible = 0
	glowbatleft.visible = 1 : glowbatleft3.visible = 1 : glowbatright.visible = 1 : GlowBatLightLeft.state = 1 : GlowBatLightRight.state = 1 : GlowBatLightLeft3.state = 1
	glowbatleft.image = "glowbat Pink"
	glowbatright.image = "glowbat Pink"
	glowbatleft3.image = "glowbat Pink"
	glowbatleft2.image = "glowbat Pink"
	glowbatright2.image = "glowbat Pink"
	PFupPlateauPrim2.material = "AcrylicBLTopsPink"
	GlowBatLightLeft.color = RGB(255,0,128) : GlowBatLightLeft.colorfull = RGB(255,0,128)
	GlowBatLightRight.color = RGB(255,0,128): GlowBatLightRight.colorfull = RGB(255,0,128)
	GlowBatLightLeft3.color = RGB(255,0,128) : GlowBatLightLeft3.colorfull = RGB(255,0,128)
	GlowBatLightLeft2.color = RGB(255,0,128) : GlowBatLightLeft2.colorfull = RGB(255,0,128)
	GlowBatLightRight2.color = RGB(255,0,128): GlowBatLightRight2.colorfull = RGB(255,0,128)
'	End If
End Sub
Sub ChangePalmYel
'	If BorderFlipMulticolor >= 1 Then
	CheckPalmUPvisible
	LFLogo.visible=0 : RFLogo.visible=0 : LFLogo001.visible=0
	FlipperLSh.visible = 0 : FlipperRSh.visible = 0 : FlipperULSh.visible = 0
	glowbatleft.visible = 1 : glowbatleft3.visible = 1 : glowbatright.visible = 1 : GlowBatLightLeft.state = 1 : GlowBatLightRight.state = 1 : GlowBatLightLeft3.state = 1
	glowbatleft.image = "glowbat Yel"
	glowbatright.image = "glowbat Yel" 
	glowbatleft3.image = "glowbat Yel"
	glowbatleft2.image = "glowbat Yel"
	glowbatright2.image = "glowbat Yel"
	PFupPlateauPrim2.material = "AcrylicBLTopsYel"
	GlowBatLightLeft.color = RGB(255,255,0) : GlowBatLightLeft.colorfull = RGB(255,255,0)
	GlowBatLightRight.color = RGB(255,255,0): GlowBatLightRight.colorfull = RGB(255,255,0)
	GlowBatLightLeft3.color = RGB(255,255,0) : GlowBatLightLeft3.colorfull = RGB(255,255,0)
	GlowBatLightLeft2.color = RGB(255,255,0) : GlowBatLightLeft2.colorfull = RGB(255,255,0)
	GlowBatLightRight2.color = RGB(255,255,0): GlowBatLightRight2.colorfull = RGB(255,255,0)
'	End If
End Sub
Sub ChangePalmBICOL
'	If BorderFlipMulticolor >= 1 Then
	CheckPalmUPvisible
	LFLogo.visible=0 : RFLogo.visible=0 : LFLogo001.visible=0
	FlipperLSh.visible = 0 : FlipperRSh.visible = 0 : FlipperULSh.visible = 0
	glowbatleft.visible = 1 : glowbatleft3.visible = 1 : glowbatright.visible = 1 : GlowBatLightLeft.state = 1 : GlowBatLightRight.state = 1 : GlowBatLightLeft3.state = 1
	glowbatleft.image = "glowbat Blue"
	glowbatright.image = "glowbat Pink" 
	glowbatleft3.image = "glowbat Blue"
	glowbatleft2.image = "glowbat Blue"
	glowbatright2.image = "glowbat Pink" 
	PFupPlateauPrim2.material = "AcrylicBLTopsBlue"
	GlowBatLightLeft.color = RGB(0,128,255) : GlowBatLightLeft.colorfull = RGB(0,128,255)
	GlowBatLightRight.color = RGB(255,0,128): GlowBatLightRight.colorfull = RGB(255,0,128)
	GlowBatLightLeft3.color = RGB(0,128,255) : GlowBatLightLeft3.colorfull = RGB(0,128,255)
	GlowBatLightLeft2.color = RGB(0,128,255) : GlowBatLightLeft2.colorfull = RGB(0,128,255)
	GlowBatLightRight2.color = RGB(255,0,128): GlowBatLightRight2.colorfull = RGB(255,0,128)
'	End If
End Sub

'------------------------------

'********************* START OF PUPDMD FRAMEWORK v3.0 BETA *************************
'******************************************************************************
'*****   Create a PUPPack within PUPPackEditor for layout config!!!  **********
'******************************************************************************
'
'  Quick Steps:
'      1>  create a folder in PUPVideos with Starter_PuPPack.zip and call the folder "yourgame"
'      2>  above set global variable pGameName="yourgame"
'      3>  copy paste the settings section above to top of table script for user changes.
'      4>  on Table you need to create ONE timer only called pupDMDUpdate and set it to 250 ms enabled on startup.
'      5>  go to your table1_init or table first startup function and call PUPINIT function
'      6>  Go to bottom on framework here and setup game to call the appropriate events like pStartGame (call that in your game code where needed)...etc
'      7>  attractmodenext at bottom is setup for you already,  just go to each case and add/remove as many as you want and setup the messages to show.  
'      8>  Have fun and use pDMDDisplay(xxxx)  sub all over where needed.  remember its best to make a bunch of mp4 with text animations... looks the best for sure!
'
'
'Note:  for *Future Pinball* "pupDMDupdate_Timer()" timer needs to be renamed to "pupDMDupdate_expired()"  and then all is good.
'       and for future pinball you need to add the follow lines near top
'Need to use BAM and have com idll enabled.
'				Dim icom : Set icom = xBAM.Get("icom") ' "icom" is name of "icom.dll" in BAM\Plugins dir
'				if icom is Nothing then MSGBOX "Error cannot run without icom.dll plugin"
'				Function CreateObject(className)       
'   					Set CreateObject = icom.CreateObject(className)   
'				End Function


'**************************
'   PinUp Player USER Config
'**************************

Dim pGameName       : pGameName="Shooting_The_Rapids"  'pupvideos foldername, probably set to cGameName in realworld


Const HasPuP = True   'dont set to false as it will break pup

Const pTopper=0
Const pBackglass=2
Const pDMD=5
Const pMusic=4
Const pCallouts=6
Const pMusic2=7
Const pMusic3=8
Const pPopUP=11
Const pPopUP2=12


'pages
Const pDMDBlank=0
Const pScores=1
Const pBigLine=2
Const pThreeLines=3
Const pTwoLines=4
Const pTargerLetters=5

dim clRed:   clRed = rgb(249,21,48)
dim clGreen: clGreen = rgb(83,189,36)
dim clBlue:  clBlue = rgb(1,196,252)
dim clWhite: clWhite = rgb(255,255,255)
dim clNavy:  clNavy = rgb(34,32,72)
dim clBlack:  clNavy = rgb(0,0,0)


Dim PuPlayer
dim PUPDMDObject  'for realtime mirroring.
Dim pDMDlastchk: pDMDLastchk= -1    'performance of updates
Dim pDMDCurPage: pDMDCurPage= 0     'default page is empty.
Dim pInAttract : pInAttract=false   'pAttract mode
Dim pFrameSizeX: pFrameSizeX=1920     'DO NOT CHANGE, this is pupdmd author framesize
Dim pFrameSizeY: pFrameSizeY=1080     'DO NOT CHANGE, this is pupdmd author framesize
Dim pUseFramePos : pUseFramePos=1     'DO NOT CHANGE, this is pupdmd author setting


'*************  starts PUP system,  must be called AFTER b2s/controller running so put in last line of table1_init
Sub PuPInit

Set PuPlayer = CreateObject("PinUpPlayer.PinDisplay")   
PuPlayer.B2SInit "", pGameName
PuPlayer.LabelInit pDMD
pSetPageLayouts
pDMDSetPage(pDMDBlank)   'set blank text overlay page.
pDMDStartUP				 ' firsttime running for like an startup video..
End Sub 'end PUPINIT

Sub pDMDStartUP
'do stuff fancy pants on first run
'pInAttract = True
'pDMDSetPage(pScores)
	pAttractStart
end Sub 'end DMDStartup

Sub pTranslatePos(Byref xpos, byref ypos)  'if using uUseFramePos then all coordinates are based on framesize
   xpos=int(xpos/pFrameSizeX*10000) / 100
   ypos=int(ypos/pFrameSizeY*10000) / 100
end Sub

Sub pTranslateY(Byref ypos)           'if using uUseFramePos then all heights are based on framesize
   ypos=int(ypos/pFrameSizeY*10000) / 100
end Sub

Sub pTranslateX(Byref xpos)           'if using uUseFramePos then all heights are based on framesize
   xpos=int(xpos/pFrameSizeX*10000) / 100
end Sub



'***********************************************************PinUP Player DMD Helper Functions

Sub pDMDLabelSet(labName,LabText)
PuPlayer.LabelSet pDMD,labName,LabText,1,""   
end sub


Sub pDMDLabelHide(labName)
PuPlayer.LabelSet pDMD,labName,"`u`",0,""   
end sub

Sub pDMDLabelShow(labName)
PuPlayer.LabelSet pDMD,labName,"`u`",1,""   
end sub

Sub pDMDLabelVisible(labName, isVis)
PuPlayer.LabelSet pDMD,labName,"`u`",isVis,""   
end sub

Sub pDMDLabelSendToBack(labName)
PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'zback': 1 }"   
end sub

Sub pDMDLabelSendToFront(labName)
PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'ztop': 1 }"   
end sub

sub pDMDLabelSetPos(labName, byVal xpos, byVal ypos)
   if pUseFramePos=1 Then pTranslatePos xpos,ypos
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'xpos':"&xpos& ",'ypos':"&ypos&"}"    
end sub

sub pDMDLabelSetSizeImage(labName, byVal lWidth, byVal lHeight)
   if pUseFramePos=1 Then pTranslatePos lWidth,lHeight
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'width':"& lWidth & ",'height':"&lHeight&"}" 
end sub

sub pDMDLabelSetSizeText(labName, byVal fHeight)
   if pUseFramePos=1 Then pTranslateY fHeight
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'size':"&fHeight&"}" 
end sub

sub pDMDLabelSetAutoSize(labName, byVal lWidth, byVal lHeight)
   if pUseFramePos=1 Then pTranslatePos lWidth,lHeight
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'autow':"& lWidth & ",'autoh':"&lHeight&"}" 
end sub

sub PDMDLabelSetAlign(labName,xAlign, YAlign)  '0=left 1=center 2=right,  note you should use center as much as possible because some things like rotate/zoom/etc only look correct with center align!
    PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'xalign':"& xAlign & ",'yalign':"&yAlign&"}"     
end sub

sub pDMDLabelStopAnis(labName)    'stop any pup animations on label/image (zoom/flash/pulse).  this is not about animated gifs
     PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'stopani':1 }" 
end sub

sub pDMDLabelSetRotateText(labName, fAngle)  ' in tenths.  so 900 is 90 degrees.
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'rotate':"&fAngle&"}" 
end sub

sub pDMDLabelSetRotate(labName, fAngle)  ' in tenths.  so 900 is 90 degrees. rotate support for images too.  note images must be aligned center to rotate properly(default)
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'rotate':"&fAngle&"}" 
end sub

sub pDMDLabelSetZoom(labName, fFactor)  ' fFactor is 120 for 120% of current height, 80% etc...
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'zoom':"&fFactor&"}" 
end sub

sub pDMDLabelSetColor(labName, lCol)
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'color':"&lCol&"}" 
end sub

sub pDMDLabelSetAlpha(labName, lAlpha)  '0-255  255=full, 0=blank
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'alpha':"&lAlpha&"}" 
end sub

sub pDMDLabelSetColorGradient(labName, byVal startCol, byVal EndCol)
dim GS: GS=1
if startCol=EndCol Then GS=0  'turn grad off is same colors.
PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'color':"&startCol&" ,'gradstate':"&GS&" , 'gradcolor':"&endCol&"}" 
end sub

Sub pDMDLabelSetColorGradient2(labName, myText, ByVal startCol, ByVal EndCol)
    Dim GS: GS = 1
    If startCol = EndCol Then GS = 0  ' Désactive le dégradé si les couleurs sont identiques
    
    If HasPuP Then
        PuPlayer.LabelSet pDMD, labName, myText, 1, "{'mt':2, 'color':" & startCol & ", 'gradstate':" & GS & ", 'gradcolor':" & EndCol & "}" 
    End If
End Sub

sub pDMDLabelSetColorGradientPercent(labName, byVal startCol, byVal EndCol, byVal StartPercent)
if startCol=EndCol Then StartPercent=0  'turn grad off is same colors.
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'color':"&startCol&" ,  'gradstate':"&StartPercent&", 'gradcolor':"&endCol&"}" 
end sub

sub pDMDLabelSetGrayScale(labName, isGray)  'only on image objects.  will show as grayscale.  1=gray filter on 0=off normal mode
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'grayscale':"&isGray&"}" 
end sub

sub pDMDLabelSetFilter(labName, fMode)  ''fmode 1-5 (invertRGB, invert,grayscale,invertalpha,clear),blur)
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'filter':"&fmode&"}" 
end sub

Sub pDMDLabelFlashFilter(LabName,byVal timeSec,fMode)   'timeSec in ms  'fmode 1-5 (invertRGB, invert,grayscale,invertalpha,clear,blur)
    if timeSec<20 Then timeSec=timeSec*1000
    PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':1,'at':9,'fq':150,'len':" & (timeSec) & ",'fm':" & fMode & "}"   
end sub



sub pDMDLabelSetShadow(labName,lCol,offsetx,offsety,isVis)  ' shadow of text
dim ST: ST=1 : if isVIS=false Then St=0
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'shadowcolor':"&lCol&",'shadowtype': "&ST&", 'xoffset': "&offsetx&", 'yoffset': "&offsety&"}"
end sub

sub pDMDLabelSetBorder(labName,lCol,offsetx,offsety,isVis)   'outline/border around text.
dim ST: ST=2 : if isVIS=false Then St=0
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'shadowcolor':"&lCol&",'shadowtype': "&ST&", 'xoffset': "&offsetx&", 'yoffset': "&offsety&"}"
end sub



'animations   'pDMDLabelPulseText "pulsetext","jackpot",4000,rgb(100,0,0)

sub pDMDLabelPulseText(LabName,LabValue,mLen,mColor)       'mlen in ms
    PuPlayer.LabelSet pDMD,labName,LabValue,1,"{'mt':1,'at':4,'hstart':80,'hend':120,'len':" & (mLen) & ",'pspeed': 0,'fc':" & mColor & ",'aa':0 }"
end Sub

sub pDMDLabelPulseNumber(LabName,LabValue,mLen,mColor,pNumStart,pNumEnd,pNumformat)   'pnumformat 0 no format, 1 with thousands  mLen=ms
     PuPlayer.LabelSet pDMD,labName,LabValue,1,"{'mt':1,'at':4,'hstart':80,'hend':120,'len':" & (mLen) & ",'pspeed': 0,'fc':" & mColor & ",'numstart':"&pNumStart&",'numend' :"&pNumEnd&", 'numformat':"&pNumFormat&",'aa':0 }"    
end Sub

sub pDMDLabelPulseImage(LabName,mLen,isVis)       'mlen in ms isVis is state after animation
    PuPlayer.LabelSet pDMD,labName,"`u`",isVis,"{'mt':1,'at':4,'hstart':80,'hend':120,'len':" & (mLen) & ",'pspeed': 0 }"
end Sub
sub pDMDLabelPulseImage2(LabName,mLen,isVis)       'mlen in ms isVis is state after animation
	PuPlayer.LabelSet pDMD, LabName, "`u`", isVis, "{'mt':1, 'at':2, 'fsstart':10, 'fsend':100, 'yps':-50, 'ype':0, 'len':" & (mLen) & "}" 
end Sub

sub pDMDLabelPulseTextEX(LabName,LabValue,mLen,mColor,isVis,zStart,zEnd)       'mlen in ms  same subs as above but youspecifiy zoom start and zoom end in % height of original font.
    PuPlayer.LabelSet pDMD,labName,LabValue,isVis,"{'mt':1,'at':4,'hstart':"&zStart&",'hend':"&zEnd&",'len':" & (mLen) & ",'pspeed': 0,'fc':" & mColor & ",'aa':0 }"
end Sub

sub pDMDLabelPulseNumberEX(LabName,LabValue,mLen,mColor,pNumStart,pNumEnd,pNumformat,isVis,zStart,zEnd)   'pnumformat 0 no format, 1 with thousands  mLen=ms
     PuPlayer.LabelSet pDMD,labName,LabValue,isVis,"{'mt':1,'at':4,'hstart':"&zStart&",'hend':"&zEnd&",'len':" & (mLen) & ",'pspeed': 0,'fc':" & mColor & ",'numstart':"&pNumStart&",'numend' :"&pNumEnd&", 'numformat':"&pNumFormat&",'aa':0}"    
end Sub

sub pDMDLabelPulseImageEX(LabName,mLen,isVis,zStart,zEnd)       'mlen in ms isVis is state after animation
    PuPlayer.LabelSet pDMD,labName,"`u`",isVis,"{'mt':1,'at':4,'hstart':"&zStart&",'hend':"&zEnd&",'len':" & (mLen) & ",'pspeed': 0 }"
end Sub

sub pDMDLabelWiggleText(LabName,LabValue,mLen,mColor)       'mlen in ms  zstart MUST be less than zEND.  -40 to 40 for example
    PuPlayer.LabelSet pDMD,labName,LabValue,1,"{'mt':1,'at':8,'rstart':-45,'rend':45,'len':" & (mLen) & ",'rspeed': 5,'fc':" & mColor & ",'aa':0 }"
end Sub

sub pDMDLabelWiggleTextEX(LabName,LabValue,mLen,mColor,isVis,zStart,zEnd)       'mlen in ms  zstart MUST be less than zEND.  -40 to 40 for example
    PuPlayer.LabelSet pDMD,labName,LabValue,isVis,"{'mt':1,'at':8,'rstart':"&zStart&",'rend':"&zEnd&",'len':" & (mLen) & ",'rspeed': 5,'fc':" & mColor & ",'aa':0 }"
end Sub

sub pDMDLabelWiggleImage(LabName,mLen,isVis)         'mlen in ms  zstart MUST be less than zEND.  -40 to 40 for example
    PuPlayer.LabelSet pDMD,labName,"`u`",isVis,"{'mt':1,'at':8,'rstart':-45,'rend':45,'len':" & (mLen) & ",'rspeed': 5,'fc':" & 0 & ",'aa':0 }"
end Sub

sub pDMDLabelWiggleImageEX(LabName,mLen,isVis,zStart,zEnd)       'mlen in ms  zstart MUST be less than zEND.  -40 to 40 for example
    PuPlayer.LabelSet pDMD,labName,"`u`",isVis,"{'mt':1,'at':8,'rstart':"&zStart&",'rend':"&zEnd&",'len':" & (mLen) & ",'rspeed': 5,'fc':" & 0 & ",'aa':0 }"
end Sub




sub pDMDPNGAnimate(labName,cSpeed)  'speed is frame timer, 0 = stop animation  100 is 10fps for animated png and gif nextframe timer.
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'animate':"&cSpeed&"}" 
end sub

sub pDMDPNGAnimateEx(labName,startFrame,endFrame,LoopMode)  'sets up the apng/gif settings before you call animate.  if you set start/end frame same if will display that frame, set start to -1 to reset settings.
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'gifstart':"&startFrame&",'gifend':"&endFrame&",'gifloop':"&loopMode&" }"          'gifstart':3, 'gifend':10, 'gifloop': 1
end sub

sub pDMDPNGShowFrame(labName,fFrame)  'in a animated png/gif, will set it to an individual frame so you could use as an imagelist control
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'gifstart':"&fFrame&",'gifend':"&fFrame&" }"          '
end sub

sub pDMDPNGAnimateOnce(labName,cSpeed)  'will show an animated gif/png and then hide when done, overrides loop to force stop at end.
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'animate':"&cSpeed&", 'gifloop': 0 , 'aniendhide':1 }" 
end sub

sub pDMDPNGAnimateReset(labName)  'speed is frame timer, 0 = stop animation  100 is 10fps for animated png and gif nextframe timer, this will show anigif and hide at end no loop
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'animate':0, 'gifloop': 1 , 'aniendhide':0 , 'gifstart':-1}" 
end sub





sub pDMDLabelSetOutShadow(labName, lCol,offsetx,offsety,isOutline,isVis)
   PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'shadowcolor':"&lCol&",'shadowstate': "&isVis&", 'xoffset': "&offsetx&", 'yoffset': "&offsety&", 'outline': "&isOutline&"}"
end sub

sub pDMDLabelMoveHorz(LabName,LabValue,mLen,mColor,pMoveStart,pMoveEnd)   'pmovestart is -1= left-off 0=current pos 1=right-off    or can use % 
     PuPlayer.LabelSet pDMD,labName,LabValue,1,"{'mt':1,'at':2, 'len':" & (mLen) & ", 'fc':" & mColor & ",'xps':"&pMoveStart&",'xpe' :"&pMoveEnd&", 'tt':2,'ad':1 }"    
end Sub

sub pDMDLabelMoveVert(LabName,LabValue,mLen,mColor,pMoveStart,pMoveEnd)   'pmovestart is -1= left-off 0=current pos 1=right-off   or can use %  
     PuPlayer.LabelSet pDMD,labName,LabValue,1,"{'mt':1,'at':2, 'len':" & (mLen) & ", 'fc':" & mColor & ",'yps':"&pMoveStart&",'ype' :"&pMoveEnd&", 'tt':2,'ad':1 }"    
end Sub

sub pDMDLabelMoveTO(LabName,LabValue,mLen,mColor,byVal pStartX,byVal pStartY,byVal pEndX,byVal pEndY)   'pmovestart is -1= left-off 0=current pos 1=right-off
     if pUseFramePos=1 AND (pStartX+pStartY+pEndx+pendY)>4 Then 
                       pTranslatePos pStartX,pStartY
                       pTranslatePos pEndX,pEndY
     end IF 
     PuPlayer.LabelSet pDMD,labName,LabValue,1,"{'mt':1,'at':2, 'len':" & (mLen) & ", 'fc':" & mColor & ",'xps':"&pStartX&",'xpe' :"&pEndX& ",'yps':"&pStartY&",'ype' :"&pEndY&", 'tt':2 ,'ad':1}"    
end Sub

sub pDMDLabelMoveHorzFade(LabName,LabValue,mLen,mColor,pMoveStart,pMoveEnd)   'pmovestart is -1= left-off 0=current pos 1=right-off, or can use %
     PuPlayer.LabelSet pDMD,labName,LabValue,0,"{'mt':1,'at':2, 'len':" & (mLen) & ", 'fc':" & mColor & ",'xps':"&pMoveStart&",'xpe' :"&pMoveEnd&", 'tt':2 ,'ad':1, 'af':700}"    
end Sub

sub pDMDLabelMoveVertFade(LabName,LabValue,mLen,mColor,pMoveStart,pMoveEnd)   'pmovestart is -1= left-off 0=current pos 1=right-off  or can use %   
     PuPlayer.LabelSet pDMD,labName,LabValue,0,"{'mt':1,'at':2, 'len':" & (mLen) & ", 'fc':" & mColor & ",'yps':"&pMoveStart&",'ype' :"&pMoveEnd&", 'tt':2 ,'ad':1, 'af':700}"    
end Sub

sub pDMDLabelMoveTOFade(LabName,LabValue,mLen,mColor,byVal pStartX,byVal pStartY,byVal pEndX,byVal pEndY)   'pmovestart is -1= left-off 0=current pos 1=right-off
     if pUseFramePos=1 AND (pStartX+pStartY+pEndx+pendY)>4 Then 
                       pTranslatePos pStartX,pStartY
                       pTranslatePos pEndX,pEndY
     end IF 
     PuPlayer.LabelSet pDMD,labName,LabValue,0,"{'mt':1,'at':2, 'len':" & (mLen) & ", 'fc':" & mColor & ",'xps':"&pStartX&",'xpe' :"&pEndX& ",'yps':"&pStartY&",'ype' :"&pEndY&", 'tt':6 ,'ad':1, 'af':700}"    
end Sub





sub pDMDLabelFadeOut(LabName,mLen)   'alpha is 255 max, 0=clear.  
     PuPlayer.LabelSet pDMD,labName,"`u`",0,"{'mt':1,'at':5,'astart':255,'aend':0,'len':" & (mLen) & " }"    
end Sub

sub pDMDLabelFadeIn(LabName,mLen)    'alpha is 255 max, 0=clear. 
     PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':1,'at':5,'astart':0,'aend':255,'len':" & (mLen) & " }"    
end Sub


sub pDMDLabelFadePulse(LabName,mLen,mColor)   'alpha is 255 max, 0=clear. alpha start/end and pulsespeed of change
    PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':1,'at':6,'astart':70,'aend':255,'len':" & (mLen) & ",'pspeed': 40,'fc':" & mColor & "}" 
end Sub

Sub pDMDLabelFlash(LabName,byVal timeSec, mColor)   'timeSec in ms
    if timeSec<20 Then timeSec=timeSec*1000
    PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':1,'at':1,'fq':150,'len':" & (timeSec) & ",'fc':" & mColor & "}"   
end sub



sub pDMDScreenFadeOut(LabName,mLen)   'alpha is 255 max, 0=clear.  
     PuPlayer.LabelSet pDMD,labName,"`u`",0,"{'mt':1,'at':7,'astart':255,'aend':0,'len':" & (mLen) & " }"    
end Sub

sub pDMDScreenFadeIn(LabName,mLen)    'alpha is 255 max, 0=clear. 
     PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':1,'at':7,'astart':0,'aend':255,'len':" & (mLen) & " }"    
end Sub



Sub pDMDScrollBig(LabName,msgText,byVal timeSec,mColor) 'timeSec in MS
if timeSec<20 Then timeSec=timeSec*1000
PuPlayer.LabelSet pDMD,LabName,msgText,0,"{'mt':1,'at':2,'xps':1,'xpe':-1,'len':" & (timeSec) & ",'mlen':" & (timeSec*1) & ",'tt':0,'fc':" & mColor & "}"
end sub

Sub pDMDScrollBigV(LabName,msgText,byVal timeSec,mColor) 'timeSec in MS
if timeSec<20 Then timeSec=timeSec*1000
PuPlayer.LabelSet pDMD,LabName,msgText,0,"{'mt':1,'at':2,'yps':1,'ype':-1,'len':" & (timeSec) & ",'mlen':" & (timeSec*0.8) & ",'tt':0,'fc':" & mColor & "}"
end sub


Sub pDMDZoomBig(LabName,msgText,byVal timeSec,mColor,isVis,byVal zStart,byVal zEnd)  'timeSec in MS  zstart/end is % of screen height  notice aa antialias is 0 for big font zooms for performance.  'ns is size by %label height.
if timeSec<20 Then timeSec=timeSec*1000
PuPlayer.LabelSet pDMD,LabName,msgText,isVis,"{'mt':1,'at':3,'hstart':" & (zStart) & ",'hend':" & (zEnd) & ",'len':" & (timeSec) & ",'mlen':" & (timeSec*0.4) & ",'tt':" & 0 & ",'fc':" & mColor & ", 'ns':1, 'aa':0}"
end sub




Sub AudioDuckPuP(MasterPuPID,VolLevel)  
'will temporary volume duck all pups (not masterid) till masterid currently playing video ends.  will auto-return all pups to normal.
'VolLevel is number,  0 to mute 99 for 99%  
PuPlayer.SendMSG "{ ""mt"":301, ""SN"": "& MasterPuPID& ", ""FN"": 42, ""DV"": "&VolLevel&" }"             
end Sub

Sub AudioDuckPuPAll(MasterPuPID,VolLevel)  
'will temporary volume duck all pups (not masterid) till masterid currently playing video ends.  will auto-return all pups to normal.
'VolLevel is number,  0 to mute 99 for 99%  
PuPlayer.SendMSG "{ ""mt"":301, ""SN"": "& MasterPuPID& ", ""FN"": 42, ""DV"": "&VolLevel&" , ""ALL"":1 }"             
end Sub




Sub pSetAspectRatio(PuPID, arWidth, arHeight)
     PuPlayer.SendMSG "{ ""mt"":301, ""SN"": "&PuPID& ", ""FN"": 50, ""WIDTH"": "&arWidth&", ""HEIGHT"": "&arHeight&" }"   
end Sub  

Sub pDisableLoopRefresh(PuPID)
     PuPlayer.SendMSG "{ ""mt"":301, ""SN"": "&PuPID& ", ""FN"": 2, ""FF"":0, ""FO"":0 }"   
end Sub  

'set safeloop mode on current playing media.  Good for background videos that refresh often?  { "mt":301, "SN": XX, "FN":41 }
Sub pSafeLoopModeCurrentVideo(PuPID)
     PuPlayer.SendMSG "{ ""mt"":301, ""SN"": "&PuPID& ", ""FN"": 41 }"   
end Sub  

Sub pSetLowQualityPc  'sets fulldmd to run in lower quality mode (slowpc mode)  AAlevel for text is removed and other performance/quality items.  default is always run quality, 
     PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 5, ""FN"":45, ""SP"":1 }"    'slow pc mode
end Sub 

Sub pDMDLabelDispose(labName)   'not needed unless you want to want to free a heavy resource label from cache/memory.  or temp lables that you created.  performance reasons.
      PuPlayer.LabelSet pDMD,labName,"`u`",1,"{'mt':2,'dispose': 1 }"   
end Sub

Sub pDMDAlwaysPAD  'will pad all text with a space before and after to help with possible text clipping.
     PuPlayer.SendMSG "{ ""mt"":301, ""SN"": 5, ""FN"":46, ""PA"":1 }"    'slow pc mode
end Sub   


Sub pDMDSetHUD(isVis)   'show hide just the pBackGround object (HUD overlay).      
    pDMDLabelVisible "pBackGround",isVis
end Sub  




Sub pDMDSetPage(pagenum)    
    PuPlayer.LabelShowPage pDMD,pagenum,0,""   'set page to blank 0 page if want off
    PDMDCurPage=pagenum
end Sub

Sub pDMDSplashPage(pagenum, cTime)    'cTime is seconds.  3 5,  it will auto return to current page after ctime
    PuPlayer.LabelShowPage pDMD,pagenum,cTime,""   'set page to blank 0 page if want off
    PDMDCurPage=pagenum
end Sub



Sub PDMDSplashPagePlaying(pagenum)  'will hide HUD and show labepage while current media is playing. and then autoreturn.
    PuPlayer.LabelShowPage pDMD,pagenum,500,"hidehudplay"
end Sub    

Sub PDMDSplashPagePlayingHUD(pagenum)  'will show labelpage and auto return to def after current video stopped
    PuPlayer.LabelShowPage pDMD,pagenum,500,"returnplay"
end Sub    


Sub pHideOverlayDuringCurrentPlay() 'will hide pup text labels and HUD till current video stops playing.
    PuPlayer.SendMSG "{ ""mt"":301, ""SN"": "& "5"& ", ""FN"": 34 }"             'hideoverlay text during next videoplay on DMD auto return
end Sub


Sub pSetVideoPosMS(mPOS)  'set position of video/audio in ms,  must be playing already or will be ignored.  { "mt":301, "SN": XX, "FN":51, "SP": 3431} 
    PuPlayer.SendMSG "{ ""mt"":301, ""SN"": "& "5"& ", ""FN"": 51, ""SP"":"&mPOS&" }"
end Sub

sub pAllVisible(lvis)   '0/1 to show hide pup text overlay and HUD
    PuPlayer.SendMSG "{ ""mt"":301, ""SN"": "& "5"& ",""OT"":"&lvis&", ""FN"": 3 }"             'hideoverlay text force
end Sub


Sub pDMDSetBackFrame(fname)
  PuPlayer.playlistplayex pDMD,"PUPFrames",fname,0,1    
end Sub

Sub pDMDBackLoopStart(fPlayList,fname)
  PuPlayer.playlistplayex pDMD,fPlayList,fname,0,1
  PuPlayer.SetBackGround pDMD,1
end Sub

Sub pDMDBackLoopStop
  PuPlayer.SetBackGround pDMD,0
  PuPlayer.playstop pDMD
end Sub

'jukebox mode will auto advance to next media in playlist and you can use next/prior sub to manuall advance
'you should really have a specific pupid# display like musictrack that is only used for the playlist
'sub PUPDisplayAsJukebox(pupid) needs to be called/set prior to sending your first media to that pupdisplay.
'pupid=pupdiplay# like pMusic

Sub PUPDisplayAsJukebox(pupid)
PuPlayer.SendMSG("{'mt':301, 'SN': " & pupid & ", 'FN':30, 'PM':1 }")
End Sub

Sub PuPlayListPrior(pupid)
 PuPlayer.SendMSG("{'mt':301, 'SN': " & pupid & ", 'FN':31, 'PM':1 }")
End Sub

Sub PuPlayListNext(pupid)
 PuPlayer.SendMSG("{'mt':301, 'SN': " & pupid & ", 'FN':31, 'PM':2 }")
End Sub

Sub pDMDPause()
 PuPlayer.playpause pDMD
end Sub

Sub pDMDResume()
 PuPlayer.playresume pDMD
end Sub

Sub pDMDStop()
 PuPlayer.playstop pDMD
end Sub

Sub pDMDVolumeDef(cVol)  'sets the default volume of player, doesnt affect current playing media
 PuPlayer.setVolume pdmd,cVol
end Sub

Sub pDMDVolumeCurrent(cVol)  'sets the volume of current media (like to duck audio), doesnt affect default volume for next media.
 PuPlayer.setVolumeCurrent pdmd,cVol
end Sub

Sub pDMDSetLoop(isLoop)     'it will loop the currently playing file 0=cancel looping 1=loop
 PuPlayer.setLoop pDMD,isLoop
end Sub

Sub pDMDBackground(isBack)  'will set the currently playing file as background video and continue to loop and return to it automatically 0=turn off as background.
 PuPlayer.setBackground pDMD,isBack
end Sub


Sub PuPEvent(EventNum)
if hasPUP=false then Exit Sub
PuPlayer.B2SData "E"&EventNum,1  'send event to puppack driver  
End Sub


Sub pupCreateLabel(lName, lValue, lFont, lSize, lColor, xpos, ypos,pagenum, lvis)
PuPlayer.LabelNew pDMD,lName ,lFont,lSize,lColor,0,1,1,1,1,pagenum,lvis
if pUseFramePos=1 Then pTranslatePos xpos,ypos
if pUseFramePos=1 Then pTranslateY lSize
PuPlayer.LabelSet pDMD,lName,lValue,lvis,"{'mt':2,'xpos':"& xpos & ",'ypos':"&ypos&",'fonth':"&lsize&",'v2':1 }"
end Sub

Sub pupCreateLabelImage(lName, lFilename,xpos, ypos, Iwidth, Iheight, pagenum, lvis)
PuPlayer.LabelNew pDMD,lName ,"",50,RGB(100,100,100),0,1,1,0,1,pagenum,lvis
if pUseFramePos=1 Then pTranslatePos xpos,ypos
if pUseFramePos=1 Then pTranslatePos Iwidth,iHeight
PuPlayer.LabelSet pDMD,lName,lFilename,lvis,"{'mt':2,'width':"&IWidth&",'height':"&Iheight&",'xpos':"&xpos&",'ypos':"&ypos&",'v2':1 }"
end Sub


Sub pSetPageLayouts

DIM dmddef
DIM dmdalt
DIM dmdscr
DIM dmdfixed
DIM dmdtomb
DIM dmdExo

'Using FULL BIG LCD PuPDMD  ************ lcd **************
'
'Sub CreateLabel(lName, lValue, lFont, lSize, lColor, xpos, ypos, alignX, alignY, pagenum, lvis)
'
'Sub CreateLabelImage(lName, lFilename,xpos, ypos, Iwidth, Iheight, pagenum, lvis)
	
		dmdalt="PKMN Pinball"
		dmdfixed="Instruction"
		dmdscr="Impact"    'main scorefont
		dmddef="Zig"
		dmdtomb="Ruben"
		dmdExo="Exo 2 Extra Bold"

	'Page 1 (default score display)
		'PuPlayer.LabelNew pDMD,"Credits" ,dmddef,20,33023   ,0,2,2,95,0,1,0
       
        pDMDAlwaysPAD		'we pad all text with space before and after for shadow clipping/etc
'1920,1080
		pupCreateLabelImage "Overlay", "PuPAlphas\\Overlay.png",960,540,1920,1080,1,0
'		PuPlayer.LabelNew pDMD,"Credits" ,dmdscr,5,5548032   ,0,1,1,38,9,1,0 '
''		PuPlayer.LabelNew pDMD,"PlayersNumber" ,dmdscr,7,5112227   ,0,1,1,62,62,1,0 'OK
'		PuPlayer.LabelNew pDMD,"Ball"    ,dmdscr,5,5548032   ,0,1,1,62,9,1,0 'OK '12870144 blue
'		PuPlayer.LabelNew pDMD,"Play1"   ,dmdscr,8,32896   ,0,1,1,50,6,1,0 'OK '5112227 Pink
'		PuPlayer.LabelNew pDMD,"CurScore",dmdscr,14,32896   ,0,1,1,50,92,1,0 'OK '32896 doré
		pupCreateLabel "Credits","",      dmdscr, 45,  5548032	,740,98,1,0
		pupCreateLabel "Ball","",         dmdscr, 45,  5548032	,1180,98,1,0
		pupCreateLabel "Play1","",        dmdscr, 90, 32896	,960,55,1,0
		pupCreateLabel "CurScore","",     dmdscr, 150, 32896	,960,980,1,0 'ok	
'		PuPlayer.LabelNew pDMD,"Credits" ,dmdscr,6,5112227   ,0,1,1,8,12,1,0 '
'		PuPlayer.LabelNew pDMD,"Ball"    ,dmdscr,6,5112227   ,0,1,1,8,17,1,0 'OK
'		PuPlayer.LabelNew pDMD,"Play1"   ,dmdscr,10,436985   ,0,1,1,9,5,1,0 'OK
'		PuPlayer.LabelNew pDMD,"CurScore",dmdscr,16,436985   ,0,1,1,55,90,1,0 'OK
'		PuPlayer.LabelNew pDMD,"CScoreP1",dmdExo,5,32896   ,0,1,1,30,2,1,0
'		PuPlayer.LabelNew pDMD,"CScoreP2",dmdExo,5,12870144     ,0,1,1,30,6,1,0
'		PuPlayer.LabelNew pDMD,"CScoreP3",dmdExo,5,128    ,0,1,1,70,2,1,0
'		PuPlayer.LabelNew pDMD,"CScoreP4",dmdExo,5,1992703   ,0,1,1,70,6,1,0
'		pupCreateLabel "Credits","",      dmdscr, 70,  5112227	,154,130,1,0
'		pupCreateLabel "Ball","",         dmdscr, 65,  5112227	,154,190,1,0
'		pupCreateLabel "Play1","",        dmdscr, 105, 436985	,160,54,1,0
'		pupCreateLabel "CurScore","",     dmdscr, 200, 436985	,960,980,1,0 'ok		
		pupCreateLabel "CScoreP1","",     dmdExo, 60,  32896	,250,850,1,0',740,795,1,0
		pupCreateLabel "CScoreP2","",     dmdExo, 60,  12870144	,250,910,1,0',740,855,1,0
		pupCreateLabel "CScoreP3","",     dmdExo, 60,  128		,250,970,1,0',1180,795,1,0
		pupCreateLabel "CScoreP4","",     dmdExo, 60,  1992703	,250,1030,1,0',1180, 855,  1, 0
		pDMDLabelSetBorder "CurScore",clBlack,2,2,1
		pDMDLabelSetShadow "CurScore",RGB(0,0,0),3,3,1
		pDMDLabelSetBorder "Play1",clBlack,2,2,1
		pDMDLabelSetShadow "Play1",RGB(0,0,0),3,3,1
		pDMDLabelSetColorGradient2 "CurScore", "", 8421376, 58339
		pDMDLabelSetColorGradient2 "Play1", "", 58339, 8421376
		pDMDLabelSetBorder "CScoreP1",clBlack,2,2,1
		pDMDLabelSetBorder "CScoreP2",clBlack,2,2,1
		pDMDLabelSetBorder "CScoreP3",clBlack,2,2,1
		pDMDLabelSetBorder "CScoreP4",clBlack,2,2,1
		pDMDLabelSetColorGradient2 "CScoreP1", "", 895218, 5112227
		pDMDLabelSetColorGradient2 "CScoreP2", "", 895218, 5112227
		pDMDLabelSetColorGradient2 "CScoreP3", "", 895218, 5112227
		pDMDLabelSetColorGradient2 "CScoreP4", "", 895218, 5112227


		'(Text 1 Line)
'		PuPlayer.LabelNew pDMD,"Texte1a",dmdscr,25,16732584,0,1,0,50,30,1,0 '8454143
		pupCreateLabel "Texte1a","",    dmdscr, 240, 16732584, 960,  500, 1, 0				'TILT
		pDMDLabelSetBorder "Texte1a",clBlack,2,2,1
		pDMDLabelSetShadow "Texte1a",RGB(0,0,0),3,3,1
		pDMDLabelSetColorGradient2 "Texte1a", "", 503800, 164
		'(Text 2 Line)
'		PuPlayer.LabelNew pDMD,"Texte2a",dmdscr,20,16732584,0,1,0,50,30,1,0 '8454143
'		PuPlayer.LabelNew pDMD,"Texte2b",dmdscr,18,5112227,0,1,2,50,70,1,0  '8454143
		pupCreateLabel "Texte2a","",    dmdscr, 150, 22188, 960,  600, 1, 0				' Win-Lose = mission / Totem / Minigame
		pupCreateLabel "Texte2b","",    dmdscr, 125, 5112227,  960,  720, 1, 2				' + Time is Up
		pDMDLabelSetBorder "Texte2a",clBlack,2,2,1
		pDMDLabelSetShadow "Texte2a",RGB(0,0,0),3,3,1
		pDMDLabelSetColorGradient2 "Texte2a", "", 8453888, 16711680 
		pDMDLabelSetBorder "Texte2b",clBlack,2,2,1
		pDMDLabelSetShadow "Texte2b",RGB(0,0,0),3,3,1
		pDMDLabelSetColorGradient2 "Texte2b", "", 22188, 65535 '65535, 22188

		'(Text 3 Line)
'		PuPlayer.LabelNew pDMD,"Texte3a",dmdscr,16,5112227	,0,1,0,50,35,1,0 '
'		PuPlayer.LabelNew pDMD,"Texte3b",dmdscr,14,16732584	,0,1,0,50,50,1,0 '
'		PuPlayer.LabelNew pDMD,"Texte3c",dmdscr,16,5112227	,0,1,0,50,65,1,0 '
		pupCreateLabel "Texte3a","",    dmdscr, 190,  5112227,  960,  300, 1, 0				'No use 
		pupCreateLabel "Texte3b","",    dmdscr, 165,  16732584, 960,  450, 1, 0 			'No use 
		pupCreateLabel "Texte3c","",    dmdscr, 100,  5112227,  960,  830, 1, 0 			'skillShot 
		pDMDLabelSetBorder "Texte3c",clBlack,2,2,1
		pDMDLabelSetShadow "Texte3c",RGB(0,0,0),3,3,1
		pDMDLabelSetColorGradient2 "Texte3c", "", 65535, 6160571 '65535, 22188
	
'		PuPlayer.LabelNew pDMD,"HighScore",dmdscr,			10,33023  ,0,1,1,48,70,1,1
'		PuPlayer.LabelNew pDMD,"HighScoreL1",dmdscr,		10,16744448	,0,1,1,67,70,1,1
'		PuPlayer.LabelNew pDMD,"HighScoreL2",dmdscr,		10,16744448	,0,1,1,71,70,1,1
'		PuPlayer.LabelNew pDMD,"HighScoreL3",dmdscr,		10,16744448	,0,1,1,75,70,1,1
		pupCreateLabelImage "HighScoreIMG", "PuPAlphas\\HighScore.png",960,400,1000,1000,1,0
		pupCreateLabel "HighScore","",   dmdscr, 100,  436985,    872,  650, 1, 1
		pupCreateLabel "HighScoreL1","", dmdscr, 100,  5112227, 1236, 650, 1, 1
		pupCreateLabel "HighScoreL2","", dmdscr, 100,  5112227, 1313, 650, 1, 1
		pupCreateLabel "HighScoreL3","", dmdscr, 100,  5112227,  1390, 650, 1, 1
		pDMDLabelSetBorder "HighScore",clBlack,2,2,1
		pDMDLabelSetBorder "HighScoreL1",clBlack,2,2,1
		pDMDLabelSetBorder "HighScoreL2",clBlack,2,2,1
		pDMDLabelSetBorder "HighScoreL3",clBlack,2,2,1
		pDMDLabelSetColorGradient2 "HighScore", "", 65535, 22188
		pDMDLabelSetColorGradient2 "HighScoreL1", "", 65280, 11031552
		pDMDLabelSetColorGradient2 "HighScoreL2", "", 65280, 11031552
		pDMDLabelSetColorGradient2 "HighScoreL3", "", 65280, 11031552

		'onverlay 

		pupCreateLabelImage "MiniGame000", "PuPAlphas\\StateMiniGame000.png",960,540,1920,1080,1,0
		pupCreateLabelImage "MiniGame001", "PuPAlphas\\StateSUN.png",960,540,1920,1080,1,0
		pupCreateLabelImage "MiniGame002", "PuPAlphas\\StateWIND.png",960,540,1920,1080,1,0
		pupCreateLabelImage "MiniGame003", "PuPAlphas\\StateMOON.png",960,540,1920,1080,1,0
		pupCreateLabel "ActiveMiniGame001","",         dmdscr, 80,  clWhite	,110,165,1,0
		pupCreateLabel "ActiveMiniGame002","",         dmdscr, 80,  clWhite	,110,165,1,0
		pupCreateLabel "ActiveMiniGame003","",         dmdscr, 80,  clWhite	,110,165,1,0
		pDMDLabelSetBorder "ActiveMiniGame001",clBlack,2,2,1
		pDMDLabelSetBorder "ActiveMiniGame002",clBlack,2,2,1
		pDMDLabelSetBorder "ActiveMiniGame003",clBlack,2,2,1
		pDMDLabelSetShadow "ActiveMiniGame001",RGB(0,0,0),3,3,1
		pDMDLabelSetShadow "ActiveMiniGame002",RGB(0,0,0),3,3,1
		pDMDLabelSetShadow "ActiveMiniGame003",RGB(0,0,0),3,3,1
		PuPlayer.LabelNew pDMD,"Mi001",zoomfont,				6,16777215 	,0,1,1, 0,0,1,0
		PuPlayer.LabelNew pDMD,"Mi002",zoomfont,				6,16777215 	,0,1,1, 0,0,1,0
		PuPlayer.LabelNew pDMD,"Mi003",zoomfont,				6,16777215 	,0,1,1, 0,0,1,0
		PuPlayer.LabelNew pDMD,"Mi004",zoomfont,				6,16777215 	,0,1,1, 0,0,1,0
		PuPlayer.LabelNew pDMD,"Mi005",zoomfont,				6,16777215 	,0,1,1, 0,0,1,0
		PuPlayer.LabelNew pDMD,"MiActive001",zoomfont,				6,16777215 	,0,1,1, 0,0,1,0
		pupCreateLabelImage "MiActive001", "PuPAlphas\\StateMI001.png",960,540,1920,1080,1,0 'ok
		pupCreateLabelImage "MiActive002", "PuPAlphas\\StateMI002.png",960,540,1920,1080,1,0
		pupCreateLabelImage "MiActive003", "PuPAlphas\\StateMI003.png",960,540,1920,1080,1,0
		pupCreateLabelImage "MiActive004", "PuPAlphas\\StateMI004.png",960,540,1920,1080,1,0
		pupCreateLabelImage "MiActive005", "PuPAlphas\\StateMI005.png",960,540,1920,1080,1,0
		pupCreateLabel "ActiveMi001","",         dmdscr, 65,  clWhite	,1850,100,1,0
		pupCreateLabel "ActiveMi002","",         dmdscr, 65,  clWhite	,1850,250,1,0
		pupCreateLabel "ActiveMi003","",         dmdscr, 65,  clWhite	,1850,410,1,0
		pupCreateLabel "ActiveMi004L","",         dmdscr, 55,  clWhite	,1850,545,1,0
		pupCreateLabel "ActiveMi004R","",         dmdscr, 55,  clWhite	,1850,605,1,0
		pupCreateLabel "ActiveMi005","",         dmdscr, 65,  clWhite	,1850,730,1,0
		pDMDLabelSetBorder "ActiveMi001",clBlack,2,2,1
		pDMDLabelSetShadow "ActiveMi001",RGB(0,0,0),3,3,1
		pDMDLabelSetBorder "ActiveMi002",clBlack,2,2,1
		pDMDLabelSetShadow "ActiveMi002",RGB(0,0,0),3,3,1
		pDMDLabelSetBorder "ActiveMi003",clBlack,2,2,1
		pDMDLabelSetShadow "ActiveMi003",RGB(0,0,0),3,3,1
		pDMDLabelSetBorder "ActiveMi004R",clBlack,2,2,1
		pDMDLabelSetShadow "ActiveMi004R",RGB(0,0,0),3,3,1
		pDMDLabelSetBorder "ActiveMi004L",clBlack,2,2,1
		pDMDLabelSetShadow "ActiveMi004L",RGB(0,0,0),3,3,1
		pDMDLabelSetBorder "ActiveMi005",clBlack,2,2,1
		pDMDLabelSetShadow "ActiveMi005",RGB(0,0,0),3,3,1

		pupCreateLabelImage "InfoBOW", "PuPAlphas\\InfoBOW.png",960,540,1920,1080,1,0
		pupCreateLabelImage "InfoCANOE", "PuPAlphas\\InfoCANOE.png",960,540,1920,1080,1,0
		pupCreateLabelImage "InfoFLOW", "PuPAlphas\\InfoFLOW.png",960,540,1920,1080,1,0
		pupCreateLabelImage "InfoMB", "PuPAlphas\\InfoMultiball.png",960,540,1920,1080,1,0
		pupCreateLabelImage "InfoNET", "PuPAlphas\\InfoNET.png",960,540,1920,1080,1,0
		pupCreateLabelImage "InfoRETURN", "PuPAlphas\\InfoRETURN.png",960,540,1920,1080,1,0
		pupCreateLabelImage "InfoRIVER", "PuPAlphas\\InfoRIVER.png",960,540,1920,1080,1,0
		pupCreateLabelImage "InfoROCK", "PuPAlphas\\InfoROCK.png",960,540,1920,1080,1,0
		pupCreateLabelImage "InfoTOMAHAWK", "PuPAlphas\\InfoTOMAHAWK.png",960,540,1920,1080,1,0

		pupCreateLabelImage "Combo001", "PuPAlphas\\Combo001.png",420,700,1000,1000,1,0
		pupCreateLabelImage "Combo002", "PuPAlphas\\Combo002.png",420,700,1000,1000,1,0
		pupCreateLabelImage "Combo003", "PuPAlphas\\Combo003.png",420,700,1000,1000,1,0
		pupCreateLabelImage "Combo005", "PuPAlphas\\Combo005.png",420,700,1000,1000,1,0
		pupCreateLabelImage "BonusXup", "PuPAlphas\\BonusXup.png",420,700,1000,1000,1,0
		pupCreateLabelImage "NetBonus1M", "PuPAlphas\\NetBonus1M.png",960,520,1000,1000,1,0
		pupCreateLabelImage "NetBonus3M", "PuPAlphas\\NetBonus3M.png",960,520,1000,1000,1,0
		pupCreateLabelImage "Multiball", "PuPAlphas\\Multiball.png",960,520,1000,1000,1,0
		pupCreateLabelImage "SkillShot", "PuPAlphas\\SkillShot.png",960,520,1000,1000,1,0
		pupCreateLabelImage "SuperSkillShot", "PuPAlphas\\SuperSkillShot.png",960,540,1000,1000,1,0
		pupCreateLabelImage "BallSaved", "PuPAlphas\\BallSaved.png",960,520,1000,1000,1,0
		pupCreateLabelImage "EchoTotem", "PuPAlphas\\EchoTotem.png",960,430,650,650,1,0

		pupCreateLabelImage "TimerMI", "PuPAlphas\\TimerMI.png",1450,880,230,230,1,0
		pupCreateLabelImage "TimerSpirit", "PuPAlphas\\TimerSpirit.png",1580,980,230,230,1,0
		pupCreateLabelImage "TimerTHL", "PuPAlphas\\TimerTHL.png",1710,880,230,230,1,0
		pupCreateLabelImage "TimerTHR", "PuPAlphas\\TimerTHR.png",1840,980,230,230,1,0
		pupCreateLabel "CountTimerMI","",        dmdscr, 70, clWhite	,1450,880,1,0
		pDMDLabelSetBorder "CountTimerMI",clBlack,2,2,1
		pupCreateLabel "CountTimerSpirit","",        dmdscr, 70, clWhite	,1580,980,1,0
		pDMDLabelSetBorder "CountTimerSpirit",clBlack,2,2,1
		pupCreateLabel "CountTimerTHL","",        dmdscr, 70, clWhite	,1710,880,1,0
		pDMDLabelSetBorder "CountTimerTHL",clBlack,2,2,1
		pupCreateLabel "CountTimerTHR","",        dmdscr, 70, clWhite	,1840,980,1,0
		pDMDLabelSetBorder "CountTimerTHR",clBlack,2,2,1


		'Bonus 
'		PuPlayer.LabelNew pDMD,"BonusMultip",dmdExo,		9,59624  ,0,1,1,70,32,1,0
'		PuPlayer.LabelNew pDMD,"Bonus1",dmdExo,			    7,5112227  ,0,1,1,40,20,1,0 'OK ExperienceBonus
'		PuPlayer.LabelNew pDMD,"Bonus2",dmdExo,			    7,5548032  ,0,1,1,40,28,1,0 'OK Ressources collected
'		PuPlayer.LabelNew pDMD,"Bonus3",dmdExo,			    7,5112227  ,0,1,1,40,36,1,0 'OK Personnage Switch
'		PuPlayer.LabelNew pDMD,"Bonus4",dmdExo,			    7,5548032  ,0,1,1,40,44,1,0 'OK Missions Actived
'		PuPlayer.LabelNew pDMD,"BonusTotal",dmdExo,			10,1992703  ,0,1,1,52,60,1,0
		pupCreateLabel "BonusMultip","", dmdExo, 90,  59624,    1400, 430, 1, 1
		pupCreateLabel "Bonus1","",      dmdExo, 75,  5112227,  700,  220, 1, 1 ' Ramps
		pupCreateLabel "Bonus2","",      dmdExo, 75,  5548032,  700,  300, 1, 1 ' Orbits
		pupCreateLabel "Bonus3","",      dmdExo, 75,  5112227,  700,  380, 1, 1 ' Targets
		pupCreateLabel "Bonus4","",      dmdExo, 75,  5548032,  700,  460, 1, 1 ' Bumpers
		pupCreateLabel "Bonus5","",      dmdExo, 75,  5112227,  700,  540, 1, 1 ' Combos
		pupCreateLabel "Bonus6","",      dmdExo, 75,  5548032,  700,  620, 1, 1 ' Mission et Minigame et Totem
		pupCreateLabel "BonusTotal","",  dmdExo, 100,  1992703,  960,  730, 1, 1
		pDMDLabelSetBorder "BonusMultip",clBlack,2,2,1
		pDMDLabelSetBorder "BonusTotal",clBlack,2,2,1
		pDMDLabelSetShadow "BonusTotal",RGB(0,0,0),3,3,1
		pDMDLabelSetColorGradient2 "BonusMultip", "", 65535, 22188
		pDMDLabelSetColorGradient2 "BonusTotal", "", 895218, 5112227
		pDMDLabelSetColorGradient2 "Bonus1", "", 13107300, 16777088
		pDMDLabelSetColorGradient2 "Bonus2", "", 13107300, 16777088
		pDMDLabelSetColorGradient2 "Bonus3", "", 13107300, 16777088
		pDMDLabelSetColorGradient2 "Bonus4", "", 13107300, 16777088
		pDMDLabelSetColorGradient2 "Bonus5", "", 7697664, 8453888
		pDMDLabelSetColorGradient2 "Bonus6", "", 7697664, 8453888
		pDMDLabelSetBorder "Bonus1",clBlack,2,2,1
		pDMDLabelSetBorder "Bonus2",clBlack,2,2,1
		pDMDLabelSetBorder "Bonus3",clBlack,2,2,1
		pDMDLabelSetBorder "Bonus4",clBlack,2,2,1
		pDMDLabelSetBorder "Bonus5",clBlack,2,2,1
		pDMDLabelSetBorder "Bonus6",clBlack,2,2,1

		'Page 3 (default Attract)
		pupCreateLabel "AttractTitle", "", dmdExo, 180, 10066176, 960, 250, 3, 0 '16732584
		pupCreateLabel "AttractLine1", "", dmdExo, 140, 16732584, 960, 400, 3, 0  '5112227
		pupCreateLabel "AttractLine2", "", dmdExo, 140, 16732584, 960, 540, 3, 0  '5112227
		pupCreateLabel "AttractLine3", "", dmdExo, 140, 5112227, 960, 680, 3, 0  '5112227
		pupCreateLabel "AttractLine4", "", dmdExo, 120, 436985, 960, 980, 3, 0   '436985
        pDMDLabelSetShadow "AttractTitle",RGB(0,0,0),3,3,1
		pDMDLabelSetBorder "AttractTitle",clBlack,2,2,1
        pDMDLabelSetBorder "AttractLine1",clBlack,2,2,1
        pDMDLabelSetBorder "AttractLine2",clBlack,2,2,1
        pDMDLabelSetBorder "AttractLine3",clBlack,2,2,1
		pDMDLabelSetBorder "AttractLine4",clBlack,2,2,1
		pupCreateLabel "TmpCredits","",      dmdscr, 90,  5112227	,180,80,3,0
		pupCreateLabel "TmpCredits","",      dmdscr, 90,  5112227	,180,80,3,0
		pDMDLabelSetBorder "TmpCredits",clBlack,2,2,1
		pDMDLabelSetShadow "TmpCredits",RGB(0,0,0),3,3,1
		pDMDLabelSetColorGradient2 "TmpCredits", "", 58339, 8421376
		pDMDLabelSetColorGradient2 "AttractTitle", "", 895218, 5112227
		pDMDLabelSetColorGradient2 "AttractLine1", "", 16777088, 13107300
		pDMDLabelSetColorGradient2 "AttractLine2", "", 13107300, 16777088
		pDMDLabelSetColorGradient2 "AttractLine3", "", 16777088, 13107300 'Good effet vert bleu / 65280, 11031552
		pDMDLabelSetColorGradient2 "AttractLine4", "", 65535, 22188
'        pDMDLabelSetBorder "Player",clWhite,3,3,1
'        pDMDLabelSetBorder "Ball",clWhite,3,3,1
'        pDMDLabelSetBorder "Splash",clgreen,3,3,1
'        pDMDLabelSetShadow "curScore",RGB(0,0,0),3,3,1
      
        'sample for image label
        'pupCreateLabelImage "cJewel","dmdmisc\\jewel.png",91.25,80.3,15,30,1,1
end Sub 'page Layouts



Sub pDMDSplashBig(msgText,timeSec, mColor)   'note timesec is seconds( 2, 3..etc) , if timesec>1000 then its ms. (2300, 3200)
PuPlayer.LabelShowPage pDMD,2,timeSec,""
PuPlayer.LabelSet pDMD,"Splash",msgText,0,"{'mt':1,'at':1,'fq':150,'len':" & (timeSec*1000) & ",'fc':" & mColor & "}"   
end sub

Sub pDMDSplashScore(msgText,timeSec, mColor)   'note timesec is seconds( 2, 3..etc) , if timesec>1000 then its ms. (2300, 3200)
PuPlayer.LabelSet pDMD,"ScoreSplash",msgText,0,"{'mt':1,'at':1,'fq':150,'len':" & (timeSec*1000) & ",'fc':" & mColor & "}"   
end sub



'************************ called during gameplay to update Scores ***************************
Dim CurTestScore:CurTestScore=100000
Sub pUpdateScores  'call this ONLY on timer 300ms is good enough 
    If pDMDCurPage <> pScores Then Exit Sub

    ' 1. Informations Joueur & Partie
    If PlayerScore(CurrentPlayer) <> OldScore Then
        OldScore = PlayerScore(CurrentPlayer)
        puPlayer.LabelSet pDMD, "CurScore", "" & FormatNumber(OldScore, 0), 1, ""
    End If

    If CurrentPlayer <> OldPlayer Then
        OldPlayer = CurrentPlayer
        puPlayer.LabelSet pDMD, "Play1", "Player " & FormatNumber(OldPlayer, 0), 1, ""
    End If

    If BallinGame(CurrentPlayer) <> OldBall Then
        OldBall = BallinGame(CurrentPlayer)
        puPlayer.LabelSet pDMD, "Ball", "Balls " & FormatNumber(OldBall, 0) & "/" & FormatNumber(BallsPerGame, 0), 1, ""
    End If

    If Credits <> OldCredits Then
        OldCredits = Credits
        PuPlayer.LabelSet pDMD, "Credits", "Crédits " & OldCredits, 1, ""
    End If
 
    ' 2. Missions 1 à 5
    UpdateMissionLabel 1, Mission1_State(CurrentPlayer), Mi1Count, OldMi1State, OldMi1Count, "ActiveMi001", "MiActive001", "/4"
    UpdateMissionLabel 2, Mission2_State(CurrentPlayer), Mi2Count, OldMi2State, OldMi2Count, "ActiveMi002", "MiActive002", "/40"
    UpdateMissionLabel 3, Mission3_State(CurrentPlayer), Mi3Count, OldMi3State, OldMi3Count, "ActiveMi003", "MiActive003", "/10"
    UpdateMissionDoubleLabel 4, Mission4_State(CurrentPlayer), Mi4LCount, Mi4RCount, OldMi4State, OldMi4LCount, OldMi4RCount, "ActiveMi004L", "ActiveMi004R", "MiActive004", "/5"
    UpdateMissionLabel 5, Mission5_State(CurrentPlayer), Mi5Count, OldMi5State, OldMi5Count, "ActiveMi005", "MiActive005", "/4"

    ' 3. Mini-jeux (Si bille en jeu)
    Dim bBallsActive
    bBallsActive = (BallsOnPlayfield >= 1)

    UpdateMiniGameLabel MiniGameSUN(CurrentPlayer), TargetSunCount(CurrentPlayer), OldSunState, OldSunCount, "ActiveMiniGame001", "Minigame001", "/3", bBallsActive
    UpdateMiniGameLabel MiniGameWIND(CurrentPlayer), RampWINDCount, OldWindState, OldWindCount, "ActiveMiniGame002", "Minigame002", "/5", bBallsActive
    UpdateMiniGameLabel MiniGameMOON(CurrentPlayer), SpinUpCount, OldMoonState, OldMoonCount, "ActiveMiniGame003", "Minigame003", "/20", bBallsActive

    MajBGXP
    DebugDmdTimer

    ' 4. Scores Multi-joueurs
    If PlayersPlayingGame <= 1 Or UseBGB2S = 1 Then
        If OldPlayersPlaying <> -1 Then
            OldPlayersPlaying = -1
            PuPlayer.LabelSet pDMD, "CScoreP1", "P1 - " & FormatNumber(PlayerScore(1), 0), 0, ""
            PuPlayer.LabelSet pDMD, "CScoreP2", "P2 - " & FormatNumber(PlayerScore(2), 0), 0, ""
            PuPlayer.LabelSet pDMD, "CScoreP3", "P3 - " & FormatNumber(PlayerScore(3), 0), 0, ""
            PuPlayer.LabelSet pDMD, "CScoreP4", "P4 - " & FormatNumber(PlayerScore(4), 0), 0, ""
        End If
    Else
        ' Vérifie si le nombre de joueurs a changé pour forcer le premier affichage à 0
        Dim bNumPlayersChanged
        bNumPlayersChanged = (OldPlayersPlaying <> PlayersPlayingGame)
        OldPlayersPlaying = PlayersPlayingGame

        ' Joueur 1
        If PlayerScore(1) <> OldP1Score Or bNumPlayersChanged Then
            OldP1Score = PlayerScore(1)
            PuPlayer.LabelSet pDMD, "CScoreP1", "P1 - " & FormatNumber(OldP1Score, 0), 1, ""
        End If

        ' Joueur 2
        If PlayersPlayingGame >= 2 Then
            If PlayerScore(2) <> OldP2Score Or bNumPlayersChanged Then
                OldP2Score = PlayerScore(2)
                PuPlayer.LabelSet pDMD, "CScoreP2", "P2 - " & FormatNumber(OldP2Score, 0), 1, ""
            End If
        Else
            PuPlayer.LabelSet pDMD, "CScoreP2", "", 0, ""
        End If

        ' Joueur 3
        If PlayersPlayingGame >= 3 Then
            If PlayerScore(3) <> OldP3Score Or bNumPlayersChanged Then
                OldP3Score = PlayerScore(3)
                PuPlayer.LabelSet pDMD, "CScoreP3", "P3 - " & FormatNumber(OldP3Score, 0), 1, ""
            End If
        Else
            PuPlayer.LabelSet pDMD, "CScoreP3", "", 0, ""
        End If

        ' Joueur 4
        If PlayersPlayingGame >= 4 Then
            If PlayerScore(4) <> OldP4Score Or bNumPlayersChanged Then
                OldP4Score = PlayerScore(4)
                PuPlayer.LabelSet pDMD, "CScoreP4", "P4 - " & FormatNumber(OldP4Score, 0), 1, ""
            End If
        Else
            PuPlayer.LabelSet pDMD, "CScoreP4", "", 0, ""
        End If
    End If
End Sub

Sub DebugDmdTimer
    If SpiritBumperTimer.Enabled = False Then EndCountTimerSpirit
    If MissionActive = False Then EndCountTimerMission
    If TomahawkSpinLTimer.Enabled = False Then EndCountTimerTHL
    If TomahawkSpinRTimer.Enabled = False Then EndCountTimerTHR

    ' Gestion de la visibilité d'EchoTotem uniquement en cas de changement
    Dim bShouldHide
    bShouldHide = (FlowTotemActive(CurrentPlayer) = False Or SeqBonusActive = True)

    If bShouldHide <> OldEchoTotemState Then
        OldEchoTotemState = bShouldHide
        If bShouldHide Then pDMDLabelHide "EchoTotem"
    End If
End Sub

Sub MajBGXP
    UpdateBGXPLabel Mission1_State(CurrentPlayer), OldMi1XPState, "Mi001", "PUPAlphas\\Mi001.png"
    UpdateBGXPLabel Mission2_State(CurrentPlayer), OldMi2XPState, "Mi002", "PUPAlphas\\Mi002.png"
    UpdateBGXPLabel Mission3_State(CurrentPlayer), OldMi3XPState, "Mi003", "PUPAlphas\\Mi003.png"
    UpdateBGXPLabel Mission4_State(CurrentPlayer), OldMi4XPState, "Mi004", "PUPAlphas\\Mi004.png"
    UpdateBGXPLabel Mission5_State(CurrentPlayer), OldMi5XPState, "Mi005", "PUPAlphas\\Mi005.png"
End Sub

' Helper dédié pour la mise à jour des icônes XP
Sub UpdateBGXPLabel(CurState, ByRef OldState, LabelName, ImgPath)
    If CurState <> OldState Then
        OldState = CurState
        If CurState = 3 Then
            PuPlayer.LabelSet pDMD, LabelName, ImgPath, 1, "{'mt':2,'width': 100, 'height': 100, 'yalign': 1}"
        Else
            PuPlayer.LabelSet pDMD, LabelName, ImgPath, 0, "{'mt':2,'width': 100, 'height': 100, 'yalign': 1}"
        End If
    End If
End Sub

Sub UpdateMissionLabel(MiNum, CurState, CurCount, ByRef OldState, ByRef OldCount, LabelName, ShowName, MaxValStr)
    If CurState <> OldState Or CurCount <> OldCount Then
        OldState = CurState
        OldCount = CurCount
        If CurState = 2 Then
            puPlayer.LabelSet pDMD, LabelName, "" & FormatNumber(CurCount, 0) & MaxValStr, 1, ""
            pDMDLabelShow ShowName
        Else
            puPlayer.LabelSet pDMD, LabelName, "" & FormatNumber(CurCount, 0) & MaxValStr, 0, ""
            pDMDLabelHide ShowName
        End If
    End If
End Sub

Sub UpdateMissionDoubleLabel(MiNum, CurState, CurLCount, CurRCount, ByRef OldState, ByRef OldLCount, ByRef OldRCount, LabelL, LabelR, ShowName, MaxValStr)
    If CurState <> OldState Or CurLCount <> OldLCount Or CurRCount <> OldRCount Then
        OldState = CurState
        OldLCount = CurLCount
        OldRCount = CurRCount
        If CurState = 2 Then
            puPlayer.LabelSet pDMD, LabelL, "" & FormatNumber(CurLCount, 0) & MaxValStr, 1, ""
            puPlayer.LabelSet pDMD, LabelR, "" & FormatNumber(CurRCount, 0) & MaxValStr, 1, ""
            pDMDLabelShow ShowName
        Else
            puPlayer.LabelSet pDMD, LabelL, "" & FormatNumber(CurLCount, 0) & MaxValStr, 0, ""
            puPlayer.LabelSet pDMD, LabelR, "" & FormatNumber(CurRCount, 0) & MaxValStr, 0, ""
            pDMDLabelHide ShowName
        End If
    End If
End Sub

Sub UpdateMiniGameLabel(MiniState, CurCount, ByRef OldState, ByRef OldCount, LabelName, ShowName, MaxValStr, bActive)
    Dim EffectiveState
    If bActive Then EffectiveState = MiniState Else EffectiveState = 0
    
    If EffectiveState <> OldState Or CurCount <> OldCount Then
        OldState = EffectiveState
        OldCount = CurCount
        If EffectiveState = 1 Then
            pDMDLabelShow ShowName
            puPlayer.LabelSet pDMD, LabelName, "" & FormatNumber(CurCount, 0) & MaxValStr, 1, ""
        Else
            pDMDLabelHide ShowName
            puPlayer.LabelSet pDMD, LabelName, "" & FormatNumber(CurCount, 0) & MaxValStr, 0, ""
        End If
    End If
End Sub

PUPINIT   '*****REMINDER **********  you need to call PUPINIT sub in last line of table1_init



'*************************** SAMPLE END OF BALL BONUS SCREEN,  same idea/concept can be used for ATTRACT MODE too **************************************

'sub EndOfBallEnd
'pDMDSetPage 1 'put back to scores
'end Sub
'
'Sub EndOfBallNext
'    Select Case EOBCurIndex
'
'        Case 0
'            pDMDSplashLinesEOB "", FormatNumber(Bonus,0,, ,True) & " x " & BonusMult, 1, clWhite
'            EndOfBallBonus
'            TriggerScript 2200,"EndOfBallNext'"
'
'        Case 1
'            pDMDSplashLinesEOB "", FormatNumber(TotalBonusScore,0,, ,True), 1, clWhite
'            TriggerScript 2200,"EndOfBallNext'"
'
'        Case 2
'            EndOfBallEnd
'
'    End Select
'
'    EOBCurIndex = EOBCurIndex + 1
'End Sub
'
'sub EndOfBallStart
'pDMDSetPage 4  'set to EOB screen
'EOBCurIndex=0
'EndOfBallNext
'end Sub
'
'
'Sub pDMDSplashLinesEOB(msgText,msgText2,timeSec,mColor)
'	PuPlayer.LabelSet pDMD,"EOBLine1",msgText,0,"{'mt':1,'at':1,'fq':250,'len':" & (timeSec*1000) & ",'fc':" & mColor & "}"
'	PuPlayer.LabelSet pDMD,"EOBLine2",msgText2,0,"{'mt':1,'at':1,'fq':250,'len':" & (timeSec*1000) & ",'fc':" & mColor & "}"   
'end Sub
'---------
Sub pDMDmessage1L(msgText,timeSec)
	DmDmessageOFFTimer.Enabled = False
	Dim vis:vis=1
	if pLine1Ani<>"" Then vis=0
	PuPlayer.LabelSet pDMD,"Texte1a",msgText,vis,pLine1Ani
	DmDmessageOFFTimer.Enabled = True
end Sub
Sub pDMDmessage2L(msgText,msgText2,timeSec)
	DmDmessageOFFTimer.Enabled = False
	Dim vis:vis=1
	if pLine1Ani<>"" Then vis=0
	PuPlayer.LabelSet pDMD,"Texte2a",msgText,vis,pLine1Ani
	PuPlayer.LabelSet pDMD,"Texte2b",msgText2,vis,pLine2Ani
	DmDmessageOFFTimer.Enabled = True
end Sub

Sub pDMDmessage3L(msgText,msgText2,msgText3,timeSec)
	DmDmessageOFFTimer.Enabled = False
	Dim vis:vis=1
	if pLine1Ani<>"" Then vis=0
	PuPlayer.LabelSet pDMD,"Texte3a",msgText,vis,pLine1Ani
	PuPlayer.LabelSet pDMD,"Texte3b",msgText2,vis,pLine2Ani
	PuPlayer.LabelSet pDMD,"Texte3c",msgText3,vis,pLine3Ani
	DmDmessageOFFTimer.Enabled = True
end Sub

	'need to make a timer and add and remove to it instead of showtext and hide text
Sub DmDmessageOFFTimer_Timer()
	ResetMessage123L
End Sub 
Sub ResetMessage123L
	DmDmessageOFFTimer.Enabled = False
	PuPlayer.LabelSet pDMD, "Texte1a","",0,""
	PuPlayer.LabelSet pDMD, "Texte2a","",0,""
	PuPlayer.LabelSet pDMD, "Texte2b","",0,""
	PuPlayer.LabelSet pDMD, "Texte3a","",0,""
	PuPlayer.LabelSet pDMD, "Texte3b","",0,""
	PuPlayer.LabelSet pDMD, "Texte3c","",0,""
End Sub 
'****************************************************************************************************************************************
' ATTRACT MODE
'****************************************************************************************************************************************
Dim AttractIndex

Sub pAttractStart
    pInAttract = True 
    hsbModeActive = False
    pDMDSetPage 3
    AttractIndex = 0
    AttractNext
End Sub


Sub AttractNext
    If pInAttract = False Then Exit Sub

    Select Case AttractIndex
			' Use fade/pulse effect instead of blinking
		Case 0
			pDMDSplashLinesAttract "", "", "","","", 2
			TriggerScript 500, "AttractNext" 

        Case 1 
            pDMDSplashLinesAttract "", "","","","GAME OVER", 2
            TriggerScript 6500, "AttractNext" 
            AttractIndex = 1 

		Case 2
			pDMDSplashLinesAttract "", "", "","","", 2
			pDMDLabelHide "Overlay"
			PuPEvent 800
            TriggerScript 10000, "AttractNext"
			
        Case 3
           pDMDSplashLinesAttract _
           "HIGH SCORES", _
			"1. " & HighScoreName(0) & " - " & FormatNumber(HighScore(0), 0), _
            "2. " & HighScoreName(1) & " - " & FormatNumber(HighScore(1), 0), _
            "3. " & HighScoreName(2) & " - " & FormatNumber(HighScore(2), 0), _
            "", _
            4000
            TriggerScript 11000, "AttractNext"

		Case 4
			pDMDSplashLinesAttract "VPX Version", "Inspired by","Shooting the Rapids Deluxe","Zaccaria Pinball","", 2
            TriggerScript 8000, "AttractNext"

		Case 5
			If(Credits> 0) then
				pDMDSplashLinesAttract "", "PRESS","START","","GAME OVER", 2
			Else
				pDMDSplashLinesAttract "", "INSERT","Coins","","GAME OVER", 2
			End If
'			PuPEvent 800
            TriggerScript 8000, "AttractNext"

        Case 6
            pDMDSplashLinesAttract "Replay", "At", "50 Million","","", 2
            TriggerScript 8000, "AttractNext"
			Playerscore(CurrentPlayer) = 0
            AttractIndex = -1 
    End Select

    AttractIndex = AttractIndex + 1
End Sub


Sub pDMDSplashLinesAttract(msgTitle, msgText1, msgText2, msgText3, msgText4, timeMs)
    PuPlayer.LabelSet pDMD, "AttractTitle", msgTitle, 1, "" 
    PuPlayer.LabelSet pDMD, "AttractLine1", msgText1, 1, ""
    PuPlayer.LabelSet pDMD, "AttractLine2", msgText2, 1, ""
    PuPlayer.LabelSet pDMD, "AttractLine3", msgText3, 1, ""
    PuPlayer.LabelSet pDMD, "AttractLine4", msgText4, 1, ""
End Sub

Sub AttractEnd
    AttractIndex = 0                ' reset index
    pInAttract = False              ' stops AttractNext from doing anything
	pDMDLabelshow "Overlay"
	PuPEvent 801
	pDMDSplashLinesAttract "", "","","","", 2
	PuPlayer.LabelSet pDMD,"tmpCredits","Crédits "& Credits,0,""
    TriggerScript 2000, "ResetHUD"
End Sub

Sub ResetHUD()
    PuPEvent 841
	pDMDSetPage pScores
End Sub

Sub pDMDGameOver
	playclear pDMD
	pAttractStart
end Sub

Sub pDMDStartGame
	AttractEnd
end Sub
'************** Nailbuster TriggerScript Code v1.20
' create a timer in table named exactly pTriggerScript
' set interval on timer to 100ms (not enabled on startup)
' 
'  currently support up to 10 concurrent timers
'
'
'   usage:    TriggerScript <ms>, "vbcode to execute"
'
'   simpletest:  TriggerScript 3500,"MsgBox 1234"   'will show a dialog 1234
'

'Const TriggerScriptSize=10
'Dim pReset(10)                 ' TriggerScriptSize
'Dim pStatement(10)             ' TriggerScriptSize - holds future scripts
'Dim FX

Sub TriggersStopAll()
for fx=0 to TriggerScriptSize
    pReset(FX)=0
    pStatement(FX)=""
next
pTriggerScript.Enabled=False  'YOU MUST HAVE A TIMER NAMED pTriggerScript interval 100 not active on startup.
end Sub

TriggersStopAll



DIM pTriggerCounter:pTriggerCounter=pTriggerScript.interval    'YOU MUST HAVE A TIMER NAMED pTriggerScript interval 100 not active on startup.

Sub pTriggerScript_Timer()
    dim bMoreToRun:bMoreToRun=False
    for fx=0 to TriggerScriptSize  
        if pReset(fx)>0 Then    
            pReset(fx)=pReset(fx)-pTriggerCounter 
            if pReset(fx)<=0 Then
                pReset(fx)=0
                execute(pStatement(fx))
            end if
            bMoreToRun=True            
        End if
    next
    if bMoreToRun = False then pTriggerScript.Enabled=False    ' Disable when we dont need it 
End Sub

Sub TriggerScript(pTimeMS, pScript) ' This is used to Trigger script after the pTriggerScript Timer
    for fx=0 to TriggerScriptSize  
        if pReset(fx)=0 Then
            pReset(fx)=pTimeMS
            pStatement(fx)=pScript
            if pTriggerScript.enabled=false Then pTriggerScript.enabled=true
            Exit Sub
        End If 
    next
end Sub

'--------------------------------
'--- BONUS SEQUENCE
'--------------------------------
Sub resetbackglassOFFScore
	PuPlayer.LabelSet pDMD,"BonusMultip", FormatNumber(BonusMultiplier,0),0,""
	PuPlayer.LabelSet pDMD,"Bonus1", FormatNumber(Bonus1Count,0),0,""
	PuPlayer.LabelSet pDMD,"Bonus2", FormatNumber(Bonus2Count,0),0,""
	PuPlayer.LabelSet pDMD,"Bonus3", FormatNumber(Bonus3Count,0),0,""
	PuPlayer.LabelSet pDMD,"Bonus4", FormatNumber(Bonus4Count,0),0,""
	PuPlayer.LabelSet pDMD,"Bonus5", FormatNumber(Bonus5Count,0),0,""
	PuPlayer.LabelSet pDMD,"Bonus6", FormatNumber(Bonus6Count,0),0,""
	PuPlayer.LabelSet pDMD,"BonusTotal", FormatNumber(TotalBonus,0),0,""
	PuPEvent 821
End Sub

Function BonusScoreTotal()
	BonusScoreTotal = BonusMultiplier * ((Bonus1Count * 750) + (Bonus2Count * 850) + (Bonus3Count * 50) + (Bonus4Count * 950) + (Bonus5Count * 8000) + (Bonus6Count * 35000) )
End Function 

Sub SeqBonus
	PlaySoundseqBonus
	SeqBonusActive = True
	ResetMessage123L
	StopInfoMode
	EndCountTimerSpirit
	EndCountTimerMission
	EndCountTimerTHL
	EndCountTimerTHR
	pDMDLabelHide "MiniGame000"
	vpmtimer.addtimer 200, "SeqBonus1 '"
	vpmtimer.addtimer 600, "SeqBonus2 '"
	vpmtimer.addtimer 1000, "SeqBonus3 '"
	vpmtimer.addtimer 1500, "SeqBonus4 '"
	vpmtimer.addtimer 2000, "SeqBonus5 '"
	vpmtimer.addtimer 2500, "SeqBonus6 '"
	vpmtimer.addtimer 3000, "SeqBonus7 '"
End Sub
Sub SeqBonus1
	PuPlayer.LabelSet pDMD,"BonusMultip","BONUS x " & FormatNumber(BonusMultiplier,0),1,""
'	PuPlayer.LabelSet pDMD,"Bonus1", "Ramps = " & FormatNumber((Bonus1Count * 1500),0),1,""
	PuPlayer.LabelSet pDMD,"Bonus1", ""& FormatNumber(Bonus1Count, 0) & " Ramps = " & FormatNumber((Bonus1Count * 750),0),1,"" 
End Sub
Sub SeqBonus2
	PuPlayer.LabelSet pDMD,"Bonus2", ""& FormatNumber(Bonus2Count, 0) & " Orbits = " & FormatNumber((Bonus2Count * 850),0),1,""
End Sub
Sub SeqBonus3
	PuPlayer.LabelSet pDMD,"Bonus3", ""& FormatNumber(Bonus3Count, 0) & " Targets = " & FormatNumber((Bonus3Count * 50),0),1,""
End Sub
Sub SeqBonus4
	PuPlayer.LabelSet pDMD,"Bonus4", ""& FormatNumber(Bonus4Count, 0) & " Bumpers = " & FormatNumber((Bonus4Count * 950),0),1,""
End Sub
Sub SeqBonus5
	PuPlayer.LabelSet pDMD,"Bonus5", ""& FormatNumber(Bonus5Count, 0) & " Combos = " & FormatNumber((Bonus5Count * 8000),0),1,""
End Sub
Sub SeqBonus6
	PuPlayer.LabelSet pDMD,"Bonus6", ""& FormatNumber(Bonus6Count, 0) & " Special Modes = " & FormatNumber((Bonus6Count * 35000),0),1,""
End Sub
Sub SeqBonus7
	PuPlayer.LabelSet pDMD,"BonusTotal", "TOTAL BONUS = " & FormatNumber(BonusScoreTotal,0),1,""
	PlayerScore(CurrentPlayer) = PlayerScore(CurrentPlayer) + BonusScoreTotal
End Sub

Sub DMDinfoBOW
	StopInfoMode
	infoModeTimer.Enabled = True
	pDMDLabelShow "InfoBOW"
End Sub 
Sub DMDinfoCANOE
	StopInfoMode
	infoModeTimer.Enabled = True
	pDMDLabelShow "InfoCANOE"
End Sub 
Sub DMDinfoFLOW
	StopInfoMode
	infoModeTimer.Enabled = True
	pDMDLabelShow "InfoFLOW"
End Sub 
Sub DMDinfoMB
	StopInfoMode
	infoModeTimer.Enabled = True
	pDMDLabelShow "InfoMB"
End Sub 
Sub DMDinfoNET
	StopInfoMode
	infoModeTimer.Enabled = True
	pDMDLabelShow "InfoNET"
End Sub 
Sub DMDinfoRETURN
	StopInfoMode
	infoModeTimer.Enabled = True
	pDMDLabelShow "InfoRETURN"
End Sub 
Sub DMDinfoRIVER
	StopInfoMode
	infoModeTimer.Enabled = True
	pDMDLabelShow "InfoRIVER"
End Sub 
Sub DMDinfoROCK
	StopInfoMode
	infoModeTimer.Enabled = True
	pDMDLabelShow "InfoROCK"
End Sub 
Sub DMDinfoTOMAHAWK
	StopInfoMode
	infoModeTimer.Enabled = True
	pDMDLabelShow "InfoTOMAHAWK"
End Sub
Sub DMDinfoMiniGame
	If MiniGameSUN(CurrentPlayer) = 0 And MiniGameSUN(CurrentPlayer) = 0 And MiniGameSUN(CurrentPlayer) = 0 Then
'	StopInfoMode
	infoModeTimer.Enabled = True
	pDMDLabelShow "MiniGame000"
	End If
End Sub

Sub infoModeTimer_Timer()
	StopInfoMode
End Sub 

Sub StopInfoMode
	infoModeTimer.Enabled = False
	pDMDLabelHide "InfoBOW"
	pDMDLabelHide "InfoCANOE"
	pDMDLabelHide "InfoFLOW"
	pDMDLabelHide "InfoMB"
	pDMDLabelHide "InfoNET"
	pDMDLabelHide "InfoRETURN"
	pDMDLabelHide "InfoRIVER"
	pDMDLabelHide "InfoROCK"
	pDMDLabelHide "InfoTOMAHAWK"
'	pDMDLabelHide "MiniGame000"
End Sub 

'--------------------------
'-----------AMINATION Bear
'--------------------------
' --- Animation Tête d'ours (Ours002) ---
Dim BearHeadStep        ' Étape de l'animation (0 = repos, 1 = aller, 2 = retour)
Dim BearHeadTarget      ' Tableau contenant la cible sélectionnée
Dim BearHeadProgress    ' Avancement de l'interpolation (0.0 à 1.0)

' Positions de référence (Repos)
Dim BearBaseRotX, BearBaseRotY, BearBaseRotZ
Dim BearBaseObjRotX, BearBaseObjRotY, BearBaseObjRotZ

BearBaseRotX = 90 : BearBaseRotY = 0 : BearBaseRotZ = 0
BearBaseObjRotX = 0 : BearBaseObjRotY = 0 : BearBaseObjRotZ = 0

' Tableau des 4 mouvements cibles [0 à 3][0 à 5]
' (RotX, RotY, RotZ, ObjRotX, ObjRotY, ObjRotZ)
Dim BearMovements(3, 5)

' Mouvement 1
BearMovements(0, 0) = 90 : BearMovements(0, 1) = 20  : BearMovements(0, 2) = -20
BearMovements(0, 3) = 20 : BearMovements(0, 4) = 0   : BearMovements(0, 5) = 0

' Mouvement 2
BearMovements(1, 0) = 90 : BearMovements(1, 1) = -20 : BearMovements(1, 2) = 10
BearMovements(1, 3) = 20 : BearMovements(1, 4) = 0   : BearMovements(1, 5) = 0

' Mouvement 3
BearMovements(2, 0) = 90 : BearMovements(2, 1) = 20  : BearMovements(2, 2) = 0
BearMovements(2, 3) = -20: BearMovements(2, 4) = 0   : BearMovements(2, 5) = 0

' Mouvement 4
BearMovements(3, 0) = 90 : BearMovements(3, 1) = -20 : BearMovements(3, 2) = 0
BearMovements(3, 3) = -10: BearMovements(3, 4) = 0   : BearMovements(3, 5) = 0

Sub BearHeadAnimation()
    If BearHeadTimer.Enabled = False Then
        ' Choix aléatoire d'un mouvement entre 0 et 3
        Dim idx
        idx = Int(RND * 4)
        
        ' Stockage de la cible
        BearHeadTarget = Array(BearMovements(idx,0), BearMovements(idx,1), BearMovements(idx,2), _
                               BearMovements(idx,3), BearMovements(idx,4), BearMovements(idx,5))
        
        BearHeadProgress = 0
        BearHeadStep = 1 ' Démarrage de la phase d'ALLER
        BearHeadTimer.Interval = 10 ' Vitesse de mise à jour (~60fps)
        BearHeadTimer.Enabled = True
    End If
End Sub

Sub BearHeadTimer_Timer()
    ' Incrément de l'animation (ajuster 0.05 pour modifier la vitesse)
    BearHeadProgress = BearHeadProgress + 0.01 

    If BearHeadStep = 1 Then
        ' Phase Aller : Interpolation de la position initiale vers la position cible
        Ours002.RotX    = BearBaseRotX    + (BearHeadTarget(0) - BearBaseRotX)    * BearHeadProgress
        Ours002.RotY    = BearBaseRotY    + (BearHeadTarget(1) - BearBaseRotY)    * BearHeadProgress
        Ours002.RotZ    = BearBaseRotZ    + (BearHeadTarget(2) - BearBaseRotZ)    * BearHeadProgress
        Ours002.ObjRotX = BearBaseObjRotX + (BearHeadTarget(3) - BearBaseObjRotX) * BearHeadProgress
        Ours002.ObjRotY = BearBaseObjRotY + (BearHeadTarget(4) - BearBaseObjRotY) * BearHeadProgress
        Ours002.ObjRotZ = BearBaseObjRotZ + (BearHeadTarget(5) - BearBaseObjRotZ) * BearHeadProgress

        If BearHeadProgress >= 1.0 Then
            BearHeadProgress = 0
            BearHeadStep = 2 ' Bascule sur la phase RETOUR
        End If

    ElseIf BearHeadStep = 2 Then
        ' Phase Retour : Interpolation de la position cible vers la position initiale
        Ours002.RotX    = BearHeadTarget(0) + (BearBaseRotX    - BearHeadTarget(0)) * BearHeadProgress
        Ours002.RotY    = BearHeadTarget(1) + (BearBaseRotY    - BearHeadTarget(1)) * BearHeadProgress
        Ours002.RotZ    = BearHeadTarget(2) + (BearBaseRotZ    - BearHeadTarget(2)) * BearHeadProgress
        Ours002.ObjRotX = BearHeadTarget(3) + (BearBaseObjRotX - BearHeadTarget(3)) * BearHeadProgress
        Ours002.ObjRotY = BearHeadTarget(4) + (BearBaseObjRotY - BearHeadTarget(4)) * BearHeadProgress
        Ours002.ObjRotZ = BearHeadTarget(5) + (BearBaseObjRotZ - BearHeadTarget(5)) * BearHeadProgress

        If BearHeadProgress >= 1.0 Then
            ' Alignement parfait à zéro et arrêt du timer
            Ours002.RotX = BearBaseRotX : Ours002.RotY = BearBaseRotY : Ours002.RotZ = BearBaseRotZ
            Ours002.ObjRotX = BearBaseObjRotX : Ours002.ObjRotY = BearBaseObjRotY : Ours002.ObjRotZ = BearBaseObjRotZ
            BearHeadStep = 0
            BearHeadTimer.Enabled = False
        End If
    End If
End Sub

Sub LiSun001_animate: P1.BlendDisableLighting = 200 * (LiSun001.GetInPlayIntensity / LiSun001.Intensity): End Sub
Sub LiSun002_animate: P2.BlendDisableLighting = 200 * (LiSun002.GetInPlayIntensity / LiSun002.Intensity): End Sub
Sub LiSun003_animate: P3.BlendDisableLighting = 200 * (LiSun003.GetInPlayIntensity / LiSun003.Intensity): End Sub
Sub LiSun000_animate: P4.BlendDisableLighting = 200 * (LiSun000.GetInPlayIntensity / LiSun000.Intensity): End Sub
Sub LiWind000_animate: P5.BlendDisableLighting = 200 * (LiWind000.GetInPlayIntensity / LiWind000.Intensity): End Sub
Sub LiMoon000_animate: P6.BlendDisableLighting = 200 * (LiMoon000.GetInPlayIntensity / LiMoon000.Intensity): End Sub
Sub LiNet002_animate: P7.BlendDisableLighting = 200 * (LiNet002.GetInPlayIntensity / LiNet002.Intensity): End Sub
Sub LiNet001_animate: P8.BlendDisableLighting = 200 * (LiNet001.GetInPlayIntensity / LiNet001.Intensity): End Sub
Sub LiLock002_animate: P9.BlendDisableLighting = 200 * (LiLock002.GetInPlayIntensity / LiLock002.Intensity): End Sub
Sub LiLock001_animate: P10.BlendDisableLighting = 200 * (LiLock001.GetInPlayIntensity / LiLock001.Intensity): End Sub
Sub LiCapZize001_animate: P11.BlendDisableLighting = 200 * (LiCapZize001.GetInPlayIntensity / LiCapZize001.Intensity): End Sub
Sub LiWind001_animate: P12.BlendDisableLighting = 200 * (LiWind001.GetInPlayIntensity / LiWind001.Intensity): End Sub
Sub LiCapZize002_animate: P13.BlendDisableLighting = 200 * (LiCapZize002.GetInPlayIntensity / LiCapZize002.Intensity): End Sub
Sub LiLoop_animate: P14.BlendDisableLighting = 300 * (LiLoop.GetInPlayIntensity / LiLoop.Intensity): End Sub
Sub LiWaterCombo_animate: P15.BlendDisableLighting = 200 * (LiWaterCombo.GetInPlayIntensity / LiWaterCombo.Intensity): End Sub
Sub LiCapZize003_animate: P16.BlendDisableLighting = 200 * (LiCapZize003.GetInPlayIntensity / LiCapZize003.Intensity): End Sub
Sub LiMoon001_animate: P17.BlendDisableLighting = 200 * (LiMoon001.GetInPlayIntensity / LiMoon001.Intensity): End Sub

Sub LiBonusX2_animate: P18.BlendDisableLighting = 300 * (LiBonusX2.GetInPlayIntensity / LiBonusX2.Intensity): End Sub
Sub LiBonusX6_animate: P19.BlendDisableLighting = 300 * (LiBonusX6.GetInPlayIntensity / LiBonusX6.Intensity): End Sub
Sub LiBonusX10_animate: P20.BlendDisableLighting = 300 * (LiBonusX10.GetInPlayIntensity / LiBonusX10.Intensity): End Sub
Sub LiBonusX8_animate: P21.BlendDisableLighting = 300 * (LiBonusX8.GetInPlayIntensity / LiBonusX8.Intensity): End Sub
Sub LiBonusX4_animate: P22.BlendDisableLighting = 300 * (LiBonusX4.GetInPlayIntensity / LiBonusX4.Intensity): End Sub
Sub LeftOutlane_animate: P23.BlendDisableLighting = 300 * (LeftOutlane.GetInPlayIntensity / LeftOutlane.Intensity): End Sub
Sub LeftInlane_animate: P24.BlendDisableLighting = 300 * (LeftInlane.GetInPlayIntensity / LeftInlane.Intensity): End Sub
Sub LeftInlane001_animate: P25.BlendDisableLighting = 300 * (LeftInlane001.GetInPlayIntensity / LeftInlane001.Intensity): End Sub
Sub RightInlane001_animate: P26.BlendDisableLighting = 300 * (RightInlane001.GetInPlayIntensity / RightInlane001.Intensity): End Sub
Sub RightInlane_animate: P27.BlendDisableLighting = 300 * (RightInlane.GetInPlayIntensity / RightInlane.Intensity): End Sub
Sub RightOutlane_animate: P28.BlendDisableLighting = 300 * (RightOutlane.GetInPlayIntensity / RightOutlane.Intensity): End Sub
Sub LightShootAgain_animate: P29.BlendDisableLighting = 300 * (LightShootAgain.GetInPlayIntensity / LightShootAgain.Intensity): End Sub
Sub LiMiss003_animate: P30.BlendDisableLighting = 300 * (LiMiss003.GetInPlayIntensity / LiMiss003.Intensity): End Sub
Sub LiMiss001_animate: P31.BlendDisableLighting = 300 * (LiMiss001.GetInPlayIntensity / LiMiss001.Intensity): End Sub
Sub LiMiss002_animate: P32.BlendDisableLighting = 300 * (LiMiss002.GetInPlayIntensity / LiMiss002.Intensity): End Sub
Sub LiMiss004_animate: P33.BlendDisableLighting = 300 * (LiMiss004.GetInPlayIntensity / LiMiss004.Intensity): End Sub
Sub LiMiss005_animate: P34.BlendDisableLighting = 300 * (LiMiss005.GetInPlayIntensity / LiMiss005.Intensity): End Sub
Sub LiFlow001_animate: P35.BlendDisableLighting = 300 * (LiFlow001.GetInPlayIntensity / LiFlow001.Intensity): End Sub
Sub LiFlow002_animate: P36.BlendDisableLighting = 300 * (LiFlow002.GetInPlayIntensity / LiFlow002.Intensity): End Sub
Sub LiFlow003_animate: P37.BlendDisableLighting = 300 * (LiFlow003.GetInPlayIntensity / LiFlow003.Intensity): End Sub
Sub LiFlow004_animate: P38.BlendDisableLighting = 300 * (LiFlow004.GetInPlayIntensity / LiFlow004.Intensity): End Sub
Sub LiBow001_animate: P39.BlendDisableLighting = 300 * (LiBow001.GetInPlayIntensity / LiBow001.Intensity): End Sub
Sub LiBow002_animate: P40.BlendDisableLighting = 300 * (LiBow002.GetInPlayIntensity / LiBow002.Intensity): End Sub
Sub LiBow003_animate: P41.BlendDisableLighting = 300 * (LiBow003.GetInPlayIntensity / LiBow003.Intensity): End Sub
Sub LiCanoe001_animate: P42.BlendDisableLighting = 300 * (LiCanoe001.GetInPlayIntensity / LiCanoe001.Intensity): End Sub
Sub LiCanoe002_animate: P43.BlendDisableLighting = 300 * (LiCanoe002.GetInPlayIntensity / LiCanoe002.Intensity): End Sub
Sub LiCanoe003_animate: P44.BlendDisableLighting = 300 * (LiCanoe003.GetInPlayIntensity / LiCanoe003.Intensity): End Sub
Sub LiCanoe004_animate: P45.BlendDisableLighting = 300 * (LiCanoe004.GetInPlayIntensity / LiCanoe004.Intensity): End Sub
Sub LiCanoe005_animate: P46.BlendDisableLighting = 300 * (LiCanoe005.GetInPlayIntensity / LiCanoe005.Intensity): End Sub
Sub LiRock001_animate: P47.BlendDisableLighting = 300 * (LiRock001.GetInPlayIntensity / LiRock001.Intensity): End Sub
Sub LiRock002_animate: P48.BlendDisableLighting = 300 * (LiRock002.GetInPlayIntensity / LiRock002.Intensity): End Sub
Sub LiRock003_animate: P49.BlendDisableLighting = 300 * (LiRock003.GetInPlayIntensity / LiRock003.Intensity): End Sub
Sub LiRock004_animate: P50.BlendDisableLighting = 300 * (LiRock004.GetInPlayIntensity / LiRock004.Intensity): End Sub
Sub LiRiver001_animate: P51.BlendDisableLighting = 300 * (LiRiver001.GetInPlayIntensity / LiRiver001.Intensity): End Sub
Sub LiRiver002_animate: P52.BlendDisableLighting = 300 * (LiRiver002.GetInPlayIntensity / LiRiver002.Intensity): End Sub
Sub LiRiver003_animate: P53.BlendDisableLighting = 300 * (LiRiver003.GetInPlayIntensity / LiRiver003.Intensity): End Sub
Sub LiRiver004_animate: P54.BlendDisableLighting = 300 * (LiRiver004.GetInPlayIntensity / LiRiver004.Intensity): End Sub
Sub LiRiver005_animate: P55.BlendDisableLighting = 300 * (LiRiver005.GetInPlayIntensity / LiRiver005.Intensity): End Sub
Sub LiStart001_animate: P56.BlendDisableLighting = 300 * (LiStart001.GetInPlayIntensity / LiStart001.Intensity): End Sub
Sub LiStart002_animate: P57.BlendDisableLighting = 300 * (LiStart002.GetInPlayIntensity / LiStart002.Intensity): End Sub
Sub LiRCombo001_animate: P58.BlendDisableLighting = 300 * (LiRCombo001.GetInPlayIntensity / LiRCombo001.Intensity): End Sub
Sub LiRCombo002_animate: P59.BlendDisableLighting = 300 * (LiRCombo002.GetInPlayIntensity / LiRCombo002.Intensity): End Sub
Sub LiRCombo003_animate: P60.BlendDisableLighting = 300 * (LiRCombo003.GetInPlayIntensity / LiRCombo003.Intensity): End Sub
Sub LiRCombo004_animate: P61.BlendDisableLighting = 300 * (LiRCombo004.GetInPlayIntensity / LiRCombo004.Intensity): End Sub
Sub LiRCombo005_animate: P62.BlendDisableLighting = 300 * (LiRCombo005.GetInPlayIntensity / LiRCombo005.Intensity): End Sub
Sub LiRCombo006_animate: P63.BlendDisableLighting = 300 * (LiRCombo006.GetInPlayIntensity / LiRCombo006.Intensity): End Sub
Sub LiThunder_animate: P64.BlendDisableLighting = 300 * (LiThunder.GetInPlayIntensity / LiThunder.Intensity): End Sub
Sub LiMB_animate: P65.BlendDisableLighting = 300 * (LiMB.GetInPlayIntensity / LiMB.Intensity): End Sub

'Sub LiSun001_animate()
'    Dim factor
'    factor = LiSun001.GetInPlayIntensity / LiSun001.Intensity
'    
'    ' Ajuste la brillance de la primitive allumée
'    P1.BlendDisableLighting = 300 * factor
'    
'    ' Masque complètement P1 si la lumière est éteinte pour éviter tout artefact visuel
'    P1.Visible = (factor > 0.01)
'End Sub

' ============================================================================
' SYSTEME DE BALAYAGE DYNAMIQUE SPOTLIGHT & OMBRES PORTÉES TOTEM
' ============================================================================

' 1. Déclaration des variables globales
Dim SpotRotY(3), LightRotZ(3), TargetShadows, FlowStates(3)
Dim CurrentSpotRotY, CurrentLightRotZ
Dim SweepDirection, SweepSpeed

' Configuration des angles pour chaque cible (B, C, D, E)
SpotRotY(0) = 110  : LightRotZ(0) = -160 ' Target B
SpotRotY(1) = 130  : LightRotZ(1) = -140 ' Target C
SpotRotY(2) = 153  : LightRotZ(2) = -117 ' Target D
SpotRotY(3) = 180  : LightRotZ(3) = -90  ' Target E

SweepSpeed = 0.5

' 2. Initialisation des objets (À appeler idéalement dans Table1_Init)
Sub InitSpotSystem()
    ' On assigne le tableau d'objets une fois la table complètement chargée
    TargetShadows = Array(FlasherB, FlasherC, FlasherD, FlasherE)
End Sub

' Lancer le balayage
Sub StartSpotSweep()
	Spot1.visible = 1
    ' Sécurité au cas où le tableau n'est pas encore assigné
    If IsEmpty(TargetShadows) Then InitSpotSystem
    
    UpdateActiveTargets
    SweepDirection = 1
    SpotSweeperTimer.Enabled = True
End Sub

' Arrêter le balayage et cacher les ombres
Sub StopSpotSweep()
	Spot1.visible = 0
    SpotSweeperTimer.Enabled = False
    If Not IsEmpty(TargetShadows) Then
        Dim i
        For i = 0 To 3
            TargetShadows(i).Visible = False
        Next
    End If
End Sub

' Mise à jour des états actifs depuis FlowStates
Sub UpdateActiveTargets()
    FlowStates(0) = Flow1State(CurrentPlayer)
    FlowStates(1) = Flow2State(CurrentPlayer)
    FlowStates(2) = Flow3State(CurrentPlayer)
    FlowStates(3) = Flow4State(CurrentPlayer)
End Sub

' ============================================================================
' BOUCLE DU TIMER DE BALAYAGE TOTEM
' ============================================================================
Sub SpotSweeperTimer_Timer()
    UpdateActiveTargets
    
    Dim minIdx, maxIdx, i
    minIdx = -1 : maxIdx = -1
    
    For i = 0 To 3
        If FlowStates(i) = 2 Then
            If minIdx = -1 Then minIdx = i
            maxIdx = i
        End If
    Next
    
    If minIdx = -1 Then
        StopSpotSweep
        Exit Sub
    End If
    
    If minIdx = maxIdx Then
        CurrentSpotRotY = SpotRotY(minIdx)
        CurrentLightRotZ = LightRotZ(minIdx)
    Else
        If CurrentSpotRotY < SpotRotY(minIdx) Then CurrentSpotRotY = SpotRotY(minIdx)
        If CurrentSpotRotY > SpotRotY(maxIdx) Then CurrentSpotRotY = SpotRotY(maxIdx)
        
        CurrentSpotRotY = CurrentSpotRotY + (SweepSpeed * SweepDirection)
        
        If CurrentSpotRotY >= SpotRotY(maxIdx) Then
            CurrentSpotRotY = SpotRotY(maxIdx)
            SweepDirection = -1
        ElseIf CurrentSpotRotY <= SpotRotY(minIdx) Then
            CurrentSpotRotY = SpotRotY(minIdx)
            SweepDirection = 1
        End If
        
        Dim progressRatio
        progressRatio = (CurrentSpotRotY - SpotRotY(0)) / (SpotRotY(3) - SpotRotY(0))
        CurrentLightRotZ = LightRotZ(0) + progressRatio * (LightRotZ(3) - LightRotZ(0))
    End If
    
    Spot.RotY = CurrentSpotRotY
    Spot1.RotZ = CurrentLightRotZ
    
    Dim angleDiff, maxAngleShadow, shadowFactor
    maxAngleShadow = 20 ' Angle max où l'ombre commence à apparaître
    
    For i = 0 To 3
        If FlowStates(i) = 2 Then
            angleDiff = Abs(CurrentSpotRotY - SpotRotY(i))
            
            If angleDiff <= maxAngleShadow Then
                ' Calcul d'un facteur de proximité (1.0 = pile en face, 0.0 = à 20°)
                shadowFactor = 1 - (angleDiff / maxAngleShadow)
                
                ' Courbe de fondu non-linéaire pour un rendu plus doux (X^2)
                ' L'ombre reste douce plus longtemps et devient intense seulement à la fin
                shadowFactor = shadowFactor * shadowFactor 
                
                TargetShadows(i).Visible = True
                
                ' Ajustement de l'Opacité maximale (ici 80% max pour pas que ce soit trop noir)
                TargetShadows(i).Opacity = Int(shadowFactor * 80)
            Else
                TargetShadows(i).Visible = False
            End If
        Else
            TargetShadows(i).Visible = False
        End If
    Next
End Sub

' ============================================================================
' GESTION DE LA PORTE À 2 VANTAUX (ColOpenR & ColOpenL)
' ============================================================================

Dim DoorCurrentAngle   ' Angle actuel
Dim DoorTargetAngle    ' Angle cible (0 = Fermé, -110 = Ouvert)
Dim DoorSpeed          ' Vitesse de rotation (degrés par tic)

DoorCurrentAngle = 0
DoorTargetAngle = 0
DoorSpeed = 3.0        ' Ajuste cette valeur pour modifier la vitesse

' Appeler cette Sub pour OUVRIR la porte
Sub OpenDoors()
	PlaySound "fx_door_open"
    DoorTargetAngle = -110
    DoorAnimTimer.Enabled = True
End Sub

' Appeler cette Sub pour FERMER la porte
Sub CloseDoors()
	PlaySound "fx_door_close"
    DoorTargetAngle = 0
    DoorAnimTimer.Enabled = True
End Sub

' --- BOUCLE DE L'ANIMATION ---
Sub DoorAnimTimer_Timer()
    ' Vérification de la direction du mouvement
    If DoorCurrentAngle < DoorTargetAngle Then
        ' Ouverture/Fermeture selon le sens
        DoorCurrentAngle = DoorCurrentAngle + DoorSpeed
        If DoorCurrentAngle >= DoorTargetAngle Then
            DoorCurrentAngle = DoorTargetAngle
            DoorAnimTimer.Enabled = False ' Arrivé à destination
        End If
    ElseIf DoorCurrentAngle > DoorTargetAngle Then
        DoorCurrentAngle = DoorCurrentAngle - DoorSpeed
        If DoorCurrentAngle <= DoorTargetAngle Then
            DoorCurrentAngle = DoorTargetAngle
            DoorAnimTimer.Enabled = False ' Arrivé à destination
        End If
    Else
        DoorAnimTimer.Enabled = False
    End If

    ' Application de la rotation aux deux primitives
    ColOpenR.RotZ = DoorCurrentAngle
    ColOpenL.RotZ = DoorCurrentAngle
End Sub
