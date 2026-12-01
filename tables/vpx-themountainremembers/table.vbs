' __      _________          __  ______                           _        _______    _     _
' \ \    / /  __ \ \        / / |  ____|                         | |      |__   __|  | |   | |
'  \ \  / /| |__) \ \  /\  / /  | |__  __  ____ _ _ __ ___  _ __ | | ___     | | __ _| |__ | | ___
'   \ \/ / |  ___/ \ \/  \/ /   |  __| \ \/ / _` | '_ ` _ \| '_ \| |/ _ \    | |/ _` | '_ \| |/ _ \
'    \  /  | |      \  /\  /    | |____ >  < (_| | | | | | | |_) | |  __/    | | (_| | |_) | |  __/
'     \/   |_|       \/  \/     |______/_/\_\__,_|_| |_| |_| .__/|_|\___|    |_|\__,_|_.__/|_|\___|   V1.7
'                                                          | |
'                                                          |_|
'
'
'*********************************************************************************************************************************
' === TABLE OF CONTENTS  ===
'
' You can quickly jump to a section by searching the four letter tag (ZXXX)
'
'	ZTUT: VPW Tutorial Videos
'	ZOPT: User Options
'	ZCON: Constants and Global Variables
'	ZDMD: FlexDMD
'	ZTIM: Timers
'	ZINI: Table Initialization and Exiting
' 	ZMAT: General Math Functions
'	ZANI: MISC ANIMATIONS
'	ZDRN: Drain, Trough, and Ball Release
'	ZSCR: Scoring
'	ZKEY: Key Press Handling
'	ZFLP: Flippers
'	ZBMP: Bumpers
'	ZGII: GI
'	ZSLG: Slingshots
'	ZKIC: Kickers, Saucers
' 	ZTRI: Triggers
'	ZTAR: Targets
'	ZSOL: Other Solenoids
'	ZLIS: ROM SoundCommand Listener
'	ZSHA: AMBIENT BALL SHADOWS
'	ZPHY: GNEREAL ADVICE ON PHYSICS
'	ZNFF: FLIPPER CORRECTIONS
' 	ZDMP: RUBBER DAMPENERS
' 	ZBOU: VPW TargetBouncer for targets and posts
'	ZSSC: SLINGSHOT CORRECTION
' 	ZRDT: DROP TARGETS
'	ZRST: STAND-UP TARGETS
' 	ZBRL: BALL ROLLING AND DROP SOUNDS
' 	ZRRL: RAMP ROLLING SFX
' 	ZFLE: FLEEP MECHANICAL SOUNDS
' 	Z3DI: 3D INSERTS
' 	ZFLD: FLUPPER DOMES
' 	ZFLB: FLUPPER BUMPERS
' 	ZTST: Debug Shot Tester
' 	ZQUE: VPIN WORKSHOP ADVANCED QUEUING SYSTEM
'  	ZLOG: ERROR LOGS
' 	ZCRD: Instruction Card Zoom
' 	ZVRR: VR Room / VR Cabinet
'
'*********************************************************************************************************************************

' CONTENT CONTRIBUTION CREDITS
' Dynamic Ball Shadows: iaakki, apophis, Wylte
' Rubberizer: iaakki
' Target Bouncer: iaakki, wrd1972, apophis
' Flipper and physics corrections: nFozzy, Rothbauerw
' Sound effects package: Fleep
' Ramp rolling sounds: nFozzy
' Lampz: nFozzy
' Bumpers: Flupper
' Flasher domes: Flupper
' 3D inserts: Flupper, Benji
' Drop targets: Rothbauerw
' VR Cabinet & Room: Sixtoe, Flupper, 3rdaxis
' FlexDMD: oqqsan
' Queuing System & Coding Standard: Arelyel
' Error logs: baldgeek
'
'
' NOTES. PLEASE READ
'
' - This table contains many of the tools, resources, and best practices that have been developed by the VPX community over the years.
'   These techniques continue to be developed, so this table attempts to capture their latest versions.
' - Most VPX projects are recreations and use a ROM to control the game. However, this example table does not use a ROM so in some cases
'   it does not fully describe how to implement features that interact with the ROM.
' - This table provides an example of a "physical trough" where balls are only created once at table initialization and never destroyed.
'   This approach is different than traditional, but it is considered a best practice by VPW as it forces the table to behave more realistically.
'   Part of the implementation of this includes the use of a global ball array called "gBOT". If you want to use the more typical scripting
'   techniques that allow for ball destruction, you will want to replace all instances of "gBOT" with "BOT" and use "GetBalls" calls where needed.
'
'
' CHANGE LOG
'001 apophis -	Included: nFozzy flippers, dampeners, and physics; Fleep sound package; Roth drop targets; VPW dynamic shadows; VPW rubberizer and targetbouncer
'002 Sixtoe -	Added basic VR cabinet and room and associated scripting, primitive sideblades, primitive lockdown and siderails, ocd tidied up some bits, unhidden screws, added slingshot animations, added low poly versions of bolt prims, added locknut prims to slingshot plastics,
'003 fluffhead35 - Added Ramp Rolling SFX subroutine by nFozzy
'004 iaakki -	very simple nFozzy Lampz light fading example added
'005 apophis -	Updated ramp roll sounds so volume is function of ballspeed
'006 fluffhead35 - Removed BallPitch subroutine as not used anymore after 005 was applied
'007 apophis -	Added Flupper Dome flashers example
'008 Wylte -	Added explanations for Dynamic Ball Shadow code, deprecated RtxBScnt and CntDwn code (superceded by currentShadowCount), renamed collection to DynamicSources (working on removing rtx from most places)
'009 apophis -	Added flasherblooms, and updated Flupper dome installation instructions
'010 apophis -	Added 3D inserts examples. Added more installation instructions throughout.
'011 apophis -	Added Flupper bumpers example
'012 iaakki -	some insert adjustments
'013 apophis -	Added drop target shadows example. Added drop target textures.
'014 apophis -	Fixed some layer assignments. Changed the pincab and backbox textures.
'015 apophis -	Added lightning shaped 3D inserts. Scaled bumpers to be effectively 1.5 inches tall (thanks gtxjoe). Fixed Csng error in some Fleep functions (thanks iaakki).
'016 gtxjoe -	Added debug shot tester.  Press 2 to block drain and outlanes. Press and hold a debug key (W,E,R,Y,U,I,P,A,S,F,G) to capture ball. Release key to shoot ball
'017 apophis -	Adjusted blue and purple insert materials opacity from 0.6 to 0.99. Was not being rendered well on some systems.
'018 apophis -	Added orange Flupper dome flasher textures and made flasherbloom colors initialize correctly. Minor tweaks to ball shadow sub. Updated TargetBouncer to conserver energy.
'019 apophis -	Fixed new TargetBouncer
'020 apophis -	Added a second rubberizer option. Fixed divide by zero issue in new TargetBouncer
'021 Wylte -	Small update to shadow instructions, added z code back in + instructions (commented by default), added required functions to segment (commented), added toggle for ambient shadow
'022 apophis -	Added multiple target bouncer options
'023 oqqsan -	Added Flex DMD intro and scoring with some effects
'024 apophis -	Some final table and physics tweaks before release. Added new backglass image. Updated Lampz comments.
'025 apophis -	Rubberizer logic updated
'026 Devious626 - Added player options for FlexDMD and a some extra information in instructions
'1.0 apophis -	Final script formatting adjustments made for release.
'1.01 oqqsan -	added my rules magnifier, such a goonie before i rememberd to get it on here
'1.02 oqqsan -	added Flex Flasher DMD only when in vrroom
'1.03 apophis -	Added UsingROM option and removed b2son variable. Added some notes to the Dynamic Shadow instructions.
'1.04 Wylte -	Shadow code optimized...then complicated again (still should be better though), flasher shadows added, more ambient shadow options given, changelog formatted to give me less of a headache (damn you long-named people!)
'1.04b Wylte -	Dynamic Ball Shadow instructions overhauled
'1.05 fluffhead35 - Updating RampRoll Sounds code as well well as adding BallRolling and RampRolling Amplification Sounds
'1.06 fluffhead35 - Updating RampRoll Sound Logic after discussions with apophis
'1.07 apophis -	Updated drop target code with help from rothbauerw (thanks!) to handle collisions with ball when target is raised.
'1.1 apophis -	Initialized LFState and RFState variables. Ready for release.
'1.11 rothbauerw - Bug fix to drop target raise animation, added Fleep drop target and relay sounds, added GI On/Off when hitting bumper 1,
'	 updated flasher domes to automatically also place flasher, light, and assign correct bloom images, fixed flipper nudge bug, added stand up target code (similar to drop targets),
'	 added DTAction and STAction to correctly account for target hits in non-ROM based tables, updated rubberizer to most recent code, adjusted target bouncer to work when
'	 hitting secondary drop target and stand up target objects instead of primary objects.
'1.12 iaakki -  DynamicShadows to use arrays to improve performance. Merging Roth's implementation. Fixed lamptimer so fading speed is not linked to fps.
'1.13 Wylte -	Small bugfix, updated instructions for shadows, changed collection slightly (fewer top lanes, added 1 outlane light each side)
'1.14 apophis -	Updated ball rolling and ramp rolling to use only loudest sound effect with a volume option. Changed nudge strength settings to value 1. Rubberizer option removed, now using rothbauerw's version. Physics options moved away from player options area.
'1.15 scampa123 - Updated the BallRolling, RampLoop, WireLoop sounds in Sound Manager and updated the code to address the name changes (removed _amp9).  Added some additional comments to the table.
'1.2 apophis -	Minor comment edits. Removed old target bouncer code. Other cleanup.
'1.21 apophis -	Sling angle code test revA
'1.22 Wylte -	Fixed standups
'1.23 apophis - Added better installation instructions for slingshot corrections. Updated the correction curve.
'1.24 apophis - Added physical trough. Added mechanical tilt stuff (from oqqsan). Kicker randomness (from Thal).
'1.25 Wylte	-	Update shadow code (thanks vbousquet), better comments, switched all getballs to gBOT
'1.26 apophis - Added fix to table1_exit logic and ST collidable prim positions. Updated flasher domes to use ObjTargetLevel (iaakki). Updated Lampz class to support modulated signals, per TZ example (Niwak).
'1.27 apophis - Added SoundFX call to SoundFlipperUpAttackLeft and SoundFlipperUpAttackRight
'1.3 apophis -  Release
'1.31 Wylte	-	Fix shadows, ramp DB, added comments and reorganized shadow code for (hopefully) more clarity
'1.31a Wylte -	Couple more fixes/comments after doing a split pf
'1.32 apophis - Released with DMD folder
'1.33 Wylte -	ROM SoundCommandListener, ball on ramp shadows improved, update efficiency improved
'1.4 Arelyel -  VPin Workshop Advanced Queuing System 1.1.0 + examples; added additional property to DTArray elements for determining if a drop target is dropped
'1.41 Wylte -   Implement fluffhead35's bsRampType definitions for accurate shadows on ramps, small tweaks to ramp geometry
'1.5 Arelyel -  Implemented the VPW Coding Standard; fixed the script with the new standard; Breaking: renamed Lampz.UseFunc to Lampz.UseFunc; Added baldgeek error logs from Blood Machines
'1.5.1 apophis -Converted four spaces to tabs. Updated lampz to support original tables. Renamed and organized layers.
'1.5.2 Arelyel - Minor bug fixes in DTArrayID and STArrayID; useful tip for tabbing blocks of code added
'1.5.3 apophis - Updated flipper correction code per nFozzy's update. Added rendered playfield shadows. Updated rtx shadow image (bsrtx8) with softer edges. Updated drop target primitives and textures. Reduced target elasticity falloff (per nFozzy). Cleaned up slingshot objects. Added table of contents in the comments. Automated VRRoom.
'1.5.4 apophis - Updated all the video links to our new tutorial videos on YouTube
'1.5.5 Arelyel - Updated coding standards; added link to auto-formatting tool for VPX scripts
'1.5.6 apophis - Updated roth DT and ST code to be compatible with VPX standalone implementations
'1.5.7 Arelyel - Added function DTDropped; Code format
'1.5.8 jsm174 - Script updates to support standalone VPX builds
'1.5.9 apophis - Added new flipper trick FlipperCradleCollision. Tuned on VPW's Godzilla (Sega)
'1.5.10 apophis - Added min function. Fixed VolumeDial application in Fleep code. Commented new flipper trick.
'1.5.11 mcarter78 - Add random wire ramp stop sounds
'1.5.12 rothbauerw - Drop Target fix for edge case discovered on Paragon, new recommendations for EOSTNew, moved FlipperActivate and FlipperDeactivate to the flipper Sol subs
'1.5.13 rothbauerw - Added code for stand up and drop targets to handle multiple switches with same number, added instructions for creating prims for stand-up and drop targets, added updated live catch code, added updated flipper trajectory code, flipper physics recommendations, and new polarity and velocity curves.
'1.5.14 apophis - Updated tutorial vid links. Removed coding standards section. Added Inlane switch speed limit code. Added Flipper_Animate examples. Moved most timer stuff to FrameTimer (improved performance). Reorg some script. Added table rules and description with markdown formatting examples (Table > Table Info ...)
'1.5.15 mcarter78
' - Add tweak menu examples, including LUTs (Table1_OptionEvent). 
' - Removed old dynamic shadows in favor of new built-in dynamic shadows.
' - Updated ambient shadow code.
' - Remove Lampz in favor of VPX light handler (use VPX "Incandescent" fader for lights)
' - Add light_animate subs for all 3D inserts (to control their primitive blenddisablelighting)
'1.5.16 mcarter78 - set insert lights to incandescent fader
'1.5.17 RobbyKingPin - Added new improved primitives for the Flupper Domes
'1.5.18 apophis - Insert light fade times longer (so fading is more obvious). Updated pf-shadows image.
'1.5.19 apophis - Disabled "hide parts behind" for ball and flipper shadow primitives.
'1.5.20 apophis - Added correction to aBall.velz in dampener code
'1.5.21 apophis - Added examples of correctly sized flippers to the Flippers layer.
'1.5.22 apophis - Updated DisableStaticPreRendering functionality to be consistent with VPX 10.8.1 API
'1.6.1 apophis - Fixed issue with flipper dampening code.
'1.6.2 apophis - Set DTMass and STMass to 0.1.
'1.6.3 apophis - Updated slingshot correction curves
'1.6.4 apophis - Added Gottlieb flippers (thanks BorgDog). Fixed default EOSReturn setting. Converted some Fleep sounds to mono.
'1.7 Release


'*********************************************************************************************************************************
' === ZTUT: VPW TUTORIAL VIDEOS  ===
'
' Watch all the VPW videos at:     									https://www.youtube.com/@vpinworkshop
'
' The following videos pertain to examples presented in this table:
'
' Audio : Adding Fleep Part 1										https://youtu.be/rG35JVHxtx4
' Audio : Adding Fleep Part 2										https://youtu.be/dk110pWMxGo
' Audio : Adding Fleep Part 3										https://youtu.be/ESXWGJZY_EI
' Adding nFozzy roth physics : pt1 rubber dampeners 				https://youtu.be/AXX3aen06FM
' Adding nFozzy roth physics : pt2 flipper physics 					https://youtu.be/VSBFuK2RCPE
' Adding nFozzy roth physics : pt3 other elements 					https://youtu.be/JN8HEJapCvs
' Shadows : How to make rendered playfield shadows					https://youtu.be/rYI-gI7-RyE
' Basic VP kicker holes in Blender 2.8								https://youtu.be/Zzg89u8j0zA
' Intermediate VP mesh playfield in Blender 2.8						https://youtu.be/khq5elVVmw4
'
'*********************************************************************************************************************************



Option Explicit
Randomize

On Error Resume Next
ExecuteGlobal GetTextFile("controller.vbs")
If Err Then MsgBox "You need the controller.vbs In order To run this table, available In the vp10 package"
On Error GoTo 0


'*******************************************
'  ZOPT: User Options
'*******************************************


'----- DMD Options -----
Const UseFlexDMD = 1				'0 = no FlexDMD, 1 = enable FlexDMD
Const FlexONPlayfield = False	   'False = off, True=DMD on playfield ( vrroom overrides this )

'----- VR Room -----
Const VRRoomChoice = 1			  ' 1 - Minimal Room, 2 - Ultra Minimal Room

Dim LightLevel : LightLevel = 0.25				' Level of room lighting (0 to 1), where 0 is dark and 100 is brightest
Dim ColorLUT : ColorLUT = 1						' Color desaturation LUTs: 1 to 11, where 1 is normal and 11 is black'n'white
Dim VolumeDial : VolumeDial = 0.8           	' Overall Mechanical sound effect volume. Recommended values should be no greater than 1.
Dim BallRollVolume : BallRollVolume = 0.5   	' Level of ball rolling volume. Value between 0 and 1
Dim RampRollVolume : RampRollVolume = 0.5 		' Level of ramp rolling volume. Value between 0 and 1
Dim StagedFlippers : StagedFlippers = 0         ' Staged Flippers. 0 = Disabled, 1 = Enabled
Dim FreePlay : FreePlay = 1                     ' Free Play. 1 = On (Start always starts a game), 0 = Off (coins add credits, Start uses one)
Const MaxCredits = 9                            ' Most credits the coin door will hold when Free Play is off


' Called when options are tweaked by the player. 
' - 0: game has started, good time to load options and adjust accordingly
' - 1: an option has changed
' - 2: options have been reseted
' - 3: player closed the tweak UI, good time to update staticly prerendered parts
' Table1.Option arguments are: 
' - option name, minimum value, maximum value, step between valid values, default value, unit (0=None, 1=Percent), an optional arry of literal strings
Dim dspTriggered : dspTriggered = False
Sub Table1_OptionEvent(ByVal eventId)
	If eventId = 1 And Not dspTriggered Then dspTriggered = True : DisableStaticPreRendering = True : End If

	' Color Saturation
    ColorLUT = Table1.Option("Color Saturation", 1, 11, 1, 1, 0, _
		Array("Normal", "Desaturated 10%", "Desaturated 20%", "Desaturated 30%", "Desaturated 40%", "Desaturated 50%", _
        "Desaturated 60%", "Desaturated 70%", "Desaturated 80%", "Desaturated 90%", "Black 'n White"))
	if ColorLUT = 1 Then Table1.ColorGradeImage = ""
	if ColorLUT = 2 Then Table1.ColorGradeImage = "colorgradelut256x16-10"
	if ColorLUT = 3 Then Table1.ColorGradeImage = "colorgradelut256x16-20"
	if ColorLUT = 4 Then Table1.ColorGradeImage = "colorgradelut256x16-30"
	if ColorLUT = 5 Then Table1.ColorGradeImage = "colorgradelut256x16-40"
	if ColorLUT = 6 Then Table1.ColorGradeImage = "colorgradelut256x16-50"
	if ColorLUT = 7 Then Table1.ColorGradeImage = "colorgradelut256x16-60"
	if ColorLUT = 8 Then Table1.ColorGradeImage = "colorgradelut256x16-70"
	if ColorLUT = 9 Then Table1.ColorGradeImage = "colorgradelut256x16-80"
	if ColorLUT = 10 Then Table1.ColorGradeImage = "colorgradelut256x16-90"
	if ColorLUT = 11 Then Table1.ColorGradeImage = "colorgradelut256x16-100"

    ' Sound volumes
    VolumeDial = Table1.Option("Mech Volume", 0, 1, 0.01, 0.8, 1)
    BallRollVolume = Table1.Option("Ball Roll Volume", 0, 1, 0.01, 0.5, 1)
	RampRollVolume = Table1.Option("Ramp Roll Volume", 0, 1, 0.01, 0.5, 1)

	' Room brightness
'	LightLevel = Table1.Option("Table Brightness (Ambient Light Level)", 0, 1, 0.01, .5, 1)
	LightLevel = NightDay/100
'	SetRoomBrightness LightLevel   'Uncomment this line for lightmapped tables.

    ' Staged Flippers
    StagedFlippers = Table1.Option("Staged Flippers", 0, 1, 1, 0, 0, Array("Disabled", "Enabled"))

    ' Free Play
    FreePlay = Table1.Option("Free Play", 0, 1, 1, 1, 0, Array("Off", "On"))
    HCRStatusAt = 0      ' refresh the attract display's credit line now

	If eventId = 3 And dspTriggered Then dspTriggered = False : DisableStaticPreRendering = False : End If
End Sub


'*******************************************
'  ZCON: Constants and Global Variables
'*******************************************

Const UsingROM = False			  'The UsingROM flag is to indicate code that requires ROM usage. Mostly for instructional purposes only.

Const BallSize = 50				 'Ball diameter in VPX units; must be 50
Const BallMass = 1				  'Ball mass must be 1
Const tnob = 5					  'Total number of balls the table can hold
Const lob = 0					   'Locked balls
Const cGameName = "mountainremembers"		 'The unique alphanumeric name for this table

'Detect if VPX is rendering in VR and then make sure the VR Room Chioce is used
Dim VRRoom
If RenderingMode = 2 Then
	VRRoom = VRRoomChoice
Else
	VRRoom = 0
End If

Dim tablewidth
tablewidth = Table1.width
Dim tableheight
tableheight = Table1.height
Dim BIP							 'Balls in play
BIP = 0
Dim BIPL							'Ball in plunger lane
BIPL = False

Dim PlayerScore(4)
Dim CurrentPlayer
Dim BonusX(4)					   'Bonus X tracking at bumper inlanes

Dim queue						   'Main queue system via vpwQueueManager
Set queue = New vpwQueueManager

Dim FlexScenes(100)				 'Array of FlexDMD scenes

'*******************************************
'  ZDMD: FlexDMD
'*******************************************
'
' DMDTimer @17ms
' StartFlex with the intro @ Table1_Init
' Startgame ( KeyDown : PlungerKey ) calls the Game DMD to start if intro is on
' Make a copy of VPWExampleTableDMD folder, rename and paste into Visual Pinball\Tables\"InsertTableNameDMD"
' Update .ProjectFolder = ".\VPWExampleTableDMD\" to DMD folder name from previous step
' Update DMDTimer_Timer Sub to allow DMD to update remaining balls and credit: find ("Ball") and ("Credit")

' Commands :
'	 DMDBigText "LAUNCH",77,1  : display text instead of score : "text",frames(x17ms),effect  0=solid 1=blink
'	DMDBGFlash=15 : will light up background with new image for xx frames
'	DMDFire=Flexframe+50  : will animate the font for 50 frames
'
' For another demo, see the following from the FlexDMD developer:
'   https://github.com/vbousquet/flexdmd/tree/master/FlexDemo


Dim FlexDMD	 'This is the FlexDMD object
Dim FlexMode	'This is use for specifying the state of the DMD
Dim FlexFrame   'This is the current Frame count. It increments every time DMDTimer_Timer is run

Const FlexDMD_RenderMode_DMD_GRAY = 0, _
FlexDMD_RenderMode_DMD_GRAY_4 = 1, _
FlexDMD_RenderMode_DMD_RGB = 2, _
FlexDMD_RenderMode_SEG_2x16Alpha = 3, _
FlexDMD_RenderMode_SEG_2x20Alpha = 4, _
FlexDMD_RenderMode_SEG_2x7Alpha_2x7Num = 5, _
FlexDMD_RenderMode_SEG_2x7Alpha_2x7Num_4x1Num = 6, _
FlexDMD_RenderMode_SEG_2x7Num_2x7Num_4x1Num = 7, _
FlexDMD_RenderMode_SEG_2x7Num_2x7Num_10x1Num = 8, _
FlexDMD_RenderMode_SEG_2x7Num_2x7Num_4x1Num_gen7 = 9, _
FlexDMD_RenderMode_SEG_2x7Num10_2x7Num10_4x1Num = 10, _
FlexDMD_RenderMode_SEG_2x6Num_2x6Num_4x1Num = 11, _
FlexDMD_RenderMode_SEG_2x6Num10_2x6Num10_4x1Num = 12, _
FlexDMD_RenderMode_SEG_4x7Num10 = 13, _
FlexDMD_RenderMode_SEG_6x4Num_4x1Num = 14, _
FlexDMD_RenderMode_SEG_2x7Num_4x1Num_1x16Alpha = 15, _
FlexDMD_RenderMode_SEG_1x16Alpha_1x16Num_1x7Num = 16

Const FlexDMD_Align_TopLeft = 0, _
FlexDMD_Align_Top = 1, _
FlexDMD_Align_TopRight = 2, _
FlexDMD_Align_Left = 3, _
FlexDMD_Align_Center = 4, _
FlexDMD_Align_Right = 5, _
FlexDMD_Align_BottomLeft = 6, _
FlexDMD_Align_Bottom = 7, _
FlexDMD_Align_BottomRight = 8


Dim FontScoreInactive
Dim FontScoreActive
Dim FontBig1
Dim FontBig2
Dim FontBig3

Sub Flex_Init
	If UseFlexDMD = 0 Then Exit Sub
	Set FlexDMD = CreateObject("FlexDMD.FlexDMD")
	If FlexDMD Is Nothing Then
		MsgBox "No FlexDMD found. This table will Not run without it."
		Exit Sub
	End If
	SetLocale(1033)
	With FlexDMD
		.GameName = cGameName
		.TableFile = Table1.Filename & ".vpx"
		.Color = RGB(255, 88, 32)
		.RenderMode = FlexDMD_RenderMode_DMD_RGB
		.Width = 128
		.Height = 32
		.ProjectFolder = "./MountainRemembersDMD/"
		.Clear = True
		.Run = True
	End With
	
	'----- Build flex scenes -----
	
	' Stern Score Scene
	Dim i
	Set FontScoreActive = FlexDMD.NewFont("TeenyTinyPixls5.fnt", vbWhite, vbWhite, 0)
	Set FontScoreInactive = FlexDMD.NewFont("TeenyTinyPixls5.fnt", RGB(100, 100, 100), vbWhite, 0)
	Set FontBig1 = FlexDMD.NewFont("sys80.fnt", vbWhite, vbBlack, 0)
	Set FontBig2 = FlexDMD.NewFont("sys80_1.fnt", vbWhite, vbBlack, 0)
	Set FontBig3 = FlexDMD.NewFont("sys80.fnt", RGB ( 10,10,10) ,vbBlack, 0)
	Set FlexScenes(0) = FlexDMD.NewGroup("Score")
	With FlexScenes(0)
		.AddActor FlexDMD.NewImage("bg","mr_bg.png")
		.Getimage("bg").visible = True ' False
		.AddActor FlexDMD.NewImage("bg2","mr_bg_flash.png")
		.Getimage("bg2").visible = False
		For i = 1 To 4
			.AddActor FlexDMD.NewLabel("Score_" & i, FontScoreInactive, "0")
		Next
		.AddActor FlexDMD.NewFrame("VSeparator")
		.GetFrame("VSeparator").Thickness = 1
		.GetFrame("VSeparator").SetBounds 45, 0, 1, 32
		.AddActor FlexDMD.NewGroup("Content")
		.GetGroup("Content").Clip = True
		.GetGroup("Content").SetBounds 47, 0, 81, 32
	End With
	Dim title
	Set title = FlexDMD.NewLabel("TitleScroller", FontScoreActive, ">>> Flex DMD <<<")
	Dim af
	Set af = title.ActionFactory
	Dim list
	Set list = af.Sequence()
	list.Add af.MoveTo(128, 2, 0)
	list.Add af.Wait(0.5)
	list.Add af.MoveTo( - 128, 2, 5.0)
	list.Add af.Wait(3.0)
	title.AddAction af.Repeat(list, - 1)
	FlexScenes(0).GetGroup("Content").AddActor title
	Set title = FlexDMD.NewLabel("Title2", FontBig3, " ")
	title.SetAlignedPosition 42, 16, FlexDMD_Align_Center
	FlexScenes(0).GetGroup("Content").AddActor title
	Set title = FlexDMD.NewLabel("Title", FontBig1, " ")
	title.SetAlignedPosition 42, 16, FlexDMD_Align_Center
	FlexScenes(0).GetGroup("Content").AddActor title
	FlexScenes(0).GetGroup("Content").AddActor FlexDMD.NewLabel("Ball", FontScoreActive, "Ball 1")
	FlexScenes(0).GetGroup("Content").AddActor FlexDMD.NewLabel("Credit", FontScoreActive, "Credit 5")
	
	' Welcome animation
	Set FlexScenes(1) = FlexDMD.NewGroup("Welcome")
	With FlexScenes(1)
		.AddActor FlexDMD.Newvideo ("test","mr_welcome.gif")
		.Getvideo("test").visible = True
		.AddActor FlexDMD.NewImage("logo","mr_title.png")
		.Getimage("logo").visible = False
	End With
	
	' Bonus X animation
	Set FlexScenes(2) = FlexDMD.NewGroup("BonusX")
	FlexScenes(2).AddActor FlexDMD.Newvideo ("bonusX","bonusx.gif")
	
	' Multiball
	Set FlexScenes(3) = FlexDMD.NewGroup("multiball")
	FlexScenes(3).AddActor FlexDMD.Newvideo ("multiball","multiball.gif")
	
	' Jackpot
	Set FlexScenes(4) = FlexDMD.NewGroup("jackpot")
	FlexScenes(4).AddActor FlexDMD.Newvideo ("jackpot","jackpot.gif")
	
	' Drop target bonus
	Set FlexScenes(5) = FlexDMD.NewGroup("nobonus")
	FlexScenes(5).AddActor FlexDMD.Newvideo ("nobonus","nobonus.gif")
	Set FlexScenes(6) = FlexDMD.NewGroup("bonus1")
	FlexScenes(6).AddActor FlexDMD.Newvideo ("bonus1","bonus1.gif")
	Set FlexScenes(7) = FlexDMD.NewGroup("bonus2")
	FlexScenes(7).AddActor FlexDMD.Newvideo ("bonus2","bonus2.gif")
	Set FlexScenes(8) = FlexDMD.NewGroup("bonus3")
	FlexScenes(8).AddActor FlexDMD.Newvideo ("bonus3","bonus3.gif")
End Sub

'--------------------------------------------
' Easy wrapper to play a FlexDMD scene
'
' flexScene: FlexDMD.Group to play
' render: The render mode to use
' mode: The mode number used in the DMDTimer
'--------------------------------------------
Sub ShowScene(flexScene, render, mode) 'Easy wrapper to play a FlexDMD scene
	If UseFlexDMD = 0 Then Exit Sub
	
	FlexDMD.LockRenderThread
	FlexDMD.RenderMode = render
	FlexDMD.Stage.RemoveAll
	FlexDMD.Stage.AddActor flexScene
	If VRroom > 0 Or FlexONPlayfield Then FlexDMD.Show = False Else FlexDMD.Show = True
	FlexDMD.UnlockRenderThread
	
	FlexMode = mode
End Sub

Dim DMDTextOnScore
Dim DMDTextDisplayTime
Dim DMDTextEffect
Sub DMDBigText(text,Time,effect)
	If UseFlexDMD = 0 Then Exit Sub
	DMDTextOnScore = text
	DMDTextDisplayTime = FLEXframe + Time
	
	DMDTextEffect = effect
End Sub

Sub FlexFlasher 'Flex on vrroom and playfield runs this one
	Dim DMDp
	DMDp = FlexDMD.DMDColoredPixels
	If Not IsEmpty(DMDp) Then
		DMDWidth = FlexDMD.Width
		DMDHeight = FlexDMD.Height
		DMDColoredPixels = DMDp
	End If
End Sub

Dim DMDFire
Dim DMDBGFlash
Sub DMDTimer_Timer 'Main FlexDMD Timer
	If UseFlexDMD = 0 Then Exit Sub
	If VRroom > 0 Or FlexONPlayfield Then FlexFlasher
	
	Dim i, n, x, y, label
	FlexFrame = FlexFrame + 1
	FlexDMD.LockRenderThread
	
	Select Case FlexMode
		Case 1 'scoreboard
			'If (FlexFrame Mod 64) = 0 Then CurrentPlayer = 1 + (CurrentPlayer Mod 4)
			If (FlexFrame Mod 16) = 0 Then
				For i = 1 To 4
					Set label = FlexDMD.Stage.GetLabel("Score_" & i)
					If i = CurrentPlayer Then
						label.Font = FontScoreActive
					Else
						label.Font = FontScoreInactive
					End If
					label.Text = FormatNumber(PlayerScore(i), 0)
					label.SetAlignedPosition 45, 1 + (i - 1) * 6, FlexDMD_Align_TopRight
				Next
			End If
			
			If DMDBGFlash > 0 Then
				DMDBGFlash = DMDBGFlash - 1
				FlexDMD.Stage.GetImage("bg2").visible = True
			Else
				FlexDMD.Stage.GetImage("bg2").visible = False
			End If
			
			If DMDfire > FLEXframe And (FlexFrame Mod 8) > 3 Then
				FlexDMD.Stage.GetLabel("Title").font = FontBig2
			Else
				FlexDMD.Stage.GetLabel("Title").font = FontBig1
			End If
			
			If DMDTextDisplayTime > FLEXframe Then
				If DMDTextEffect = 1 And (FLEXframe Mod 20) > 10 Then
					FlexDMD.Stage.GetLabel("Title").Text = " "
					FlexDMD.Stage.GetLabel("Title2").Text = " "
				Else
					FlexDMD.Stage.GetLabel("Title").Text = DMDTextOnScore
					FlexDMD.Stage.GetLabel("Title2").Text = DMDTextOnScore
				End If
			Else
				FlexDMD.Stage.GetLabel("Title").Text = FormatNumber(PlayerScore(CurrentPlayer), 0)
				FlexDMD.Stage.GetLabel("Title2").Text = FormatNumber(PlayerScore(CurrentPlayer), 0)
			End If
			
			FlexDMD.Stage.GetLabel("Title").SetAlignedPosition 42, 16, FlexDMD_Align_Center
			FlexDMD.Stage.GetLabel("Title2").SetAlignedPosition 43, 17, FlexDMD_Align_Center
			FlexDMD.Stage.GetLabel("Ball").SetAlignedPosition 0, 33, FlexDMD_Align_BottomLeft
			FlexDMD.Stage.GetLabel("Credit").SetAlignedPosition 81, 33, FlexDMD_Align_BottomRight
			'Update with your own code for BallsRemaining
			'   FlexDMD.Stage.GetLabel("Ball").Text = "Ball " & 4 - BallsRemaining(CurrentPlayer)
			'Update with your own code for Credits
			'   FlexDMD.Stage.GetLabel("Credit").Text = "Credit " & (Credits(CurrentPlayer)) - 1
			
		Case 2 'dmdintro
			If FlexFrame = 88 Then FlexDMD.Stage.Getimage("logo").visible = True
			
			If FlexFrame > 110 Then
				If (FlexFrame Mod 32) = 10 Then FlexDMD.Stage.Getimage("logo").visible = True
				If (FlexFrame Mod 32) = 1 Then FlexDMD.Stage.Getimage("logo").visible = False
			End If
	End Select
	FlexDMD.UnlockRenderThread
End Sub

'*******************************************
'	ZTIM: Timers
'*******************************************

'The FrameTimer interval should be -1, so executes at the display frame rate
'The frame timer should be used to update anything visual, like some animations, shadows, etc.
'However, a lot of animations will be handled in their respective _animate subroutines.

Dim FrameTime, InitFrameTime
InitFrameTime = 0

FrameTimer.Interval = -1
Sub FrameTimer_Timer() 'The frame timer interval should be -1, so executes at the display frame rate
	FrameTime = GameTime - InitFrameTime
	InitFrameTime = GameTime	'Count frametime
	'Add animation stuff here
	RollingUpdate   		'update rolling sounds
	DoDTAnim				'handle drop target animations
	DoSTAnim				'handle stand up target animations
	queue.Tick	      		'handle the queue system
	BSUpdate
End Sub

'The CorTimer interval should be 10. It's sole purpose is to update the Cor calculations
CorTimer.Interval = 10
Sub CorTimer_Timer(): Cor.Update: End Sub



'*******************************************
'	ZINI: Table Initialization and Exiting
'*******************************************

LoadCoreFiles
Sub LoadCoreFiles
	On Error Resume Next
	ExecuteGlobal GetTextFile("core.vbs") 'TODO: drop-in replacement for vpmTimer (maybe vpwQueueManager) and cvpmDictionary (Scripting.Dictionary) to remove core.vbs dependency
	If Err Then MsgBox "Can't open core.vbs"
	On Error GoTo 0
End Sub

Dim ETBall1, ETBall2, ETBall3, ETBall4, ETBall5, gBOT

Sub Table1_Init
	Dim i
	
	'Ball initializations need for physical trough
	Set ETBall1 = swTrough1.CreateSizedballWithMass(Ballsize / 2,Ballmass)
	Set ETBall2 = swTrough2.CreateSizedballWithMass(Ballsize / 2,Ballmass)
	Set ETBall3 = swTrough3.CreateSizedballWithMass(Ballsize / 2,Ballmass)
	Set ETBall4 = swTrough4.CreateSizedballWithMass(Ballsize / 2,Ballmass)
	Set ETBall5 = swTrough5.CreateSizedballWithMass(Ballsize / 2,Ballmass)
	
	'*** Use gBOT in the script wherever BOT is normally used. Then there is no need for GetBalls calls ***
	gBOT = Array(ETBall1, ETBall2, ETBall3, ETBall4, ETBall5)

	'Map all lamps to the corresponding ROM output using the value of TimerInterval of each light object
	vpmMapLights AllLamps 		'Make a collection called "AllLamps" and put all the light objects in it.
	
	Dim xx
	
	' Turn on the GI lights
	For Each xx In GI
		xx.state = 1
	Next
	
	' Make drop target shadows visible
	For Each xx In ShadowDT
		xx.visible = True
	Next
	
	' Turn off the bumper lights
	FlBumperFadeTarget(1) = 0
	FlBumperFadeTarget(2) = 0
	FlBumperFadeTarget(3) = 0
	FlBumperFadeTarget(4) = 0
	FlBumperFadeTarget(5) = 0
	
	' Gameplay variable inits
	For i = 1 To 4
		PlayerScore(i) = 0
	Next
	CurrentPlayer = 1
	
	' FlexDMD
	Flex_Init
	ShowScene flexScenes(1), FlexDMD_RenderMode_DMD_RGB, 2
	
	' All bumper inlanes are "off"
	For i = 0 To 3
		BonusX(i) = False
	Next
	
	' Set the queueEmpty callback
	queue.QueueEmpty = "QueueEmptyRoutine"
End Sub


Sub Table1_Exit
	If B2SOn Then Controller.Stop
	'Close flexDMD
	If UseFlexDMD = 0 Then Exit Sub
	If Not FlexDMD Is Nothing Or VRRoom = 0 Then
		FlexDMD.Show = False
		FlexDMD.Run = False
		FlexDMD = Null
	End If
End Sub




'**********************************
' 	ZMAT: General Math Functions
'**********************************
' These get used throughout the script. 

Dim PI
PI = 4 * Atn(1)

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




'******************************************************
'  ZANI: Misc Animations
'******************************************************

Sub LeftFlipper_Animate
	dim a: a = LeftFlipper.CurrentAngle
	FlipperLSh.RotZ = a
	LFLogo.RotZ = a
	'Add any left flipper related animations here
End Sub

Sub RightFlipper_Animate
	dim a: a = RightFlipper.CurrentAngle
	FlipperRSh.RotZ = a
	RFlogo.RotZ = a
	'Add any right flipper related animations here
End Sub




'*******************************************
'	ZDRN: Drain, Trough, and Ball Release
'*******************************************
' It is best practice to never destroy balls. This leads to more stable and accurate pinball game simulations.
' The following code supports a "physical trough" where balls are not destroyed.
' To use this,
'   - The trough geometry needs to be modeled with walls, and a set of kickers needs to be added to
'	 the trough. The number of kickers depends on the number of physical balls on the table.
'   - A timer called "UpdateTroughTimer" needs to be added to the table. It should have an interval of 300 and be initially disabled.
'   - The balls need to be created within the Table1_Init sub. A global ball array (gBOT) can be created and used throughout the script


'TROUGH
Sub swTrough1_Hit
	UpdateTrough
End Sub
Sub swTrough1_UnHit
	UpdateTrough
End Sub
Sub swTrough2_Hit
	UpdateTrough
End Sub
Sub swTrough2_UnHit
	UpdateTrough
End Sub
Sub swTrough3_Hit
	UpdateTrough
End Sub
Sub swTrough3_UnHit
	UpdateTrough
End Sub
Sub swTrough4_Hit
	UpdateTrough
End Sub
Sub swTrough4_UnHit
	UpdateTrough
End Sub
Sub swTrough5_Hit
	UpdateTrough
End Sub
Sub swTrough5_UnHit
	UpdateTrough
End Sub

Sub UpdateTrough
	UpdateTroughTimer.Interval = 300
	UpdateTroughTimer.Enabled = 1
End Sub

Sub UpdateTroughTimer_Timer
	If swTrough1.BallCntOver = 0 Then swTrough2.kick 57, 10
	If swTrough2.BallCntOver = 0 Then swTrough3.kick 57, 10
	If swTrough3.BallCntOver = 0 Then swTrough4.kick 57, 10
	If swTrough4.BallCntOver = 0 Then swTrough5.kick 57, 10
	Me.Enabled = 0
End Sub

' DRAIN & RELEASE
Sub Drain_Hit
	BIP = BIP - 1
	HCR_Drain
	RandomSoundDrain Drain
	vpmTimer.AddTimer 500, "Drain.kick 57, 20'"
End Sub

Sub SolRelease(enabled)
	If enabled Then
		BIP = BIP + 1
		HCR_UntagServed
		swTrough1.kick 90, 10
		RandomSoundBallRelease swTrough1
		HCD 120, 2
	End If
End Sub

'*******************************************
'	ZSCR: Scoring
'*******************************************

Sub Addscore (value)
	HCR_Touch
	PlayerScore(CurrentPlayer) = PlayerScore(CurrentPlayer) + value * HCR_Mult
	If value > 199 Then DMDBGFlash = 15
	If value > 4999 Then DMDFire = Flexframe + 50
End Sub

'*******************************************
'	ZKEY: Key Press Handling
'*******************************************

Sub Table1_KeyDown(ByVal keycode)
	DebugShotTableKeyDownCheck keycode
	If keycode = LeftMagnaSave Then HC_Belay 0, True
	If keycode = RightMagnaSave Then HC_Belay 1, True
	
	If keycode = 19 Then
		ScoreCard = 1
		CardTimer.enabled = True
	End If
	
	If keycode = LeftFlipperKey And HCR_FlippersLive Then
		SolLFlipper True	'This would be called by the solenoid callbacks if using a ROM
	End If
	
	If keycode = RightFlipperKey And HCR_FlippersLive Then
		SolRFlipper True	'This would be called by the solenoid callbacks if using a ROM
	End If
	
	If keycode = PlungerKey Then
		Plunger.Pullback
		SoundPlungerPull
		If FlexMode = 2 Then ShowScene flexScenes(0), FlexDMD_RenderMode_DMD_RGB, 1
	End If
	
	If keycode = LeftTiltKey Then
		Nudge 90, 1
		SoundNudgeLeft
	End If
	If keycode = RightTiltKey Then
		Nudge 270, 1
		SoundNudgeRight
	End If
	If keycode = CenterTiltKey Then
		Nudge 0, 1
		SoundNudgeCenter
	End If
	If keycode = MechanicalTilt Then
		SoundNudgeCenter() 'Send the Tilting command to the ROM (usually by pulsing a Switch), or run the tilting code for an orginal table
	End If
	
	If keycode = StartGameKey Then
		SoundStartButton
		
		HCR_StartKey
	End If
	
	'   If keycode = keyInsertCoin1 or keycode = keyInsertCoin2 or keycode = keyInsertCoin3 or keycode = keyInsertCoin4 Then 'Use this for ROM based games
	If keycode = AddCreditKey Or keycode = AddCreditKey2 Then
		Select Case Int(Rnd * 3)
			Case 0
				PlaySound ("Coin_In_1"), 0, CoinSoundLevel, 0, 0.25
			Case 1
				PlaySound ("Coin_In_2"), 0, CoinSoundLevel, 0, 0.25
			Case 2
				PlaySound ("Coin_In_3"), 0, CoinSoundLevel, 0, 0.25
		End Select
		HCR_AddCredit
	End If
	
End Sub



Sub Table1_KeyUp(ByVal keycode)
	DebugShotTableKeyUpCheck keycode
	If keycode = LeftMagnaSave Then HC_Belay 0, False
	If keycode = RightMagnaSave Then HC_Belay 1, False
	
	If keycode = 19 Then ScoreCard = 0
	
	If KeyCode = PlungerKey Then
		Plunger.Fire
		If BIPL = 1 Then
			SoundPlungerReleaseBall()   'Plunger release sound when there is a ball in shooter lane
		Else
			SoundPlungerReleaseNoBall() 'Plunger release sound when there is no ball in shooter lane
		End If
	End If
	
	If keycode = LeftFlipperKey Then
		SolLFlipper False   'This would be called by the solenoid callbacks if using a ROM
	End If
	
	If keycode = RightFlipperKey Then
		SolRFlipper False   'This would be called by the solenoid callbacks if using a ROM
	End If
End Sub

'*******************************************
'	ZFLP: Flippers
'*******************************************

Const ReflipAngle = 20

' Flipper Solenoid Callbacks (these subs mimics how you would handle flippers in ROM based tables)
Sub SolLFlipper(Enabled) 'Left flipper solenoid callback
	If Enabled Then
		FlipperActivate LeftFlipper, LFPress
		LF.Fire  'leftflipper.rotatetoend
		HC_Flip 0, True
		
		If leftflipper.currentangle < leftflipper.endangle + ReflipAngle Then
			RandomSoundReflipUpLeft LeftFlipper
		Else
			SoundFlipperUpAttackLeft LeftFlipper
			RandomSoundFlipperUpLeft LeftFlipper
		End If
	Else
		FlipperDeActivate LeftFlipper, LFPress
		LeftFlipper.RotateToStart
		HC_Flip 0, False
		If LeftFlipper.currentangle < LeftFlipper.startAngle - 5 Then
			RandomSoundFlipperDownLeft LeftFlipper
		End If
		FlipperLeftHitParm = FlipperUpSoundLevel
	End If
End Sub

Sub SolRFlipper(Enabled) 'Right flipper solenoid callback
	If Enabled Then
		FlipperActivate RightFlipper, RFPress
		RF.Fire 'rightflipper.rotatetoend
		HC_Flip 1, True
		
		If rightflipper.currentangle > rightflipper.endangle - ReflipAngle Then
			RandomSoundReflipUpRight RightFlipper
		Else
			SoundFlipperUpAttackRight RightFlipper
			RandomSoundFlipperUpRight RightFlipper
		End If
	Else
		FlipperDeActivate RightFlipper, RFPress
		RightFlipper.RotateToStart
		HC_Flip 1, False
		If RightFlipper.currentangle > RightFlipper.startAngle + 5 Then
			RandomSoundFlipperDownRight RightFlipper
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

'*******************************************
'	ZBMP: Bumpers
'*******************************************

Sub Bumper1_Hit
	Addscore 250
	HC_Bump 1
	RandomSoundBumperTop Bumper1
	FlBumperFadeTarget(1) = 1   'Flupper bumper demo
	Bumper1.timerenabled = True
End Sub

Sub Bumper1_Timer
	FlBumperFadeTarget(1) = 0
End Sub

Sub Bumper2_Hit
	Addscore 250
	RandomSoundBumperMiddle Bumper2
	FlBumperFadeTarget(2) = 1   'Flupper bumper demo
	Bumper2.timerenabled = True
End Sub

Sub Bumper2_Timer
	FlBumperFadeTarget(2) = 0
End Sub

Sub Bumper3_Hit
	Addscore 250
	RandomSoundBumperBottom Bumper3
	FlBumperFadeTarget(3) = 1   'Flupper bumper demo
	Bumper3.timerenabled = True
End Sub

Sub Bumper3_Timer
	FlBumperFadeTarget(3) = 0
End Sub

Sub Bumper4_Hit
	Addscore 250
	HC_Bump 4
	RandomSoundBumperTop Bumper4
	FlBumperFadeTarget(4) = 1   'Flupper bumper demo
	Bumper4.timerenabled = True
End Sub

Sub Bumper4_Timer
	FlBumperFadeTarget(4) = 0
End Sub

Sub Bumper5_Hit
	Addscore 250
	HC_Bump 5
	RandomSoundBumperMiddle Bumper5
	FlBumperFadeTarget(5) = 1   'Flupper bumper demo
	Bumper5.timerenabled = True
End Sub

Sub Bumper5_Timer
	FlBumperFadeTarget(5) = 0
End Sub

'****************************************************************
'	ZGII: GI
'****************************************************************

Dim gilvl   'General Illumination light state tracked for Ball Shadows
gilvl = 1

Sub ToggleGI(Enabled)
	Dim xx
	If enabled Then
		For Each xx In GI
			xx.state = 1
		Next
		gilvl = 1
	Else
		For Each xx In GI
			xx.state = 0
		Next
		GITimer.enabled = True
		gilvl = 0
	End If
	Sound_GI_Relay enabled, bumper1
End Sub

Sub GITimer_Timer()
	Me.enabled = False
	ToggleGI 1
End Sub

'****************************************************************
'	ZSLG: Slingshots
'****************************************************************

' RStep and LStep are the variables that increment the animation
Dim RStep, LStep

Sub RightSlingShot_Slingshot
	HCD 104, 2
	RS.VelocityCorrect(ActiveBall)
	Addscore 10
	HCF_Sling 1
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
	HCD 103, 2
	LS.VelocityCorrect(ActiveBall)
	Addscore 10
	HCF_Sling 0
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

'*******************************************
'	ZKIC: Kickers, Saucers
'*******************************************

'To include some randomness in the Kicker's kick, use the following parmeters
Const KickerAngleTol = 2	'Number of degrees the kicker angle varies around its intended direction
Const KickerStrengthTol = 1 'Number of strength units the kicker varies around its intended strength
Dim ballInKicker1
ballInKicker1 = False

'*******************************************
'	ZTRI: Triggers
'*******************************************

Sub Trigger1_Hit
	BIPL = True
End Sub

Sub Trigger1_UnHit
	BIPL = False
	HCF_Launch
End Sub

Sub Spinner_Spin
	Addscore 110
	HC_Spin
	SoundSpinner Spinner
End Sub

Sub LeftInlane_Hit: leftInlaneSpeedLimit: HCF_Lane 3: End Sub
Sub RighttInlane_Hit: rightInlaneSpeedLimit: End Sub

' Inlane switch speedlimit code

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

'*******************************************
'  Ramp Triggers
'*******************************************
Sub ramptrigger01_hit()
	WireRampOn True	 'Play Plastic Ramp Sound
End Sub

Sub ramptrigger02_hit()
	WireRampOff	 'Turn off the Plastic Ramp Sound
End Sub

Sub ramptrigger02_unhit()
	Addscore 10000
	WireRampOn False	'On Wire Ramp, Play Wire Ramp Sound
	queue.Add "flexJackpot", "ShowScene flexScenes(4), FlexDMD_RenderMode_DMD_RGB, 5", 5, 0, 0, 3000, 3000, False   'Jackpot animation becomes irrelevant if not played within 3 seconds
End Sub

Sub ramptrigger03_hit()
	WireRampOff	 'Exiting Wire Ramp Stop Playing Sound
End Sub

Sub ramptrigger03_unhit()
	RandomSoundRampStop ramptrigger03
End Sub

'********************************************
'	ZTAR: Targets
'********************************************

Sub sw11_Hit
	STHit 11
End Sub

Sub sw11o_Hit
	TargetBouncer ActiveBall, 1
End Sub

Sub sw12_Hit
	STHit 12
End Sub

Sub sw12o_Hit
	TargetBouncer ActiveBall, 1
End Sub

Sub sw13_Hit
	STHit 13
End Sub

Sub sw13o_Hit
	TargetBouncer ActiveBall, 1
End Sub

'********************************************
'  Drop Target Controls
'********************************************

' Drop targets
Sub sw1_Hit
	DTHit 1
End Sub

Sub sw2_Hit
	DTHit 2
End Sub

Sub sw3_Hit
	DTHit 3
End Sub

' If the drop targets can be reset individually, use specific solenoid subs for each like below
' These subroutines would be called by the solenoid callbacks if using a ROM

Sub SolDT1(enabled) ' Drop Target 1 Solenoid
	If enabled Then
		RandomSoundDropTargetReset sw1p
		DTRaise 1
	End If
End Sub

Sub SolDT2(enabled) ' Drop Target 2 Solenoid
	If enabled Then
		RandomSoundDropTargetReset  sw2p
		DTRaise 2
	End If
End Sub

Sub SolDT3(enabled) ' Drop Target 3 Solenoid
	If enabled Then
		RandomSoundDropTargetReset  sw3p
		DTRaise 3
	End If
End Sub

' If a whole bank of drop targets can be reset at once, use sub like below

Sub SolDTBank123(enabled)
	Dim xx
	If enabled Then
		RandomSoundDropTargetReset sw2p
		DTRaise 1
		DTRaise 2
		DTRaise 3
		For Each xx In ShadowDT
			xx.visible = True
		Next
	End If
End Sub

'*******************************************
'	ZSOL: Other Solenoids
'*******************************************

' Knocker (this sub mimics how you would handle kicker in ROM based tables)
' For this to work, you must create a primitive on the table named KnockerPosition
' SolCallback(XX) = "SolKnocker"  'In ROM based tables, change the solenoid number XX to the correct number for your table.
Sub SolKnocker(Enabled) 'Knocker solenoid
	If enabled Then
		KnockerSolenoid 'Add knocker position object
	End If
End Sub

'********************************************************
'	ZLIS: ROM SoundCommand Listener
'********************************************************
'Originally by ...?
'LotR code by Apophis
'2-in-1 sub by Wylte

'Examples from Robot (simple If-Then use) and LotR (complicated state combinations)

' *** Sound Commands ***

'It's good to note them here for reference

'In Robot
' D4,D4,54,	- Challenge (New Game)
' D2,D2,52,	- Mission Completed (End Game)
' C4,C4,44,	- Whoa Whoa (Tilt)
' C3,C3,43,	- Ow (Tilt)
' E3,E3,63,	- New Ball

'In LotR
' FD1D = start of destroy the ring mode
' FD2C = successfully completed DTR
' FD0B = Ring wraithes mission 1
' FD0C = Ring wraithes mission 2
' FD0D = Ring wraithes mission 3
' FD09 = shelob mission starts
' FD04 = end of ball
' FD03 = main theme 2 (not in a mode)
' FD02 = main theme 1 (not in a mode)

' *** Constants ***

' The commands from the ROM come through in hex
' so add constants for the numbers you're listening for

'Const hexFD = 253
'Const hexE3 = 227
'Const hexD4 = 212
'Const hexD2 = 210
'Const hexC3 = 196
'Const hexC4 = 195
'Const hex7F = 127
'Const hex54 = 84
'Const hex52 = 82
'Const hex2C = 44
'Const hex1D = 29
'Const hex0D = 13
'Const hex0C = 12
'Const hex0B = 11
'Const hex09 = 9
'Const hex08 = 8
'Const hex04 = 4
'Const hex03 = 3
'Const hex02 = 2

Dim SndCmdStr
Dim LastSnd
LastSnd = 0

' *** Listener ***

' WHAT YOU NEED:

' Add the SoundCmdListener call to a fast timer that always runs
' Copy in the 10 "Listener###" textboxes from the backglass view
' Play the game, writing down the values for the event you need
' The event you want may have multiple sounds including sounds played at other times
' If unsure, you can note the values and watch to see if they are used elsewhere
' You may want to record your screen if it's moving fast

Sub SoundCmdListener
	Dim NewSounds,ii,Snd
	NewSounds = Controller.NewSoundCommands	 ' Listening to the ROM
	If Not IsEmpty(NewSounds) Then
		'* Finding the Values *
		' Comment out or delete this part once you know the commands
		' And delete the text boxes
		SndCmdStr = ""	  ' Empty the string
		For ii = 0 To UBound(NewSounds)	 ' Setting the new to a string to display
			Snd = NewSounds(ii,0)
			If Snd <> 0 And Snd <> 255 Then
				SndCmdStr = SndCmdStr & Hex(Snd) & ","
			End If
		Next
		
		Listener010.Text = Listener009.Text				 ' Display sound commands in textboxes
		Listener009.Text = Listener008.Text				 ' ^^^
		Listener008.Text = Listener007.Text				 ' ^^^
		Listener007.Text = Listener006.Text				 ' ^^^
		Listener006.Text = Listener005.Text				 ' ^^^
		Listener005.Text = Listener004.Text				 ' ^^^
		Listener004.Text = Listener003.Text				 ' ^^^
		Listener003.Text = Listener002.Text				 ' ^^^
		Listener002.Text = Listener001.Text				 ' ^^^
		Listener001.Text = SndCmdStr						' Arrange them vertically so the sound commands scroll up the screen
		
		'* Using them to do stuff *
		
		For ii = 0 To UBound(NewSounds) 'Listen for specific commands; if a specified combination occurs, do a thing
			Snd = NewSounds(ii,0)
			'From Robot:
			'			If LastSnd = hexD2 And Snd = hexD2 Then													'End Game, Flippers Off and Dropped
			'				FlippersDisabled = True
			'				LeftFlipper.RotateToStart
			'				RightFlipper.RotateToStart
			'			End If
			'End Robot
			
			'From LotR:
			'			If LastSnd = hexFD Then
			'				Select Case Snd
			'					Case hex1D: ClearSndFlags : Snd_DTRstart = True : TORcnt = 1 : TheOneRingUpdates.Enabled=True ': debug.print "Snd_DTRstart = True"
			'					Case hex2C: ClearSndFlags : Snd_DTRfinal = True ': debug.print "Snd_DTRfinal = True"
			'					Case hex0D: ClearSndFlags : Snd_Wraithes = True ': debug.print "hex0D: Snd_Wraithes = True"
			'					Case hex0C: ClearSndFlags : Snd_Wraithes = True ': debug.print "hex0C: Snd_Wraithes = True"
			'					Case hex0B: ClearSndFlags : Snd_Wraithes = True ': debug.print "hex0B: Snd_Wraithes = True"
			'					Case hex08: ClearSndFlags ': debug.print "hex08: Snd_Wraithes = False"
			'					Case hex09: ClearSndFlags : Snd_Shelob = True : Setlamp 102,1 ': debug.print "Snd_Shelob = True"
			'					Case hex04: ClearSndFlags : Snd_EOB = True ': debug.print "Snd_EOB = True"
			'					Case hex03: ClearSndFlags : Snd_Main = True ': debug.print "Snd_Main = True"
			'					Case hex02: ClearSndFlags : Snd_Main = True ': debug.print "Snd_Main = True"
			'				End Select
			'			End If
			'End LotR
			
			LastSnd = Snd	   ' Remembering the previous bit of hex
			'			debug.print "LastSnd: " & LastSnd
		Next
	End If
End Sub

'LotR Specific code (here for reference)

'Sub ClearSndFlags
'	'debug.print "ClearSndFlags"
'	Snd_DTRstart = False
'	Snd_DTRfinal = False
'	Snd_Shelob = False
'	Snd_Wraithes = False
'	Snd_EOB = False
'	Snd_Main = False
'
'	Setlamp 102,0
'End Sub

'********************************************************
'  END ROM SoundCommand Listener
'********************************************************

'***************************************************************
'	ZSHA: Ambient ball shadows
'***************************************************************

' For dynamic ball shadows, Check the "Raytraced ball shadows" box for the specific light. 
' Also make sure the light's z position is around 25 (mid ball)

'Ambient (Room light source)
Const AmbientBSFactor = 0.9    '0 To 1, higher is darker
Const AmbientMovement = 1	   '1+ higher means more movement as the ball moves left and right
Const offsetX = 0			   'Offset x position under ball (These are if you want to change where the "room" light is for calculating the shadow position,)
Const offsetY = 0			   'Offset y position under ball (^^for example 5,5 if the light is in the back left corner)

' *** Trim or extend these to match the number of balls/primitives/flashers on the table!  (will throw errors if there aren't enough objects)
Dim objBallShadow(7)

'Initialization
BSInit

Sub BSInit()
	Dim iii
	'Prepare the shadow objects before play begins
	For iii = 0 To tnob - 1
		Set objBallShadow(iii) = Eval("BallShadow" & iii)
		objBallShadow(iii).material = "BallShadow" & iii
		UpdateMaterial objBallShadow(iii).material,1,0,0,0,0,0,AmbientBSFactor,RGB(0,0,0),0,0,False,True,0,0,0,0
		objBallShadow(iii).Z = 3 + iii / 1000
		objBallShadow(iii).visible = 0
	Next
End Sub


Sub BSUpdate
	Dim s: For s = lob To UBound(gBOT)
		' *** Normal "ambient light" ball shadow
		
		'Primitive shadow on playfield, flasher shadow in ramps
		'** If on main and upper pf
		If gBOT(s).Z > 20 And gBOT(s).Z < 30 Then
			objBallShadow(s).visible = 1
			objBallShadow(s).X = gBOT(s).X + (gBOT(s).X - (tablewidth / 2)) / (Ballsize / AmbientMovement) + offsetX
			objBallShadow(s).Y = gBOT(s).Y + offsetY
			HCG_Shadow objBallShadow(s), objBallShadow(s).X, objBallShadow(s).Y, gBOT(s).Z
			'objBallShadow(s).Z = gBOT(s).Z + s/1000 + 1.04 - 25	

		ElseIf gBOT(s).Z > -72 And gBOT(s).Z < -50 Then
			objBallShadow(s).visible = 1
			objBallShadow(s).X = gBOT(s).X
			objBallShadow(s).Y = gBOT(s).Y
			HCG_Shadow objBallShadow(s), gBOT(s).X, gBOT(s).Y, gBOT(s).Z
		'** No shadow if ball is off the main playfield (this may need to be adjusted per table)
		Else
			objBallShadow(s).visible = 0
		End If
	Next
End Sub


'******************************************************
'	ZPHY:  GNEREAL ADVICE ON PHYSICS
'******************************************************
'
' It's advised that flipper corrections, dampeners, and general physics settings should all be updated per these
' examples as all of these improvements work together to provide a realistic physics simulation.
'
' Tutorial videos provided by Bord
' Adding nFozzy roth physics : pt1 rubber dampeners 				https://youtu.be/AXX3aen06FM
' Adding nFozzy roth physics : pt2 flipper physics 					https://youtu.be/VSBFuK2RCPE
' Adding nFozzy roth physics : pt3 other elements 					https://youtu.be/JN8HEJapCvs
'
' Note: BallMass must be set to 1. BallSize should be set to 50 (in other words the ball radius is 25)
'
' Recommended Table Physics Settings
' | Gravity Constant             | 0.97      |
' | Playfield Friction           | 0.15-0.25 |
' | Playfield Elasticity         | 0.25      |
' | Playfield Elasticity Falloff | 0         |
' | Playfield Scatter            | 0         |
' | Default Element Scatter      | 2         |
'
' Bumpers
' | Force         | 12-15    |
' | Hit Threshold | 1.6-2    |
' | Scatter Angle | 2        |
'
' Slingshots
' | Hit Threshold      | 2    |
' | Slingshot Force    | 3-5  |
' | Slingshot Theshold | 2-3  |
' | Elasticity         | 0.85 |
' | Friction           | 0.8  |
' | Scatter Angle      | 1    |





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

'
''*******************************************
'' Late 70's to early 80's
'
'Sub InitPolarity()
'   dim x, a : a = Array(LF, RF)
'	for each x in a
'		x.AddPt "Ycoef", 0, RightFlipper.Y-65, 1 'disabled
'		x.AddPt "Ycoef", 1, RightFlipper.Y-11, 1
'		x.enabled = True
'		x.TimeDelay = 80
'		x.DebugOn=False ' prints some info in debugger
'
'
'        x.AddPt "Polarity", 0, 0, 0
'        x.AddPt "Polarity", 1, 0.05, - 2.7
'        x.AddPt "Polarity", 2, 0.16, - 2.7
'        x.AddPt "Polarity", 3, 0.22, - 0
'        x.AddPt "Polarity", 4, 0.25, - 0
'        x.AddPt "Polarity", 5, 0.3, - 1
'        x.AddPt "Polarity", 6, 0.4, - 2
'        x.AddPt "Polarity", 7, 0.5, - 2.7
'        x.AddPt "Polarity", 8, 0.65, - 1.8
'        x.AddPt "Polarity", 9, 0.75, - 0.5
'        x.AddPt "Polarity", 10, 0.81, - 0.5
'        x.AddPt "Polarity", 11, 0.88, 0
'        x.AddPt "Polarity", 12, 1.3, 0
'
'		x.AddPt "Velocity", 0, 0, 0.85
'		x.AddPt "Velocity", 1, 0.15, 0.85
'		x.AddPt "Velocity", 2, 0.2, 0.9
'		x.AddPt "Velocity", 3, 0.23, 0.95
'		x.AddPt "Velocity", 4, 0.41, 0.95
'		x.AddPt "Velocity", 5, 0.53, 0.95 '0.982
'		x.AddPt "Velocity", 6, 0.62, 1.0
'		x.AddPt "Velocity", 7, 0.702, 0.968
'		x.AddPt "Velocity", 8, 0.95,  0.968
'		x.AddPt "Velocity", 9, 1.03,  0.945
'		x.AddPt "Velocity", 10, 1.5,  0.945
'
'	Next
'
'	' SetObjects arguments: 1: name of object 2: flipper object: 3: Trigger object around flipper
'    LF.SetObjects "LF", LeftFlipper, TriggerLF
'    RF.SetObjects "RF", RightFlipper, TriggerRF
'End Sub
'
'
'
''*******************************************
'' Mid 80's
'
'Sub InitPolarity()
'   dim x, a : a = Array(LF, RF)
'	for each x in a
'		x.AddPt "Ycoef", 0, RightFlipper.Y-65, 1 'disabled
'		x.AddPt "Ycoef", 1, RightFlipper.Y-11, 1
'		x.enabled = True
'		x.TimeDelay = 80
'		x.DebugOn=False ' prints some info in debugger
'
'		x.AddPt "Polarity", 0, 0, 0
'		x.AddPt "Polarity", 1, 0.05, - 3.7
'		x.AddPt "Polarity", 2, 0.16, - 3.7
'		x.AddPt "Polarity", 3, 0.22, - 0
'		x.AddPt "Polarity", 4, 0.25, - 0
'		x.AddPt "Polarity", 5, 0.3, - 2
'		x.AddPt "Polarity", 6, 0.4, - 3
'		x.AddPt "Polarity", 7, 0.5, - 3.7
'		x.AddPt "Polarity", 8, 0.65, - 2.3
'		x.AddPt "Polarity", 9, 0.75, - 1.5
'		x.AddPt "Polarity", 10, 0.81, - 1
'		x.AddPt "Polarity", 11, 0.88, 0
'		x.AddPt "Polarity", 12, 1.3, 0
'
'		x.AddPt "Velocity", 0, 0, 0.85
'		x.AddPt "Velocity", 1, 0.15, 0.85
'		x.AddPt "Velocity", 2, 0.2, 0.9
'		x.AddPt "Velocity", 3, 0.23, 0.95
'		x.AddPt "Velocity", 4, 0.41, 0.95
'		x.AddPt "Velocity", 5, 0.53, 0.95 '0.982
'		x.AddPt "Velocity", 6, 0.62, 1.0
'		x.AddPt "Velocity", 7, 0.702, 0.968
'		x.AddPt "Velocity", 8, 0.95,  0.968
'		x.AddPt "Velocity", 9, 1.03,  0.945
'		x.AddPt "Velocity", 10, 1.5,  0.945
'
'	Next
'
'	' SetObjects arguments: 1: name of object 2: flipper object: 3: Trigger object around flipper
'    LF.SetObjects "LF", LeftFlipper, TriggerLF
'    RF.SetObjects "RF", RightFlipper, TriggerRF
'End Sub
'
''*******************************************
''  Late 80's early 90's
'
'Sub InitPolarity()
'	dim x, a : a = Array(LF, RF)
'	for each x in a
'		x.AddPt "Ycoef", 0, RightFlipper.Y-65, 1 'disabled
'		x.AddPt "Ycoef", 1, RightFlipper.Y-11, 1
'		x.enabled = True
'		x.TimeDelay = 60
'		x.DebugOn=False ' prints some info in debugger
'
'		x.AddPt "Polarity", 0, 0, 0
'		x.AddPt "Polarity", 1, 0.05, - 5
'		x.AddPt "Polarity", 2, 0.16, - 5
'		x.AddPt "Polarity", 3, 0.22, - 0
'		x.AddPt "Polarity", 4, 0.25, - 0
'		x.AddPt "Polarity", 5, 0.3, - 2
'		x.AddPt "Polarity", 6, 0.4, - 3
'		x.AddPt "Polarity", 7, 0.5, - 4.0
'		x.AddPt "Polarity", 8, 0.7, - 3.5
'		x.AddPt "Polarity", 9, 0.75, - 3.0
'		x.AddPt "Polarity", 10, 0.8, - 2.5
'		x.AddPt "Polarity", 11, 0.85, - 2.0
'		x.AddPt "Polarity", 12, 0.9, - 1.5
'		x.AddPt "Polarity", 13, 0.95, - 1.0
'		x.AddPt "Polarity", 14, 1, - 0.5
'		x.AddPt "Polarity", 15, 1.1, 0
'		x.AddPt "Polarity", 16, 1.3, 0
'
'		x.AddPt "Velocity", 0, 0, 0.85
'		x.AddPt "Velocity", 1, 0.15, 0.85
'		x.AddPt "Velocity", 2, 0.2, 0.9
'		x.AddPt "Velocity", 3, 0.23, 0.95
'		x.AddPt "Velocity", 4, 0.41, 0.95
'		x.AddPt "Velocity", 5, 0.53, 0.95 '0.982
'		x.AddPt "Velocity", 6, 0.62, 1.0
'		x.AddPt "Velocity", 7, 0.702, 0.968
'		x.AddPt "Velocity", 8, 0.95,  0.968
'		x.AddPt "Velocity", 9, 1.03,  0.945
'		x.AddPt "Velocity", 10, 1.5,  0.945

'	Next
'
'	' SetObjects arguments: 1: name of object 2: flipper object: 3: Trigger object around flipper
'	LF.SetObjects "LF", LeftFlipper, TriggerLF
'	RF.SetObjects "RF", RightFlipper, TriggerRF
'End Sub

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
	'   Dim BOT
	'   BOT = GetBalls
	
	If Flipper1.currentangle = Endangle1 And EOSNudge1 <> 1 Then
		EOSNudge1 = 1
		'   debug.print Flipper1.currentangle &" = "& Endangle1 &"--"& Flipper2.currentangle &" = "& EndAngle2
		If Flipper2.currentangle = EndAngle2 Then
			For b = 0 To UBound(gBOT)
				If FlipperTrigger(gBOT(b).x, gBOT(b).y, Flipper1) Then
					'Debug.Print "ball in flip1. exit"
					Exit Sub
				End If
			Next
			For b = 0 To UBound(gBOT)
				If FlipperTrigger(gBOT(b).x, gBOT(b).y, Flipper2) Then
					gBOT(b).velx = gBOT(b).velx / 1.3
					gBOT(b).vely = gBOT(b).vely - 0.5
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
'Const EOSReturn = 0.055  'EM's
'Const EOSReturn = 0.045  'late 70's to mid 80's
'Const EOSReturn = 0.035  'mid 80's to early 90's
Const EOSReturn = 0.025  'mid 90's and later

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
		Dim b', BOT
		'		BOT = GetBalls
		
		For b = 0 To UBound(gBOT)
			If Distance(gBOT(b).x, gBOT(b).y, Flipper.x, Flipper.y) < 55 Then 'check for cradle
				If gBOT(b).vely >= - 0.4 Then gBOT(b).vely =  - 0.4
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

Dim cor
Set cor = New CoRTracker

Class CoRTracker
	Public ballvel, ballvelx, ballvely
	
	Private Sub Class_Initialize
		ReDim ballvel(0)
		ReDim ballvelx(0)
		ReDim ballvely(0)
	End Sub
	
	Public Sub Update()	'tracks in-ball-velocity
		Dim str, b, AllBalls, highestID
		allBalls = GetBalls
		
		For Each b In allballs
			If b.id >= HighestID Then highestID = b.id
		Next
		
		If UBound(ballvel) < highestID Then ReDim ballvel(highestID)	'set bounds
		If UBound(ballvelx) < highestID Then ReDim ballvelx(highestID)	'set bounds
		If UBound(ballvely) < highestID Then ReDim ballvely(highestID)	'set bounds
		
		For Each b In allballs
			ballvel(b.id) = BallSpeed(b)
			ballvelx(b.id) = b.velx
			ballvely(b.id) = b.vely
		Next
	End Sub
End Class

' Note, cor.update must be called in a 10 ms timer. The example table uses the GameTimer for this purpose, but sometimes a dedicated timer call RDampen is used.
'
'Sub RDampen_Timer
'	Cor.Update
'End Sub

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
	AddSlingsPt 0, 0.00, - 3
	AddSlingsPt 1, 0.30, - 5
	AddSlingsPt 2, 0.40,	-30
	AddSlingsPt 3, 0.60,	30
	AddSlingsPt 4, 0.70,	5
	AddSlingsPt 5, 1.00,	3
End Sub

Sub AddSlingsPt(idx, aX, aY)		'debugger wrapper for adjusting flipper script In-game
	Dim a
	a = Array(LS, RS)
	Dim x
	For Each x In a
		x.addpoint idx, aX, aY
	Next
End Sub

'' The following sub are needed, however they may exist somewhere else in the script. Uncomment below if needed
'Dim PI: PI = 4*Atn(1)
'Function dSin(degrees)
'	dsin = sin(degrees * Pi/180)
'End Function
'Function dCos(degrees)
'	dcos = cos(degrees * Pi/180)
'End Function
'
'Function RotPoint(x,y,angle)
'	dim rx, ry
'	rx = x*dCos(angle) - y*dSin(angle)
'	ry = x*dSin(angle) + y*dCos(angle)
'	RotPoint = Array(rx,ry)
'End Function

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
' 	ZRDT:  DROP TARGETS by Rothbauerw
'******************************************************
' The Stand Up and Drop Target solutions improve the physics for targets to create more realistic behavior. It allows the ball
' to move through the target enabling the ability to score more than one target with a well placed shot.
' It also handles full target animation, switch handling and deflection on hit. For drop targets there is also a slight lift when
' the drop targets raise, bricking, and popping the ball up if it's over the drop target when it raises.
'
' Add a Timers named DTAnim and STAnim to editor to handle drop & standup target animations, or run them off an always-on 10ms timer (GameTimer)
' DTAnim.interval = 10
' DTAnim.enabled = True

' Sub DTAnim_Timer
' 	DoDTAnim
'	DoSTAnim
' End Sub

' For each drop target, we'll use two wall objects for physics calculations and one primitive for visuals and
' animation. We will not use target objects.  Place your drop target primitive the same as you would a VP drop target.
' The primitive should have it's pivot point centered on the x and y axis and at or just below the playfield
' level on the z axis. Orientation needs to be set using Rotz and bending deflection using Rotx. You'll find a hooded
' target mesh in this table's example. It uses the same texture map as the VP drop targets.
'
' For each stand up target we'll use a vp target, a laid back collidable primitive, and one primitive for visuals and animation.
' The visual primitive should should have it's pivot point centered on the x and y axis and the z should be at or just below the playfield.
' The target should animate backwards using transy.
'
' To create visual target primitives that work with the stand up and drop target code, follow the below instructions:
' (Other methods will work as well, but this is easy for even non-blender users to do)
' 1) Open a new blank table. Delete everything off the table in editor.
' 2) Copy and paste the VP target from your table into this blank table.
' 3) Place the target at x = 0, y = 0  (upper left hand corner) with an orientation of 0 (target facing the front of the table)
' 4) Under the file menu, select Export "OBJ Mesh"
' 5) Go to "https://threejs.org/editor/". Here you can modify the exported obj file. When you export, it exports your target and also 
'    the playfield mesh. You need to delete the playfield mesh here. Under the file menu, chose import, and select the obj you exported
'    from VPX. In the right hand panel, find the Playfield object and click on it and delete. Then use the file menu to Export OBJ.
' 6) In VPX, you can add a primitive and use "Import Mesh" to import the exported obj from the previous step. X,Y,Z scale should be 1.
'    The primitive will use the same target texture as the VP target object. 
'
' * Note, each target must have a unique switch number. If they share a same number, add 100 to additional target with that number.
' For example, three targets with switch 32 would use 32, 132, 232 for their switch numbers.
' The 100 and 200 will be removed when setting the switch value for the target.

'******************************************************
'  DROP TARGETS INITIALIZATION
'******************************************************

Class DropTarget
  Private m_primary, m_secondary, m_prim, m_sw, m_animate, m_isDropped

  Public Property Get Primary(): Set Primary = m_primary: End Property
  Public Property Let Primary(input): Set m_primary = input: End Property

  Public Property Get Secondary(): Set Secondary = m_secondary: End Property
  Public Property Let Secondary(input): Set m_secondary = input: End Property

  Public Property Get Prim(): Set Prim = m_prim: End Property
  Public Property Let Prim(input): Set m_prim = input: End Property

  Public Property Get Sw(): Sw = m_sw: End Property
  Public Property Let Sw(input): m_sw = input: End Property

  Public Property Get Animate(): Animate = m_animate: End Property
  Public Property Let Animate(input): m_animate = input: End Property

  Public Property Get IsDropped(): IsDropped = m_isDropped: End Property
  Public Property Let IsDropped(input): m_isDropped = input: End Property

  Public default Function init(primary, secondary, prim, sw, animate, isDropped)
    Set m_primary = primary
    Set m_secondary = secondary
    Set m_prim = prim
    m_sw = sw
    m_animate = animate
    m_isDropped = isDropped

    Set Init = Me
  End Function
End Class

'Define a variable for each drop target
Dim DT1, DT2, DT3

'Set array with drop target objects
'
'DropTargetvar = Array(primary, secondary, prim, swtich, animate)
'   primary:	primary target wall to determine drop
'   secondary:  wall used to simulate the ball striking a bent or offset target after the initial Hit
'   prim:	   primitive target used for visuals and animation
'				   IMPORTANT!!!
'				   rotz must be used for orientation
'				   rotx to bend the target back
'				   transz to move it up and down
'				   the pivot point should be in the center of the target on the x, y and at or below the playfield (0) on z
'   switch:	 ROM switch number
'   animate:	Array slot for handling the animation instrucitons, set to 0
'				   Values for animate: 1 - bend target (hit to primary), 2 - drop target (hit to secondary), 3 - brick target (high velocity hit to secondary), -1 - raise target
'   isDropped:  Boolean which determines whether a drop target is dropped. Set to false if they are initially raised, true if initially dropped.
'					Use the function DTDropped(switchid) to check a target's drop status.

Set DT1 = (new DropTarget)(sw1, sw1a, sw1p, 1, 0, False)
Set DT2 = (new DropTarget)(sw2, sw2a, sw2p, 2, 0, False)
Set DT3 = (new DropTarget)(sw3, sw3a, sw3p, 3, 0, False)

Dim DTArray
DTArray = Array(DT1, DT2, DT3)

'Configure the behavior of Drop Targets.
Const DTDropSpeed = 90 'in milliseconds
Const DTDropUpSpeed = 40 'in milliseconds
Const DTDropUnits = 44 'VP units primitive drops so top of at or below the playfield
Const DTDropUpUnits = 10 'VP units primitive raises above the up position on drops up
Const DTMaxBend = 8 'max degrees primitive rotates when hit
Const DTDropDelay = 20 'time in milliseconds before target drops (due to friction/impact of the ball)
Const DTRaiseDelay = 40 'time in milliseconds before target drops back to normal up position after the solenoid fires to raise the target
Const DTBrickVel = 30 'velocity at which the target will brick, set to '0' to disable brick
Const DTEnableBrick = 0 'Set to 0 to disable bricking, 1 to enable bricking
Const DTMass = 0.1 'Mass of the Drop Target (between 0 and 1), higher values provide more resistance

'******************************************************
'  DROP TARGETS FUNCTIONS
'******************************************************

Sub DTHit(switch)
	Dim i
	i = DTArrayID(switch)
	
	PlayTargetSound
	DTArray(i).animate = DTCheckBrick(ActiveBall,DTArray(i).prim)
	If DTArray(i).animate = 1 Or DTArray(i).animate = 3 Or DTArray(i).animate = 4 Then
		DTBallPhysics ActiveBall, DTArray(i).prim.rotz, DTMass
	End If
	DoDTAnim
End Sub

Sub DTRaise(switch)
	Dim i
	i = DTArrayID(switch)
	
	DTArray(i).animate =  - 1
	DoDTAnim
End Sub

Sub DTDrop(switch)
	Dim i
	i = DTArrayID(switch)
	
	DTArray(i).animate = 1
	DoDTAnim
End Sub

Function DTArrayID(switch)
	Dim i
	For i = 0 To UBound(DTArray)
		If DTArray(i).sw = switch Then
			DTArrayID = i
			Exit Function
		End If
	Next
End Function

Sub DTBallPhysics(aBall, angle, mass)
	Dim rangle,bangle,calc1, calc2, calc3
	rangle = (angle - 90) * 3.1416 / 180
	bangle = atn2(cor.ballvely(aball.id),cor.ballvelx(aball.id))
	
	calc1 = cor.BallVel(aball.id) * Cos(bangle - rangle) * (aball.mass - mass) / (aball.mass + mass)
	calc2 = cor.BallVel(aball.id) * Sin(bangle - rangle) * Cos(rangle + 4 * Atn(1) / 2)
	calc3 = cor.BallVel(aball.id) * Sin(bangle - rangle) * Sin(rangle + 4 * Atn(1) / 2)
	
	aBall.velx = calc1 * Cos(rangle) + calc2
	aBall.vely = calc1 * Sin(rangle) + calc3
End Sub

'Check if target is hit on it's face or sides and whether a 'brick' occurred
Function DTCheckBrick(aBall, dtprim)
	Dim bangle, bangleafter, rangle, rangle2, Xintersect, Yintersect, cdist, perpvel, perpvelafter, paravel, paravelafter
	rangle = (dtprim.rotz - 90) * 3.1416 / 180
	rangle2 = dtprim.rotz * 3.1416 / 180
	bangle = atn2(cor.ballvely(aball.id),cor.ballvelx(aball.id))
	bangleafter = Atn2(aBall.vely,aball.velx)
	
	Xintersect = (aBall.y - dtprim.y - Tan(bangle) * aball.x + Tan(rangle2) * dtprim.x) / (Tan(rangle2) - Tan(bangle))
	Yintersect = Tan(rangle2) * Xintersect + (dtprim.y - Tan(rangle2) * dtprim.x)
	
	cdist = Distance(dtprim.x, dtprim.y, Xintersect, Yintersect)
	
	perpvel = cor.BallVel(aball.id) * Cos(bangle - rangle)
	paravel = cor.BallVel(aball.id) * Sin(bangle - rangle)
	
	perpvelafter = BallSpeed(aBall) * Cos(bangleafter - rangle)
	paravelafter = BallSpeed(aBall) * Sin(bangleafter - rangle)
	
	If perpvel > 0 And  perpvelafter <= 0 Then
		If DTEnableBrick = 1 And  perpvel > DTBrickVel And DTBrickVel <> 0 And cdist < 8 Then
			DTCheckBrick = 3
		Else
			DTCheckBrick = 1
		End If
	ElseIf perpvel > 0 And ((paravel > 0 And paravelafter > 0) Or (paravel < 0 And paravelafter < 0)) Then
		DTCheckBrick = 4
	Else
		DTCheckBrick = 0
	End If
End Function

Sub DoDTAnim()
	Dim i
	For i = 0 To UBound(DTArray)
		DTArray(i).animate = DTAnimate(DTArray(i).primary,DTArray(i).secondary,DTArray(i).prim,DTArray(i).sw,DTArray(i).animate)
	Next
End Sub

Function DTAnimate(primary, secondary, prim, switch, animate)
	Dim transz, switchid
	Dim animtime, rangle
	
	switchid = switch
	
	Dim ind
	ind = DTArrayID(switchid)
	
	rangle = prim.rotz * PI / 180
	
	DTAnimate = animate
	
	If animate = 0 Then
		primary.uservalue = 0
		DTAnimate = 0
		Exit Function
	ElseIf primary.uservalue = 0 Then
		primary.uservalue = GameTime
	End If
	
	animtime = GameTime - primary.uservalue
	
	If (animate = 1 Or animate = 4) And animtime < DTDropDelay Then
		primary.collidable = 0
		If animate = 1 Then secondary.collidable = 1 Else secondary.collidable = 0
		prim.rotx = DTMaxBend * Cos(rangle)
		prim.roty = DTMaxBend * Sin(rangle)
		DTAnimate = animate
		Exit Function
	ElseIf (animate = 1 Or animate = 4) And animtime > DTDropDelay Then
		primary.collidable = 0
		If animate = 1 Then secondary.collidable = 1 Else secondary.collidable = 1 'If animate = 1 Then secondary.collidable = 1 Else secondary.collidable = 0 'updated by rothbauerw to account for edge case
		prim.rotx = DTMaxBend * Cos(rangle)
		prim.roty = DTMaxBend * Sin(rangle)
		animate = 2
		SoundDropTargetDrop prim
	End If
	
	If animate = 2 Then
		transz = (animtime - DTDropDelay) / DTDropSpeed * DTDropUnits *  - 1
		If prim.transz >  - DTDropUnits  Then
			prim.transz = transz
		End If
		
		prim.rotx = DTMaxBend * Cos(rangle) / 2
		prim.roty = DTMaxBend * Sin(rangle) / 2
		
		If prim.transz <= - DTDropUnits Then
			prim.transz =  - DTDropUnits
			secondary.collidable = 0
			DTArray(ind).isDropped = True 'Mark target as dropped
			If UsingROM Then
				controller.Switch(Switchid mod 100) = 1
			Else
				DTAction switchid
			End If
			primary.uservalue = 0
			DTAnimate = 0
			Exit Function
		Else
			DTAnimate = 2
			Exit Function
		End If
	End If
	
	If animate = 3 And animtime < DTDropDelay Then
		primary.collidable = 0
		secondary.collidable = 1
		prim.rotx = DTMaxBend * Cos(rangle)
		prim.roty = DTMaxBend * Sin(rangle)
	ElseIf animate = 3 And animtime > DTDropDelay Then
		primary.collidable = 1
		secondary.collidable = 0
		prim.rotx = 0
		prim.roty = 0
		primary.uservalue = 0
		DTAnimate = 0
		Exit Function
	End If
	
	If animate =  - 1 Then
		transz = (1 - (animtime) / DTDropUpSpeed) * DTDropUnits *  - 1
		
		If prim.transz =  - DTDropUnits Then
			Dim b
			'Dim gBOT
			'gBOT = GetBalls
			
			For b = 0 To UBound(gBOT)
				If InRotRect(gBOT(b).x,gBOT(b).y,prim.x, prim.y, prim.rotz, - 25, - 10,25, - 10,25,25, - 25,25) And gBOT(b).z < prim.z + DTDropUnits + 25 Then
					gBOT(b).velz = 20
				End If
			Next
		End If
		
		If prim.transz < 0 Then
			prim.transz = transz
		ElseIf transz > 0 Then
			prim.transz = transz
		End If
		
		If prim.transz > DTDropUpUnits Then
			DTAnimate =  - 2
			prim.transz = DTDropUpUnits
			prim.rotx = 0
			prim.roty = 0
			primary.uservalue = GameTime
		End If
		primary.collidable = 0
		secondary.collidable = 1
		DTArray(ind).isDropped = False 'Mark target as not dropped
		If UsingROM Then controller.Switch(Switchid mod 100) = 0
	End If
	
	If animate =  - 2 And animtime > DTRaiseDelay Then
		prim.transz = (animtime - DTRaiseDelay) / DTDropSpeed * DTDropUnits *  - 1 + DTDropUpUnits
		If prim.transz < 0 Then
			prim.transz = 0
			primary.uservalue = 0
			DTAnimate = 0
			
			primary.collidable = 1
			secondary.collidable = 0
		End If
	End If
End Function

Function DTDropped(switchid)
	Dim ind
	ind = DTArrayID(switchid)
	
	DTDropped = DTArray(ind).isDropped
End Function

Sub DTAction(switchid)
	Select Case switchid
		Case 1
			Addscore 1000
			ShadowDT(0).visible = False
			
		Case 2
			Addscore 1000
			ShadowDT(1).visible = False
			
		Case 3
			Addscore 1000
			ShadowDT(2).visible = False
	End Select
End Sub


'******************************************************
'****  END DROP TARGETS
'******************************************************




'******************************************************
'	ZRST: STAND-UP TARGETS by Rothbauerw
'******************************************************

Class StandupTarget
  Private m_primary, m_prim, m_sw, m_animate

  Public Property Get Primary(): Set Primary = m_primary: End Property
  Public Property Let Primary(input): Set m_primary = input: End Property

  Public Property Get Prim(): Set Prim = m_prim: End Property
  Public Property Let Prim(input): Set m_prim = input: End Property

  Public Property Get Sw(): Sw = m_sw: End Property
  Public Property Let Sw(input): m_sw = input: End Property

  Public Property Get Animate(): Animate = m_animate: End Property
  Public Property Let Animate(input): m_animate = input: End Property

  Public default Function init(primary, prim, sw, animate)
    Set m_primary = primary
    Set m_prim = prim
    m_sw = sw
    m_animate = animate

    Set Init = Me
  End Function
End Class

'Define a variable for each stand-up target
Dim ST11, ST12, ST13

'Set array with stand-up target objects
'
'StandupTargetvar = Array(primary, prim, swtich)
'   primary:	vp target to determine target hit
'   prim:	   primitive target used for visuals and animation
'				   IMPORTANT!!!
'				   transy must be used to offset the target animation
'   switch:	 ROM switch number
'   animate:	Arrary slot for handling the animation instrucitons, set to 0
'
'You will also need to add a secondary hit object for each stand up (name sw11o, sw12o, and sw13o on the example Table1)
'these are inclined primitives to simulate hitting a bent target and should provide so z velocity on high speed impacts


Set ST11 = (new StandupTarget)(sw11, psw11,11, 0)
Set ST12 = (new StandupTarget)(sw12, psw12,12, 0)
Set ST13 = (new StandupTarget)(sw13, psw13,13, 0)

'Add all the Stand-up Target Arrays to Stand-up Target Animation Array
'   STAnimationArray = Array(ST1, ST2, ....)
Dim STArray
STArray = Array(ST11, ST12, ST13)

'Configure the behavior of Stand-up Targets
Const STAnimStep = 1.5  'vpunits per animation step (control return to Start)
Const STMaxOffset = 9   'max vp units target moves when hit

Const STMass = 0.1	  'Mass of the Stand-up Target (between 0 and 1), higher values provide more resistance

'******************************************************
'				STAND-UP TARGETS FUNCTIONS
'******************************************************

Sub STHit(switch)
	Dim i
	i = STArrayID(switch)
	
	PlayTargetSound
	STArray(i).animate = STCheckHit(ActiveBall,STArray(i).primary)
	
	If STArray(i).animate <> 0 Then
		DTBallPhysics ActiveBall, STArray(i).primary.orientation, STMass
	End If
	DoSTAnim
End Sub

Function STArrayID(switch)
	Dim i
	For i = 0 To UBound(STArray)
		If STArray(i).sw = switch Then
			STArrayID = i
			Exit Function
		End If
	Next
End Function

Function STCheckHit(aBall, target) 'Check if target is hit on it's face
	Dim bangle, bangleafter, rangle, rangle2, perpvel, perpvelafter, paravel, paravelafter
	rangle = (target.orientation - 90) * 3.1416 / 180
	bangle = atn2(cor.ballvely(aball.id),cor.ballvelx(aball.id))
	bangleafter = Atn2(aBall.vely,aball.velx)
	
	perpvel = cor.BallVel(aball.id) * Cos(bangle - rangle)
	paravel = cor.BallVel(aball.id) * Sin(bangle - rangle)
	
	perpvelafter = BallSpeed(aBall) * Cos(bangleafter - rangle)
	paravelafter = BallSpeed(aBall) * Sin(bangleafter - rangle)
	
	If perpvel > 0 And  perpvelafter <= 0 Then
		STCheckHit = 1
	ElseIf perpvel > 0 And ((paravel > 0 And paravelafter > 0) Or (paravel < 0 And paravelafter < 0)) Then
		STCheckHit = 1
	Else
		STCheckHit = 0
	End If
End Function

Sub DoSTAnim()
	Dim i
	For i = 0 To UBound(STArray)
		STArray(i).animate = STAnimate(STArray(i).primary,STArray(i).prim,STArray(i).sw,STArray(i).animate)
	Next
End Sub

Function STAnimate(primary, prim, switch,  animate)
	Dim animtime
	
	STAnimate = animate
	
	If animate = 0  Then
		primary.uservalue = 0
		STAnimate = 0
		Exit Function
	ElseIf primary.uservalue = 0 Then
		primary.uservalue = GameTime
	End If
	
	animtime = GameTime - primary.uservalue
	
	If animate = 1 Then
		primary.collidable = 0
		prim.transy =  - STMaxOffset
		If UsingROM Then
			vpmTimer.PulseSw switch mod 100
		Else
			STAction switch
		End If
		STAnimate = 2
		Exit Function
	ElseIf animate = 2 Then
		prim.transy = prim.transy + STAnimStep
		If prim.transy >= 0 Then
			prim.transy = 0
			primary.collidable = 1
			STAnimate = 0
			Exit Function
		Else
			STAnimate = 2
		End If
	End If
End Function


Sub STAction(Switch)
	Select Case Switch
		Case 11
			Addscore 1000
			Flash1 True 'Demo of the flasher
			vpmTimer.AddTimer 150,"Flash1 False'"   'Disable the flash after short time, just like a ROM would do
			
		Case 12
			Addscore 1000
			Flash2 True 'Demo of the flasher
			vpmTimer.AddTimer 150,"Flash2 False'"   'Disable the flash after short time, just like a ROM would do
			
		Case 13
			Addscore 1000
			Flash3 True 'Demo of the flasher
			vpmTimer.AddTimer 150,"Flash3 False'"   'Disable the flash after short time, just like a ROM would do
	End Select
End Sub

'******************************************************
'****   END STAND-UP TARGETS
'******************************************************




'******************************************************
'	ZBRL:  BALL ROLLING AND DROP SOUNDS
'******************************************************

' Be sure to call RollingUpdate in a timer with a 10ms interval see the GameTimer_Timer() sub

ReDim rolling(tnob)
InitRolling

Dim DropCount
ReDim DropCount(tnob)

Sub InitRolling
	Dim i
	For i = 0 To tnob
		rolling(i) = False
	Next
End Sub

Sub RollingUpdate()
	Dim b
	'   Dim BOT
	'   BOT = GetBalls
	
	' stop the sound of deleted balls
	For b = UBound(gBOT) + 1 To tnob - 1
		rolling(b) = False
		StopSound("BallRoll_" & b)
	Next
	
	' exit the sub if no balls on the table
	If UBound(gBOT) =  - 1 Then Exit Sub
	
	' play the rolling sound for each ball
	For b = 0 To UBound(gBOT)
		If BallVel(gBOT(b)) > 1 And gBOT(b).z < 30 Then
			rolling(b) = True
			PlaySound ("BallRoll_" & b), - 1, VolPlayfieldRoll(gBOT(b)) * BallRollVolume * VolumeDial, AudioPan(gBOT(b)), 0, PitchPlayfieldRoll(gBOT(b)), 1, 0, AudioFade(gBOT(b))
		Else
			If rolling(b) = True Then
				StopSound("BallRoll_" & b)
				rolling(b) = False
			End If
		End If
		
		' Ball Drop Sounds
		If gBOT(b).VelZ <  - 1 And gBOT(b).z < 55 And gBOT(b).z > 27 Then 'height adjust for ball drop sounds
			If DropCount(b) >= 5 Then
				DropCount(b) = 0
				If gBOT(b).velz >  - 7 Then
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

'******************************************************
'****  END BALL ROLLING AND DROP SOUNDS
'******************************************************




'******************************************************
' 	ZRRL: RAMP ROLLING SFX
'******************************************************

'Ball tracking ramp SFX 1.0
'   Reqirements:
'		  * Import A Sound File for each ball on the table for plastic ramps.  Call It RampLoop<Ball_Number> ex: RampLoop1, RampLoop2, ...
'		  * Import a Sound File for each ball on the table for wire ramps. Call it WireLoop<Ball_Number> ex: WireLoop1, WireLoop2, ...
'		  * Create a Timer called RampRoll, that is enabled, with a interval of 100
'		  * Set RampBAlls and RampType variable to Total Number of Balls
'	Usage:
'		  * Setup hit events and call WireRampOn True or WireRampOn False (True = Plastic ramp, False = Wire Ramp)
'		  * To stop tracking ball
'				 * call WireRampOff
'				 * Otherwise, the ball will auto remove if it's below 30 vp units
'

Dim RampMinLoops
RampMinLoops = 4

' RampBalls
' Setup:  Set the array length of x in RampBalls(x,2) Total Number of Balls on table + 1:  if tnob = 5, then RampBalls(6,2)
Dim RampBalls(6,2)
'x,0 = ball x,1 = ID, 2 = Protection against ending early (minimum amount of updates)

'0,0 is boolean on/off, 0,1 unused for now
RampBalls(0,0) = False

' RampType
' Setup: Set this array to the number Total number of balls that can be tracked at one time + 1.  5 ball multiball then set value to 6
' Description: Array type indexed on BallId and a values used to deterimine what type of ramp the ball is on: False = Wire Ramp, True = Plastic Ramp
Dim RampType(6)

Sub WireRampOn(input)
	Waddball ActiveBall, input
	RampRollUpdate
End Sub

Sub WireRampOff()
	WRemoveBall ActiveBall.ID
End Sub

' WaddBall (Active Ball, Boolean)
Sub Waddball(input, RampInput) 'This subroutine is called from WireRampOn to Add Balls to the RampBalls Array
	' This will loop through the RampBalls array checking each element of the array x, position 1
	' To see if the the ball was already added to the array.
	' If the ball is found then exit the subroutine
	Dim x
	For x = 1 To UBound(RampBalls)	'Check, don't add balls twice
		If RampBalls(x, 1) = input.id Then
			If Not IsEmpty(RampBalls(x,1) ) Then Exit Sub	'Frustating issue with BallId 0. Empty variable = 0
		End If
	Next
	
	' This will itterate through the RampBalls Array.
	' The first time it comes to a element in the array where the Ball Id (Slot 1) is empty.  It will add the current ball to the array
	' The RampBalls assigns the ActiveBall to element x,0 and ball id of ActiveBall to 0,1
	' The RampType(BallId) is set to RampInput
	' RampBalls in 0,0 is set to True, this will enable the timer and the timer is also turned on
	For x = 1 To UBound(RampBalls)
		If IsEmpty(RampBalls(x, 1)) Then
			Set RampBalls(x, 0) = input
			RampBalls(x, 1) = input.ID
			RampType(x) = RampInput
			RampBalls(x, 2) = 0
			'exit For
			RampBalls(0,0) = True
			RampRoll.Enabled = 1	 'Turn on timer
			'RampRoll.Interval = RampRoll.Interval 'reset timer
			Exit Sub
		End If
		If x = UBound(RampBalls) Then	 'debug
			Debug.print "WireRampOn error, ball queue Is full: " & vbNewLine & _
			RampBalls(0, 0) & vbNewLine & _
			TypeName(RampBalls(1, 0)) & " ID:" & RampBalls(1, 1) & "type:" & RampType(1) & vbNewLine & _
			TypeName(RampBalls(2, 0)) & " ID:" & RampBalls(2, 1) & "type:" & RampType(2) & vbNewLine & _
			TypeName(RampBalls(3, 0)) & " ID:" & RampBalls(3, 1) & "type:" & RampType(3) & vbNewLine & _
			TypeName(RampBalls(4, 0)) & " ID:" & RampBalls(4, 1) & "type:" & RampType(4) & vbNewLine & _
			TypeName(RampBalls(5, 0)) & " ID:" & RampBalls(5, 1) & "type:" & RampType(5) & vbNewLine & _
			" "
		End If
	Next
End Sub

' WRemoveBall (BallId)
Sub WRemoveBall(ID) 'This subroutine is called from the RampRollUpdate subroutine and is used to remove and stop the ball rolling sounds
	'   Debug.Print "In WRemoveBall() + Remove ball from loop array"
	Dim ballcount
	ballcount = 0
	Dim x
	For x = 1 To UBound(RampBalls)
		If ID = RampBalls(x, 1) Then 'remove ball
			Set RampBalls(x, 0) = Nothing
			RampBalls(x, 1) = Empty
			RampType(x) = Empty
			StopSound("RampLoop" & x)
			StopSound("wireloop" & x)
		End If
		'if RampBalls(x,1) = Not IsEmpty(Rampballs(x,1) then ballcount = ballcount + 1
		If Not IsEmpty(Rampballs(x,1)) Then ballcount = ballcount + 1
	Next
	If BallCount = 0 Then RampBalls(0,0) = False	'if no balls in queue, disable timer update
End Sub

Sub RampRoll_Timer()
	RampRollUpdate
End Sub

Sub RampRollUpdate()	'Timer update
	Dim x
	For x = 1 To UBound(RampBalls)
		If Not IsEmpty(RampBalls(x,1) ) Then
			If BallVel(RampBalls(x,0) ) > 1 Then ' if ball is moving, play rolling sound
				If RampType(x) Then
					PlaySound("RampLoop" & x), - 1, VolPlayfieldRoll(RampBalls(x,0)) * RampRollVolume * VolumeDial, AudioPan(RampBalls(x,0)), 0, BallPitchV(RampBalls(x,0)), 1, 0, AudioFade(RampBalls(x,0))
					StopSound("wireloop" & x)
				Else
					StopSound("RampLoop" & x)
					PlaySound("wireloop" & x), - 1, VolPlayfieldRoll(RampBalls(x,0)) * RampRollVolume * VolumeDial, AudioPan(RampBalls(x,0)), 0, BallPitch(RampBalls(x,0)), 1, 0, AudioFade(RampBalls(x,0))
				End If
				RampBalls(x, 2) = RampBalls(x, 2) + 1
			Else
				StopSound("RampLoop" & x)
				StopSound("wireloop" & x)
			End If
			If RampBalls(x,0).Z < 30 And RampBalls(x, 2) > RampMinLoops Then	'if ball is on the PF, remove  it
				StopSound("RampLoop" & x)
				StopSound("wireloop" & x)
				Wremoveball RampBalls(x,1)
			End If
		Else
			StopSound("RampLoop" & x)
			StopSound("wireloop" & x)
		End If
	Next
	If Not RampBalls(0,0) Then RampRoll.enabled = 0
End Sub

' This can be used to debug the Ramp Roll time.  You need to enable the tbWR timer on the TextBox
Sub tbWR_Timer()	'debug textbox
	Me.text = "on? " & RampBalls(0, 0) & " timer: " & RampRoll.Enabled & vbNewLine & _
	"1 " & TypeName(RampBalls(1, 0)) & " ID:" & RampBalls(1, 1) & " type:" & RampType(1) & " Loops:" & RampBalls(1, 2) & vbNewLine & _
	"2 " & TypeName(RampBalls(2, 0)) & " ID:" & RampBalls(2, 1) & " type:" & RampType(2) & " Loops:" & RampBalls(2, 2) & vbNewLine & _
	"3 " & TypeName(RampBalls(3, 0)) & " ID:" & RampBalls(3, 1) & " type:" & RampType(3) & " Loops:" & RampBalls(3, 2) & vbNewLine & _
	"4 " & TypeName(RampBalls(4, 0)) & " ID:" & RampBalls(4, 1) & " type:" & RampType(4) & " Loops:" & RampBalls(4, 2) & vbNewLine & _
	"5 " & TypeName(RampBalls(5, 0)) & " ID:" & RampBalls(5, 1) & " type:" & RampType(5) & " Loops:" & RampBalls(5, 2) & vbNewLine & _
	"6 " & TypeName(RampBalls(6, 0)) & " ID:" & RampBalls(6, 1) & " type:" & RampType(6) & " Loops:" & RampBalls(6, 2) & vbNewLine & _
	" "
End Sub

Function BallPitch(ball) ' Calculates the pitch of the sound based on the ball speed
	BallPitch = pSlope(BallVel(ball), 1, - 1000, 60, 10000)
End Function

Function BallPitchV(ball) ' Calculates the pitch of the sound based on the ball speed Variation
	BallPitchV = pSlope(BallVel(ball), 1, - 4000, 60, 7000)
End Function

Sub RandomSoundRampStop(obj)
	Select Case Int(rnd*3)
		Case 0: PlaySoundAtVol "wireramp_stop1", obj, 0.2*VolumeDial:PlaySoundAtLevelActiveBall ("Rubber_Strong_1"), Vol(ActiveBall) * RubberStrongSoundFactor * 0.6
		Case 1: PlaySoundAtVol "wireramp_stop2", obj, 0.2*VolumeDial:PlaySoundAtLevelActiveBall ("Rubber_Strong_2"), Vol(ActiveBall) * RubberStrongSoundFactor * 0.6
		Case 2: PlaySoundAtVol "wireramp_stop3", obj, 0.2*VolumeDial:PlaySoundAtLevelActiveBall ("Rubber_1_Hard"), Vol(ActiveBall) * RubberStrongSoundFactor * 0.6
	End Select
End Sub

'******************************************************
'**** END RAMP ROLLING SFX
'******************************************************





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
' Audio : Adding Fleep Part 1					https://youtu.be/rG35JVHxtx4
' Audio : Adding Fleep Part 2					https://youtu.be/dk110pWMxGo
' Audio : Adding Fleep Part 3					https://youtu.be/ESXWGJZY_EI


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

'/////////////////////////////  GI AND FLASHER RELAYS  ////////////////////////////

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
'****  FLEEP MECHANICAL SOUNDS
'******************************************************


'******************************************************
' 	Z3DI:   3D INSERTS
'******************************************************
'
'
' Before you get started adding the inserts to your playfield in VPX, there are a few things you need to have done to prepare:
'	 1. Cut out all the inserts on the playfield image so there is alpha transparency where they should be.
'	  Make sure the playfield material has Opacity Active checkbox checked.
'	2. All the  insert text and/or images that lie over the insert plastic needs to be in its own file with
'	   alpha transparency. Many playfields may require finding the original font and remaking the insert text.
'
' To add the inserts:
'	1. Import all the textures (images) and materials from this file that start with the word "Insert" into your Table
'   2. Copy and past the two primitves that make up the insert you want to use. One primitive is for the on state, the other for the off state.
'   3. Align the primitives with the associated insert light. Name the on and off primitives correctly.
'   5. You will need to manually tweak the disable lighting value and material parameters to achielve the effect you want.
'
'
' Quick Reference:  Laying the Inserts ( Tutorial From Iaakki)
' - Each insert consists of two primitives. On and Off primitive. Suggested naming convention is to use lamp number in the name. For example
'   is lamp number is 57, the On primitive is "p57" and the Off primitive is "p57off". This makes it easier to work on script side.
' - When starting from a new table, I'd first select to make few inserts that look quite similar. Lets say there is total of 6 small triangle
'   inserts, 4 yellow and 2 blue ones.
' - Import the insert on/off images from the image manager and the vpx materials used from the sample project first, and those should appear
'   selected properly in the primitive settings when you paste your actual insert trays in your target table . Then open up your target project
'   at same time as the sample project and use copy&paste to copy desired inserts to target project.
' - There are quite many parameters in primitive that affect a lot how they will look. I wouldn't mess too much with them. Use Size options to
'   scale the insert properly into PF hole. Some insert primitives may have incorrect pivot point, which means that changing the depth, you may
'   also need to alter the Z-position too.
' - Once you have the first insert in place, wire it up in the script (detailed in part 3 below). Then set the light bulb's intensity to zero,
'   so it won't harass the adjustment.
' - Start up the game with F6 and visually see if the On-primitive blinks properly. If it is too dim, hit D and open editor. Write:
' - p57.BlendDisableLighting = 300 and hit enter
' - -> The insert should appear differently. Find good looking brightness level. Not too bright as the light bulb is still missing. Just generic good light.
'	 - If you cannot find proper light color or "mood", you can also fiddle with primitive material values. Provided material should be
'	   quite ok for most of the cases.
'	 - Now when you have found proper DL value (165), but that into script:
' - That one insert is now adjusted and you should be able to copy&paste rest of the triangle inserts in place and name them correctly. And add them
'   into script. And fine tune their brightness and color.
'
' Light bulbs and ball reflection:
'
' - This kind of lighted primitives are not giving you ball reflections. Also some more glow vould be needed to make the insert to bloom correctly.
' - Take the original lamp (l57), set the bulb mode enabled, set Halo Height to -3 (something that is inside the 2 insert primitives). I'd start with
'   falloff 100, falloff Power 2-2.5, Intensity 10, scale mesh 10, Transmit 5.
' - Start the game with F6, throw a ball on it and move the ball near the blinking insert. Visually see how the reflection looks.
' - Hit D once the reflection is the highest. Open light editor and start fine tuning the bulb values to achieve realistic look for the reflection.
' - Falloff Power value is the one that will affect reflection creatly. The higher the power value is, the brighter the reflection on the ball is.
'   This is the reason why falloff is rather large and falloff power is quite low. Change scale mesh if reflection is too small or large.
' - Transmit value can bring nice bloom for the insert, but it may also affect to other primitives nearby. Sometimes one need to set transmit to
'   zero to avoid affecting surrounding plastics. If you really need to have higher transmit value, you may set Disable Lighting From Below to 1
'   in surrounding primitive. This may remove the problem, but can make the primitive look worse too.

' Sub l4_animate: p4.BlendDisableLighting = 200 * (l4.GetInPlayIntensity / l4.Intensity): End Sub
' Sub l5_animate: p5.BlendDisableLighting = 200 * (l5.GetInPlayIntensity / l5.Intensity): End Sub

' Sub l10_animate: p10.BlendDisableLighting = 200 * (l10.GetInPlayIntensity / l10.Intensity): End Sub


'******************************************************
'*****   END 3D INSERTS
'******************************************************






'******************************************************
' 	ZFLD:  FLUPPER DOMES
'******************************************************
' Based on FlupperDoms2.2

' What you need in your table to use these flashers:
' Open this table and your table both in VPX
' Export all the materials domebasemat, Flashermaterial0 - 20 and import them in your table
' Export all textures (images) starting with the name "dome" and "ronddome" and import them into your table with the same names
' Export all textures (images) starting with the name "flasherbloom" and import them into your table with the same names
' Copy a set of 4 objects flasherbase, flasherlit, flasherlight and flasherflash from layer 7 to your table
' If you duplicate the four objects for a new flasher dome, be sure that they all end with the same number (in the 0-20 range)
' Copy the flasherbloom flashers from layer 10 to your table. you will need to make one per flasher dome that you plan to make
' Select the correct flasherbloom texture for each flasherbloom flasher, per flasher dome
' Copy the script below

' Place your flasher base primitive where you want the flasher located on your Table
' Then run InitFlasher in the script with the number of your flasher objects and the color of the flasher.  This will align the flasher object, light object, and
' flasher lit primitive.  It will also assign the appropriate flasher bloom images to the flasher bloom object.
'
' Example: InitFlasher 1, "green"
'
' Color Options: "blue", "green", "red", "purple", "yellow", "white", and "orange"

' You can use the RotateFlasher call to align the Rotz/ObjRotz of the flasher primitives with "handles".  Don't set those values in the editor,
' call the RotateFlasher sub instead (this call will likely crash VP if it's call for the flasher primitives without "handles")
'
' Example: RotateFlasher 1, 180		 'where 1 is the flasher number and 180 is the angle of Z rotation

' For flashing the flasher use in the script: "ObjLevel(1) = 1 : FlasherFlash1_Timer"
' This should also work for flashers with variable flash levels from the rom, just use ObjLevel(1) = xx from the rom (in the range 0-1)
'
' Notes (please read!!):
' - Setting TestFlashers = 1 (below in the ScriptsDirectory) will allow you to see how the flasher objects are aligned (need the targetflasher image imported to your table)
' - The rotation of the primitives with "handles" is done with a script command, not on the primitive itself (see RotateFlasher below)
' - Color of the objects are set in the script, not on the primitive itself
' - Screws are optional to copy and position manually
' - If your table is not named "Table1" then change the name below in the script
' - Every flasher uses its own material (Flashermaterialxx), do not use it for anything else
' - Lighting > Bloom Strength affects how the flashers look, do not set it too high
' - Change RotY and RotX of flasherbase only when having a flasher something other then parallel to the playfield
' - Leave RotX of the flasherflash object to -45; this makes sure that the flash effect is visible in FS and DT
' - If you want to resize a flasher, be sure to resize flasherbase, flasherlit and flasherflash with the same percentage
' - If you think that the flasher effects are too bright, change flasherlightintensity and/or flasherflareintensity below

' Some more notes for users of the v1 flashers and/or JP's fading lights routines:
' - Delete all textures/primitives/script/materials in your table from the v1 flashers and scripts before you start; they don't mix well with v2
' - Remove flupperflash(m) routines if you have them; they do not work with this new script
' - Do not try to mix this v2 script with the JP fading light routine (that is making it too complicated), just use the example script below

' example script for rom based tables (non modulated):

' SolCallback(25)="FlashRed"
'
' Sub FlashRed(flstate)
'	If Flstate Then
'		ObjTargetLevel(1) = 1
'	Else
'		ObjTargetLevel(1) = 0
'	End If
'   FlasherFlash1_Timer
' End Sub

' example script for rom based tables (modulated):

' SolModCallback(25)="FlashRed"
'
' Sub FlashRed(level)
'	ObjTargetLevel(1) = level/255 : FlasherFlash1_Timer
' End Sub

Sub Flash1(Enabled)
	If Enabled Then
		ObjTargetLevel(1) = 1
	Else
		ObjTargetLevel(1) = 0
	End If
	FlasherFlash1_Timer
	Sound_Flash_Relay enabled, Flasherbase1
End Sub

Sub Flash2(Enabled)
	If Enabled Then
		ObjTargetLevel(2) = 1
	Else
		ObjTargetLevel(2) = 0
	End If
	FlasherFlash2_Timer
	Sound_Flash_Relay enabled, Flasherbase2
End Sub

Sub Flash3(Enabled)
	If Enabled Then
		ObjTargetLevel(3) = 1
	Else
		ObjTargetLevel(3) = 0
	End If
	FlasherFlash3_Timer
	Sound_Flash_Relay enabled, Flasherbase3
End Sub

Sub Flash4(Enabled)
	If Enabled Then
		ObjTargetLevel(4) = 1
	Else
		ObjTargetLevel(4) = 0
	End If
	FlasherFlash4_Timer
	Sound_Flash_Relay enabled, Flasherbase1
End Sub

Dim TestFlashers, TableRef, FlasherLightIntensity, FlasherFlareIntensity, FlasherBloomIntensity, FlasherOffBrightness

' *********************************************************************
TestFlashers = 0				' *** set this to 1 to check position of flasher object			 ***
Set TableRef = Table1		   ' *** change this, if your table has another name				   ***
FlasherLightIntensity = 0.1	 ' *** lower this, if the VPX lights are too bright (i.e. 0.1)	   ***
FlasherFlareIntensity = 0.3	 ' *** lower this, if the flares are too bright (i.e. 0.1)		   ***
FlasherBloomIntensity = 0.2	 ' *** lower this, if the blooms are too bright (i.e. 0.1)		   ***
FlasherOffBrightness = 0.5	  ' *** brightness of the flasher dome when switched off (range 0-2)  ***
' *********************************************************************

Dim ObjLevel(20), objbase(20), objlit(20), objflasher(20), objbloom(20), objlight(20), ObjTargetLevel(20)
'Dim tablewidth, tableheight : tablewidth = TableRef.width : tableheight = TableRef.height

'initialise the flasher color, you can only choose from "green", "red", "purple", "blue", "white" and "yellow"
InitFlasher 1, "green"
InitFlasher 2, "red"
InitFlasher 3, "blue"
InitFlasher 4, "white"

' rotate the flasher with the command below (first argument = flasher nr, second argument = angle in degrees)
'   RotateFlasher 1,17
'   RotateFlasher 2,0
'   RotateFlasher 3,90
'   RotateFlasher 4,90

Sub InitFlasher(nr, col)
	' store all objects in an array for use in FlashFlasher subroutine
	Set objbase(nr) = Eval("Flasherbase" & nr)
	Set objlit(nr) = Eval("Flasherlit" & nr)
	Set objflasher(nr) = Eval("Flasherflash" & nr)
	Set objlight(nr) = Eval("Flasherlight" & nr)
	Set objbloom(nr) = Eval("Flasherbloom" & nr)
	
	' If the flasher is parallel to the playfield, rotate the VPX flasher object for POV and place it at the correct height
	If objbase(nr).RotY = 0 Then
		objbase(nr).ObjRotZ = Atn( (tablewidth / 2 - objbase(nr).x) / (objbase(nr).y - tableheight * 1.1)) * 180 / 3.14159
		objflasher(nr).RotZ = objbase(nr).ObjRotZ
		objflasher(nr).height = objbase(nr).z + 40
	End If
	
	' set all effects to invisible and move the lit primitive at the same position and rotation as the base primitive
	objlight(nr).IntensityScale = 0
	objlit(nr).visible = 0
	objlit(nr).material = "Flashermaterial" & nr
	objlit(nr).RotX = objbase(nr).RotX
	objlit(nr).RotY = objbase(nr).RotY
	objlit(nr).RotZ = objbase(nr).RotZ
	objlit(nr).ObjRotX = objbase(nr).ObjRotX
	objlit(nr).ObjRotY = objbase(nr).ObjRotY
	objlit(nr).ObjRotZ = objbase(nr).ObjRotZ
	objlit(nr).x = objbase(nr).x
	objlit(nr).y = objbase(nr).y
	objlit(nr).z = objbase(nr).z
	objbase(nr).BlendDisableLighting = FlasherOffBrightness
	
	'rothbauerw
	'Adjust the position of the flasher object to align with the flasher base.
	'Comment out these lines if you want to manually adjust the flasher object
	If objbase(nr).roty > 135 Then
		objflasher(nr).y = objbase(nr).y + 50
		objflasher(nr).height = objbase(nr).z + 20
	Else
		objflasher(nr).y = objbase(nr).y + 20
		objflasher(nr).height = objbase(nr).z + 50
	End If
	objflasher(nr).x = objbase(nr).x
	
	'rothbauerw
	'Adjust the position of the light object to align with the flasher base.
	'Comment out these lines if you want to manually adjust the flasher object
	objlight(nr).x = objbase(nr).x
	objlight(nr).y = objbase(nr).y
	objlight(nr).bulbhaloheight = objbase(nr).z - 10
	
	'rothbauerw
	'Assign the appropriate bloom image basked on the location of the flasher base
	'Comment out these lines if you want to manually assign the bloom images
	Dim xthird, ythird
	xthird = tablewidth / 3
	ythird = tableheight / 3
	If objbase(nr).x >= xthird And objbase(nr).x <= xthird * 2 Then
		objbloom(nr).imageA = "flasherbloomCenter"
		objbloom(nr).imageB = "flasherbloomCenter"
	ElseIf objbase(nr).x < xthird And objbase(nr).y < ythird Then
		objbloom(nr).imageA = "flasherbloomUpperLeft"
		objbloom(nr).imageB = "flasherbloomUpperLeft"
	ElseIf  objbase(nr).x > xthird * 2 And objbase(nr).y < ythird Then
		objbloom(nr).imageA = "flasherbloomUpperRight"
		objbloom(nr).imageB = "flasherbloomUpperRight"
	ElseIf objbase(nr).x < xthird And objbase(nr).y < ythird * 2 Then
		objbloom(nr).imageA = "flasherbloomCenterLeft"
		objbloom(nr).imageB = "flasherbloomCenterLeft"
	ElseIf  objbase(nr).x > xthird * 2 And objbase(nr).y < ythird * 2 Then
		objbloom(nr).imageA = "flasherbloomCenterRight"
		objbloom(nr).imageB = "flasherbloomCenterRight"
	ElseIf objbase(nr).x < xthird And objbase(nr).y < ythird * 3 Then
		objbloom(nr).imageA = "flasherbloomLowerLeft"
		objbloom(nr).imageB = "flasherbloomLowerLeft"
	ElseIf  objbase(nr).x > xthird * 2 And objbase(nr).y < ythird * 3 Then
		objbloom(nr).imageA = "flasherbloomLowerRight"
		objbloom(nr).imageB = "flasherbloomLowerRight"
	End If
	
	' set the texture and color of all objects
	Select Case objbase(nr).image
		Case "dome2basewhite"
			objbase(nr).image = "dome2base" & col
			objlit(nr).image = "dome2lit" & col
			
		Case "ronddomebasewhite"
			objbase(nr).image = "ronddomebase" & col
			objlit(nr).image = "ronddomelit" & col
			
		Case "domeearbasewhite"
			objbase(nr).image = "domeearbase" & col
			objlit(nr).image = "domeearlit" & col
	End Select
	If TestFlashers = 0 Then
		objflasher(nr).imageA = "domeflashwhite"
		objflasher(nr).visible = 0
	End If
	Select Case col
		Case "blue"
			objlight(nr).color = RGB(4,120,255)
			objflasher(nr).color = RGB(200,255,255)
			objbloom(nr).color = RGB(4,120,255)
			objlight(nr).intensity = 5000
			
		Case "green"
			objlight(nr).color = RGB(12,255,4)
			objflasher(nr).color = RGB(12,255,4)
			objbloom(nr).color = RGB(12,255,4)
			
		Case "red"
			objlight(nr).color = RGB(255,32,4)
			objflasher(nr).color = RGB(255,32,4)
			objbloom(nr).color = RGB(255,32,4)
			
		Case "purple"
			objlight(nr).color = RGB(230,49,255)
			objflasher(nr).color = RGB(255,64,255)
			objbloom(nr).color = RGB(230,49,255)
			
		Case "yellow"
			objlight(nr).color = RGB(200,173,25)
			objflasher(nr).color = RGB(255,200,50)
			objbloom(nr).color = RGB(200,173,25)
			
		Case "white"
			objlight(nr).color = RGB(255,240,150)
			objflasher(nr).color = RGB(100,86,59)
			objbloom(nr).color = RGB(255,240,150)
			
		Case "orange"
			objlight(nr).color = RGB(255,70,0)
			objflasher(nr).color = RGB(255,70,0)
			objbloom(nr).color = RGB(255,70,0)
	End Select
	objlight(nr).colorfull = objlight(nr).color
	If TableRef.ShowDT And ObjFlasher(nr).RotX =  - 45 Then
		objflasher(nr).height = objflasher(nr).height - 20 * ObjFlasher(nr).y / tableheight
		ObjFlasher(nr).y = ObjFlasher(nr).y + 10
	End If
End Sub

Sub RotateFlasher(nr, angle)
	angle = ((angle + 360 - objbase(nr).ObjRotZ) Mod 180) / 30
	objbase(nr).showframe(angle)
	objlit(nr).showframe(angle)
End Sub

Sub FlashFlasher(nr)
	If Not objflasher(nr).TimerEnabled Then
		objflasher(nr).TimerEnabled = True
		objflasher(nr).visible = 1
		objbloom(nr).visible = 1
		objlit(nr).visible = 1
	End If
	objflasher(nr).opacity = 1000 * FlasherFlareIntensity * ObjLevel(nr) ^ 2.5
	objbloom(nr).opacity = 100 * FlasherBloomIntensity * ObjLevel(nr) ^ 2.5
	objlight(nr).IntensityScale = 0.5 * FlasherLightIntensity * ObjLevel(nr) ^ 3
	objbase(nr).BlendDisableLighting = FlasherOffBrightness + 10 * ObjLevel(nr) ^ 3
	objlit(nr).BlendDisableLighting = 10 * ObjLevel(nr) ^ 2
	UpdateMaterial "Flashermaterial" & nr,0,0,0,0,0,0,ObjLevel(nr),RGB(255,255,255),0,0,False,True,0,0,0,0
	If Round(ObjTargetLevel(nr),1) > Round(ObjLevel(nr),1) Then
		ObjLevel(nr) = ObjLevel(nr) + 0.3
		If ObjLevel(nr) > 1 Then ObjLevel(nr) = 1
	ElseIf Round(ObjTargetLevel(nr),1) < Round(ObjLevel(nr),1) Then
		ObjLevel(nr) = ObjLevel(nr) * 0.85 - 0.01
		If ObjLevel(nr) < 0 Then ObjLevel(nr) = 0
	Else
		ObjLevel(nr) = Round(ObjTargetLevel(nr),1)
		objflasher(nr).TimerEnabled = False
	End If
	'   ObjLevel(nr) = ObjLevel(nr) * 0.9 - 0.01
	If ObjLevel(nr) < 0 Then
		objflasher(nr).TimerEnabled = False
		objflasher(nr).visible = 0
		objbloom(nr).visible = 0
		objlit(nr).visible = 0
	End If
End Sub

Sub FlasherFlash1_Timer()
	FlashFlasher(1)
End Sub
Sub FlasherFlash2_Timer()
	FlashFlasher(2)
End Sub
Sub FlasherFlash3_Timer()
	FlashFlasher(3)
End Sub
Sub FlasherFlash4_Timer()
	FlashFlasher(4)
End Sub

'******************************************************
'******  END FLUPPER DOMES
'******************************************************





'******************************************************
' 	ZFLB:  FLUPPER BUMPERS
'******************************************************
' Based on FlupperBumpers 0.145 final

' Explanation of how these bumpers work:
' There are 10 elements involved per bumper:
' - the shadow of the bumper ( a vpx flasher object)
' - the bumper skirt (primitive)
' - the bumperbase (primitive)
' - a vpx light which colors everything you can see through the bumpertop
' - the bulb (primitive)
' - another vpx light which lights up everything around the bumper
' - the bumpertop (primitive)
' - the VPX bumper object
' - the bumper screws (primitive)
' - the bulb highlight VPX flasher object
' All elements have a special name with the number of the bumper at the end, this is necessary for the fading routine and the initialisation.
' For the bulb and the bumpertop there is a unique material as well per bumpertop.
' To use these bumpers you have to first copy all 10 elements to your table.
' Also export the textures (images) with names that start with "Flbumper" and "Flhighlight" and materials with names that start with "bumper".
' Make sure that all the ten objects are aligned on center, if possible with the exact same x,y coordinates
' After that copy the script (below); also copy the BumperTimer vpx object to your table
' Every bumper needs to be initialised with the FlInitBumper command, see example below;
' Colors available are red, white, blue, orange, yellow, green, purple and blacklight.
' In a GI subroutine you can then call set the bumperlight intensity with the "FlBumperFadeTarget(nr) = value" command
' where nr is the number of the bumper, value is between 0 (off) and 1 (full on) (so you can also use 0.3 0.4 etc).

' Notes:
' - There is only one color for the disk; you can photoshop it to a different color
' - The bumpertops are angle independent up to a degree; my estimate is -45 to + 45 degrees horizontally, 0 (topview) to 70-80 degrees (frontview)
' - I built in correction for the day-night slider; this might not work perfectly, depending on your table lighting
' - These elements, textures and materials do NOT integrate with any of the lighting routines I have seen in use in many VPX tables
'   (just find the GI handling routine and insert the FlBumperFadeTarget statement)
' - If you want to use VPX native bumperdisks just copy my bumperdisk but make it invisible

' prepare some global vars to dim/brighten objects when using day-night slider
Dim DayNightAdjust , DNA30, DNA45, DNA90
If NightDay < 10 Then
	DNA30 = 0
	DNA45 = (NightDay - 10) / 20
	DNA90 = 0
	DayNightAdjust = 0.4
Else
	DNA30 = (NightDay - 10) / 30
	DNA45 = (NightDay - 10) / 45
	DNA90 = (NightDay - 10) / 90
	DayNightAdjust = NightDay / 25
End If

Dim FlBumperFadeActual(6), FlBumperFadeTarget(6), FlBumperColor(6), FlBumperTop(6), FlBumperSmallLight(6), Flbumperbiglight(6)
Dim FlBumperDisk(6), FlBumperBase(6), FlBumperBulb(6), FlBumperscrews(6), FlBumperActive(6), FlBumperHighlight(6)
Dim cnt
For cnt = 1 To 6
	FlBumperActive(cnt) = False
Next

' colors available are red, white, blue, orange, yellow, green, purple and blacklight
FlInitBumper 1, "blue"
FlInitBumper 4, "blue"
FlInitBumper 5, "blue"

' ### uncomment the statement below to change the color for all bumpers ###
'   Dim ind
'   For ind = 1 To 5
'	   FlInitBumper ind, "green"
'   Next

Sub FlInitBumper(nr, col)
	FlBumperActive(nr) = True
	
	' store all objects in an array for use in FlFadeBumper subroutine
	FlBumperFadeActual(nr) = 1
	FlBumperFadeTarget(nr) = 1.1
	FlBumperColor(nr) = col
	Set FlBumperTop(nr) = Eval("bumpertop" & nr)
	FlBumperTop(nr).material = "bumpertopmat" & nr
	Set FlBumperSmallLight(nr) = Eval("bumpersmalllight" & nr)
	Set Flbumperbiglight(nr) = Eval("bumperbiglight" & nr)
	Set FlBumperDisk(nr) = Eval("bumperdisk" & nr)
	Set FlBumperBase(nr) = Eval("bumperbase" & nr)
	Set FlBumperBulb(nr) = Eval("bumperbulb" & nr)
	FlBumperBulb(nr).material = "bumperbulbmat" & nr
	Set FlBumperscrews(nr) = Eval("bumperscrews" & nr)
	FlBumperscrews(nr).material = "bumperscrew" & col
	Set FlBumperHighlight(nr) = Eval("bumperhighlight" & nr)
	
	' set the color for the two VPX lights
	Select Case col
		Case "red"
			FlBumperSmallLight(nr).color = RGB(255,4,0)
			FlBumperSmallLight(nr).colorfull = RGB(255,24,0)
			FlBumperBigLight(nr).color = RGB(255,32,0)
			FlBumperBigLight(nr).colorfull = RGB(255,32,0)
			FlBumperHighlight(nr).color = RGB(64,255,0)
			FlBumperSmallLight(nr).BulbModulateVsAdd = 0.98
			FlBumperSmallLight(nr).TransmissionScale = 0
			
		Case "blue"
			FlBumperBigLight(nr).color = RGB(32,80,255)
			FlBumperBigLight(nr).colorfull = RGB(32,80,255)
			FlBumperSmallLight(nr).color = RGB(0,80,255)
			FlBumperSmallLight(nr).colorfull = RGB(0,80,255)
			FlBumperSmallLight(nr).TransmissionScale = 0
			MaterialColor "bumpertopmat" & nr, RGB(8,120,255)
			FlBumperHighlight(nr).color = RGB(255,16,8)
			FlBumperSmallLight(nr).BulbModulateVsAdd = 1
			
		Case "green"
			FlBumperSmallLight(nr).color = RGB(8,255,8)
			FlBumperSmallLight(nr).colorfull = RGB(8,255,8)
			FlBumperBigLight(nr).color = RGB(32,255,32)
			FlBumperBigLight(nr).colorfull = RGB(32,255,32)
			FlBumperHighlight(nr).color = RGB(255,32,255)
			MaterialColor "bumpertopmat" & nr, RGB(16,255,16)
			FlBumperSmallLight(nr).TransmissionScale = 0.005
			FlBumperSmallLight(nr).BulbModulateVsAdd = 1
			
		Case "orange"
			FlBumperHighlight(nr).color = RGB(255,130,255)
			FlBumperSmallLight(nr).BulbModulateVsAdd = 1
			FlBumperSmallLight(nr).TransmissionScale = 0
			FlBumperSmallLight(nr).color = RGB(255,130,0)
			FlBumperSmallLight(nr).colorfull = RGB (255,90,0)
			FlBumperBigLight(nr).color = RGB(255,190,8)
			FlBumperBigLight(nr).colorfull = RGB(255,190,8)
			
		Case "white"
			FlBumperBigLight(nr).color = RGB(255,230,190)
			FlBumperBigLight(nr).colorfull = RGB(255,230,190)
			FlBumperHighlight(nr).color = RGB(255,180,100)
			FlBumperSmallLight(nr).TransmissionScale = 0
			FlBumperSmallLight(nr).BulbModulateVsAdd = 0.99
			
		Case "blacklight"
			FlBumperBigLight(nr).color = RGB(32,32,255)
			FlBumperBigLight(nr).colorfull = RGB(32,32,255)
			FlBumperHighlight(nr).color = RGB(48,8,255)
			FlBumperSmallLight(nr).TransmissionScale = 0
			FlBumperSmallLight(nr).BulbModulateVsAdd = 1
			
		Case "yellow"
			FlBumperSmallLight(nr).color = RGB(255,230,4)
			FlBumperSmallLight(nr).colorfull = RGB(255,230,4)
			FlBumperBigLight(nr).color = RGB(255,240,50)
			FlBumperBigLight(nr).colorfull = RGB(255,240,50)
			FlBumperHighlight(nr).color = RGB(255,255,220)
			FlBumperSmallLight(nr).BulbModulateVsAdd = 1
			FlBumperSmallLight(nr).TransmissionScale = 0
			
		Case "purple"
			FlBumperBigLight(nr).color = RGB(80,32,255)
			FlBumperBigLight(nr).colorfull = RGB(80,32,255)
			FlBumperSmallLight(nr).color = RGB(80,32,255)
			FlBumperSmallLight(nr).colorfull = RGB(80,32,255)
			FlBumperSmallLight(nr).TransmissionScale = 0
			FlBumperHighlight(nr).color = RGB(32,64,255)
			FlBumperSmallLight(nr).BulbModulateVsAdd = 1
	End Select
End Sub

Sub FlFadeBumper(nr, Z)
	FlBumperBase(nr).BlendDisableLighting = 0.5 * DayNightAdjust
	'   UpdateMaterial(string, float wrapLighting, float roughness, float glossyImageLerp, float thickness, float edge, float edgeAlpha, float opacity,
	'			   OLE_COLOR base, OLE_COLOR glossy, OLE_COLOR clearcoat, VARIANT_BOOL isMetal, VARIANT_BOOL opacityActive,
	'			   float elasticity, float elasticityFalloff, float friction, float scatterAngle) - updates all parameters of a material
	FlBumperDisk(nr).BlendDisableLighting = (0.5 - Z * 0.3 ) * DayNightAdjust
	
	Select Case FlBumperColor(nr)
		Case "blue"
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1 - Z, 1 - Z, 1 - Z, 0.9999, RGB(38 - 24 * Z,130 - 98 * Z,255), RGB(255,255,255), RGB(32,32,32), False, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 20 + 500 * Z / (0.5 + DNA30)
			FlBumperTop(nr).BlendDisableLighting = 3 * DayNightAdjust + 50 * Z
			FlBumperBulb(nr).BlendDisableLighting = 12 * DayNightAdjust + 5000 * (0.03 * Z + 0.97 * Z ^ 3)
			Flbumperbiglight(nr).intensity = 25 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 10000 * (Z ^ 3) / (0.5 + DNA90)
			
		Case "green"
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1 - Z, 1 - Z, 1 - Z, 0.9999, RGB(16 + 16 * Sin(Z * 3.14),255,16 + 16 * Sin(Z * 3.14)), RGB(255,255,255), RGB(32,32,32), False, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 10 + 150 * Z / (1 + DNA30)
			FlBumperTop(nr).BlendDisableLighting = 2 * DayNightAdjust + 20 * Z
			FlBumperBulb(nr).BlendDisableLighting = 7 * DayNightAdjust + 6000 * (0.03 * Z + 0.97 * Z ^ 10)
			Flbumperbiglight(nr).intensity = 10 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 6000 * (Z ^ 3) / (1 + DNA90)
			
		Case "red"
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1 - Z, 1 - Z, 1 - Z, 0.9999, RGB(255, 16 - 11 * Z + 16 * Sin(Z * 3.14),0), RGB(255,255,255), RGB(32,32,32), False, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 17 + 100 * Z / (1 + DNA30 ^ 2)
			FlBumperTop(nr).BlendDisableLighting = 3 * DayNightAdjust + 18 * Z / (1 + DNA90)
			FlBumperBulb(nr).BlendDisableLighting = 20 * DayNightAdjust + 9000 * (0.03 * Z + 0.97 * Z ^ 10)
			Flbumperbiglight(nr).intensity = 10 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 2000 * (Z ^ 3) / (1 + DNA90)
			MaterialColor "bumpertopmat" & nr, RGB(255,20 + Z * 4,8 - Z * 8)
			
		Case "orange"
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1 - Z, 1 - Z, 1 - Z, 0.9999, RGB(255, 100 - 22 * z + 16 * Sin(Z * 3.14),Z * 32), RGB(255,255,255), RGB(32,32,32), False, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 17 + 250 * Z / (1 + DNA30 ^ 2)
			FlBumperTop(nr).BlendDisableLighting = 3 * DayNightAdjust + 50 * Z / (1 + DNA90)
			FlBumperBulb(nr).BlendDisableLighting = 15 * DayNightAdjust + 2500 * (0.03 * Z + 0.97 * Z ^ 10)
			Flbumperbiglight(nr).intensity = 10 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 4000 * (Z ^ 3) / (1 + DNA90)
			MaterialColor "bumpertopmat" & nr, RGB(255,100 + Z * 50, 0)
			
		Case "white"
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1 - Z, 1 - Z, 1 - Z, 0.9999, RGB(255,230 - 100 * Z, 200 - 150 * Z), RGB(255,255,255), RGB(32,32,32), False, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 20 + 180 * Z / (1 + DNA30)
			FlBumperTop(nr).BlendDisableLighting = 5 * DayNightAdjust + 30 * Z
			FlBumperBulb(nr).BlendDisableLighting = 18 * DayNightAdjust + 3000 * (0.03 * Z + 0.97 * Z ^ 10)
			Flbumperbiglight(nr).intensity = 8 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 1000 * (Z ^ 3) / (1 + DNA90)
			FlBumperSmallLight(nr).color = RGB(255,255 - 20 * Z,255 - 65 * Z)
			FlBumperSmallLight(nr).colorfull = RGB(255,255 - 20 * Z,255 - 65 * Z)
			MaterialColor "bumpertopmat" & nr, RGB(255,235 - z * 36,220 - Z * 90)
			
		Case "blacklight"
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1 - Z, 1 - Z, 1 - Z, 1, RGB(30 - 27 * Z ^ 0.03,30 - 28 * Z ^ 0.01, 255), RGB(255,255,255), RGB(32,32,32), False, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 20 + 900 * Z / (1 + DNA30)
			FlBumperTop(nr).BlendDisableLighting = 3 * DayNightAdjust + 60 * Z
			FlBumperBulb(nr).BlendDisableLighting = 15 * DayNightAdjust + 30000 * Z ^ 3
			Flbumperbiglight(nr).intensity = 25 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 2000 * (Z ^ 3) / (1 + DNA90)
			FlBumperSmallLight(nr).color = RGB(255 - 240 * (Z ^ 0.1),255 - 240 * (Z ^ 0.1),255)
			FlBumperSmallLight(nr).colorfull = RGB(255 - 200 * z,255 - 200 * Z,255)
			MaterialColor "bumpertopmat" & nr, RGB(255 - 190 * Z,235 - z * 180,220 + 35 * Z)
			
		Case "yellow"
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1 - Z, 1 - Z, 1 - Z, 0.9999, RGB(255, 180 + 40 * z, 48 * Z), RGB(255,255,255), RGB(32,32,32), False, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 17 + 200 * Z / (1 + DNA30 ^ 2)
			FlBumperTop(nr).BlendDisableLighting = 3 * DayNightAdjust + 40 * Z / (1 + DNA90)
			FlBumperBulb(nr).BlendDisableLighting = 12 * DayNightAdjust + 2000 * (0.03 * Z + 0.97 * Z ^ 10)
			Flbumperbiglight(nr).intensity = 10 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 1000 * (Z ^ 3) / (1 + DNA90)
			MaterialColor "bumpertopmat" & nr, RGB(255,200, 24 - 24 * z)
			
		Case "purple"
			UpdateMaterial "bumperbulbmat" & nr, 0, 0.75 , 0, 1 - Z, 1 - Z, 1 - Z, 0.9999, RGB(128 - 118 * Z - 32 * Sin(Z * 3.14), 32 - 26 * Z ,255), RGB(255,255,255), RGB(32,32,32), False, True, 0, 0, 0, 0
			FlBumperSmallLight(nr).intensity = 15 + 200 * Z / (0.5 + DNA30)
			FlBumperTop(nr).BlendDisableLighting = 3 * DayNightAdjust + 50 * Z
			FlBumperBulb(nr).BlendDisableLighting = 15 * DayNightAdjust + 10000 * (0.03 * Z + 0.97 * Z ^ 3)
			Flbumperbiglight(nr).intensity = 25 * Z / (1 + DNA45)
			FlBumperHighlight(nr).opacity = 4000 * (Z ^ 3) / (0.5 + DNA90)
			MaterialColor "bumpertopmat" & nr, RGB(128 - 60 * Z,32,255)
	End Select
End Sub

Sub BumperTimer_Timer
	Dim nr
	For nr = 1 To 6
		If FlBumperFadeActual(nr) < FlBumperFadeTarget(nr) And FlBumperActive(nr)  Then
			FlBumperFadeActual(nr) = FlBumperFadeActual(nr) + (FlBumperFadeTarget(nr) - FlBumperFadeActual(nr)) * 0.8
			If FlBumperFadeActual(nr) > 0.99 Then FlBumperFadeActual(nr) = 1
			FlFadeBumper nr, FlBumperFadeActual(nr)
		End If
		If FlBumperFadeActual(nr) > FlBumperFadeTarget(nr) And FlBumperActive(nr)  Then
			FlBumperFadeActual(nr) = FlBumperFadeActual(nr) + (FlBumperFadeTarget(nr) - FlBumperFadeActual(nr)) * 0.4 / (FlBumperFadeActual(nr) + 0.1)
			If FlBumperFadeActual(nr) < 0.01 Then FlBumperFadeActual(nr) = 0
			FlFadeBumper nr, FlBumperFadeActual(nr)
		End If
	Next
End Sub

'******************************************************
'******  END FLUPPER BUMPERS
'******************************************************





'******************************************************
' 	ZTST:  Debug Shot Tester
'******************************************************

'****************************************************************
' Section; Debug Shot Tester v3.2
'
' 1.  Raise/Lower outlanes and drain posts by pressing 2 key
' 2.  Capture and Launch ball, Press and hold one of the buttons (W, E, R, Y, U, I, P, A) below to capture ball by flipper.  Release key to shoot ball
' 3.  To change the test shot angles, press and hold a key and use Flipper keys to adjust the shot angle.  Shot angles are saved into the User direction as cgamename.txt
' 4.  Set DebugShotMode = 0 to disable debug shot test code.
'
' HOW TO INSTALL: Copy all debug* objects from Layer 2 to table and adjust. Copy the Debug Shot Tester code section to the script.
'	Add "DebugShotTableKeyDownCheck keycode" to top of Table1_KeyDown sub and add "DebugShotTableKeyUpCheck keycode" to top of Table1_KeyUp sub
'****************************************************************
Const DebugShotMode = 1 'Set to 0 to disable.  1 to enable
Dim DebugKickerForce
DebugKickerForce = 55

' Enable Disable Outlane and Drain Blocker Wall for debug testing
Dim DebugBLState
debug_BLW1.IsDropped = 1
debug_BLP1.Visible = 0
debug_BLR1.Visible = 0
debug_BLW2.IsDropped = 1
debug_BLP2.Visible = 0
debug_BLR2.Visible = 0
debug_BLW3.IsDropped = 1
debug_BLP3.Visible = 0
debug_BLR3.Visible = 0

Sub BlockerWalls
	DebugBLState = (DebugBLState + 1) Mod 4
	'	debug.print "BlockerWalls"
	PlaySound ("Start_Button")
	
	Select Case DebugBLState
		Case 0
			debug_BLW1.IsDropped = 1
			debug_BLP1.Visible = 0
			debug_BLR1.Visible = 0
			debug_BLW2.IsDropped = 1
			debug_BLP2.Visible = 0
			debug_BLR2.Visible = 0
			debug_BLW3.IsDropped = 1
			debug_BLP3.Visible = 0
			debug_BLR3.Visible = 0
			
		Case 1
			debug_BLW1.IsDropped = 0
			debug_BLP1.Visible = 1
			debug_BLR1.Visible = 1
			debug_BLW2.IsDropped = 0
			debug_BLP2.Visible = 1
			debug_BLR2.Visible = 1
			debug_BLW3.IsDropped = 0
			debug_BLP3.Visible = 1
			debug_BLR3.Visible = 1
			
		Case 2
			debug_BLW1.IsDropped = 0
			debug_BLP1.Visible = 1
			debug_BLR1.Visible = 1
			debug_BLW2.IsDropped = 0
			debug_BLP2.Visible = 1
			debug_BLR2.Visible = 1
			debug_BLW3.IsDropped = 1
			debug_BLP3.Visible = 0
			debug_BLR3.Visible = 0
			
		Case 3
			debug_BLW1.IsDropped = 1
			debug_BLP1.Visible = 0
			debug_BLR1.Visible = 0
			debug_BLW2.IsDropped = 1
			debug_BLP2.Visible = 0
			debug_BLR2.Visible = 0
			debug_BLW3.IsDropped = 0
			debug_BLP3.Visible = 1
			debug_BLR3.Visible = 1
	End Select
End Sub

Sub DebugShotTableKeyDownCheck (Keycode)
	'Cycle through Outlane/Centerlane blocking posts
	'-----------------------------------------------
	If Keycode = 3 Then
		BlockerWalls
	End If
	
	If DebugShotMode = 1 Then
		'Capture and launch ball:
		'	Press and hold one of the buttons (W, E, R, T, Y, U, I, P) below to capture ball by flipper.  Release key to shoot ball
		'	To change the test shot angles, press and hold a key and use Flipper keys to adjust the shot angle.
		'--------------------------------------------------------------------------------------------
		If keycode = 17 Then 'W key
			debugKicker.enabled = True
			TestKickerVar = TestKickAngleW
		End If
		If keycode = 18 Then 'E key
			debugKicker.enabled = True
			TestKickerVar = TestKickAngleE
		End If
		If keycode = 19 Then 'R key
			debugKicker.enabled = True
			TestKickerVar = TestKickAngleR
		End If
		If keycode = 21 Then 'Y key
			debugKicker.enabled = True
			TestKickerVar = TestKickAngleY
		End If
		If keycode = 22 Then 'U key
			debugKicker.enabled = True
			TestKickerVar = TestKickAngleU
		End If
		If keycode = 23 Then 'I key
			debugKicker.enabled = True
			TestKickerVar = TestKickAngleI
		End If
		If keycode = 25 Then 'P key
			debugKicker.enabled = True
			TestKickerVar = TestKickAngleP
		End If
		If keycode = 30 Then 'A key
			debugKicker.enabled = True
			TestKickerVar = TestKickAngleA
		End If
		If keycode = 31 Then 'S key
			debugKicker.enabled = True
			TestKickerVar = TestKickAngleS
		End If
		If keycode = 33 Then 'F key
			debugKicker.enabled = True
			TestKickerVar = TestKickAngleF
		End If
		If keycode = 34 Then 'G key
			debugKicker.enabled = True
			TestKickerVar = TestKickAngleG
		End If
		
		If debugKicker.enabled = True Then		'Use Flippers to adjust angle while holding key
			If keycode = LeftFlipperKey Then
				debugKickAim.Visible = True
				TestKickerVar = TestKickerVar - 1
				Debug.print TestKickerVar
			ElseIf keycode = RightFlipperKey Then
				debugKickAim.Visible = True
				TestKickerVar = TestKickerVar + 1
				Debug.print TestKickerVar
			End If
			debugKickAim.ObjRotz = TestKickerVar
		End If
	End If
End Sub


Sub DebugShotTableKeyUpCheck (Keycode)
	' Capture and launch ball:
	' Release to shoot ball. Set up angle and force as needed for each shot.
	'--------------------------------------------------------------------------------------------
	If DebugShotMode = 1 Then
		If keycode = 17 Then 'W key
			TestKickAngleW = TestKickerVar
			debugKicker.kick TestKickAngleW, DebugKickerForce
			debugKicker.enabled = False
		End If
		If keycode = 18 Then 'E key
			TestKickAngleE = TestKickerVar
			debugKicker.kick TestKickAngleE, DebugKickerForce
			debugKicker.enabled = False
		End If
		If keycode = 19 Then 'R key
			TestKickAngleR = TestKickerVar
			debugKicker.kick TestKickAngleR, DebugKickerForce
			debugKicker.enabled = False
		End If
		If keycode = 21 Then 'Y key
			TestKickAngleY = TestKickerVar
			debugKicker.kick TestKickAngleY, DebugKickerForce
			debugKicker.enabled = False
		End If
		If keycode = 22 Then 'U key
			TestKickAngleU = TestKickerVar
			debugKicker.kick TestKickAngleU, DebugKickerForce
			debugKicker.enabled = False
		End If
		If keycode = 23 Then 'I key
			TestKickAngleI = TestKickerVar
			debugKicker.kick TestKickAngleI, DebugKickerForce
			debugKicker.enabled = False
		End If
		If keycode = 25 Then 'P key
			TestKickAngleP = TestKickerVar
			debugKicker.kick TestKickAngleP, DebugKickerForce
			debugKicker.enabled = False
		End If
		If keycode = 30 Then 'A key
			TestKickAngleA = TestKickerVar
			debugKicker.kick TestKickAngleA, DebugKickerForce
			debugKicker.enabled = False
		End If
		If keycode = 31 Then 'S key
			TestKickAngleS = TestKickerVar
			debugKicker.kick TestKickAngleS, DebugKickerForce
			debugKicker.enabled = False
		End If
		If keycode = 33 Then 'F key
			TestKickAngleF = TestKickerVar
			debugKicker.kick TestKickAngleF, DebugKickerForce
			debugKicker.enabled = False
		End If
		If keycode = 34 Then 'G key
			TestKickAngleG = TestKickerVar
			debugKicker.kick TestKickAngleG, DebugKickerForce
			debugKicker.enabled = False
		End If
		
		'		EXAMPLE CODE to set up key to cycle through 3 predefined shots
		'		If keycode = 17 Then	 'Cycle through all left target shots
		'			If TestKickerAngle = -28 then
		'				TestKickerAngle = -24
		'			ElseIf TestKickerAngle = -24 Then
		'				TestKickerAngle = -19
		'			Else
		'				TestKickerAngle = -28
		'			End If
		'			debugKicker.kick TestKickerAngle, DebugKickerForce: debugKicker.enabled = false			 'W key
		'		End If
		
	End If
	
	If (debugKicker.enabled = False And debugKickAim.Visible = True) Then 'Save Angle changes
		debugKickAim.Visible = False
		SaveTestKickAngles
	End If
End Sub

Dim TestKickerAngle, TestKickerAngle2, TestKickerVar, TeskKickKey, TestKickForce
Dim TestKickAngleWDefault, TestKickAngleEDefault, TestKickAngleRDefault, TestKickAngleYDefault, TestKickAngleUDefault, TestKickAngleIDefault
Dim TestKickAnglePDefault, TestKickAngleADefault, TestKickAngleSDefault, TestKickAngleFDefault, TestKickAngleGDefault
Dim TestKickAngleW, TestKickAngleE, TestKickAngleR, TestKickAngleY, TestKickAngleU, TestKickAngleI
Dim TestKickAngleP, TestKickAngleA, TestKickAngleS, TestKickAngleF, TestKickAngleG
TestKickAngleWDefault =  - 27
TestKickAngleEDefault =  - 20
TestKickAngleRDefault =  - 14
TestKickAngleYDefault =  - 8
TestKickAngleUDefault =  - 3
TestKickAngleIDefault = 1
TestKickAnglePDefault = 5
TestKickAngleADefault = 11
TestKickAngleSDefault = 17
TestKickAngleFDefault = 19
TestKickAngleGDefault = 5
If DebugShotMode = 1 Then LoadTestKickAngles

Sub SaveTestKickAngles
	Dim FileObj, OutFile
	Set FileObj = CreateObject("Scripting.FileSystemObject")
	If Not FileObj.FolderExists(UserDirectory) Then Exit Sub
	Set OutFile = FileObj.CreateTextFile(UserDirectory & cGameName & ".txt", True)
	
	OutFile.WriteLine TestKickAngleW
	OutFile.WriteLine TestKickAngleE
	OutFile.WriteLine TestKickAngleR
	OutFile.WriteLine TestKickAngleY
	OutFile.WriteLine TestKickAngleU
	OutFile.WriteLine TestKickAngleI
	OutFile.WriteLine TestKickAngleP
	OutFile.WriteLine TestKickAngleA
	OutFile.WriteLine TestKickAngleS
	OutFile.WriteLine TestKickAngleF
	OutFile.WriteLine TestKickAngleG
	OutFile.Close
	
	Set OutFile = Nothing
	Set FileObj = Nothing
End Sub

Sub LoadTestKickAngles
	Dim FileObj, OutFile, TextStr
	
	Set FileObj = CreateObject("Scripting.FileSystemObject")
	If Not FileObj.FolderExists(UserDirectory) Then
		MsgBox "User directory missing"
		Exit Sub
	End If
	
	If FileObj.FileExists(UserDirectory & cGameName & ".txt") Then
		Set OutFile = FileObj.GetFile(UserDirectory & cGameName & ".txt")
		Set TextStr = OutFile.OpenAsTextStream(1,0)
		If (TextStr.AtEndOfStream = True) Then
			Exit Sub
		End If
		
		TestKickAngleW = TextStr.ReadLine
		TestKickAngleE = TextStr.ReadLine
		TestKickAngleR = TextStr.ReadLine
		TestKickAngleY = TextStr.ReadLine
		TestKickAngleU = TextStr.ReadLine
		TestKickAngleI = TextStr.ReadLine
		TestKickAngleP = TextStr.ReadLine
		TestKickAngleA = TextStr.ReadLine
		TestKickAngleS = TextStr.ReadLine
		TestKickAngleF = TextStr.ReadLine
		TestKickAngleG = TextStr.ReadLine
		TextStr.Close
	Else
		'create file
		TestKickAngleW = TestKickAngleWDefault
		TestKickAngleE = TestKickAngleEDefault
		TestKickAngleR = TestKickAngleRDefault
		TestKickAngleY = TestKickAngleYDefault
		TestKickAngleU = TestKickAngleUDefault
		TestKickAngleI = TestKickAngleIDefault
		TestKickAngleP = TestKickAnglePDefault
		TestKickAngleA = TestKickAngleADefault
		TestKickAngleS = TestKickAngleSDefault
		TestKickAngleF = TestKickAngleFDefault
		TestKickAngleG = TestKickAngleGDefault
		SaveTestKickAngles
	End If
	
	Set OutFile = Nothing
	Set FileObj = Nothing
	
End Sub
'****************************************************************
' End of Section; Debug Shot Tester 3.2
'****************************************************************





'***************************************************************
' 	ZQUE: VPIN WORKSHOP ADVANCED QUEUING SYSTEM - 1.1.1
'***************************************************************
' WHAT IS IT?
' The VPin Workshop Advanced Queuing System allows table authors
' to put sub routine calls in a queue without creating a bunch
' of timers. There are many use cases for this: queuing sequences
' for light shows and DMD scenes, delaying solenoids until the
' DMD is finished playing all its sequences (such as holding a
' ball in a scoop), managing what actions take priority over
' others (e.g. an extra ball sequence is probably more important
' than a small jackpot), and many more.
'
' This system uses Scripting.Dictionary, a single timer, and the
' GameTime global to keep track of everything in the queue.
' This allows for better stability and a virtually unlimited
' number of items in the queue. It also allows for greater
' versatility, like pre-delays, queue delays, priorities, and
' even modifying items in the queue.
'
' The VPin Workshop Queuing System can replace vpmTimer as a
' proper queue system (each item depends on the previous)
' whereas vpmTimer is a collection of virtual timers that run
' in parallel. It also adds on other advanced functionality.
' However, this queue system does not have ROM support out of
' the box like vpmTimer does.
'
' I recommend reading all the comments before you implement the
' queuing system into your table.
'
' WHAT YOU NEED to use the queuing system:
' 1) Put this VBS file in your scripts folder.
' 2) Include this file via Scripting.FileSystemObject, and
'	ExecuteGlobal it.
' 3) Make one or more queues by constructing the vpwQueueManager:
'	Dim queue : Set queue = New vpwQueueManager
' 4) Create (or use) a timer that is always enabled and
'	preferably has an interval of 1 millisecond. Use a
'	higher number for less time precision but less resource
'	use. You only need one timer even if you
'	have multiple queues.
' 5) For each queue you created, call its Tick routine in
'	the timer's *_timer() routine:
'	queue.Tick
' 6) You're done! Refer to the routines in vpwQueueManager to
'	learn how to use the queuing system.
'***************************************************************

'===========================================
' vpwQueueManager
' This class manages a queue of
' vpwQueueItems and executes them.
'===========================================
Class vpwQueueManager
	Public qItems	   ' A dictionary of vpwQueueItems in the queue (do NOT use native Scripting.Dictionary.Add/Remove; use the vpwQueueManager's Add/Remove methods instead!)
	Public preQItems	' A dictionary of vpwQueueItems pending to be added to qItems
	Public debugOn	  ' Null = no debug. String = activate debug by using this unique label for the queue. REQUIRES baldgeek's error logs.
	
	'----------------------------------------------------------
	' vpwQueueManager.qCurrentItem
	' This contains a string of the key currently active / at
	' the top of the queue. An empty string means no items are
	' active right now.
	' This is an important property; it should be monitored
	' in another timer or routine whenever you Add a queue item
	' with a -1 (indefinite) preDelay or postDelay. Then, for
	' preDelay, ExecuteCurrentItem should be called to run the
	' queue item. And for postDelay, DoNextItem should be
	' called to move to the next item in the queue.
	'
	' For example, let's say you add a queue item with the
	' key "kickTheBall" and an indefinite preDelay. You want
	' to wait until another timer fires before this queue item
	' executes and kicks the ball out of a scoop. In the other
	' timer, you will monitor qCurrentItem. Once it equals
	' "kickTheBall", call ExecuteCurrentItem, which will run
	' the queue item and presumably kick out the ball.
	'
	' WARNING!: If you do not properly execute one of these
	' callback routines on an indefinite delayed item, then
	' the queue will effectively freeze / stop until you do.
	'---------------------------------------------------------
	Public qCurrentItem
	
	Public preDelayTime	 ' The GameTime the preDelay for the qCurrentItem was started
	Public postDelayTime	' The GameTime the postDelay for the qCurrentItem was started
	
	Private onQueueEmpty	' A string or object to be called every time the queue empties (use the QueueEmpty property to get/set this)
	Private queueWasEmpty   ' Boolean to determine if the queue was already empty when firing DoNextItem
	
	Private Sub Class_Initialize
		Set qItems = CreateObject("Scripting.Dictionary")
		Set preQItems = CreateObject("Scripting.Dictionary")
		qCurrentItem = ""
		onQueueEmpty = ""
		queueWasEmpty = True
		debugOn = Null
	End Sub
	
	'----------------------------------------------------------
	' vpwQueueManager.Tick
	' This is where all the magic happens! Call this method in
	' your timer's _timer routine to check the queue and
	' execute the necessary methods. We do not iterate over
	' every item in the queue here, which allows for superior
	' performance even if you have hundreds of items in the
	' queue.
	'----------------------------------------------------------
	Public Sub Tick()
		Dim item
		If qItems.Count > 0 Then ' Don't waste precious resources if we have nothing in the queue
			' If no items are active, or the currently active item no longer exists, move to the next item in the queue.
			' (This is also a failsafe to ensure the queue continues to work even if an item gets manually deleted from the dictionary).
			If qCurrentItem = "" Or Not qItems.Exists(qCurrentItem) Then
				DoNextItem
			Else ' We are good; do stuff as normal
				Set item = qItems.item(qCurrentItem)
				
				If item.Executed Then
					' If the current item was executed and the post delay passed, go to the next item in the queue
					If item.postDelay >= 0 And GameTime >= (postDelayTime + item.postDelay) Then
						DebugLog qCurrentItem & " - postDelay of " & item.postDelay & " passed."
						DoNextItem
					End If
				Else
					' If the current item expires before it can be executed, go to the next item in the queue
					If item.timeToLive > 0 And GameTime >= (item.queuedOn + item.timeToLive) Then
						DebugLog qCurrentItem & " - expired (Time To live). Moving To the Next queue item."
						DoNextItem
					End If
					
					' If the current item was not executed yet and the pre delay passed, then execute it
					If item.preDelay >= 0 And GameTime >= (preDelayTime + item.preDelay) Then
						DebugLog qCurrentItem & " - preDelay of " & item.preDelay & " passed. Executing callback."
						item.Execute
						preDelayTime = 0
						postDelayTime = GameTime
					End If
				End If
			End If
		End If
		
		' Loop through each item in the pre-queue to find any that is ready to be added
		If preQItems.Count > 0 Then
			Dim k, key
			k = preQItems.Keys
			For Each key In k
				Set item = preQItems.Item(key)
				
				' If a queue item was pre-queued and is ready to be considered as actually in the queue, add it
				If GameTime >= (item.queuedOn + item.preQueueDelay) Then
					DebugLog key & " (preQueue) - preQueueDelay of " & item.preQueueDelay & " passed. Item added To the main queue."
					preQItems.Remove key
					item.preQueueDelay = 0
					item.queuedOn = GameTime
					qItems.Add key, item
					queueWasEmpty = False
				End If
			Next
		End If
	End Sub
	
	'----------------------------------------------------------
	' vpwQueueManager.DoNextItem
	' Goes to the next item in the queue and deletes the
	' currently active one.
	'----------------------------------------------------------
	Public Sub DoNextItem()
		If Not qCurrentItem = "" Then
			If qItems.Exists(qCurrentItem) Then qItems.Remove qCurrentItem ' Remove the current item from the queue if it still exists
			qCurrentItem = ""
		End If
		
		If qItems.Count > 0 Then
			Dim k, key
			Dim nextItem
			Dim nextItemPriority
			Dim nextItemTimeToLive
			Dim nextItemQueuedOn
			Dim item
			nextItemPriority = 0
			nextItem = ""
			
			' Find which item needs to run next based on priority first, queue order second (ignore items with an active preQueueDelay)
			k = qItems.Keys
			For Each key In k
				Set item = qItems.Item(key)
				
				If item.preQueueDelay <= 0 And item.priority > nextItemPriority Then
					nextItem = key
					nextItemPriority = item.priority
					nextItemTimeToLive = item.timeToLive
					nextItemQueuedOn = item.queuedOn
				End If
			Next
			
			If qItems.Exists(nextItem) Then
				DebugLog "DoNextItem - checking " & nextItem & " (priority " & nextItemPriority & ")"
				
				' Make sure the item is not expired. If it is, remove it and re-call doNextItem
				If nextItemTimeToLive > 0 And GameTime >= (nextItemQueuedOn + nextItemTimeToLive) Then
					DebugLog "DoNextItem - " & nextItem & " expired (Time To live). Removing And going To the Next item."
					qItems.Remove nextItem
					DoNextItem
					Exit Sub
				End If
				
				' Set item as current / active, and execute if it has no pre-delay (otherwise Tick will take care of pre-delay)
				qCurrentItem = nextItem
				Set item = qItems.Item(nextItem)
				If item.preDelay = 0 Then
					DebugLog "DoNextItem - " & nextItem & " Now active. It has no preDelay, so executing callback immediately."
					item.Execute
					preDelayTime = 0
					postDelayTime = GameTime
				Else
					DebugLog "DoNextItem - " & nextItem & " Now active. Waiting For a preDelay of " & item.preDelay & " before executing."
					preDelayTime = GameTime
					postDelayTime = 0
				End If
			End If
		ElseIf queueWasEmpty = False Then
			DebugLog "DoNextItem - Queue Is Now Empty; executing queueEmpty callback."
			CallQueueEmpty() ' Call QueueEmpty if this was the last item in the queue
		End If
	End Sub
	
	'----------------------------------------------------------
	' vpwQueueManager.ExecuteCurrentItem
	' Helper routine that can be used when the current item is
	' on an indefinite preDelay. Call this when you are ready
	' for that item to execute.
	'----------------------------------------------------------
	Public Sub ExecuteCurrentItem()
		If Not qCurrentItem = "" And qItems.Exists(qCurrentItem) Then
			DebugLog "ExecuteCurrentItem - Executing the callback For " & qCurrentItem & "."
			Dim item
			Set item = qItems.Item(qCurrentItem)
			item.Execute
			preDelayTime = 0
			postDelayTime = GameTime
		End If
	End Sub
	
	'----------------------------------------------------------
	' vpwQueueManager.Add
	' REQUIRES Class vpwQueueItem
	'
	' Add an item to the queue.
	'
	' PARAMETERS:
	'
	' key (string) - Unique name for this queue item
	' (warning: Specifying a key that already exists will
	'  overwrite the item in the queue)
	'
	' qCallback (object|string) - An object to be called,
	' or string to be executed globally, when this queue item
	' runs. I highly recommend making sub routines for groups
	' of things that should be executed by the queue so that
	' your qCallback string does not get long, and you can
	' easily organize your callbacks. Also, use double
	' double-quotes when the call itself has quotes in it
	' (VBScript escaping).
	' Example: "playsound ""Plunger"""
	'
	' priority (number) - Items in the queue will be executed
	' in order from highest priority to lowest. Items with the
	' same priority will be executed in order according to
	' when they were added to the queue. Use any number
	' greater than 0. My recommendation is to make a plan for
	' your table on how you will prioritize various types of
	' queue items and what priority number each type should
	' have. Also, you should reserve priority 1 (lowest) to
	' items which should wait until everything else in the
	' queue is done (such as ejecting a ball from a scoop).
	'
	' preQueueDelay (number) - The number of
	' milliseconds before the queue actually considers this
	' item as "in the queue" (pretend you started a timer to
	' add this item into the queue after this delay; this
	' logically works in a similar way; the only difference is
	' timeToLive is still considered even when an item is
	' pre-queued.) Set to 0 to add to the queue immediately.
	' NOTE: this should be less than timeToLive.
	'
	' preDelay (number) - The number of milliseconds before
	' the qCallback executes once this item is active (top)
	' in the queue. Set this to 0 to immediately execute the
	' qCallback when this item becomes active.
	' Set this to -1 to have an indefinite delay until
	' vpwQueueManager.ExecuteCurrentItem is called (see the
	' comment for qCurrentItem for more information).
	' NOTE: this should be less than timeToLive. And, if
	' timeToLive runs out before preDelay runs out, the item
	' will be removed and will not execute.
	'
	' postDelay (number) - After the qCallback executes, the
	' number of milliseconds before moving on to the next item
	' in the queue. Set this to -1 to have an indefinite delay
	' until vpwQueueManager.DoNextItem is called (see the
	' comment for qCurrentItem for more information).
	'
	' timeToLive (number) - After this item is added to the
	' queue, the number of milliseconds before this queue item
	' expires / is removed if the qCallback is not executed by
	' then. Set to 0 to never expire. NOTE: If not 0, this should
	' be greater than preDelay + preQueueDelay or the item will
	' expire before the qCallback is executed.
	' Example use case: Maybe a player scored a jackpot, but
	' it would be awkward / irrelevant to play that jackpot
	' sequence if it hasn't played after a few seconds (e.g.
	' other items in the queue took priority).
	'
	' executeNow (boolean) - Specify true if this item
	' should interrupt the queue and run immediately. This
	' will only happen, however, if the currently active item
	' has a priority less than or equal to the item you are
	' adding. Note this does not bypass preQueueDelay nor
	' preDelay if set.
	' Example: If a player scores an extra ball, you might
	' want that to interrupt everything else going on as it
	' is an important milestone.
	'----------------------------------------------------------
	Public Sub Add(key, qCallback, priority, preQueueDelay, preDelay, postDelay, timeToLive, executeNow)
		DebugLog "Added " & key
		
		' Remove duplicate if it exists
		If preQueueDelay <= 0 And qItems.Exists(key) Then
			DebugLog key & " (Add) - Already exists In the queue. Replacing With the new one."
			qItems.Remove key
			If qCurrentItem = key Then qCurrentItem = "" ' Prevent infinite loops if this queue item has no preDelay and re-adds itself via the callback
		End If
		If preQueueDelay > 0 And preQItems.Exists(key) Then
			preQItems.Remove key
		End If
		
		' Construct the item class
		Dim newClass
		Set newClass = New vpwQueueItem
		With newClass
			.Callback = qCallback
			.priority = priority
			.preQueueDelay = preQueueDelay
			.preDelay = preDelay
			.postDelay = postDelay
			.timeToLive = timeToLive
		End With
		
		' Determine execution stuff if this item does not have a pre-queue delay
		If preQueueDelay <= 0 Then
			If executeNow = True Then
				' Make sure this item does not immediately execute if the current item has a higher priority
				If Not qCurrentItem = "" And qItems.Exists(qCurrentItem) Then
					Dim item
					Set item = qItems.Item(qCurrentItem)
					If item.priority <= priority Then
						DebugLog key & " (Add) - Execute Now was Set To True And this item's priority (" & priority & ") Is >= the active item's priority (" & item.priority & " from " & qCurrentItem & "). Making it the current active queue item."
						qItems.Remove qCurrentItem ' TODO: Do we really want to remove an item if it has not executed yet (preDelay)?
						qCurrentItem = key
						If preDelay = 0 Then
							DebugLog key & " (Add) - No pre-delay. Executing the callback immediately."
							newClass.Execute
							preDelayTime = 0
							postDelayTime = GameTime
						Else
							DebugLog key & " (Add) - Waiting For a pre-delay of " & preDelay & " before executing the callback."
							preDelayTime = GameTime
							postDelayTime = 0
						End If
					Else
						DebugLog key & " (Add) - Execute Now was Set To True, but this item's priority (" & priority & ") Is Not >= the active item's priority (" & item.priority & " from " & qCurrentItem & "). This item will Not be executed Now And will be added To the queue normally."
					End If
				Else
					DebugLog key & " (Add) - Execute Now was Set To True And no item was active In the queue. Making it the current active queue item."
					qCurrentItem = key
					If preDelay = 0 Then
						DebugLog key & " (Add) - No pre-delay. Executing the callback immediately."
						newClass.Execute
						preDelayTime = 0
						postDelayTime = GameTime
					Else
						DebugLog key & " (Add) - Waiting For a pre-delay of " & preDelay & " before executing the callback."
						preDelayTime = GameTime
						postDelayTime = 0
					End If
				End If
			ElseIf qCurrentItem = key Then
				DebugLog key & " (Add) - An item With the same key Is currently the active queue item. Making this item the active one Now."
				If preDelay = 0 Then
					DebugLog key & " (Add) - No pre-delay. Executing the callback immediately."
					newClass.Execute
					preDelayTime = 0
					postDelayTime = GameTime
				Else
					DebugLog key & " (Add) - Waiting For a pre-delay of " & preDelay & " before executing the callback."
					preDelayTime = GameTime
					postDelayTime = 0
				End If
			Else
				DebugLog key & " (Add) - Execute Now was False. This item was added To the queue."
			End If
			qItems.Add key, newClass
			queueWasEmpty = False
		Else
			DebugLog key & " (Add) - Not actually added To the queue yet. It has a pre-queue delay of " & preQueueDelay
			preQItems.Add key, newClass
		End If
	End Sub
	
	'----------------------------------------------------------
	' vpwQueueManager.Remove
	'
	' Removes an item from the queue. It is better to use this
	' than to remove the item from qItems directly as this sub
	' will also call DoNextItem to advance the queue if
	' the item removed was the active item.
	' NOTE: This only removes items from qItems; to remove
	' an item from preQItems, use the standard
	' Scripting.Dictionary Remove method.
	'
	' PARAMETERS:
	'
	' key (string) - Unique name of the queue item to remove.
	'----------------------------------------------------------
	Public Sub Remove(key)
		If qItems.Exists(key) Then
			DebugLog key & " (Remove)"
			qItems.Remove key
			If qCurrentItem = key Or qCurrentItem = "" Then DoNextItem ' Ensure the queue does not get stuck
		End If
	End Sub
	
	'----------------------------------------------------------
	' vpwQueueManager.RemoveAll
	'
	' Removes all items from the queue / clears the queue.
	' It is better to call this sub than to remove all items
	' from qItems directly because this sub cleans up the queue
	' to ensure it continues to work properly.
	'
	' PARAMETERS:
	'
	' preQueue (boolean) - Also clear the pre-queue.
	'----------------------------------------------------------
	Public Sub RemoveAll(preQueue)
		DebugLog "Queue was emptied via RemoveAll."
		
		' Loop through each item in the queue and remove it
		Dim k, key
		k = qItems.Keys
		For Each key In k
			qItems.Remove key
		Next
		qCurrentItem = ""
		
		If queueWasEmpty = False Then CallQueueEmpty() ' Queue is now empty, so call our callback if applicable
		
		If preQueue Then
			k = preQItems.Keys
			For Each key In k
				preQItems.Remove key
			Next
		End If
	End Sub
	
	'----------------------------------------------------------
	' Get vpwQueueManager.QueueEmpty
	' Get the current callback for when the queue is empty.
	'----------------------------------------------------------
	Public Property Get QueueEmpty()
		If IsObject(onQueueEmpty) Then
			Set QueueEmpty = onQueueEmpty
		Else
			QueueEmpty = onQueueEmpty
		End If
	End Property
	
	'----------------------------------------------------------
	' Let vpwQueueManager.QueueEmpty
	' Set the callback to call every time the queue empties.
	' This could be useful for setting a sub routine to be
	' called each time the queue empties for doing things such
	' as ejecting balls from scoops. Unlike using the Add
	' method, this callback is immune from getting removed by
	' higher priority items in the queue and will be called
	' every time the queue is emptied, not just once.
	'
	' PARAMETERS:
	'
	' callback (object|string) - The callback to call every
	' time the queue empties.
	'----------------------------------------------------------
	Public Property Let QueueEmpty(callback)
		If IsObject(callback) Then
			Set onQueueEmpty = callback
		ElseIf VarType(callback) = vbString Then
			onQueueEmpty = callback
		End If
	End Property
	
	'----------------------------------------------------------
	' Get vpwQueueManager.CallQueueEmpty
	' Private method that actually calls the QueueEmpty
	' callback.
	'----------------------------------------------------------
	Private Sub CallQueueEmpty()
		If queueWasEmpty = True Then Exit Sub
		
		If IsObject(onQueueEmpty) Then
			Call onQueueEmpty(0)
		ElseIf VarType(onQueueEmpty) = vbString Then
			If onQueueEmpty > "" Then ExecuteGlobal onQueueEmpty
		End If
		
		queueWasEmpty = True
	End Sub
	
	'----------------------------------------------------------
	' DebugLog
	' Log something if debugOn is not null.
	' REQUIRES / uses the WriteToLog sub from Baldgeek's
	' error log library.
	'----------------------------------------------------------
	Private Sub DebugLog(message)
		If Not IsNull(debugOn) Then
			WriteToLog "VPW Queue " & debugOn, message
		End If
	End Sub
End Class

'===========================================
' vpwQueueItem
' Represents a single item for the queue
' system. Do NOT use this class directly.
' Instead, use the vpwQueueManager.Add
' routine.

' You can, however, access an individual
' item in the queue via
' vpwQueueManager.qItems and then modify
' its properties while it is still in the
' queue.
'===========================================
Class vpwQueueItem
	Public priority		 ' The item's set priority
	Public timeToLive	   ' The item's set timeToLive milliseconds requested
	Public preQueueDelay	' The item's pre-queue milliseconds requested
	Public preDelay		 ' The item's pre delay milliseconds requested
	Public postDelay		' The item's post delay milliseconds requested
	Private qCallback	   ' The item's callback object or string (use the Callback property on the class to get/set it)
	
	Public executed		 ' Whether or not this item's qCallback was executed yet
	Public queuedOn		 ' The game time this item was added to the queue
	Public executedOn	   ' The game time this item was executed
	
	Private Sub Class_Initialize
		' Defaults
		priority = 0
		timeToLive = 0
		preQueueDelay = 0
		preDelay = 0
		postDelay = 0
		qCallback = ""
		queuedOn = GameTime
		executedOn = 0
	End Sub
	
	'----------------------------------------------------------
	' vpwQueueItem.Execute
	' Executes the qCallback on this item if it was not yet
	' already executed.
	'----------------------------------------------------------
	Public Sub Execute()
		If executed Then Exit Sub ' Do not allow an item's qCallback to ever Execute more than one time
		
		' Execute qCallback
		If IsObject(qCallback) Then
			Call qCallback(0)
		ElseIf VarType(qCallback) = vbString Then
			If qCallback > "" Then ExecuteGlobal qCallback
		End If
		
		executedOn = GameTime
		executed = True
	End Sub
	
	Public Property Get Callback()
		If IsObject(qCallback) Then
			Set Callback = qCallback
		Else
			Callback = qCallback
		End If
	End Property
	
	Public Property Let Callback(cb)
		If IsObject(cb) Then
			Set qCallback = cb
		ElseIf VarType(cb) = vbString Then
			qCallback = cb
		End If
	End Property
End Class


'*******************************************
' Routine called each time the queue is
' emptied.
'*******************************************
Sub QueueEmptyRoutine()
	ShowScene flexScenes(0), FlexDMD_RenderMode_DMD_RGB, 1 'Return FlexDMD back to score board
	
	' There is a ball waiting to be ejected from the kicker
	If ballInKicker1 = True Then
		' Prepare to eject the ball
		Kicker1.timerenabled = True
		
		' Warn the player with flashers the ball is about to come out
		Flash1 True
		vpmTimer.AddTimer 500,"Flash1 False'"
		Flash2 True
		vpmTimer.AddTimer 500,"Flash2 False'"
		
		' Reset the drop targets in this example
		SolDTBank123 1
		
		ballInKicker1 = False 'Set this to false now so that this does not get triggered a second time
	End If
End Sub

'*******************************************
' Bonus X example
'*******************************************

Sub sw6_Hit()
	HCF_Lane 1
	l6.state = 1
	BonusX(0) = True
	CheckBonusX
End Sub

Sub sw7_Hit()
	HCF_Lane 2
	l7.state = 1
	BonusX(1) = True
	CheckBonusX
End Sub

Sub sw8_Hit()
	HCF_Lane 3
	l8.state = 1
	BonusX(2) = True
	CheckBonusX
End Sub

Sub sw9_Hit()
	l9.state = 1
	BonusX(3) = True
	CheckBonusX
End Sub

Sub CheckBonusX
	If BonusX(0) = True And BonusX(1) = True And BonusX(2) = True And BonusX(3) = True Then
		Dim i
		For i = 0 To 4
			BonusX(i) = False
			AllLamps(i + 6).state = 0
		Next
		queue.Add "flexBonusX", "ShowScene flexScenes(2), FlexDMD_RenderMode_DMD_RGB, 3", 2, 0, 0, 5000, 0, False
	End If
End Sub


'***************************************************************
'***  END VPIN WORKSHOP ADVANCED QUEUING SYSTEM
'***************************************************************







'*****************************************************************************************************************************************
'  	ZLOG: ERROR LOGS by baldgeek
'*****************************************************************************************************************************************

' Log File Usage:
'   WriteToLog "Label 1", "Message 1 "
'   WriteToLog "Label 2", "Message 2 "

Class DebugLogFile
	Private Filename
	Private TxtFileStream
	
	Private Function LZ(ByVal Number, ByVal Places)
		Dim Zeros
		Zeros = String(CInt(Places), "0")
		LZ = Right(Zeros & CStr(Number), Places)
	End Function
	
	Private Function GetTimeStamp
		Dim CurrTime, Elapsed, MilliSecs
		CurrTime = Now()
		Elapsed = Timer()
		MilliSecs = Int((Elapsed - Int(Elapsed)) * 1000)
		GetTimeStamp = _
		LZ(Year(CurrTime),   4) & "-" _
		& LZ(Month(CurrTime),  2) & "-" _
		& LZ(Day(CurrTime),	2) & " " _
		& LZ(Hour(CurrTime),   2) & ":" _
		& LZ(Minute(CurrTime), 2) & ":" _
		& LZ(Second(CurrTime), 2) & ":" _
		& LZ(MilliSecs, 4)
	End Function
	
	' *** Debug.Print the time with milliseconds, and a message of your choice
	Public Sub WriteToLog(label, message, code)
		Dim FormattedMsg, Timestamp
		'   Filename = UserDirectory + "\" + cGameName + "_debug_log.txt"
		Filename = cGameName + "_debug_log.txt"
		
		Set TxtFileStream = CreateObject("Scripting.FileSystemObject").OpenTextFile(Filename, code, True)
		Timestamp = GetTimeStamp
		FormattedMsg = GetTimeStamp + " : " + label + " : " + message
		TxtFileStream.WriteLine FormattedMsg
		TxtFileStream.Close
		Debug.print label & " : " & message
	End Sub
End Class

Sub WriteToLog(label, message)
	If KeepLogs Then
		Dim LogFileObj
		Set LogFileObj = New DebugLogFile
		LogFileObj.WriteToLog label, message, 8
	End If
End Sub

Sub NewLog()
	If KeepLogs Then
		Dim LogFileObj
		Set LogFileObj = New DebugLogFile
		LogFileObj.WriteToLog "NEW Log", " ", 2
	End If
End Sub

'*****************************************************************************************************************************************
'***  END ERROR LOGS by baldgeek
'*****************************************************************************************************************************************






'**********************************************************************************************************
' 	ZCRD:  Instruction Card Zoom
'**********************************************************************************************************

Dim CardCounter, ScoreCard

Sub CardTimer_Timer
	If scorecard = 1 Then
		CardCounter = CardCounter + 2
		If CardCounter > 50 Then CardCounter = 50
	Else
		CardCounter = CardCounter - 4
		If CardCounter < 0 Then CardCounter = 0
	End If
	InstructionCard.transX = CardCounter * 6
	InstructionCard.transY = CardCounter * 6
	InstructionCard.transZ =  - cardcounter * 2
	'   InstructionCard.objRotX = -cardcounter/2
	InstructionCard.size_x = 1 + CardCounter / 25
	InstructionCard.size_y = 1 + CardCounter / 25
	If CardCounter = 0 Then
		CardTimer.Enabled = False
		InstructionCard.visible = 0
	Else
		InstructionCard.visible = 1
	End If
End Sub

'**********************************************************************************************************
'***  Instruction Card Zoom
'**********************************************************************************************************






'*******************************************
' 	ZVRR: VR Room / VR Cabinet
'*******************************************

Dim VRThings
If VRRoom <> 0 Then
	'	DMDPlayfield.dmd=False
	DMDPlayfield.visible = False
	'	DMDbackbox.DMD=True
	DMDbackbox.visible = True  ' flasher dmd
	If VRRoom = 1 Then
		For Each VRThings In VR_Cab
			VRThings.visible = 1
		Next
	End If
	If VRRoom = 2 Then
		For Each VRThings In VR_Cab
			VRThings.visible = 0
		Next
		PinCab_Backglass.visible = 1
	End If
Else
	If FlexONPlayfield Then
		'   DMDPlayfield.dmd=True
		DMDPlayfield.visible = True
	End If
	For Each VRThings In VR_Cab
		VRThings.visible = 0
	Next
End If

Dim HCDLast(130)                 ' (0.1.3) DOF's last sent states (hc_rules.vbs, HCD): declared first, as HC_BelaySet calls HCD at load
'*******************************************
'	ZHCG: High Camp whitebox: terrace flippers, saucers, test rig
'*******************************************
' HC_TEST: 0 play, 1 demo (start, plunge, a simple flipper bot), 2 shot fan off the lower flippers,
' 3 shot fan off the terrace flippers, 4 soak of the pop bumpers (balls dropped down the lanes and shot in from
' below), 5 the belay lines and the lip post, 6 the rest map (trap finder), 7 the wind disc, 8 the saucers' kick-outs,
' 9 the rules (one scripted game), 10 the lean test, 11 the launch and the pocket under the Icefall, 12 the four ROPE targets,
' 13 the loop, 14 the rain on the terrace (M21: how easily its flippers keep a ball), 15 the crevasse (M22), 16 three
' balls in the crevasse at once (M22), 17 the Icefall's feed to the right terrace bat (M22). The rig logs lines starting "hc." and ends with "hc.test.done".
Const HC_TEST = 0
Const HC_TEST_START_MS = 6000
Const HC_DEMO_MS = 70000
Const HC_FAN_N = 26            ' flip marks a flipper in the fan tests
Const HC_FAN_STEP = 3          ' (their spacing along the bat; a finer fan: --const HC_FAN_N=52 --const HC_FAN_STEP=1.5)
Const HC_LAUNCH_H0 = 120        ' the launch test's holds: from H0, DH apart (a fine scan: --const HC_LAUNCH_H0=360 --const HC_LAUNCH_DH=15)
Const HC_LAUNCH_DH = 60
Const HC_LAUNCH_V0 = 0          ' >0: the launch test sends the ball off the plunger's tip at V0, V0+DV, ... instead of plunging (0.1.2:
Const HC_LAUNCH_DV = 10         ' a cabinet's plunger or a gamepad's stick drives this mechanical plunger harder than the button's full pull)
Const HC_TRACK_MS = 30         ' the launch track's spacing (finer, with each sample's velocity: --const HC_TRACK_MS=5)
Const HC_FAN_PITCH_DOWN = 0    ' 1: the terrace fan with the three Pitches down (M23: which flips reach the summit up its ramp)
Const HC_FAN_PATH = 0          ' 1: each trial's path is logged too (hc.fanpath), every 20 ms after the flip
Const HC_FAN_FROM = 0          ' > 0: the left flipper only, its marks from here (the tip-end fan: --const HC_FAN_FROM=352)
Const HC_COULOIR_OPEN = 0      ' 1: the Couloir's gate and the launch gate held open, 2: Camp I's saucer shut as well (shot fans: is the Couloir an orbit?)
Const HC_SOAK_N = 60           ' balls in the pop bumper soak
Const HC_O2_TEST = 0           ' 1: the rules test visits Base Camp twice after Camp I, then lets the oxygen run out on the final ascent (M15)
Dim HCO2Visits : HCO2Visits = 0
Dim HCO2Before : HCO2Before = 0       ' (M24) the oxygen before a visit to Base Camp, in the scripted game
Dim HCO2Lost, HCO2Summit : HCO2Lost = 0 : HCO2Summit = False
Const HC_SEARCH_TEST = 0       ' 1: (M17) on the way down only two are carried home; the rest fall and are lost: the search party
Dim HCCarried, HCO2Falls, HCO2Home : HCCarried = 0 : HCO2Falls = -1 : HCO2Home = 0
Const HC_TURNBACK_TEST = 0     ' (M19) after the second expedition's turn-back: 1 carry everyone home (the safe party), 2 carry one
                               ' (the search, then the safe party). 0: nothing touched, as before
Dim HCCarryMax : If HC_SEARCH_TEST = 1 Then HCCarryMax = 2 Else HCCarryMax = 99     ' balls carried home on a descent
Dim HCAfterParty : HCAfterParty = 7      ' the step after a party (or a descent without one)
Dim HCTBDone : HCTBDone = False
Dim HCO2Party : HCO2Party = 0

Dim HCHeld : Set HCHeld = Nothing     ' the saucer holding a ball the rig is following
Dim HCLast : HCLast = ""

' (M22, after the owner's first game on the Frame: every Icefall shot fell off the terrace 1.1 to 1.7 s after the
' Icefall's top, as a ball does that the right bat never moved for. Each press and release of a terrace bat within
' 2.5 s of a ball topping the Icefall is logged with its time after the top, and the rules log at the top whether the
' right bat was up: a game's log then shows what the player did with the feed.)
Dim HCTRDown : HCTRDown = False
Sub HC_Flip(side, enabled)
	HCD 101 + side, enabled           ' (0.1.3: DOF, both levels' flippers)
	If side = 0 Then
		' (0.1.2) Never a one-line If with a call of no arguments just before Else: Microsoft's VBScript, which
		' VPX uses on Windows, refuses to compile one (Wine's, VPX standalone's, takes it). check_script.py refuses it.
		If enabled Then
			TLFlipper.RotateToEnd
		Else
			TLFlipper.RotateToStart
		End If
		If enabled Then HC_CrevFlip          ' (M22) the bat in the crevasse: one swing a press
	Else
		If enabled Then
			TRFlipper.RotateToEnd
		Else
			TRFlipper.RotateToStart
		End If
		HCTRDown = enabled
	End If
	If HCRGame Then
		If GameTime - HCRIceAt < 2500 Then Debug.Print "hc.terrace bat side=" & side & " down=" & enabled & " after_top=" & (GameTime - HCRIceAt)
	End If
End Sub

Sub HC_Saucer(k, tag, ms)
	HCLast = tag
	Debug.Print "hc.saucer " & tag & " t=" & GameTime
	Set HCHeld = k
	k.TimerInterval = ms
	k.TimerEnabled = True
	' (the kit's SoundSaucerLock, at the saucer and not at ActiveBall: see HC_Lean)
	PlaySoundAtLevelStatic "Saucer_Enter_" & Int(Rnd * 2) + 1, SaucerLockSoundLevel, k
End Sub

Sub HC_Kick(ByVal k, angle, force)   ' ByVal: k may be HCHeld itself, which this sub clears
	k.TimerEnabled = False
	Set HCHeld = Nothing
	k.Kick angle, force
	SoundSaucerKick 1, k
	HCD_Kick k                         ' (0.1.3: DOF)
End Sub

' Angles: 0 is up the table, clockwise.
' While a game is on (HCRGame) the rules decide what a saucer does with its ball; otherwise it just passes it on.
' Camp I (M14): Base Camp's old hole behind its windbreak, at (440, 1100). When the rules make the camp they keep its
' ball (HCR_Camp stops its timer) and raise its tent over it (Camp1Tent, a wall; hc_camps.vbs raises the model with
' it). HC_Camp1Out lets the climber go: the tent goes down, and the hole kicks the ball out once it is clear.
' Until M13 Camp I was a saucer at the Couloir's foot, where Base Camp now is.
Sub Kicker1_Hit
	HC_Saucer Kicker1, "camp1", 900
	If HCRGame Then HCR_Camp 1
End Sub
Sub Kicker1_Timer : HC_Kick Kicker1, 194, 12 : End Sub     ' to the middle of the left flipper's bat (Base Camp's kick until M13)
Sub HC_Camp1Out
	Debug.Print "hc.camp1 out t=" & GameTime
	Camp1Tent.IsDropped = True
	vpmTimer.AddTimer 800, "HC_Kick Kicker1, 194, 12 '"     ' (the tent's model takes 0.7 s down: HCC_FALL)
End Sub
Camp1Tent.IsDropped = True
' (M22) The crevasse. Until M22 a ball shot into its mouth was hoisted to the terrace once the ladder was fixed, and a
' ball that fell off the terrace into the pit came back up the mouth. The owner, 2026-11-16: "I want to develop a
' crevasse lower level when you fall off the upper level. Take out the ladder from there and the option to get up that
' way and instead have the ball fall into the crevasse. Make a place for a small dual table that you have to escape
' from by making a shot and if you don't it uses one of your ropes ... If no rope it drains ... a timed shot with a
' single flipper as it falls down through the crevasse, it should be a narrow corridor the ball goes through, like a
' crevasse". And on the first build: "The primary pit shouldn't take up quite so much width ... keeps most of the
' raised map but still shows a narrow crevasse with a save opportunity in it".
' The lower level lies under the playfield (layout_hc.py CREV_FL): one narrow crack leaning down and to the left from
' under the prow, and a bat across its foot. The way in is the pit under the terrace's lip, behind the prow and its
' bridge of snow (until M24 the mouth too, a hole in the table before the bridge. The owner, 2026-11-19: "we shouldn't
' have the ability to fall into the crevasse from the table, just make target we can hit that will cause things in and
' around it to shake a bit": that is the wall CrevTarget on the prow's front, a block of ice to look at). The pit sets the
' ball down in CrevIn, in the dark at the crack's top, which lets it go: it runs down into sight and comes to rest
' against the plug, a block of snow wedged across the crack (CrevPlug, a wall that drops). The plug holds
' HC_CREV_PLUG_MS after the ball lies still (and up to HC_CREV_PLUG_VAR more: the fall is timed by the eye, not by
' counting), then gives way: down the crack from rest, 0.55 s, onto the bat's outer half, off its tip.
'   out    a swing as it lands (or while it slides to the tip) sends it back up the crack to CrevIn: the ball comes up
'          into the pit and is thrown up out of it, over the prow and down the table (HC_PitPop; until M24 it came up
'          the mouth, whose up-kicker popped it down the table)
'   down   off the tip, down the lower crack and under the near rim to CrevDeep: the rules haul it up on a rope
'          (HC_CrevHaul: it comes up the pit too, unseen on its way) or, with no rope, let it go (HC_CrevLose: under
'          the apron to the trough)
' The bat is the left flipper button's. It swings once for each press and falls back by itself (HC_CREV_PULSE_MS): a
' bat that could be held up would need no timing. And a ball on its way down gets one swing (HC_CREV_ONE): from the
' moment the plug gives way until it is out or at the bottom the bat swings at the first press and at no
' other. (With a swing every 450 ms allowed, a button hammered from the ball's release got 4 balls of 8 out; a swing
' timed to the landing gets it out from 40 ms before the ball lands to 80 ms after.)
Const HC_CREV_FL = -90           ' the lower level's floor (layout_hc.py CREV_FL)
Const HC_PIT_FRONT_Y = 894       ' the pit's front wall (layout_hc.py PIT_FRONT; 866 until M24)
' the throw out of the pit (M24): its direction (0 up the table, clockwise), its speed, how steeply up (radians), and
' how far back from the pit's middle, toward the cliff, the ball is thrown from. It must be over the prow's snow (to
' 86 high) from where its leading edge meets the front wall until its trailing edge is past the cornice, 114 on. A
' ball in the air falls 1.88 a tick of 10 ms, each tick (a first throw of 13 straight up rose 45): thrown at 20.5 up
' and 7.6 forward it tops out about 137 high over the prow and comes down on the table some 90 beyond it.
Const HC_PIT_POP_A = 184
Const HC_PIT_POP_V = 21.9
Const HC_PIT_POP_INCL = 1.216
Const HC_PIT_POP_BACK = 26
Const HC_CREV_PULSE_MS = 130     ' the bat's swing
Const HC_CREV_REST_MS = 450      ' from one swing to the next
Const HC_CREV_ONE = 1            ' 1: a ball on its way down the crack gets one swing of the bat, no more (0: as many as the rest allows)
Dim HCCrevArmed, HCCrevUsed : HCCrevArmed = False : HCCrevUsed = False
Const HC_CREV_IN_A = 201         ' CrevIn lets the ball go down the crack's own line (0 up the table, clockwise: layout_hc.py CREV_LEAN),
Const HC_CREV_IN_V = 2           ' this fast
Const HC_CREV_PLUG_MS = 250      ' the plug holds this long after the ball has come to rest against it,
Const HC_CREV_PLUG_VAR = 350     ' and up to this much longer
Const HC_CREV_PLUG_MAX = 1800    ' and gives way at the latest this long after the ball was let go at the top
Const HC_CREV_HAUL_MS = 900      ' the ball lies at the bottom this long before it is up in the pit
Const HC_CREV_LOSE_MS = 700      ' or before it is let go
Dim HCCrevFlipAt, HCCrevVia, HCCrevDropAt, HCCrevHaulAt, HCCrevLosing, HCCrevIns, HCCrevOuts, HCCrevDeeps, HCCrevRelAt
HCCrevFlipAt = -100000 : HCCrevVia = "" : HCCrevDropAt = -100000 : HCCrevHaulAt = -100000 : HCCrevLosing = False
HCCrevIns = 0 : HCCrevOuts = 0 : HCCrevDeeps = 0 : HCCrevRelAt = -100000
Dim HCCrevLosts, HCCrevOutHold, HCCrevHaulStage : HCCrevLosts = 0 : HCCrevOutHold = False : HCCrevHaulStage = 0
Dim HCCrevClears : HCCrevClears = 0
Dim HCCrevPlug, HCCrevTopAt, HCCrevStillAt, HCCrevPlugHold      ' the plug: 0 standing with no ball due, 1 a ball is on its way to it or lies against it, 2 given way
HCCrevPlug = 0 : HCCrevTopAt = -100000 : HCCrevStillAt = 0 : HCCrevPlugHold = 250
CrevPlug.IsDropped = False
Dim HCPitPopAt, HCPitPopping : HCPitPopAt = -100000 : HCPitPopping = False

' (Each press with a ball down there is logged with its time after the plug gave way: "hc.crev swing" for a swing,
' "hc.crev press" for a press that swung nothing. A game's log then shows how a player timed it.)
Sub HC_CrevFlip
	Dim below
	below = (HC_CrevCount(0, 2000, 0, 2200) > 0)
	If GameTime - HCCrevFlipAt < HC_CREV_REST_MS Then
		If below Then Debug.Print "hc.crev press no swing (the bat rests) t=" & GameTime & " after_plug=" & (GameTime - HCCrevRelAt)
		Exit Sub
	End If
	If HC_CREV_ONE = 1 Then
		If HCHeld Is CrevIn Then                          ' a ball lies at the crack's top, about to be let go: not yet
			Debug.Print "hc.crev press no swing (the ball is held at the top) t=" & GameTime
			Exit Sub
		End If
		If HCCrevArmed And GameTime - HCCrevRelAt > 2600 Then HCCrevArmed = False      ' (a ball that never came to an end: the bat is free again)
		If HCCrevArmed Then
			If HCCrevUsed Then                             ' a ball is on its way down, and its one swing is spent
				Debug.Print "hc.crev press no swing (the one swing is spent) t=" & GameTime & " after_plug=" & (GameTime - HCCrevRelAt)
				Exit Sub
			End If
			HCCrevUsed = True
		End If
	End If
	HCCrevFlipAt = GameTime
	CrevFlipper.RotateToEnd
	HCD 115, 2
	vpmTimer.AddTimer HC_CREV_PULSE_MS, "CrevFlipper.RotateToStart '"
	If below Then
		HCF_Play "axe", 0.6       ' (heard only with a ball down there)
		If HCCrevPlug = 2 Then
			Debug.Print "hc.crev swing t=" & GameTime & " after_plug=" & (GameTime - HCCrevRelAt) & " the one=" & HCCrevArmed
		Else
			Debug.Print "hc.crev swing t=" & GameTime & " before the plug went (free)"
		End If
	End If
End Sub

' How many balls are in the crevasse's lower level within x0 to x1, y0 to y1. With more than one ball in play the
' crevasse takes them one at a time: a ball waits where it is held (the pit, the top of the crack) while
' the next place is taken, so that no ball is ever set down on another, and each has the bat to itself.
Function HC_CrevCount(x0, x1, y0, y1)
	Dim i, balls, b
	HC_CrevCount = 0
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.z < -30 And b.x >= x0 And b.x <= x1 And b.y >= y0 And b.y <= y1 Then HC_CrevCount = HC_CrevCount + 1
	Next
End Function
' is a ball in the pit, or in the air over it (one thrown out of it and not yet clear of the prow)?
Function HC_PitTaken
	Dim i, balls, b
	HC_PitTaken = False
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.z > 0 And b.z < 150 And Abs(b.x - CrevassePit.x) < 52 And b.y > 788 And b.y < HC_PIT_FRONT_Y + 12 Then HC_PitTaken = True
	Next
End Function

' The plug's clock (every 10 ms, from HCWindTimer): once the ball let go at the top lies still against the plug for
' HCCrevPlugHold, or HC_CREV_PLUG_MAX after it was let go whatever it is doing, the plug gives way. The fall starts
' here (HCCrevRelAt), and the ball's one swing is armed.
Sub HC_CrevPlugTick
	Dim i, balls, b, still
	If HCCrevPlug = 2 Then Exit Sub
	' (standing: whatever the game believes, a ball that lies still against the plug brings it down)
	still = False
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.z < -30 And b.y > 900 And b.y < 1000 Then
			If b.velx * b.velx + b.vely * b.vely < 0.5 Then still = True
		End If
	Next
	If still Then
		If HCCrevStillAt = 0 Then HCCrevStillAt = GameTime
	Else
		HCCrevStillAt = 0
	End If
	If (HCCrevStillAt > 0 And GameTime - HCCrevStillAt >= HCCrevPlugHold) Or (HCCrevPlug = 1 And GameTime - HCCrevTopAt > HC_CREV_PLUG_MAX) Then
		HCCrevPlug = 2
		CrevPlug.IsDropped = True
		HCCrevRelAt = GameTime
		HCCrevArmed = True : HCCrevUsed = False
		Debug.Print "hc.crev plug gone t=" & GameTime & " waited=" & (GameTime - HCCrevTopAt)
	End If
End Sub

' the ball held in hole k (the pit) goes down: it is set down in CrevIn
Sub HC_CrevDrop(k, via)
	HCCrevVia = via : HCCrevDropAt = GameTime
	Debug.Print "hc.crev drop via=" & via & " t=" & GameTime
	HCD 125, 2                         ' (0.1.3: DOF, shaker)
	k.KickXYZ 0, 0, 0, CrevIn.x - k.x, CrevIn.y - k.y, HC_CREV_FL
End Sub
' CrevIn, at the crack's top: a ball just set down there is let go down the crack; a ball that comes to it up the
' crack has been struck out by the bat, and goes on up into the pit (HCHeld is then CrevOut, a kicker no ball can reach:
' the name the hardware's script knows "at the way out" by)
Sub CrevIn_Hit
	If GameTime - HCCrevDropAt < 400 Then
		HCLast = "crevin"
		Set HCHeld = CrevIn
		HCCrevOutHold = False
		HCCrevIns = HCCrevIns + 1
		Debug.Print "hc.crev in via=" & HCCrevVia & " t=" & GameTime
		CrevIn.TimerInterval = 350
		CrevIn.TimerEnabled = True
		If HCRGame Then HCR_CrevIn
	Else
		HCLast = "crevout"
		Set HCHeld = CrevOut
		HCCrevOutHold = True
		HCCrevArmed = False
		If HCCrevPlug = 2 Then HCCrevPlug = 0 : CrevPlug.IsDropped = False        ' (the ball is past it, at the top: the plug stands again)
		HCCrevOuts = HCCrevOuts + 1
		Debug.Print "hc.crev out hauled=False t=" & GameTime
		CrevIn.TimerInterval = 500
		CrevIn.TimerEnabled = True
		If HCRGame Then HCR_CrevEscape
	End If
End Sub
Sub CrevIn_Timer
	If HCCrevOutHold Then
		If HC_PitTaken Then CrevIn.TimerInterval = 250 : Exit Sub      ' (the pit holds another ball, which CrevassePit_Timer throws clear: wait)
		CrevIn.TimerEnabled = False
		Set HCHeld = Nothing
		HCCrevOutHold = False
		HCPitPopAt = GameTime
		CrevIn.KickXYZ 0, 0, 0, CrevassePit.x - CrevIn.x, CrevassePit.y - CrevIn.y, -HC_CREV_FL     ' up into the pit's kicker
	Else
		' (it waits while another ball is in the crack or on the bat: one more besides itself)
		If HC_CrevCount(150, 500, 0, 1250) > 1 Then CrevIn.TimerInterval = 250 : Exit Sub
		CrevIn.TimerEnabled = False
		Set HCHeld = Nothing
		CrevPlug.IsDropped = False
		HCCrevPlug = 1 : HCCrevTopAt = GameTime : HCCrevStillAt = 0
		If HC_TEST = 15 Then HCCrevPlugHold = HC_CREV_PLUG_MS Else HCCrevPlugHold = HC_CREV_PLUG_MS + Int(Rnd * HC_CREV_PLUG_VAR)
		CrevIn.Kick HC_CREV_IN_A, HC_CREV_IN_V
	End If
End Sub
Sub CrevDeep_Hit
	HCLast = "crevdeep"
	Set HCHeld = CrevDeep
	HCCrevArmed = False
	' (the plug stands again, unless the next ball has been let go toward it already: then it stands, and is that ball's)
	If HCCrevPlug = 2 Then HCCrevPlug = 0 : CrevPlug.IsDropped = False
	HCCrevDeeps = HCCrevDeeps + 1
	Debug.Print "hc.crev deep t=" & GameTime
	If HCRGame Then
		HCR_CrevDeep
	Else
		HC_CrevHaul
	End If
End Sub
' the haul: HC_CREV_HAUL_MS at the bottom, the last half second of it "at the way out" (the hardware's toy ball comes
' up in the pit then), and the ball is in the pit's kicker
Sub HC_CrevHaul
	HCCrevLosing = False : HCCrevHaulStage = 0
	HCCrevHaulAt = GameTime
	CrevDeep.TimerInterval = HC_CREV_HAUL_MS - 500
	CrevDeep.TimerEnabled = True
End Sub
Sub HC_CrevLose
	HCCrevLosing = True
	CrevDeep.TimerInterval = HC_CREV_LOSE_MS
	CrevDeep.TimerEnabled = True
End Sub
Sub CrevDeep_Timer
	If HCCrevLosing Then
		CrevDeep.TimerEnabled = False
		Set HCHeld = Nothing
		HCCrevLosing = False
		HCCrevLosts = HCCrevLosts + 1
		Debug.Print "hc.crev lost t=" & GameTime
		CrevDeep.KickXYZ 180, 1, 0, Drain.x - CrevDeep.x, Drain.y - 34 - CrevDeep.y, -HC_CREV_FL
	ElseIf HCCrevHaulStage = 0 Then
		HCCrevHaulStage = 1
		HCLast = "crevout"
		Set HCHeld = CrevOut
		HCCrevOuts = HCCrevOuts + 1
		Debug.Print "hc.crev out hauled=True t=" & GameTime
		CrevDeep.TimerInterval = 500
	Else
		If HC_PitTaken Then CrevDeep.TimerInterval = 250 : Exit Sub      ' (the pit holds another ball: wait)
		CrevDeep.TimerEnabled = False
		Set HCHeld = Nothing
		HCCrevHaulStage = 0 : HCCrevHaulAt = -100000
		HCPitPopAt = GameTime
		CrevDeep.KickXYZ 0, 0, 0, CrevassePit.x - CrevDeep.x, CrevassePit.y - CrevDeep.y, -HC_CREV_FL
	End If
End Sub

' (M24) What a ball can strike at the crevasse's head: the wall CrevTarget on the prow's front, where the mouth was,
' drawn as a block of ice (a "target" in this file's names only: the owner, on a first version with a roundel, "looks
' like you took target a little too literally I just meant something you could hit with the ball"). A ball that
' strikes it shakes what stands in and
' round the crevasse: hc_hardware.vbs (the prow's snow, its icicles, the wands, the block itself) and
' hc_crevasse.vbs (the climber on his ropes, the plug) read HCCrevShakeAt and HCCrevShakeK, the blow's time and its
' strength (0.35 for a ball that rolled into it to 1 for a flipper's shot). The rules have their say: HCR_CrevTarget.
Dim HCCrevShakeAt, HCCrevShakeK, HCCrevHits : HCCrevShakeAt = -100000 : HCCrevShakeK = 0 : HCCrevHits = 0
Dim HCCrevNearV, HCCrevNearAt : HCCrevNearV = 0 : HCCrevNearAt = -100000
' How fast a ball is coming at the block (every 10 ms, from HCWindTimer). The wall's own hit event sees the ball after
' the blow, when it has lost most of its speed: shots at 12, 14, 26 and 28 all left it at 7.7 to 9.
Sub HC_CrevNearTick
	Dim i, balls, b, v
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.z > 0 And b.z < 60 And b.vely < 0 And b.y > HC_PIT_FRONT_Y + 30 And b.y < HC_PIT_FRONT_Y + 110 And Abs(b.x - 346) < 50 Then
			v = Sqr(b.velx * b.velx + b.vely * b.vely)
			If v > HCCrevNearV Or GameTime - HCCrevNearAt > 80 Then HCCrevNearV = v : HCCrevNearAt = GameTime
		End If
	Next
End Sub
Sub CrevTarget_Hit
	Dim v
	If GameTime - HCCrevShakeAt < 250 Then Exit Sub        ' (one blow, not its rattle)
	If GameTime - HCCrevNearAt < 150 Then
		v = HCCrevNearV / 30                                ' (a flipper's shot arrives at 30 and more)
	Else
		v = Sqr(ActiveBall.VelX * ActiveBall.VelX + ActiveBall.VelY * ActiveBall.VelY) / 12
	End If
	If v < 0.35 Then v = 0.35
	If v > 1 Then v = 1
	HC_CrevShake v
	If HCRGame Then HCR_CrevTarget
End Sub
Sub HC_CrevShake(k)
	HCCrevShakeAt = GameTime : HCCrevShakeK = k
	HCD 125, 2                         ' (0.1.3: DOF, shaker)
	HCCrevHits = HCCrevHits + 1
	HCLast = "crevtarget"
	Debug.Print "hc.crev target t=" & GameTime & " k=" & Round(k, 2)
	HCF_CrevTarget k
End Sub

' The pit. A ball that falls off the terrace lands in it, out of the player's sight behind the prow and its bridge of
' snow, and goes on down into the crevasse. (M12 to M21: it came back up the mouth by a subway. Until M12 it was set
' down on the open playfield below the hole, from nothing: the owner, 2026-11-11: "ideally the lightning should be the
' only physically non-plausible thing".)
' (M24) It is the way out too: a ball on its way out of the crevasse is set down in the pit's kicker from below
' (CrevassePit_Hit knows it by HCPitPopAt) and thrown up out of it, over the prow and down the table.
Sub HC_PitPop
	CrevassePit.KickXYZ HC_PIT_POP_A, HC_PIT_POP_V, HC_PIT_POP_INCL, 0, -HC_PIT_POP_BACK, 0
	SoundSaucerKick 1, CrevassePit
	HCD 114, 2
End Sub
Sub CrevassePit_Hit
	If GameTime - HCPitPopAt < 600 Then
		HCPitPopAt = -100000 : HCPitPopping = True
		Debug.Print "hc.saucer pitpop t=" & GameTime
		Set HCHeld = CrevassePit
		CrevassePit.TimerInterval = 300
		CrevassePit.TimerEnabled = True
		Exit Sub
	End If
	HC_Saucer CrevassePit, "fall", 450
	If HCRGame Then HCR_Fall
End Sub
Sub CrevassePit_Timer
	If HCPitPopping Then
		CrevassePit.TimerEnabled = False
		Set HCHeld = Nothing
		HCPitPopping = False
		HC_PitPop
		Exit Sub
	End If
	' (a fallen ball waits in the pit while another is in the crack or on the bat; but if a ball below is on its way
	' out and needs the pit, this one is thrown clear of it, out onto the table)
	If HCCrevOutHold Or HCCrevHaulStage = 1 Then
		CrevassePit.TimerEnabled = False
		Set HCHeld = Nothing
		HCCrevClears = HCCrevClears + 1
		Debug.Print "hc.crev pit cleared for the ball coming up t=" & GameTime
		HC_PitPop
		Exit Sub
	End If
	If HC_CrevCount(0, 2000, 0, 1250) > 0 Then CrevassePit.TimerInterval = 250 : Exit Sub
	CrevassePit.TimerEnabled = False
	Set HCHeld = Nothing
	HC_CrevDrop CrevassePit, "pit"
End Sub
' Base Camp (M14b): the side scoop low on the right, under the launch rail's gap. A ball that drops in through the
' gap soon after a plunge (a soft plunge: HCRLaunchAt) is the skill shot; any other is a visit (or, on the way down, a
' climber home). Its kicker is a VUK: it pops the ball up through the gap onto the rail's far side, moving up it, and
' the rail takes it back up the mountain. (A climber home goes under the apron instead: HCR_SendHome.)
Const HC_BC_VUK_V = 44           ' the VUK's push along the rail (22 and 32 sent the ball back down from the lane's top)
Sub BaseCamp_Hit
	HC_Saucer BaseCamp, "basecamp", 900
	If HCRGame Then
		' (the skill shot: a ball that falls into the hole from the rail above, soon after a plunge; a ball rolled in from
		' the scoop's mouth is at z 25 and not falling: in the first try, by the plunge's time alone, a VUK's own relaunch
		' made the next shot into Base Camp a skill shot)
		' (and a ball rolled back down the shooter lane comes in from behind, moving down the table: no visit either)
		' (M14c: told by HCR_SkillDrop, which knows whether the plunge went on past the rail's far end: a drop through
		' the gap that bounced into the passage behind the hole rolled in from behind, and was taken for a fall-back)
		If HCR_SkillDrop(ActiveBall.z, ActiveBall.VelZ, ActiveBall.VelY, ActiveBall.x) Then
			HCRPlungeCrossed = True
			HCR_BaseCampSkill
		ElseIf ActiveBall.VelY > 0.5 And ActiveBall.x > 850 Then
			Debug.Print "hc.basecamp from the lane t=" & GameTime
		Else
			HCR_BaseCamp
		End If
	End If
End Sub
Sub BaseCamp_Timer
	BaseCamp.TimerEnabled = False
	Set HCHeld = Nothing
	Debug.Print "hc.basecamp vuk t=" & GameTime
	BaseCamp.KickXYZ 0, HC_BC_VUK_V, 0, 2, -50, 64        ' (up through the gap onto LaunchRailB, layout_hc.py)
	HCD 109, 2
	SoundSaucerKick 1, BaseCamp
End Sub
Sub Camp2_Hit
	HC_Saucer Camp2, "camp2", 900
	If HCRGame Then HCR_Camp 2
End Sub
Sub Camp2_Timer : HC_Kick Camp2, 156, 5 : End Sub     ' into the left inlane
Sub Camp3_Hit
	HC_Saucer Camp3, "camp3", 900
	If HCRGame Then HCR_Camp 3
End Sub
Sub Camp3_Timer : HC_Kick Camp3, 180, 3 : End Sub     ' onto the right sling's face, which lets it down to the right terrace flipper     ' onto the right terrace flipper, past the disc's rim
' (M23) The summit climb. The gully's ramp ends on the Shoulder, whose saucer (Ridge) sends the ball up the summit
' ridge to the top when the rules allow (HCR_Ridge answers True; with no game on, always), and back down the gully
' when they do not. A ball that comes back short of the top is sent again, a little harder. The Summit's saucer sends
' its ball back down the ridge; the Shoulder catches it (HCRidgeDown) and lets it down the gully.
Const HC_SUMMIT_KICK_A = 266     ' 0 is up the table, clockwise: back along the summit ridge
Const HC_SUMMIT_KICK_V = 3
Const HC_SHOULDER_Z = 126       ' the Shoulder's floor (layout_hc.py SHOULDER_Z)
Const HC_RIDGE_A = 85            ' up the ridge
Const HC_RIDGE_V = 21            ' (--test 18: 20 is the least that reaches the top in one go, in 0.19 s, slowing to a walk at the
                                 ' top; 10 to 19 fall short, come back and are sent again 2 harder each time until one does; 22 to 50
                                 ' all reach it, the faster in under 0.1 s, too quick to watch)
Const HC_RIDGE_INCL = 0.6         ' radians above level: the ridge's own slope (a level kick met the slope and was thrown back)
Const HC_RIDGE_HOLD_MS = 1300    ' the ball's wait on the Shoulder before the ridge
Dim HCRidgeDown, HCRidgeUpAt, HCRidgeTries, HCRidgeGo, HCRidgeV
HCRidgeDown = False : HCRidgeUpAt = -100000 : HCRidgeTries = 0 : HCRidgeGo = False : HCRidgeV = HC_RIDGE_V
Sub Ridge_Hit
	If HCRidgeDown Then                               ' down from the top
		HCRidgeDown = False : HCRidgeGo = False
		HC_Saucer Ridge, "shoulder-down", 500
		Exit Sub
	End If
	If GameTime - HCRidgeUpAt < 6000 Then             ' sent up, and back short of the top: again, harder
		HCRidgeTries = HCRidgeTries + 1
		HCRidgeGo = True
		Debug.Print "hc.ridge short try=" & HCRidgeTries & " t=" & GameTime
		HC_Saucer Ridge, "shoulder-again", 400
		Exit Sub
	End If
	HCRidgeTries = 0
	HCRidgeGo = True
	If HCRGame Then HCRidgeGo = HCR_Ridge()
	If HCRidgeGo Then HC_Saucer Ridge, "shoulder", HC_RIDGE_HOLD_MS Else HC_Saucer Ridge, "shoulder-no", 600
End Sub
Sub Ridge_Timer
	If HCRidgeGo Then
		HCRidgeUpAt = GameTime
		Debug.Print "hc.ridge up v=" & (HCRidgeV + 2 * HCRidgeTries) & " t=" & GameTime
		Ridge.TimerEnabled = False
		Set HCHeld = Nothing
		Ridge.Kick HC_RIDGE_A, HCRidgeV + 2 * HCRidgeTries, HC_RIDGE_INCL      ' (leaning up with the ridge: a level kick met the slope and was thrown back)
		HCD 112, 2
		SoundSaucerKick 1, Ridge
	Else
		HC_Kick Ridge, 167, 3
	End If
End Sub
Sub Summit_Hit
	HCRidgeUpAt = -100000 : HCRidgeDown = True
	HC_Saucer Summit, "summit", 900
	If HCRGame Then HCR_Summit
End Sub
Sub Summit_Timer
	HC_Kick Summit, HC_SUMMIT_KICK_A, HC_SUMMIT_KICK_V     ' (M23) off the top, back down the summit ramp
	If Not HCRGame Then vpmTimer.AddTimer 1800, "HC_PitchReset '"      ' the pitches stand again once the ball is clear of the lane
End Sub

'---------------------------------------- the Pitches: three drop targets in line below the summit
Sub Pitch1_Dropped : HC_Pitch 1 : End Sub
Sub Pitch2_Dropped : HC_Pitch 2 : End Sub
Sub Pitch3_Dropped : HC_Pitch 3 : End Sub
Sub HC_Pitch(n)
	Debug.Print "hc.pitch " & n & " t=" & GameTime
	If InStr(HCSaw, "pitch" & n) = 0 Then HCSaw = HCSaw & "pitch" & n & "+"
	If HCRGame Then HCR_Pitch n
End Sub
Sub HC_PitchReset
	If Pitch1.IsDropped Or Pitch2.IsDropped Or Pitch3.IsDropped Then HCD 116, 2      ' (0.1.3: DOF)
	Pitch1.IsDropped = False : Pitch2.IsDropped = False : Pitch3.IsDropped = False
End Sub

'---------------------------------------- on belay
' The two belay buttons are the Magna-Save keys. Each raises the line at its own outlane, and either raises the post
' at the terrace lip. A belay holds for HC_BELAY_MS at most and then needs a rest. (Ropes to spend come with the rules.)
Const HC_BELAY_MS = 2000
Const HC_BELAY_REST_MS = 600
Const HC_GATE_POSE = 0
Dim HCBelayUp(1), HCBelayAt(1)
HCBelayUp(0) = False : HCBelayUp(1) = False : HCBelayAt(0) = -10000 : HCBelayAt(1) = -10000

Sub HC_Belay(side, pressed)
	If pressed Then
		If Not HCRGame And HC_TEST = 0 Then Exit Sub     ' no game, no belay (as the flippers)
		If HCBelayUp(side) Then Exit Sub
		If GameTime - HCBelayAt(side) < HC_BELAY_REST_MS Then Exit Sub
		If HCRGame Then
			If HCRRopes < 1 Then HCR_Msg "NO ROPE", 60 : Exit Sub
		End If
		HCBelayUp(side) = True
	Else
		If Not HCBelayUp(side) Then Exit Sub
		HCBelayUp(side) = False
	End If
	HCBelayAt(side) = GameTime
	HC_BelaySet
End Sub

' (M14: each button swings its outlane's gate out, BelayGateL/R in layout_hc.py; M13's lines stay down)
Sub HC_BelaySet
	HCD 117, HCBelayUp(0) : HCD 118, HCBelayUp(1)      ' (0.1.3: DOF)
	BelayL.IsDropped = True
	BelayR.IsDropped = True
	If HCBelayUp(0) Then
		BelayGateL.RotateToEnd
	Else
		BelayGateL.RotateToStart
	End If
	If HCBelayUp(1) Then
		BelayGateR.RotateToEnd
	Else
		BelayGateR.RotateToStart
	End If
	If HCBelayUp(0) Then BelaySillL.IsDropped = True       ' (the sills rise again in HC_BelayTick, once clear)
	If HCBelayUp(1) Then BelaySillR.IsDropped = True
	BelayLip.IsDropped = Not (HCBelayUp(0) Or HCBelayUp(1))
	Debug.Print "hc.belay left=" & HCBelayUp(0) & " right=" & HCBelayUp(1) & " t=" & GameTime
End Sub

Sub HC_BelayTick
	Dim side
	For side = 0 To 1
		If HCBelayUp(side) Then
			If GameTime - HCBelayAt(side) > HC_BELAY_MS Then
				HCBelayUp(side) = False : HCBelayAt(side) = GameTime
				HC_BelaySet
			End If
		End If
	Next
	If HC_GATE_POSE = 1 Then          ' (a capture pose: both gates held open)
		HCBelayUp(0) = True : HCBelayUp(1) = True : HCBelayAt(0) = GameTime : HCBelayAt(1) = GameTime : HC_BelaySet
	End If
	' a gate's sill rises 0.2 s after the gate is let go, when no ball is in the opening (M14)
	If BelaySillL.IsDropped And Not HCBelayUp(0) And GameTime - HCBelayAt(0) > 200 Then
		If Not HC_BallNear(104, 1620, 60) Then BelaySillL.IsDropped = False
	End If
	If BelaySillR.IsDropped And Not HCBelayUp(1) And GameTime - HCBelayAt(1) > 200 Then
		If Not HC_BallNear(769, 1620, 60) Then BelaySillR.IsDropped = False
	End If
End Sub

Function HC_BallNear(x, y, r)
	Dim balls, i
	HC_BallNear = False
	balls = GetBalls
	For i = 0 To UBound(balls)
		If Abs(balls(i).x - x) < r And Abs(balls(i).y - y) < r And balls(i).z < 60 Then HC_BallNear = True
	Next
End Function
HC_BelaySet

' In a headset the kit's cabinet and room are drawn (VRRoomChoice), and anything standing off the table is seen
' in the room. So the kit parts this whitebox parked are hidden, with the kit's blank logo board (VR_Logo).
' One statement each: the Mac's VPX 10.8.0 is fragile with arrays of objects.
psw11.Visible = False
psw12.Visible = False
psw13.Visible = False
sw1p.Visible = False
sw2p.Visible = False
sw3p.Visible = False
DTshadow1.Visible = False
DTshadow2.Visible = False
DTshadow3.Visible = False
Flasherbase1.Visible = False
Flasherbase2.Visible = False
Flasherlit1.Visible = False
Flasherlit2.Visible = False
VR_Logo.Visible = False
' (What the kit draws of a pop bumper is stood down in hc_storm.vbs, with the bumpers' own look.)
' The VR room is this table's own (VR_MRSky and VR_MRSnow, meshes.py): the kit's walls, roof and floor stand down.
If VRRoom <> 0 Then
	VR_Wall_Left.Visible = False
	VR_Wall_Right.Visible = False
	VR_Roof.Visible = False
	VR_Floor.Visible = False
End If
' The VR cabinet's backglass is the kit's own glass (PinCab_Backglass) with this table's painting. VPX 10.8.1 hides
' any part it takes for an old-style VR backglass and puts a panel for a backglass server's picture in its place
' (named after the part, with 001). The kit's script shows its glass again with the VR cabinet, so here the panel,
' black for a table with no backglass file, is hidden. (A panel of our own, drawn in front with the same image, was
' taken for a backglass too and got a black panel of its own.) Older VPX has no such panel: the error is passed over.
On Error Resume Next
PinCab_Backglass001.Visible = False
On Error Goto 0

'---------------------------------------- the wind at the Col
' A disc in the terrace floor in front of the terrace flippers. A ball on it is pushed round the disc's centre, harder
' the further out it is, as VPX tables do a spinning disc (core.vbs, cvpmTurntable): a fast ball crossing it is bent
' a few degrees, a slow one is thrown off sideways. The push is along the disc's motion only, so it can never hold a
' ball: the first version dragged the ball toward the disc's own speed, which carried a slow ball round and round
' (the owner's "storm spinner could trap it until whacked with the flipper", 2026-11-09). Twenty-five spins of the radio
' spinner open a weather window: the disc stops for HC_WINDOW_MS (20 s since M24).
Const HC_WIND_X = 346
Const HC_WIND_Y = 632
Const HC_WIND_R = 58
Const HC_WIND_RPS = 1.2          ' turns a second (drawn)
Const HC_WIND_K = 0.007          ' push every 10 ms per unit of distance from the centre, in VPX's speed units
Const HC_WINDOW_SPINS = 40          ' (25 until M6, when a full plunge gave five spins; the spinner now runs on longer)
Const HC_WINDOW_MS = 20000         ' (12 s until M24. The owner, 2026-11-19: "increase the weather window time period")
Dim HCWindOn, HCWindAng, HCWindLast, HCSpins, HCWindowUntil, HCSpinTotal
HCWindOn = True : HCWindAng = 0 : HCWindLast = 0 : HCSpins = 0 : HCWindowUntil = 0 : HCSpinTotal = 0

Sub HC_Spin
	HCSpins = HCSpins + 1
	HCSpinTotal = HCSpinTotal + 1
	HCF_Spin
	HCR_Spin                         ' the radio: Camp I's task (hc_rules.vbs)
	If HCSpins >= HC_WINDOW_SPINS And HCWindOn Then
		HCSpins = 0 : HCWindOn = False : HCWindowUntil = GameTime + HC_WINDOW_MS
		Debug.Print "hc.window open t=" & GameTime
		HCR_Window True
	End If
End Sub

' (M22) A capture's ball: --const HC_POSE_BALL="x,y,z" holds a ball at that place (say "347,1140,-65", on the crevasse's
' ledge, or "280,1163,-65", on its bat), from 3 s on. Never in a table that is played.
Const HC_POSE_BALL = ""
Dim HCPoseBall : Set HCPoseBall = Nothing
Sub HC_PoseTick
	Dim p
	If GameTime < 3000 Then Exit Sub
	p = Split(HC_POSE_BALL, ",")
	If HCPoseBall Is Nothing Then
		Set HCPoseBall = HCTestKicker.CreateSizedballWithMass(BallSize / 2, BallMass)
		HCTestKicker.Kick 0, 0
	End If
	HCPoseBall.x = CDbl(p(0)) : HCPoseBall.y = CDbl(p(1)) : HCPoseBall.z = CDbl(p(2))
	HCPoseBall.velx = 0 : HCPoseBall.vely = 0 : HCPoseBall.velz = 0
End Sub

Sub HCWindTimer_Timer
	Dim i, balls, dx, dy, dt, k
	If HC_POSE_BALL <> "" Then HC_PoseTick
	HC_CrevPlugTick
	HC_CrevNearTick
	dt = GameTime - HCWindLast : HCWindLast = GameTime
	If dt > 50 Then dt = 50
	HCR_IcefallTick                  ' (the rules' look at the top of the Icefall wants this timer's 10 ms)
	HCR_LaunchWatch                  ' (and the skill shot's plunge, M14c)
	If Not HCWindOn Then
		If GameTime < HCWindowUntil Then Exit Sub
		HCWindOn = True
		Debug.Print "hc.window shut t=" & GameTime
		HCR_Window False
	End If
	HCWindAng = HCWindAng + HC_WIND_RPS * 0.36 * dt
	If HCWindAng >= 360 Then HCWindAng = HCWindAng - 360
	MR_WindDisc.ObjRotZ = HCWindAng
	k = HC_WIND_K * dt / 10
	balls = GetBalls
	For i = 0 To UBound(balls)
		If balls(i).z > 110 And balls(i).z < 135 Then
			dx = balls(i).x - HC_WIND_X : dy = balls(i).y - HC_WIND_Y
			If dx * dx + dy * dy < HC_WIND_R * HC_WIND_R Then
				balls(i).velx = balls(i).velx - dy * k : balls(i).vely = balls(i).vely + dx * k
			End If
		End If
	Next
End Sub

'---------------------------------------- pop bumper skirts
' A real pop bumper fires whenever a ball leans on its skirt. VPX fires one only when a ball strikes it hard enough,
' so a ball that slows to a stop against a bumper would stay there. This timer fires the bumper under such a ball.
Dim HCLeanAt(5)
Sub HCSkirtTimer_Timer
	Dim i, balls
	HC_BelayTick
	HC_StormTick
	If HC_TEST = 0 Or HC_TEST = 1 Or HC_TEST = 9 Or HC_TEST = 11 Then HC_SearchTick
	HCR_Tick
	HCB_Tick                         ' (0.1.3: the backglass)
	balls = GetBalls
	For i = 0 To UBound(balls)
		If balls(i).z < 60 And balls(i).x > 500 And balls(i).y < 620 Then
			HC_Lean balls(i), Bumper1, 1
			HC_Lean balls(i), Bumper4, 4
			HC_Lean balls(i), Bumper5, 5
		End If
	Next
End Sub

Sub HC_Lean(b, bump, n)
	Dim dx, dy, d
	dx = b.x - bump.x : dy = b.y - bump.y
	d = Sqr(dx * dx + dy * dy)
	If d > 73 Or d < 1 Then Exit Sub
	If b.velx * b.velx + b.vely * b.vely > 1.5 Then Exit Sub
	If GameTime - HCLeanAt(n) < 150 Then Exit Sub
	HCLeanAt(n) = GameTime
	HCLeanCount = HCLeanCount + 1
	b.velx = dx / d * 9 : b.vely = dy / d * 9
	Debug.Print "hc.lean bumper=" & n & " at=" & Round(b.x) & "," & Round(b.y)
	' What the kit's BumperN_Hit does, without calling it: its sound asks for ActiveBall, and this is a timer, not a
	' ball's own event. VPX 10.8.0 (the Mac) answers that with a script error, which ended the owner's game on
	' 2026-11-10; the Frame's build lets it pass, so no headless test saw it. (check_script.py now refuses any such
	' call at build time, and test 10 runs this on the Mac.)
	Addscore 250
	HC_Bump n
	If n = 5 Then
		PlaySoundAtLevelStatic SoundFX("Bumpers_Middle_" & Int(Rnd * 5) + 1, DOFContactors), 0.4 * BumperSoundFactor, bump
	Else
		PlaySoundAtLevelStatic SoundFX("Bumpers_Top_" & Int(Rnd * 5) + 1, DOFContactors), 0.4 * BumperSoundFactor, bump
	End If
	FlBumperFadeTarget(n) = 1
	bump.TimerEnabled = True
End Sub

'---------------------------------------- ball search
' A ball that lies still in play for HC_SEARCH_MS is pushed free, as a machine's ball search fires its coils. It is
' the safety net under the layout: the rest map test finds the traps, this covers the ones it did not. Not searched:
' a ball in a saucer, in the trough or the shooter lane, on a raised belay post, or anywhere while a flipper button
' is held (the player may be cradling it).
Const HC_SEARCH_MS = 3500
Dim HCStillX(7), HCStillY(7), HCStillN(7), HCStillSeen(7), HCSearches
HCSearches = 0
Function HC_InSaucer(b)
	HC_InSaucer = True
	If HC_Near(b, BaseCamp) Then Exit Function
	If HC_Near(b, Kicker1) Then Exit Function
	If HC_Near(b, CrevassePit) Then Exit Function
	If HC_Near(b, CrevIn) Or HC_Near(b, CrevDeep) Then Exit Function      ' (M22)
	If HC_Near(b, Ridge) Then Exit Function      ' (M23)
	If HC_Near(b, Camp2) Then Exit Function
	If HC_Near(b, Camp3) Then Exit Function
	If HC_Near(b, Summit) Then Exit Function
	HC_InSaucer = False
End Function
' The pocket under the Icefall ramp, between the terrace's wall, the ramp's ice roof and its two skirts: closed on
' every side, so a ball that gets in cannot roll out, and the search's push only rattles it. The owner's game on the
' Frame (2026-11-11, M9) ended with a ball in it; how it got in is not known (48 saucer kick-outs and every test since
' M2 never put one there), so the entry is logged, and the search lifts such a ball out onto the open table below the
' Storm, as an operator would reach in.
Function HC_InPocket(b)
	HC_InPocket = (b.z < 45 And b.x > 518 And b.x < 640 And b.y < 890 And b.y > 626 + (b.x - 520) * 1.28)
End Function
Dim HCPocketSeen : HCPocketSeen = -100000
Function HC_Near(b, k)
	HC_Near = (Abs(b.x - k.x) < 14 And Abs(b.y - k.y) < 14)
End Function

Sub HC_SearchTick
	' A ball counts as stuck when it has stayed within 6 units of one spot for HC_SEARCH_MS, whether it lies still
	' or trembles between two walls.
	Dim i, j, balls, b, slot, held
	For j = 0 To 7 : HCStillSeen(j) = False : Next
	held = (LFPress = 1 Or RFPress = 1)
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If HC_InPocket(b) And GameTime - HCPocketSeen > 3000 Then
			Debug.Print "hc.pocket entered at=" & Round(b.x) & "," & Round(b.y) & "," & Round(b.z) & " vel=" & Round(b.velx, 1) & "," & _
				Round(b.vely, 1) & "," & Round(b.velz, 1) & " last=" & HCLast & " game=" & HCRGame & " t=" & GameTime
		End If
		If HC_InPocket(b) Then HCPocketSeen = GameTime
		If b.x < 856 And Not HC_InTrough(b) And Not held Then
			If Not HC_InSaucer(b) And Not (HCBelayUp(0) Or HCBelayUp(1)) Then
				slot = -1
				For j = 0 To 7
					If HCStillN(j) > 0 And Abs(HCStillX(j) - b.x) < 6 And Abs(HCStillY(j) - b.y) < 6 Then slot = j
				Next
				If slot < 0 Then
					For j = 0 To 7
						If HCStillN(j) = 0 And slot < 0 Then slot = j
					Next
					If slot >= 0 Then HCStillX(slot) = b.x : HCStillY(slot) = b.y
				End If
				If slot >= 0 Then
					HCStillSeen(slot) = True
					HCStillN(slot) = HCStillN(slot) + 1
					If HCStillN(slot) * 50 >= HC_SEARCH_MS Then
						HCSearches = HCSearches + 1
						Debug.Print "hc.search at=" & Round(b.x) & "," & Round(b.y) & "," & Round(b.z) & " n=" & HCSearches
						If HC_InPocket(b) Then
							Debug.Print "hc.search lifted out of the pocket under the Icefall"
							b.x = 700 : b.y = 940 : b.z = 25
							b.velx = 0 : b.vely = 1 : b.velz = 0
						Else
							b.velx = (Rnd - 0.5) * 9 : b.vely = 3 + Rnd * 4 : b.velz = 4
						End If
						HCStillN(slot) = 0
					End If
				End If
			End If
		End If
	Next
	For j = 0 To 7
		If Not HCStillSeen(j) Then HCStillN(j) = 0
	Next
End Sub

'---------------------------------------- test rig
Dim HCBall, HCPhase, HCTrial, HCT0, HCThr, HCFlipT, HCSide, HCCrossed, HCCrossX, HCCrossA, HCMinY, HCMaxZ, HCEndT, HCOut
Dim HCDemoStep, HCDemoT, HCLFOn, HCRFOn, HCNextLog, HCSaw, HCFallT, HCPath, HCPathT
HCPhase = -1 : HCTrial = 0 : HCDemoStep = 0 : HCLFOn = 0 : HCRFOn = 0 : HCNextLog = 0

Sub HC_Place(x, y, z)
	If HCHeld Is CrevOut Then
		' ("at the way out" is a name only: the ball lies in CrevIn or in CrevDeep, whose timer would still move it)
		CrevIn.TimerEnabled = False : CrevDeep.TimerEnabled = False
		HCCrevOutHold = False : HCCrevHaulStage = 0 : HCCrevHaulAt = -100000
		CrevIn.Kick 0, 0 : CrevDeep.Kick 0, 0
		Set HCHeld = Nothing
	End If
	If Not HCHeld Is Nothing Then HC_Kick HCHeld, 0, 0
	HCBall.x = x : HCBall.y = y : HCBall.z = z
	HCBall.velx = 0 : HCBall.vely = 0 : HCBall.velz = 0
	HCBall.AngMomX = 0 : HCBall.AngMomY = 0 : HCBall.AngMomZ = 0
End Sub

Function HC_Where(b)
	' a coarse name for where a ball is
	If b.z > 110 And b.x > 100 And b.x < 524 And b.y < 792 Then
		HC_Where = "terrace"
	ElseIf b.z > 58 And b.x > 520 And b.y < 1010 Then
		HC_Where = "icefall"
	ElseIf b.z > 56 And b.x < 180 And b.y > 790 And b.y < 1520 Then
		HC_Where = "fixedline"
	ElseIf b.x < 104 And b.y < 960 Then
		HC_Where = "orbit"
	ElseIf b.x > 768 And b.y < 760 Then
		HC_Where = "couloir"
	ElseIf b.y < 560 And b.x > 520 Then
		HC_Where = "storm"
	ElseIf b.y > 1950 Then
		HC_Where = "drain"
	Else
		HC_Where = "field"
	End If
End Function

Sub HCTimer_Timer
	If HCPhase = -1 Then
		If GameTime < HC_TEST_START_MS Then Exit Sub
		If HC_COULOIR_OPEN >= 1 Then LaunchGate.Open = True
		If HC_TEST = 1 Then
			Debug.Print "hc.test.begin demo"
			HCPhase = 10 : HCT0 = GameTime
		ElseIf HC_TEST = 9 Then
			Debug.Print "hc.test.begin rules"
			HCPhase = 10 : HCT0 = GameTime : HCDemoStep = 0 : HCDemoT = GameTime
		ElseIf HC_TEST = 12 Then
			Debug.Print "hc.test.begin ropes"          ' (no test ball: a game will not start over one)
			HCPhase = 0 : HCT0 = GameTime
		Else
			Set HCBall = HCTestKicker.CreateSizedballWithMass(BallSize / 2, BallMass)
			HCTestKicker.Kick 0, 0
			Debug.Print "hc.test.begin fan=" & HC_TEST
			HCPhase = 0
		End If
		Exit Sub
	End If
	If HC_TEST = 1 Then
		HC_Demo
	ElseIf HC_TEST = 9 Then
		HC_RulesTest
	ElseIf HC_TEST = 4 Then
		HC_Soak
	ElseIf HC_TEST = 5 Then
		HC_BelayTest
	ElseIf HC_TEST = 6 Then
		HC_Rest
	ElseIf HC_TEST = 7 Then
		HC_WindTest
	ElseIf HC_TEST = 8 Then
		HC_KickTest
	ElseIf HC_TEST = 10 Then
		HC_LeanTest
	ElseIf HC_TEST = 11 Then
		HC_LaunchTest
	ElseIf HC_TEST = 12 Then
		HC_RopeTest
	ElseIf HC_TEST = 13 Then
		HC_LoopTest
	ElseIf HC_TEST = 14 Then
		HC_RainTest
	ElseIf HC_TEST = 15 Then
		HC_CrevTest
	ElseIf HC_TEST = 16 Then
		HC_CrowdTest
	ElseIf HC_TEST = 17 Then
		HC_FeedTest
	ElseIf HC_TEST = 18 Then
		HC_SummitTest
	ElseIf HC_TEST = 19 Then
		HC_LipTest
	Else
		HC_Fan
	End If
End Sub

' The rain test (M21): how easily the terrace keeps a ball. Balls come down the terrace from y 500 at seven places,
' five angles and three speeds (105), the bats at rest and the wind on, as a ball does after a shot. A trial ends when
' the ball leaves the terrace: into the pit having touched a bat ("bat": a player could have saved it) or not ("sdtm":
' straight down the middle), the Fixed Line, a saucer, or still on the terrace after 6 s ("stays").
' (It was lost from this file in M22's first night with the hoist's code, and put back the morning after.)
Dim HCBatTouch, HCBatAt : HCBatTouch = False : HCBatAt = 0
Sub TLFlipper_Collide(parm) : HCBatTouch = True : End Sub
Sub TRFlipper_Collide(parm)
	HCBatTouch = True
	If HCBatAt = 0 Then HCBatAt = GameTime
End Sub
Sub HC_RainTest
	Dim px, ang, sp, w, done
	If HCPhase = 0 Then
		If HCTrial >= 105 Then
			HC_Place 476, 1420, 25 : Debug.Print "hc.test.done" : HCPhase = 99 : Exit Sub
		End If
		px = 200 + (HCTrial Mod 7) * 45
		ang = (((HCTrial \ 7) Mod 5) - 2) * 15
		sp = 3 + (HCTrial \ 35) * 3
		HC_Place px, 500, 125
		HCBall.velx = sp * Sin(ang / 57.29578) : HCBall.vely = sp * Cos(ang / 57.29578)
		HC_PitchReset
		HCX0 = px : HCKind = ang : HCThr = sp
		HCLast = "" : HCOut = "" : HCBatTouch = False : HCT0 = GameTime : HCPhase = 1
		Exit Sub
	End If
	If HCPhase <> 1 Then Exit Sub
	done = False
	w = HC_Where(HCBall)
	If HCLast <> "" And HCLast <> "fall" Then
		HCOut = HCLast : done = True
	ElseIf w = "fixedline" Then
		HCOut = "fixedline" : done = True
	ElseIf HCLast = "fall" Or (HCBall.z < 80 And GameTime - HCT0 > 200) Then
		If HCBatTouch Then HCOut = "bat" Else HCOut = "sdtm"
		done = True
	ElseIf GameTime - HCT0 > 6000 Then
		HCOut = "stays@" & Round(HCBall.x) & "," & Round(HCBall.y) : done = True
	End If
	If done Then
		Debug.Print "hc.rain x=" & HCX0 & " ang=" & HCKind & " sp=" & HCThr & " out=" & HCOut & " ms=" & (GameTime - HCT0)
		HCTrial = HCTrial + 1 : HCPhase = 0
	End If
End Sub

' The lip test (M24): which balls that leave the terrace's lip land in the pit, and which fly over the snow bridge onto
' the table. A ball comes down the terrace's middle from y 700 at five places across the lip's gap, eleven speeds (4 to
' 24) and three slants (165). Logged: its speed as it passes the lip, and "pit" (the pit's kicker has it), "over" (it
' is on the table beyond the bridge, with where it first came down), "back" (down on the table but not beyond the
' bridge) or "stays". The owner, 2026-11-19: "The hole to fall in from the upper table shold go back just slightly
' farther so fewer balls fall off directly onto the table (this doesn't have to be zero, it's kind of cool)".
Dim HCLipV, HCLipLand
Sub HC_LipTest
	Dim done
	If HCPhase = 0 Then
		If HCTrial >= 165 Then
			HC_Place 476, 1420, 25 : Debug.Print "hc.test.done" : HCPhase = 99 : Exit Sub
		End If
		CrevassePit.TimerEnabled = False
		HC_Place 316 + (HCTrial Mod 5) * 15, 700, 125
		HCThr = 4 + ((HCTrial \ 5) Mod 11) * 2
		HCKind = ((HCTrial \ 55) - 1) * 3
		HCBall.velx = HCKind : HCBall.vely = HCThr
		HCX0 = HCBall.x : HCLipV = 0 : HCLipLand = ""
		HCLast = "" : HCOut = "" : HCT0 = GameTime : HCPhase = 1
		Exit Sub
	End If
	If HCPhase <> 1 Then Exit Sub
	done = False
	If HCLipV = 0 And HCBall.y >= 790 Then HCLipV = Round(Sqr(HCBall.velx * HCBall.velx + HCBall.vely * HCBall.vely), 1)
	If HCLipLand = "" And HCLipV > 0 And HCBall.z < 27 And HCBall.y > 790 Then HCLipLand = Round(HCBall.x) & "," & Round(HCBall.y)
	If HCLast = "fall" Then
		HCOut = "pit" : done = True
	ElseIf HCLipLand <> "" And GameTime - HCT0 > 300 And HCBall.z < 30 And HCBall.y > HC_PIT_FRONT_Y + 30 Then
		HCOut = "over" : done = True
	ElseIf HCLipLand <> "" And GameTime - HCT0 > 2500 Then
		HCOut = "back" : done = True
	ElseIf GameTime - HCT0 > 5000 Then
		HCOut = "stays@" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) : done = True
	End If
	If done Then
		Debug.Print "hc.lip x=" & HCX0 & " vx=" & HCKind & " vy=" & HCThr & " lipv=" & HCLipV & " out=" & HCOut & " land=" & HCLipLand & " ms=" & (GameTime - HCT0)
		HCTrial = HCTrial + 1 : HCPhase = 0
	End If
End Sub

' The summit test (M23). First the gully: the Pitches down, a ball is sent up the lane from its mouth at 16 speeds (10
' to 40) at three places across it; logged: the highest it got and whether the Shoulder's saucer took it (it is then
' let down again). Then the ridge: a ball is set down on the Shoulder and sent up the ridge at 16 speeds (20 to 50);
' logged: the highest it got, whether the Summit's saucer took it, and where the ball is 4 s after it was let go.
Dim HCSumMode
Const HC_SUMMIT_PATH = 0       ' 1: each trial's path too (hc.summitpath, every 30 ms)
Const HC_SUMMIT_PATH_MS = 30
Const HC_SUMMIT_FROM = 0         ' the first trial (48: the ridge only)
Const HC_SUMMIT_V0 = 20          ' the ridge trials' first speed and their step
Const HC_SUMMIT_DV = 2
Sub HC_SummitTest
	Dim v, off, ux, uy
	ux = -0.2235 : uy = -0.9747
	If HCPhase = 0 Then
		If HCTrial < HC_SUMMIT_FROM Then HCTrial = HC_SUMMIT_FROM
		If HCTrial >= 64 Then
			HC_Place 476, 1420, 25 : Debug.Print "hc.test.done" : HCPhase = 99 : Exit Sub
		End If
		Pitch1.IsDropped = True : Pitch2.IsDropped = True : Pitch3.IsDropped = True
		HCRidgeDown = False : HCRidgeUpAt = -100000 : HCRidgeTries = 0
		If HCTrial < 48 Then
			HCSumMode = 0
			v = 10 + (HCTrial Mod 16) * 2
			off = ((HCTrial \ 16) - 1) * 9
			HC_Place 347 - uy * off, 455 + ux * off, 125
			HCBall.velx = v * ux : HCBall.vely = v * uy
			HCRidgeDown = True          ' (the gully alone: the Shoulder lets the ball down again)
		Else
			HCSumMode = 1
			v = HC_SUMMIT_V0 + (HCTrial - 48) * HC_SUMMIT_DV : off = 0
			HCRidgeV = v
			HC_Place Ridge.x, Ridge.y, HC_SHOULDER_Z + 45
		End If
		HCThr = v : HCX0 = off : HCMaxZ = 0 : HCLast = "" : HCSaw = "" : HCT0 = GameTime : HCPhase = 1
		Exit Sub
	End If
	If HCPhase <> 1 Then Exit Sub
	If HCBall.z > HCMaxZ Then HCMaxZ = HCBall.z
	If HC_SUMMIT_PATH = 1 And GameTime - HCPathT >= HC_SUMMIT_PATH_MS And GameTime - HCT0 < 3600 Then HCPath = HCPath & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) & ";" : HCPathT = GameTime
	If HCLast <> "" And InStr(HCSaw, HCLast) = 0 Then HCSaw = HCSaw & HCLast & "+"
	If (HCSumMode = 0 And (HCLast <> "" Or GameTime - HCT0 > 4000 Or (GameTime - HCT0 > 900 And HCBall.y > 470))) Or (HCSumMode = 1 And GameTime - HCT0 > 9000) Then
		Debug.Print "hc.summittest mode=" & HCSumMode & " v=" & HCThr & " off=" & HCX0 & " maxz=" & Round(HCMaxZ) & " saw=" & HCSaw & " end=" & HCLast & "@" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) & " ms=" & (GameTime - HCT0)
		If HC_SUMMIT_PATH = 1 Then Debug.Print "hc.summitpath mode=" & HCSumMode & " v=" & HCThr & " off=" & HCX0 & " pts=" & HCPath
		HCPath = "" : HCPathT = 0
		HCRidgeV = HC_RIDGE_V
		HCTrial = HCTrial + 1 : HCPhase = 0
	End If
End Sub

' The feed test (M22, after the owner's first game on the Frame: six Icefall shots, six falls into the crevasse 1.1 to
' 1.7 s after the Icefall's top). A ball is shot up the Icefall from its foot at two speeds and comes off the landing
' into the right inlane and down the right terrace bat. The bat does one of: nothing ("rest"), is held up from the
' start ("held"), or is pressed for HC_FEED_HOLD_MS a set time after the ball passed the Icefall's top ("press", 500
' to 1750 ms in steps of 50: a rolling ball does not raise the bat's Collide event, so the clock is the top's). A
' trial ends when the ball is in the pit ("fall"), in a saucer, on the Fixed Line, or still on the terrace 5 s after
' the top ("kept"). Logged: how far up the terrace the ball got after the press ("upto", its least y: a ball sent
' back up has one under 600) and the time from the top to the end. --const HC_FEED_HOLD_MS=9000: a press that is held.
Const HC_FEED_HOLD_MS = 400
Const HC_FEED_V1 = 45           ' the two speeds up the Icefall's foot (45 is the scripted game's; 52 comes off the landing
Const HC_FEED_V2 = 60           ' straight onto the bat and is in the pit a second after the top)
Const HC_FEED_PATH = 0         ' 1: the paths of the "rest" and "held" trials too (hc.feedpath, every 30 ms from the top)
Dim HCFeedTop, HCFeedMode, HCFeedV, HCFeedFlipAt, HCFeedUpAt, HCFeedMinY
Sub HC_FeedTest
	Dim w, done, v, tag
	If HCPhase = 0 Then
		If HCTrial >= 56 Then
			HC_Flip 1, False
			HC_Place 476, 1420, 25 : Debug.Print "hc.test.done" : HCPhase = 99 : Exit Sub
		End If
		HCFeedMode = HCTrial Mod 28                  ' 0 rest, 1 held, 2 to 27: a press 500 to 1750 ms after the top
		HCFeedV = Array(HC_FEED_V1, HC_FEED_V2)(HCTrial \ 28)
		HC_Flip 1, False
		HC_Place 551, 1000, 25
		HCBall.velx = 7.6 * HCFeedV / 45 : HCBall.vely = -HCFeedV
		HC_PitchReset
		If HCFeedMode = 1 Then HC_Flip 1, True
		HCLast = "" : HCOut = "" : HCBatTouch = False : HCBatAt = 0 : HCFeedTop = 0 : HCFeedFlipAt = 0 : HCFeedUpAt = 0
		HCFeedMinY = 9999 : HCPath = "" : HCPathT = 0
		HCT0 = GameTime : HCPhase = 1
		Exit Sub
	End If
	If HCPhase <> 1 Then Exit Sub
	If HCFeedTop = 0 Then
		If HCBall.z > 118 And HCBall.z < 150 And HCBall.x > 528 And HCBall.x < 618 And HCBall.y > 536 And HCBall.y < 628 Then HCFeedTop = GameTime
	End If
	If HCFeedMode >= 2 And HCFeedTop > 0 Then
		If HCFeedFlipAt = 0 And GameTime - HCFeedTop >= 500 + (HCFeedMode - 2) * 50 Then HCFeedFlipAt = GameTime : HC_Flip 1, True
		If HCFeedFlipAt > 0 And HCFeedUpAt = 0 And GameTime - HCFeedFlipAt >= HC_FEED_HOLD_MS Then HCFeedUpAt = GameTime : HC_Flip 1, False
		If HCFeedFlipAt > 0 And HCBall.z > 110 And HCBall.y < HCFeedMinY Then HCFeedMinY = HCBall.y
	End If
	If HC_FEED_PATH = 1 And HCFeedMode < 2 And HCFeedTop > 0 And GameTime - HCPathT >= 30 Then
		HCPath = HCPath & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) & ";" : HCPathT = GameTime
	End If
	done = False
	w = HC_Where(HCBall)
	If HCLast <> "" Then
		HCOut = HCLast : done = True
	ElseIf w = "fixedline" Then
		HCOut = "fixedline" : done = True
	ElseIf HCFeedTop = 0 And GameTime - HCT0 > 4000 Then
		HCOut = "short@" & Round(HCBall.x) & "," & Round(HCBall.y) : done = True
	ElseIf HCFeedTop > 0 And GameTime - HCFeedTop > 700 And HCBall.z < 80 And HCBall.z > 0 Then
		If HCBall.x > 296 And HCBall.x < 396 And HCBall.y > 790 And HCBall.y < 870 Then HCOut = "fall" Else HCOut = "off@" & Round(HCBall.x) & "," & Round(HCBall.y)
		done = True
	ElseIf HCFeedTop > 0 And GameTime - HCFeedTop > 5000 Then
		HCOut = "kept@" & Round(HCBall.x) & "," & Round(HCBall.y) : done = True
	End If
	If done Then
		If HCFeedMode = 0 Then
			tag = "rest"
		ElseIf HCFeedMode = 1 Then
			tag = "held"
		Else
			tag = "press" & (500 + (HCFeedMode - 2) * 50)
		End If
		v = -1 : If HCFeedTop > 0 Then v = GameTime - HCFeedTop
		Debug.Print "hc.feed v=" & HCFeedV & " bat=" & tag & " out=" & HCOut & " upto=" & Round(HCFeedMinY) & " top_to_end=" & v
		If HC_FEED_PATH = 1 And HCFeedMode < 2 Then Debug.Print "hc.feedpath v=" & HCFeedV & " bat=" & tag & " pts=" & HCPath
		HCTrial = HCTrial + 1 : HCPhase = 0
	End If
End Sub

' The crevasse test (M22): a ball is dropped into the pit, as a fall off the terrace, and the bat swings once,
' HC_CREV_T0 ms after the plug gives way and HC_CREV_DT later each trial (HC_CREV_N of them). Then
' HC_CREV_HAMMER balls with the button hammered (a press every 60 ms from the plug's going, the first at a different
' moment each), four with no swing, and (M24) two shot at the crevasse's target, which must not go in ("target"; until
' M24 two put in the mouth). A trial ends 2.2 s after the ball is at the way out; a
' ball that reached the bottom is hauled up (no game: HC_CrevHaul), so every trial must end at the way out. Logged: when
' the bat swung and where the ball was, what the ball met first ("out": the way out, by the bat; "deep": the bottom)
' and when, how many swings the bat made, and (M24) the throw out of the pit: how high the ball rose (popz) and where
' it first came down on the table (land).
Const HC_CREV_N = 44
Const HC_CREV_T0 = 300
Const HC_CREV_DT = 15
Const HC_CREV_HAMMER = 8
Dim HCCrevT0I, HCCrevFirst, HCCrevFirstT, HCCrevFlipX, HCCrevFlipY, HCCrevFlipT, HCCrevEndAt, HCCrevRel0, HCCrevSwings, HCCrevSeenFlip, HCCrevHamAt
Dim HCCrevPopZ, HCCrevLand
Sub HC_CrevTest
	Dim n, t, rel
	n = HC_CREV_N + HC_CREV_HAMMER + 6
	If HCPhase = 0 Then
		If HCTrial >= n Then
			HC_Place 476, 1420, 25 : Debug.Print "hc.test.done" : HCPhase = 99 : Exit Sub
		End If
		If HCTrial < HC_CREV_N Then
			HCThr = HC_CREV_T0 + HCTrial * HC_CREV_DT
		ElseIf HCTrial < HC_CREV_N + HC_CREV_HAMMER Then
			HCThr = -2
		Else
			HCThr = -1
		End If
		If HCTrial >= n - 2 Then
			HC_Place 346, HC_PIT_FRONT_Y + 130, 25
			HCBall.vely = -(12 + 16 * (HCTrial - (n - 2)))
		Else
			HC_Place CrevassePit.x, CrevassePit.y, 60
		End If
		HCCrevPopZ = 0 : HCCrevLand = ""
		HCLast = "" : HCCrevFirst = "" : HCCrevFirstT = 0 : HCCrevFlipX = 0 : HCCrevFlipY = 0 : HCCrevFlipT = 0
		HCCrevEndAt = 0 : HCCrevRel0 = HCCrevRelAt : HCPath = "" : HCPathT = 0 : HCCrevSwings = 0 : HCCrevSeenFlip = HCCrevFlipAt
		HCCrevHamAt = 0
		HCT0 = GameTime : HCPhase = 1
		Exit Sub
	End If
	If HCPhase <> 1 Then Exit Sub
	t = GameTime - HCT0
	If HCCrevFlipAt <> HCCrevSeenFlip Then HCCrevSeenFlip = HCCrevFlipAt : HCCrevSwings = HCCrevSwings + 1
	If HCCrevRelAt <> HCCrevRel0 Then
		rel = GameTime - HCCrevRelAt
		If HC_FAN_PATH = 1 And HCBall.z < -30 And GameTime - HCPathT >= 20 Then
			HCPath = HCPath & Round(HCBall.x) & "," & Round(HCBall.y) & ";" : HCPathT = GameTime
		End If
		If HCThr > 0 And HCCrevFlipT = 0 And rel >= HCThr Then
			HCCrevFlipAt = -100000
			HC_CrevFlip
			HCCrevFlipX = HCBall.x : HCCrevFlipY = HCBall.y : HCCrevFlipT = rel
		ElseIf HCThr = -2 And HCCrevFirst = "" And GameTime - HCCrevHamAt >= 60 And rel >= (HCTrial - HC_CREV_N) * 55 Then
			HCCrevHamAt = GameTime
			HC_CrevFlip                       ' (the button, hammered: the bat's own rest decides when it swings)
			If HCCrevFlipT = 0 And HCCrevFlipAt = GameTime Then HCCrevFlipX = HCBall.x : HCCrevFlipY = HCBall.y : HCCrevFlipT = rel
		End If
		If HCCrevFirst = "" Then
			If HCLast = "crevout" Then HCCrevFirst = "out" : HCCrevFirstT = rel
			If HCLast = "crevdeep" Then HCCrevFirst = "deep" : HCCrevFirstT = rel
		End If
	End If
	If HCCrevEndAt = 0 And HCLast = "crevout" Then HCCrevEndAt = GameTime
	If HCCrevEndAt = 0 And HCLast = "crevtarget" Then HCCrevEndAt = GameTime : HCCrevFirst = "target" : HCCrevFirstT = t
	If HCCrevEndAt > 0 And HCBall.z > 0 Then
		If HCBall.z > HCCrevPopZ Then HCCrevPopZ = HCBall.z
		If HCCrevLand = "" And HCCrevPopZ > 60 And HCBall.z < 27 Then HCCrevLand = Round(HCBall.x) & "," & Round(HCBall.y)
	End If
	If (HCCrevEndAt > 0 And GameTime - HCCrevEndAt > 2200) Or t > 14000 Then
		If HCCrevEndAt = 0 Then HCCrevFirst = HCCrevFirst & "+stays@" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z)
		Debug.Print "hc.crevfan trial=" & HCTrial & " mark=" & HCThr & " flip=" & Round(HCCrevFlipX) & "," & Round(HCCrevFlipY) & " flipms=" & HCCrevFlipT & _
			" first=" & HCCrevFirst & " ms=" & HCCrevFirstT & " swings=" & HCCrevSwings & " end=" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) & _
			" popz=" & Round(HCCrevPopZ) & " land=" & HCCrevLand & " total=" & t
		If HC_FAN_PATH = 1 Then Debug.Print "hc.crevpath trial=" & HCTrial & " pts=" & HCPath
		HCTrial = HCTrial + 1 : HCPhase = 0
	End If
End Sub

' The crowd test (M22): three balls into the crevasse at once, as a multiball can send them: one dropped into the
' pit, one over it at the same moment, and 300 ms later one more, on the balls lying there (M24: until then the
' second was set in the mouth). Eight times. No swing: each must be taken down in its turn, reach the bottom, be hauled
' up and be thrown out of the pit (or, one waiting in the pit, be thrown clear of it for a ball coming up), and none
' may be left below. Logged: how many came out, how many were thrown clear, how long it took, how many are still
' under the playfield.
Dim HCCrowdB(2), HCCrowdO0, HCCrowdAdded, HCCrowdC0
HCCrowdAdded = False
Sub HC_CrowdSet(b, x, y, z)
	b.x = x : b.y = y : b.z = z
	b.velx = 0 : b.vely = 0 : b.velz = 0
	b.AngMomX = 0 : b.AngMomY = 0 : b.AngMomZ = 0
End Sub
Sub HC_CrowdTest
	Dim t, i, left
	If HCPhase = 0 Then
		If HCTrial >= 8 Then
			Debug.Print "hc.test.done" : HCPhase = 99 : Exit Sub
		End If
		If Not HCCrowdAdded Then
			HCCrowdAdded = True
			Set HCCrowdB(0) = HCBall
			Set HCCrowdB(1) = HCTestKicker.CreateSizedballWithMass(BallSize / 2, BallMass)
			HCTestKicker.Kick 0, 0
			HC_CrowdSet HCCrowdB(1), 430, 1500, 25
			Set HCCrowdB(2) = HCTestKicker.CreateSizedballWithMass(BallSize / 2, BallMass)
			HCTestKicker.Kick 0, 0
			HC_CrowdSet HCCrowdB(2), 520, 1500, 25
		End If
		If Not HCHeld Is Nothing Then HC_Kick HCHeld, 0, 0
		HCCrowdO0 = HCCrevOuts : HCCrowdC0 = HCCrevClears
		HC_CrowdSet HCCrowdB(0), CrevassePit.x, CrevassePit.y, 60
		HC_CrowdSet HCCrowdB(1), CrevassePit.x, CrevassePit.y, 114
		HC_CrowdSet HCCrowdB(2), 700, 1300, 25
		HCT0 = GameTime : HCPhase = 1
		Exit Sub
	End If
	t = GameTime - HCT0
	If HCPhase = 1 And t >= 300 Then
		HC_CrowdSet HCCrowdB(2), CrevassePit.x, CrevassePit.y, 150
		HCPhase = 2
		Exit Sub
	End If
	If HCPhase <> 2 Then Exit Sub
	left = HC_CrevCount(0, 2000, 0, 2200)
	If (HCCrevOuts - HCCrowdO0 + HCCrevClears - HCCrowdC0 >= 3 And left = 0 And t > 3000) Or t > 40000 Then
		Debug.Print "hc.crowd trial=" & HCTrial & " outs=" & (HCCrevOuts - HCCrowdO0) & " cleared=" & (HCCrevClears - HCCrowdC0) & " ms=" & t & " below=" & left & _
			" at=" & Round(HCCrowdB(0).x) & "," & Round(HCCrowdB(0).y) & "," & Round(HCCrowdB(0).z) & " " & Round(HCCrowdB(1).x) & "," & Round(HCCrowdB(1).y) & "," & Round(HCCrowdB(1).z) & _
			" " & Round(HCCrowdB(2).x) & "," & Round(HCCrowdB(2).y) & "," & Round(HCCrowdB(2).z)
		HCTrial = HCTrial + 1 : HCPhase = 3 : HCT0 = GameTime
	End If
	If HCPhase = 3 Then HCPhase = 0       ' (the next round starts at once: the balls are set down again wherever they are)
End Sub

' The loop test (M14): balls sent up the left orbit at 24 speeds and places, each one's path logged (hc.looppath)
' until it is back below y 1500, in a saucer, or 7 s have passed: where the loop comes back down the right side.
' Build with --const HC_COULOIR_OPEN=1 (the gates held open, as in a game).
Sub HC_LoopTest
	If HCPhase = 0 Then
		If HCTrial >= 24 Then
			HC_Place 476, 1420, 25 : Debug.Print "hc.test.done" : HCPhase = 99 : Exit Sub
		End If
		HC_Place 48 + (HCTrial Mod 4) * 9, 1000, 25
		HCBall.vely = -(22 + (HCTrial \ 4) * 3) : HCBall.velx = 0
		HCPath = "" : HCPathT = 0 : HCT0 = GameTime : HCLast = "" : HCPhase = 1
		Exit Sub
	End If
	If HCPhase <> 1 Then Exit Sub
	If GameTime - HCPathT >= 20 Then HCPath = HCPath & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) & ";" : HCPathT = GameTime
	If (HCBall.y > 1500 And GameTime - HCT0 > 500) Or HCLast <> "" Or GameTime - HCT0 > 7000 Then
		Debug.Print "hc.looppath trial=" & HCTrial & " v=" & (22 + (HCTrial \ 4) * 3) & " end=" & HCLast & "@" & Round(HCBall.x) & "," & Round(HCBall.y) & " pts=" & HCPath
		HCTrial = HCTrial + 1 : HCPhase = 0
	End If
End Sub

' The ROPE test (M11): a game is started, and the served ball is rolled at each of the four ROPE targets in turn from
' 48 in front of it, square to its face; after the fourth a rope must be fixed.
Dim HCRopeT0Ropes
Sub HC_RopeTest
	Dim t, b, fx, fy, px, py, n
	t = GameTime - HCT0
	If HCPhase = 0 Then Table1_KeyDown StartGameKey : HCT0 = GameTime : HCPhase = 1 : Exit Sub
	If HCPhase = 1 And t > 200 Then Table1_KeyUp StartGameKey : HCT0 = GameTime : HCPhase = 2 : HCTrial = 0 : Exit Sub
	If HCPhase = 2 And t > 4000 Then HCRopeT0Ropes = HCRRopes : HCPhase = 3 : HCT0 = GameTime - 2000 : Exit Sub
	If HCPhase = 3 And t > 1800 Then
		If HCTrial >= 4 Then
			Debug.Print "hc.ropetest done ropes=" & HCRopeT0Ropes & "->" & HCRRopes & " lit=" & HCRRopeLit(1) & HCRRopeLit(2) & HCRRopeLit(3) & HCRRopeLit(4)
			Debug.Print "hc.test.done"
			HCPhase = 99
			Exit Sub
		End If
		Set b = HC_Carry(False)
		If b Is Nothing Then Set b = HC_Carry(True)
		If b Is Nothing Then
			If t > 20000 Then Debug.Print "hc.ropetest FAIL no ball" : Debug.Print "hc.test.done" : HCPhase = 99
			Exit Sub
		End If
		If HCTrial > 0 Then Debug.Print "hc.ropetest after=" & HCTrial & " lit=" & HCRRopeLit(1) & HCRRopeLit(2) & HCRRopeLit(3) & HCRRopeLit(4) & " ropes=" & HCRRopes
		fx = 194 / Sqr(194 * 194 + 56 * 56) : fy = 56 / Sqr(194 * 194 + 56 * 56)
		n = Array(41, 81, 121, 161)(HCTrial)
		px = 104 + fx * n - fy * 3 : py = 802 + fy * n + fx * 3
		HC_Send b, px - fy * 62, py + fx * 62, 25, fy * 9, -fx * 9     ' (62 out: at 70 the first started against the orbit's guide wall; a drop target's hit box reaches further out than a standup's)
		HCTrial = HCTrial + 1 : HCT0 = GameTime
	End If
End Sub

' The launch test (M10): a ball on the plunger, plunged with the button held from 0.12 to 0.9 s, fourteen times;
' logged: what it met first (the Storm's bumpers, the radio spinner, Camp I's saucer, or nothing: fell back), and its
' track. Then a ball is set in the pocket under the Icefall twice: the search must lift it out.
Dim HCLaunchS0, HCLaunchB0, HCLaunchFirst, HCLaunchHold
Sub HC_LaunchTest
	Dim t
	If HCPhase = 0 Then
		If HCTrial >= 14 Then HCPhase = 5 : Exit Sub
		HC_Place 900, 1900, 25           ' (it rolls down onto the plunger's tip and rests at y 1955, as a served ball does)
		HCT0 = GameTime : HCPhase = 1
		Exit Sub
	End If
	t = GameTime - HCT0
	If HCPhase = 1 And t > 1500 Then
		HCLaunchHold = HC_LAUNCH_H0 + HC_LAUNCH_DH * HCTrial
		HCLaunchS0 = HCSpinTotal : HCLaunchB0 = HCBumps : HCLaunchFirst = "" : HCLast = "" : HCTrack = "" : HCFallT = 0
		If HC_LAUNCH_V0 > 0 Then
			HCLaunchHold = HC_LAUNCH_V0 + HC_LAUNCH_DV * HCTrial
			HCBall.velx = 0 : HCBall.vely = -HCLaunchHold : HCBall.velz = 0
		Else
			Plunger.Pullback                  ' (the plunger itself: its button does nothing with no game on)
			vpmTimer.AddTimer HCLaunchHold, "Plunger.Fire '"
		End If
		HCT0 = GameTime : HCPhase = 2
		Exit Sub
	End If
	If HCPhase = 2 Then
		If HCLaunchFirst = "" Then
			If HCBumps > HCLaunchB0 Then HCLaunchFirst = "storm"
			If HCSpinTotal > HCLaunchS0 Then HCLaunchFirst = "spinner"
			If HCLast <> "" Then HCLaunchFirst = HCLast
		End If
		If HC_FAN_PATH = 1 Then           ' (a fine track with heights: --const HC_FAN_PATH=1)
			If t >= HC_TRACK_MS * (HCFallT + 1) And HCFallT < 140 * 30 / HC_TRACK_MS Then
				HCTrack = HCTrack & " " & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z)
				If HC_TRACK_MS < 30 Then HCTrack = HCTrack & "," & Round(HCBall.VelX, 2) & "," & Round(HCBall.VelY, 2) & "," & Round(HCBall.VelZ, 2)
				HCFallT = HCFallT + 1
			End If
		ElseIf t >= 400 * (HCFallT + 1) And HCFallT < 10 Then
			HCTrack = HCTrack & " " & Round(HCBall.x) & "," & Round(HCBall.y)
			HCFallT = HCFallT + 1
		End If
		If t > 7000 Then
			If HCLaunchFirst = "" Then HCLaunchFirst = "nothing"
			Debug.Print "hc.launch hold=" & HCLaunchHold & " first=" & HCLaunchFirst & " spins=" & (HCSpinTotal - HCLaunchS0) & " bumps=" & _
				(HCBumps - HCLaunchB0) & " saucer=" & HCLast & " track=" & HCTrack & " end=" & HC_Where(HCBall) & "@" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z)
			HCTrial = HCTrial + 1 : HCPhase = 0
		End If
		Exit Sub
	End If
	If HCPhase = 5 Then HC_Place 545, 755, 25 : HCT0 = GameTime : HCPhase = 6 : Exit Sub
	If HCPhase = 6 And t > 8000 Then
		Debug.Print "hc.pocketcheck from=545,755 now=" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) & " inside=" & HC_InPocket(HCBall)
		HC_Place 600, 790, 25 : HCT0 = GameTime : HCPhase = 7 : Exit Sub
	End If
	If HCPhase = 7 And t > 8000 Then
		Debug.Print "hc.pocketcheck from=600,790 now=" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) & " inside=" & HC_InPocket(HCBall)
		HC_Place 905, 330, 25 : HCT0 = GameTime : HCPhase = 8 : Exit Sub     ' a ball let fall onto the shooter lane's gate
	End If
	If HCPhase = 8 And t > 4000 Then
		Debug.Print "hc.gatecheck from=905,330 now=" & HC_Where(HCBall) & "@" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) & " saucer=" & HCLast
		HC_Place 476, 1420, 25
		Debug.Print "hc.test.done"
		HCPhase = 99
	End If
End Sub

' The lean test: a ball is set at rest against each pop bumper in turn (the first place is where the owner's game on
' the Mac ended with a script error on 2026-11-10). The skirt timer must fire the bumper under it, and the script
' must go on. Run it on the Mac's VPX 10.8.0 as well: the Frame's build forgives what that one does not.
Dim HCLeanCount : HCLeanCount = 0
Sub HC_LeanTest
	Dim spots
	spots = Array(587, 257, 570, 372, 604, 470)
	If HCPhase = 0 Then
		If HCTrial >= 3 Then
			HC_Place 476, 1420, 25
			Debug.Print "hc.leantest leans=" & HCLeanCount
			Debug.Print "hc.test.done"
			HCPhase = 99
			Exit Sub
		End If
		HC_Place spots(HCTrial * 2), spots(HCTrial * 2 + 1), 25
		HCT0 = GameTime : HCPhase = 1
		Exit Sub
	End If
	If HCPhase = 1 And GameTime - HCT0 > 1500 Then HCTrial = HCTrial + 1 : HCPhase = 0
End Sub

' One trial: the ball rolls down an inlane onto a flipper, which flips when the ball passes a mark on the bat.
Sub HC_Fan
	Dim n, w, done, upper
	upper = (HC_TEST = 3)
	n = HC_FAN_N
	If HCPhase = 0 Then
		If HCTrial >= 2 * n Or (HC_FAN_FROM > 0 And HCTrial >= n) Then
			HC_Place 476, 1420, 25
			Debug.Print "hc.test.done"
			HCPhase = 99
			Exit Sub
		End If
		HCSide = HCTrial \ n
		If upper Then
			If HCSide = 0 Then HCThr = 252 + (HCTrial Mod n) * 0.8 * HC_FAN_STEP Else HCThr = 440 - (HCTrial Mod n) * 0.8 * HC_FAN_STEP     ' (2.4 apart; HC_FAN_STEP=1.5 for 1.2)
			If HCSide = 0 Then HC_Place 204, 585, 125 Else HC_Place 487, 600, 128
			HC_PitchReset
			If HC_FAN_PITCH_DOWN = 1 Then Pitch1.IsDropped = True : Pitch2.IsDropped = True : Pitch3.IsDropped = True
		Else
			If HCSide = 0 Then HCThr = 296 + (HCTrial Mod n) * HC_FAN_STEP Else HCThr = 578 - (HCTrial Mod n) * HC_FAN_STEP
			If HC_FAN_FROM > 0 Then HCSide = 0 : HCThr = HC_FAN_FROM + HCTrial * HC_FAN_STEP
			If HCSide = 0 Then HC_Place 133, 1520, 25 Else HC_Place 741, 1520, 25
		End If
		HCLast = "" : HCFlipT = 0 : HCCrossed = False : HCCrossX = 0 : HCCrossA = 0 : HCMinY = 9999 : HCMaxZ = 0 : HCOut = "" : HCSaw = "" : HCFallT = 0
		HCX0 = HCSpinTotal : HCPath = "" : HCPathT = 0
		HCT0 = GameTime : HCPhase = 1
		Exit Sub
	End If
	If HCPhase <> 1 Then Exit Sub
	done = False
	If HCFlipT = 0 Then
		If (HCSide = 0 And HCBall.x >= HCThr) Or (HCSide = 1 And HCBall.x <= HCThr) Then
			HCFlipT = GameTime
			HC_Button upper, HCSide, True
		ElseIf GameTime - HCT0 > 6000 Then
			HCOut = "noflip" : done = True
		End If
	Else
		If GameTime - HCFlipT > 220 And GameTime - HCFlipT < 260 Then
			HC_Button upper, HCSide, False
		End If
		If HCBall.y < HCMinY Then HCMinY = HCBall.y
		If HCBall.z > HCMaxZ Then HCMaxZ = HCBall.z
		If HC_FAN_PATH = 1 And GameTime - HCPathT >= 20 Then
			HCPath = HCPath & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) & ";" : HCPathT = GameTime
		End If
		If Not HCCrossed Then
			If (upper And HCBall.y < 600) Or ((Not upper) And HCBall.y < 1300) Then
				HCCrossed = True : HCCrossX = HCBall.x
				HCCrossA = HC_Atan2(HCBall.velx, -HCBall.vely) * 57.29578
			End If
		End If
		w = HC_Where(HCBall)
		If w <> "field" And w <> "drain" And InStr(HCSaw, w) = 0 Then HCSaw = HCSaw & w & "+"
		If HCLast <> "" Then
			HCOut = HCLast : done = True
		ElseIf upper Then
			If w = "fixedline" Then
				HCOut = "fixedline" : done = True
			ElseIf HCFallT = 0 Then
				If w <> "terrace" And GameTime - HCFlipT > 300 Then HCFallT = GameTime
				If GameTime - HCFlipT > 4500 Then HCOut = "stays" : done = True
			ElseIf GameTime - HCFallT > 2500 Then
				HCOut = "fall:missed@" & Round(HCBall.x) & "," & Round(HCBall.y) : done = True
			End If
		Else
			If w = "terrace" Then HCOut = "terrace" : done = True
			If w = "drain" Or (HCBall.y > 1925 And GameTime - HCFlipT > 500) Then HCOut = "drain" : done = True
			If GameTime - HCFlipT > 5000 Then HCOut = "time:" & w & "@" & Round(HCBall.x) & "," & Round(HCBall.y) & ",v" & Round(Sqr(HCBall.velx ^ 2 + HCBall.vely ^ 2), 1) : done = True
		End If
	End If
	If done Then
		HC_Button upper, HCSide, False
		Debug.Print "hc.fan test=" & HC_TEST & " side=" & HCSide & " mark=" & HCThr & " crossx=" & Round(HCCrossX) & " ang=" & Round(HCCrossA, 1) & _
			" miny=" & Round(HCMinY) & " maxz=" & Round(HCMaxZ) & " out=" & HCOut & " saw=" & HCSaw & " spins=" & (HCSpinTotal - HCX0)
		If HC_FAN_PATH = 1 Then Debug.Print "hc.fanpath trial=" & HCTrial & " side=" & HCSide & " mark=" & HCThr & " out=" & HCOut & " pts=" & HCPath
		HCTrial = HCTrial + 1 : HCPhase = 0
	End If
End Sub

' The pop bumper soak. Three balls in four drop down a lane, the fourth is shot up from below. A trial ends when the
' ball leaves the pops (down the table, round the orbit, down the Couloir, into a saucer), comes to rest, or runs out
' of time; "rest" and "time" are the failures.
Dim HCBumps, HCStillT, HCX0, HCKind
HCBumps = 0
' The storm blows itself out: a ball that has taken HC_STORM_HITS bumps inside eight seconds finds the bumpers weak for
' two seconds, and falls out of them. (In the soak one ball in sixty stayed 26 seconds and took 187 bumps.)
Const HC_STORM_HITS = 16          ' (36 until M12; the owner, 2026-11-11: "you can get stuck on bumpers too long")
Const HC_STORM_WEAK_MS = 3000
Dim HCStormN, HCStormT0, HCStormWeakUntil
HCStormN = 0 : HCStormT0 = 0 : HCStormWeakUntil = 0
Sub HC_Bump(n)
	HCBumps = HCBumps + 1
	If n = 1 Then
		HCD 105, 2                       ' (0.1.3: DOF)
	ElseIf n = 4 Then
		HCD 106, 2
	ElseIf n = 5 Then
		HCD 107, 2
	End If
	HCF_Pop n
	HCR_Pop                          ' the rules count the Storm's hits (a thunderclap)
	If GameTime - HCStormT0 > 8000 Then HCStormT0 = GameTime : HCStormN = 0
	HCStormN = HCStormN + 1
	If HCStormN >= HC_STORM_HITS And HCStormWeakUntil = 0 Then
		HCStormWeakUntil = GameTime + HC_STORM_WEAK_MS
		Bumper1.Force = 3 : Bumper4.Force = 3 : Bumper5.Force = 3
		Debug.Print "hc.storm weak t=" & GameTime
	End If
End Sub
Sub HC_StormTick
	If HCStormWeakUntil > 0 And GameTime > HCStormWeakUntil Then
		HCStormWeakUntil = 0 : HCStormN = 0 : HCStormT0 = GameTime
		Bumper1.Force = 10 : Bumper4.Force = 10 : Bumper5.Force = 10
	End If
End Sub

Sub HC_Soak
	Dim j, sp, done
	If HCPhase = 0 Then
		If HCTrial >= HC_SOAK_N Then
			HC_Place 476, 1420, 25
			Debug.Print "hc.test.done"
			HCPhase = 99
			Exit Sub
		End If
		HCKind = HCTrial Mod 4 : j = HCTrial \ 4
		If HCKind = 3 Then
			HCX0 = 696 + ((j * 7) Mod 9) * 5     ' clear of the ramp's skirt, which a ball at 676 clipped
			HC_Place HCX0, 960, 25
			HCBall.velx = (((j * 5) Mod 7) - 3) * 0.8
			HCBall.vely = -(26 + (j Mod 5) * 4)
		Else
			' kind 0 the left lane, 1 the right lane, 2 onto the island's top from above (a ball coming round the arch)
			If HCKind = 0 Then
				HCX0 = 560 + (((j * 7) Mod 11) - 5) * 2.8
			ElseIf HCKind = 1 Then
				HCX0 = 724 + (((j * 7) Mod 11) - 5) * 2.8
			Else
				HCX0 = 642 + (((j * 7) Mod 11) - 5) * 7
			End If
			If HCKind = 2 Then HC_Place HCX0, 98, 25 Else HC_Place HCX0, 150, 25
			HCBall.velx = (((j * 5) Mod 7) - 3) * 0.6
			HCBall.vely = 2 + (j Mod 5) * 1.5
		End If
		HCLast = "" : HCOut = "" : HCBumps = 0
		HCT0 = GameTime : HCStillT = GameTime : HCPhase = 1
		Exit Sub
	End If
	If HCPhase <> 1 Then Exit Sub
	done = False
	sp = Sqr(HCBall.velx ^ 2 + HCBall.vely ^ 2 + HCBall.velz ^ 2)
	If sp > 0.4 Then HCStillT = GameTime
	If HCLast <> "" Then
		HCOut = HCLast : done = True
	ElseIf HCBall.y > 1010 Then
		HCOut = "down@" & Round(HCBall.x) : done = True
	ElseIf HCBall.x < 500 And HCBall.z < 60 Then
		HCOut = "orbit" : done = True
	ElseIf HCBall.y > 800 And HCKind <> 3 Then
		HCOut = "down@" & Round(HCBall.x) : done = True
	ElseIf HCBall.x > 772 And HCBall.y > 300 And HCBall.y < 760 Then
		HCOut = "couloir" : done = True
	ElseIf GameTime - HCStillT > 2000 Then
		HCOut = "rest@" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) : done = True
	ElseIf GameTime - HCT0 > 30000 Then
		HCOut = "time@" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) : done = True
	End If
	If done Then
		Debug.Print "hc.soak trial=" & HCTrial & " kind=" & HCKind & " x0=" & Round(HCX0) & " out=" & HCOut & " ms=" & (GameTime - HCT0) & " bumps=" & HCBumps
		HCTrial = HCTrial + 1 : HCPhase = 0
	End If
End Sub

' The belay test. Balls let go above each lower outlane, eight with the line up (they should reach the inlane) and
' two with it down (they should not); then eight rolled at the terrace lip with the post up (they should stop on it).
Sub HC_BelayTest
	Dim j, x, done
	If HCPhase = 0 Then
		If HCTrial >= 32 Then
			HCBelayUp(0) = False : HCBelayUp(1) = False : HC_BelaySet
			HC_Place 476, 1420, 25
			Debug.Print "hc.test.done"
			HCPhase = 99
			Exit Sub
		End If
		HCBelayUp(0) = False : HCBelayUp(1) = False
		HCWindOn = False : HCWindowUntil = GameTime + 100000000
		If HCTrial < 20 Then
			HCSide = HCTrial Mod 2 : j = HCTrial \ 2
			HCKind = 0 : If j < 8 Then HCKind = 1
			' (M14: half from above the outlane as before, half already in it, below the guide's post, as a ball draining
			' down the side; the outlane is 58 wide, so a ball's centre there is between 49 and 57)
			If j Mod 2 = 0 Then
				x = 52 + (j Mod 4) * 7
				If HCSide = 1 Then x = 874 - x
				HC_Place x, 1385, 25
			Else
				x = 50 + (j Mod 4) * 2
				If HCSide = 1 Then x = 873 - x
				HC_Place x, 1520, 25
			End If
			HCBall.velx = ((j \ 4) Mod 2 * 2 - 1) * 1.5 * (1 - 2 * HCSide)
			HCBall.vely = 3 + ((j \ 2) Mod 2) * 6        ' (M12: every other ball fast, as one coming down the outlane from above)
			HCBelayUp(HCSide) = (HCKind = 1)
		ElseIf HCTrial >= 28 Then
			' (M14: a ball down each inlane past its shut gate and sill, twice: it must reach the flipper)
			HCSide = HCTrial Mod 2 : HCKind = 0 : j = HCTrial - 28
			x = 132 : If HCSide = 1 Then x = 873 - x
			HC_Place x, 1500, 25
			HCBall.vely = 3 + (j \ 2) * 6
		Else
			HCSide = 2 : HCKind = 1 : j = HCTrial - 20
			x = 322 + j * 6
			HC_Place x, 690, 125
			HCBall.vely = 2 + (j Mod 3) * 2
			HCBelayUp(0) = True
		End If
		HCX0 = x
		HCBelayAt(0) = GameTime : HCBelayAt(1) = GameTime     ' or the two-second limit drops a line the test has just raised
		HC_BelaySet
		HCLast = "" : HCOut = "" : HCT0 = GameTime : HCPhase = 1
		Exit Sub
	End If
	If HCPhase <> 1 Then Exit Sub
	If HCBelayUp(0) Then HCBelayAt(0) = GameTime
	If HCBelayUp(1) Then HCBelayAt(1) = GameTime
	done = False
	If HCSide = 2 Then
		If GameTime - HCT0 > 2500 Then
			If HCBall.z > 110 And HCBall.y < 800 Then HCOut = "held" Else HCOut = "fell"
			HCOut = HCOut & "@" & Round(HCBall.x) & "," & Round(HCBall.y) : done = True
		End If
	ElseIf HCBall.y > 1700 Then        ' (M14: below the gates; 1600 until M13)
		If (HCSide = 0 And HCBall.x > 100) Or (HCSide = 1 And HCBall.x < 773) Then HCOut = "inlane" Else HCOut = "outlane"
		done = True
	ElseIf GameTime - HCT0 > 6000 Then
		HCOut = "time@" & Round(HCBall.x) & "," & Round(HCBall.y) : done = True
	End If
	If done Then
		Debug.Print "hc.belaytest trial=" & HCTrial & " where=" & HCSide & " up=" & HCKind & " x0=" & Round(HCX0) & " out=" & HCOut & " ms=" & (GameTime - HCT0)
		HCTrial = HCTrial + 1 : HCPhase = 0
	End If
End Sub

' The rest map: the trap finder. A ball is let go at each point of a grid (on the terrace when HC_REST_Z is 125, on the
' ground when it is 25), with the wind off. A trial ends when a saucer takes the ball, it leaves the area (falls off
' the terrace, takes the Fixed Line, reaches the lower flippers), comes to rest (a trap: logged with where) or runs
' out of time. HC_REST_PART splits the columns between two runs.
Const HC_REST_X0 = 122
Const HC_REST_X1 = 506
Const HC_REST_Y0 = 396
Const HC_REST_Y1 = 776
Const HC_REST_Z = 125
Const HC_REST_STEP = 22
Const HC_REST_VX = 0
Const HC_REST_VY = 0
Const HC_REST_PART = -1      ' -1 every column, 0 the even ones, 1 the odd ones
Sub HC_Rest
	Dim nx, ny, ix, iy, sp, done, w
	nx = Int((HC_REST_X1 - HC_REST_X0) / HC_REST_STEP) + 1
	ny = Int((HC_REST_Y1 - HC_REST_Y0) / HC_REST_STEP) + 1
	If HCPhase = 0 Then
		Do
			ix = HCTrial \ ny
			If HC_REST_PART < 0 Or ix >= nx Then Exit Do
			If ix Mod 2 = HC_REST_PART Then Exit Do
			HCTrial = HCTrial + ny
		Loop
		If ix >= nx Then
			HC_Place 476, 1420, 25
			Debug.Print "hc.test.done"
			HCPhase = 99
			Exit Sub
		End If
		iy = HCTrial Mod ny
		HCWindOn = False : HCWindowUntil = GameTime + 100000000
		HCX0 = HC_REST_X0 + ix * HC_REST_STEP : HCKind = HC_REST_Y0 + iy * HC_REST_STEP
		HC_Place HCX0, HCKind, HC_REST_Z
		HCBall.velx = HC_REST_VX : HCBall.vely = HC_REST_VY
		HC_PitchReset
		HCLast = "" : HCOut = "" : HCT0 = GameTime : HCStillT = GameTime : HCPhase = 1
		Exit Sub
	End If
	If HCPhase <> 1 Then Exit Sub
	done = False
	sp = Sqr(HCBall.velx ^ 2 + HCBall.vely ^ 2 + HCBall.velz ^ 2)
	If sp > 0.3 Then HCStillT = GameTime
	w = HC_Where(HCBall)
	If HCLast <> "" Then
		HCOut = HCLast : done = True
	ElseIf w = "fixedline" Then
		HCOut = "fixedline" : done = True
	ElseIf HC_REST_Z > 100 And HCBall.z < 80 And GameTime - HCT0 > 200 Then
		HCOut = "off@" & Round(HCBall.x) & "," & Round(HCBall.y) : done = True
	ElseIf HCBall.y > 1560 Then
		HCOut = "down@" & Round(HCBall.x) : done = True
	ElseIf GameTime - HCStillT > 1500 Then
		HCOut = "rest@" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) : done = True
	ElseIf GameTime - HCT0 > 9000 Then
		HCOut = "time@" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) : done = True
	End If
	If done Then
		Debug.Print "hc.rest x0=" & HCX0 & " y0=" & HCKind & " out=" & HCOut & " ms=" & (GameTime - HCT0)
		HCTrial = HCTrial + 1 : HCPhase = 0
	End If
End Sub

' The wind test: balls let go on the disc while it turns, at rest and rolling slowly. Each must be off the disc in a
' few seconds; "held" is the failure (the first disc carried a slow ball round until a flipper hit it).
Sub HC_WindTest
	Dim j, a, r, d, done
	If HCPhase = 0 Then
		If HCTrial >= 36 Then
			HC_Place 476, 1420, 25
			Debug.Print "hc.test.done"
			HCPhase = 99
			Exit Sub
		End If
		j = HCTrial
		a = (j Mod 12) * 0.5236 : r = ((j \ 12) Mod 3) * 20 + 4
		HCWindOn = True
		HCX0 = HC_WIND_X + r * Cos(a) : HCKind = HC_WIND_Y + r * Sin(a)
		HC_Place HCX0, HCKind, 125
		If j Mod 2 = 1 Then HCBall.velx = Cos(a * 3) * 2 : HCBall.vely = Sin(a * 3) * 2
		HCLast = "" : HCOut = "" : HCT0 = GameTime : HCPhase = 1
		Exit Sub
	End If
	If HCPhase <> 1 Then Exit Sub
	done = False
	d = Sqr((HCBall.x - HC_WIND_X) ^ 2 + (HCBall.y - HC_WIND_Y) ^ 2)
	If HCBall.z < 80 Or d > HC_WIND_R + 20 Then
		HCOut = "off@" & Round(HCBall.x) & "," & Round(HCBall.y) & ",v" & Round(Sqr(HCBall.velx ^ 2 + HCBall.vely ^ 2), 1) : done = True
	ElseIf GameTime - HCT0 > 6000 Then
		HCOut = "held@" & Round(HCBall.x) & "," & Round(HCBall.y) : done = True
	End If
	If done Then
		Debug.Print "hc.wind x0=" & Round(HCX0) & " y0=" & Round(HCKind) & " out=" & HCOut & " ms=" & (GameTime - HCT0)
		HCTrial = HCTrial + 1 : HCPhase = 0
	End If
End Sub

' The kick-out test: a ball is put in each saucer in turn, six times, and followed after the saucer lets it go. Logged:
' where it is 0.6, 1.2 and 2.4 s after the kick, where it first reaches flipper height (on the ground y 1760, on the
' terrace y 690), and where it is after 5 s. No flipper moves.
Dim HCKickAt, HCTrack, HCCrossT, HCCrossV
Const HC_KICK_ONLY = -1        ' -1 every saucer in turn, or one of them (0 basecamp, 1 camp1, 2 the crevasse's target, 3 fall, ...)
Sub HC_KickTest
	Dim k, names, z, t, done, upper
	names = Array("basecamp", "camp1", "target", "fall", "camp2", "camp3", "summit", "fixedline")
	If HCPhase = 0 Then
		If HCTrial >= 48 Then
			HC_Place 476, 1420, 25
			Debug.Print "hc.test.done"
			HCPhase = 99
			Exit Sub
		End If
		HCSide = HCTrial \ 6
		If HC_KICK_ONLY >= 0 Then
			HCSide = HC_KICK_ONLY
			If HCTrial >= 6 Then HC_Place 476, 1420, 25 : Debug.Print "hc.test.done" : HCPhase = 99 : Exit Sub
		End If
		Select Case HCSide
			Case 0 : Set k = BaseCamp : z = 30
			Case 1 : Set k = Kicker1 : z = 30
			Case 2 : Set k = Nothing      ' (M24) no saucer: a ball shot at the crevasse's target, from a roll to a flipper's shot
			Case 3 : Set k = CrevassePit : z = 60
			Case 4 : Set k = Camp2 : z = 130
			Case 5 : Set k = Camp3 : z = 130
			Case 6 : Set k = Summit : z = 130
			Case 7 : Set k = Nothing      ' no saucer: a ball let go at the top of the Fixed Line
		End Select
		HCWindOn = False : HCWindowUntil = GameTime + 100000000
		HC_PitchReset
		If HCSide = 6 Then Pitch1.IsDropped = True : Pitch2.IsDropped = True : Pitch3.IsDropped = True   ' as when a ball has climbed them
		HCLast = "" : HCOut = "" : HCTrack = "" : HCKickAt = 0 : HCCrossed = False : HCT0 = GameTime : HCPhase = 1
		If HCSide = 2 Then
			HC_Place 346 + ((HCTrial Mod 6) - 2.5) * 7, HC_PIT_FRONT_Y + 130, 25
			HCBall.vely = -(12 + 5 * (HCTrial Mod 6))
		ElseIf k Is Nothing Then
			HC_Place 134 + ((HCTrial Mod 6) - 2.5) * 1.6, 806, 122
			HCBall.vely = 2 + (HCTrial Mod 6)       ' from a dribble to a hard shot
			HCKickAt = GameTime : HCLast = "line"
		Else
			HC_Place k.x + ((HCTrial Mod 6) - 2.5) * 1.6, k.y, z
		End If
		Exit Sub
	End If
	If HCPhase <> 1 Then Exit Sub
	done = False
	If HCKickAt = 0 Then
		If HCLast <> "" And HCHeld Is Nothing Then HCKickAt = GameTime
		If GameTime - HCT0 > 4000 And HCKickAt = 0 Then HCOut = "nokick@" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) & " last=" & HCLast : done = True
	Else
		t = GameTime - HCKickAt
		upper = (HCBall.z > 110)
		If t >= 300 * (HCFallT + 1) And HCFallT < 12 Then       ' every 0.3 s
			HCTrack = HCTrack & " " & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z)
			HCFallT = HCFallT + 1
		End If
		If Not HCCrossed Then
			If (upper And HCBall.y > 690) Or ((Not upper) And HCBall.y > 1760) Then
				HCCrossed = True : HCCrossX = HCBall.x : HCCrossT = t : HCCrossV = Sqr(HCBall.velx * HCBall.velx + HCBall.vely * HCBall.vely)
			End If
		End If
		If t > 5000 Then HCOut = HC_Where(HCBall) & "@" & Round(HCBall.x) & "," & Round(HCBall.y) & "," & Round(HCBall.z) : done = True
		' (a ball off the block of ice is followed to the flippers' line and no further: left to drain, the trough's
		' kicker held it, and every second shot stood still where it was set down)
		If HCSide = 2 And HCCrossed Then HCOut = "flippers@" & Round(HCBall.x) : done = True
	End If
	If done Then
		Debug.Print "hc.kick saucer=" & names(HCSide) & " track=" & HCTrack & " flipx=" & Round(HCCrossX) & " flipt=" & HCCrossT & " flipv=" & Round(HCCrossV, 1) & " end=" & HCOut & " saw=" & HCLast
		HCTrial = HCTrial + 1 : HCPhase = 0 : HCFallT = 0 : HCCrossX = 0 : HCCrossT = 0 : HCCrossV = 0
	End If
End Sub

' The rules test: one scripted game (M7). The first ball is plunged as a player would (how many spins does a plunge
' give the radio?). Then, with balls carried by hand: Camp I refuses a ball before its radio task; balls are sent up
' through the spinner until it is done; Camp I; (M24) a ball shot at the crevasse's target (it must shake, pay, and
' not go in); (M22) a ball into the crevasse by the pit with no swing (a rope
' must haul it out) and one with the left flipper's key pressed as it lands on the bat (it must get out
' unroped, and be paid); balls are sent up the Icefall until it is fixed; Camp II; Camp III refuses a ball before its prayers;
' balls are rolled at the mani wheels until they are said; Camp III, the Pitches, the Summit, everyone carried home.
' The second expedition has its tasks set done by the rig and the Wind Horse three prayers off: one wheel hit must
' give the Wind Horse and a rescue. Then Camp I, Camp II, Base Camp twice (turning back), and nothing more is
' touched: the climber from Camp II is lost, so the ball must end; later a drain must spend the rescue; the game
' must end by itself. It logs the rules' state at every step; the rules log their own events (hcr.).
Function HC_InTrough(b)
	HC_InTrough = (b.y > 1835 And b.x > 600 And b.x < 860) Or b.y > 1935
End Function

' A ball the test may carry: one in the shooter lane, or (anywhere True) any ball on the table that is not in the
' trough or held in a saucer
Function HC_Carry(anywhere)
	Dim i, balls, b
	Set HC_Carry = Nothing
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.x > 860 And b.y > 1500 And b.y < 1960 Then
			Set HC_Carry = b
			Exit Function
		End If
	Next
	If Not anywhere Then Exit Function
	For i = 0 To UBound(balls)
		Set b = balls(i)
		' (not one below the flippers: it is draining, or already on its way from the outhole to the trough, and the
		' rules have counted it out)
		If b.x < 856 And b.y < 1885 And Not HC_InTrough(b) And Not HC_InSaucer(b) Then
			Set HC_Carry = b
			Exit Function
		End If
	Next
End Function

Sub HC_Put(b, k, z)
	If b.x > 860 Then BIPL = False       ' carried out of the shooter lane: its trigger does not see a ball vanish
	b.x = k.x : b.y = k.y : b.z = z
	b.velx = 0 : b.vely = 0 : b.velz = 0
	b.AngMomX = 0 : b.AngMomY = 0 : b.AngMomZ = 0
End Sub

' no ball in or near a saucer on the ground (the scripted game: before a ball is set down in it)
Function HC_KickerClear(k)
	Dim i, balls, b
	HC_KickerClear = True
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If Abs(b.x - k.x) < 70 And Abs(b.y - k.y) < 70 And b.z < 90 Then HC_KickerClear = False
	Next
End Function

Sub HC_RulesLog(what)
	Debug.Print "hc.rules " & what & " t=" & GameTime & " game=" & HCRGame & " ball=" & HCRBall & " stage=" & HCRStage & " bip=" & BIP & " free=" & HCR_Free & _
		" locked=" & HCRLocked & " ropes=" & HCRRopes & " resc=" & HCRRescues & " radio=" & HCRRadio & " ice=" & HCRIce & " pray=" & HCRPrayers & _
		" horse=" & HCMHorse & " banks=" & HCMBanks & " mult=" & HCR_Mult & " descent=" & HCRDescent & " home=" & HCRHome & _
		" lost=" & HCRLost & " party=" & HCRParty & " exp=" & HCRExpedition & " o2=" & HCRO2 & " o2on=" & HCRO2On & " falls=" & HCRFalls & _
		" search=" & HCRSearch & " partyon=" & HCRPartyOn & " safe=" & HCRSafe & " score=" & PlayerScore(1) & HC_BallsAt
End Sub

' where every ball outside the trough is, for the log
Function HC_BallsAt
	Dim i, balls, b
	HC_BallsAt = " queue=" & HCRServeQueue & " auto=" & HCRAuto & " bipl=" & BIPL & " at"
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If Not HC_InTrough(b) Or b.x >= 860 Then HC_BallsAt = HC_BallsAt & " " & Round(b.x) & "," & Round(b.y) & "," & Round(b.z)
	Next
End Function

' The left flipper's button pressed for a moment: did the bat move? (Live in a game, dead with no game on: the owner
' found the flippers live after a game was over, with a climber's ball rolling home from a camp, 2026-11-11.)
Dim HCProbeTag : HCProbeTag = ""
Sub HC_FlipProbe(tag)
	HCProbeTag = tag
	Table1_KeyDown LeftFlipperKey
	vpmTimer.AddTimer 250, "HC_FlipProbeEnd '"
End Sub
Sub HC_FlipProbeEnd
	Debug.Print "hc.flipprobe " & HCProbeTag & " moved=" & (Abs(LeftFlipper.CurrentAngle - LeftFlipper.StartAngle) > 5) & " game=" & HCRGame
	Table1_KeyUp LeftFlipperKey
End Sub

' a ball set down at a place with a speed
Sub HC_Send(b, x, y, z, vx, vy)
	If b.x > 860 Then BIPL = False       ' carried out of the shooter lane: its trigger does not see a ball vanish
	b.x = x : b.y = y : b.z = z
	b.velx = vx : b.vely = vy : b.velz = 0
	b.AngMomX = 0 : b.AngMomY = 0 : b.AngMomZ = 0
End Sub

Dim HCCrevR0, HCCrevO0, HCCrevS0, HCCrevSwung, HCCrevSc0, HCCrevLostTried, HCCrevL0, HCCrevH0, HCCrevI0
HCCrevSwung = False : HCCrevLostTried = False : HCCrevL0 = 0
' a ball in the crevasse's lower level, or Nothing
Function HC_CrevBall
	Dim i, balls
	Set HC_CrevBall = Nothing
	balls = GetBalls
	For i = 0 To UBound(balls)
		If balls(i).z < -30 Then Set HC_CrevBall = balls(i)
	Next
End Function

Sub HC_RulesTest
	Dim b, t, wx, wy, k
	t = GameTime - HCDemoT
	Select Case HCDemoStep
		Case 0
			Table1_KeyDown StartGameKey : HCDemoStep = 1 : HCDemoT = GameTime
		Case 1
			If t > 200 Then Table1_KeyUp StartGameKey : HCDemoStep = 2 : HCDemoT = GameTime
		Case 2          ' the first ball, plunged as a player would
			Set b = HC_Carry(False)
			If Not b Is Nothing And t > 2500 Then
				HC_RulesLog "served" : HCX0 = HCSpinTotal
				HC_FlipProbe "in-game"
				Table1_KeyDown PlungerKey
				vpmTimer.AddTimer 900, "Table1_KeyUp PlungerKey '"
				HCDemoStep = 20 : HCDemoT = GameTime
			ElseIf t > 15000 Then
				HC_RulesLog "FAIL no ball served" : HCDemoStep = 90
			End If
		Case 20         ' Camp I before its radio task: it must refuse
			If t > 5500 Then
				Set b = HC_Carry(True)
				If Not b Is Nothing Then
					HC_RulesLog "plunge-spins=" & (HCSpinTotal - HCX0)
					HCKind = 0
					If Not HCR_CampOpen(1) Then HCKind = 1 : HCLast = "" : HC_Put b, Kicker1, 30
					HCDemoStep = 21 : HCDemoT = GameTime : HCTrial = 0
				ElseIf t > 30000 Then
					HC_RulesLog "FAIL no ball after the plunge" : HCDemoStep = 90
				End If
			End If
		Case 21         ' ... then up through the spinner until the radio is made
			If t > 3200 Then
				If HCKind = 1 Then HC_RulesLog "camp1-before-radio caught=" & (HCLast = "camp1") & " (M10: shut, the ball runs on)"
				If HCKind = 1 And HCRStage <> 0 Then
					HC_RulesLog "FAIL Camp I stood before its task" : HCDemoStep = 90
				ElseIf HCR_CampOpen(1) Then
					HC_RulesLog "radio-done passes=" & HCTrial : HCDemoStep = 22 : HCDemoT = GameTime
				ElseIf HCTrial >= 8 Then
					HC_RulesLog "FAIL the radio" : HCDemoStep = 90
				Else
					Set b = HC_Carry(True)
					If Not b Is Nothing Then
						HCKind = 0 : HCTrial = HCTrial + 1
						HC_RulesLog "up-the-orbit-" & HCTrial & " spins=" & (HCSpinTotal - HCX0)
						HC_Send b, 62, 965, 25, 0, -30
						HCDemoT = GameTime
					ElseIf t > 40000 Then
						HC_RulesLog "FAIL no ball for the orbit" : HCDemoStep = 90
					End If
				End If
			End If
		Case 22         ' Camp I, now open
			Set b = HC_Carry(True)
			If Not b Is Nothing And t > 1500 Then
				HC_RulesLog "to-camp1" : HC_Put b, Kicker1, 30 : HCDemoStep = 3 : HCDemoT = GameTime
			ElseIf t > 40000 Then
				HC_RulesLog "FAIL no ball for Camp I" : HCDemoStep = 90
			End If
		Case 3          ' it rides Camp I's line; then (M24) a shot at the crevasse's target; then into the crevasse by the pit, and no swing: a rope must haul it out
			Set b = HC_Carry(True)
			If HC_O2_TEST = 1 And HCO2Visits < 2 And HCRStage = 1 And t > 4000 And Not b Is Nothing Then
				HCO2Visits = HCO2Visits + 1         ' (M15) a bottle of oxygen from each visit
				HC_RulesLog "to-base-o2-" & HCO2Visits : HC_Put b, BaseCamp, 30 : HCDemoT = GameTime
			ElseIf HCRStage = 1 And t > 4000 And Not b Is Nothing Then
				HCCrevH0 = HCCrevHits : HCCrevI0 = HCCrevIns : HCCrevSc0 = PlayerScore(1)
				HC_RulesLog "to-crevasse-target" : HC_Send b, 346, HC_PIT_FRONT_Y + 130, 25, 0, -20 : HCDemoStep = 35 : HCDemoT = GameTime
			ElseIf t > 25000 Then
				HC_RulesLog "FAIL camp1" : HCDemoStep = 90
			End If
		Case 35         ' ... the target struck: paid, and nothing fell in; then a ball into the pit
			If HCCrevHits > HCCrevH0 And t > 2500 Then
				Set b = HC_Carry(True)
				If Not b Is Nothing Then
					If HCCrevIns <> HCCrevI0 Or PlayerScore(1) <= HCCrevSc0 Then
						HC_RulesLog "FAIL crevasse target ins=" & (HCCrevIns - HCCrevI0) & " paid=" & (PlayerScore(1) - HCCrevSc0)
					Else
						HC_RulesLog "crevasse-target hits=" & (HCCrevHits - HCCrevH0) & " paid=" & (PlayerScore(1) - HCCrevSc0)
					End If
					HCCrevR0 = HCRRopes : HCCrevO0 = HCCrevOuts
					HC_RulesLog "to-crevasse-pit-noswing" : HC_Put b, CrevassePit, 60 : HCDemoStep = 32 : HCDemoT = GameTime
				End If
			ElseIf t > 12000 Then
				HC_RulesLog "FAIL crevasse target not struck" : HCDemoStep = 90
			End If
		Case 32         ' ... hauled out, a rope spent
			If HCCrevOuts > HCCrevO0 And t > 1000 Then
				If HCRRopes <> HCCrevR0 - 1 Or HCRStage <> 1 Then
					HC_RulesLog "FAIL crevasse rope " & HCCrevR0 & "->" & HCRRopes
				Else
					HC_RulesLog "crevasse-hauled ropes=" & HCCrevR0 & "->" & HCRRopes
				End If
				HCDemoStep = 33 : HCDemoT = GameTime
			ElseIf t > 15000 Then
				HC_RulesLog "FAIL crevasse: nothing came out" : HCDemoStep = 90
			End If
		Case 33         ' then a fall into the pit, and the left flipper's key as the ball lands on the bat
			Set b = HC_Carry(True)
			If t > 3000 And Not b Is Nothing Then
				HCCrevR0 = HCRRopes : HCCrevO0 = HCCrevOuts : HCCrevS0 = HCCrevRelAt : HCCrevSwung = False : HCCrevSc0 = PlayerScore(1)
				HC_RulesLog "to-crevasse-pit" : HC_Put b, CrevassePit, 60 : HCDemoStep = 34 : HCDemoT = GameTime
			ElseIf t > 25000 Then
				HC_RulesLog "FAIL no ball for the crevasse" : HCDemoStep = 90
			End If
		Case 34         ' ... out by the bat: no rope spent, and paid
			If Not HCCrevSwung And HCCrevRelAt <> HCCrevS0 Then
				Set b = HC_CrevBall
				If Not b Is Nothing Then
					' (from 40 above the pivot: at this timer's 10 ms the key goes down 40 to 50 ms before the ball lands, and
					' at a screen's 60 frames a second 30 to 50 ms before: inside the 60 the bat allows. On the Mac's VPX
					' with the machine busy, at a dozen frames a second, the ball crossed the whole stretch between two
					' looks and the key was never pressed: run this test there with nothing else running.)
					If b.y >= CrevFlipper.y - 40 And b.y < CrevFlipper.y + 40 Then
						HCCrevSwung = True
						Table1_KeyDown LeftFlipperKey
						vpmTimer.AddTimer 120, "Table1_KeyUp LeftFlipperKey '"
					End If
				End If
			End If
			If HCCrevOuts > HCCrevO0 And t > 1000 Then
				If HCRRopes <> HCCrevR0 Or Not HCCrevSwung Or HCRCrevRun < 1 Or PlayerScore(1) <= HCCrevSc0 Then
					HC_RulesLog "FAIL crevasse escape swung=" & HCCrevSwung & " ropes=" & HCCrevR0 & "->" & HCRRopes & " run=" & HCRCrevRun
				Else
					HC_RulesLog "crevasse-escape ropes=" & HCRRopes & " paid=" & (PlayerScore(1) - HCCrevSc0)
				End If
				HCDemoStep = 30 : HCDemoT = GameTime : HCTrial = 0
			ElseIf t > 15000 Then
				HC_RulesLog "FAIL crevasse: nothing came out after the swing" : HCDemoStep = 90
			End If
		Case 30         ' ... then up the Icefall until it is fixed
			If t > 3400 Then
				If HCRStage <> 1 Then
					HC_RulesLog "FAIL Camp II stood before its task" : HCDemoStep = 90
				ElseIf HCR_CampOpen(2) Then
					HC_RulesLog "icefall-done tries=" & HCTrial : HCDemoStep = 31 : HCDemoT = GameTime
				ElseIf HCTrial >= 8 Then
					HC_RulesLog "FAIL the Icefall" : HCDemoStep = 90
				Else
					Set b = HC_Carry(True)
					If Not b Is Nothing Then
						HCTrial = HCTrial + 1
						HC_RulesLog "up-the-icefall-" & HCTrial
						HC_Send b, 551, 1000, 25, 7.6, -45
						HCDemoT = GameTime
					ElseIf t > 40000 Then
						HC_RulesLog "FAIL no ball for the Icefall" : HCDemoStep = 90
					End If
				End If
			End If
		Case 31         ' Camp II, now open (until M22 by the crevasse's ladder)
			Set b = HC_Carry(True)
			If Not b Is Nothing And t > 1500 Then
				HC_RulesLog "to-camp2" : HC_Put b, Camp2, 130 : HCDemoStep = 4 : HCDemoT = GameTime
			ElseIf t > 40000 Then
				HC_RulesLog "FAIL no ball for Camp II" : HCDemoStep = 90
			End If
		Case 4          ' Camp II keeps its climber; the next one is served: Camp III must refuse it before its prayers
			Set b = HC_Carry(False)
			If HCRStage = 2 And Not b Is Nothing And t > 3000 Then
				HC_RulesLog "to-camp3-early" : HC_Put b, Camp3, 130 : HCDemoStep = 40 : HCDemoT = GameTime : HCTrial = 0
			ElseIf t > 25000 Then
				HC_RulesLog "FAIL camp2" : HCDemoStep = 90
			End If
		Case 40         ' ... then a ball rolled at the mani wheels, one after the other, until the prayers are said
			If t > 3000 Then
				If HCRStage <> 2 Then
					HC_RulesLog "FAIL Camp III stood before its task" : HCDemoStep = 90
				ElseIf HCR_CampOpen(3) Then
					HC_RulesLog "prayers-done hits=" & HCTrial : HCDemoStep = 41 : HCDemoT = GameTime
				ElseIf HCTrial >= 14 Then
					HC_RulesLog "FAIL the prayers" : HCDemoStep = 90
				Else
					Set b = HC_Carry(True)
					If Not b Is Nothing Then
						HCTrial = HCTrial + 1
						k = ((HCTrial - 1) Mod 4) + 1
						HC_RulesLog "to-wheel-" & k
						wx = Array(0, 213, 248, 283, 394) : wy = Array(0, 480, 480, 480, 410)
						HC_Send b, wx(k), wy(k), 125, 0, -10 - 6 * ((HCTrial - 1) Mod 3)      ' a touch, a hit, a hard hit
						HCDemoT = GameTime
					ElseIf t > 40000 Then
						HC_RulesLog "FAIL no ball for the wheels" : HCDemoStep = 90
					End If
				End If
			End If
		Case 41         ' Camp III, now open
			Set b = HC_Carry(True)
			If Not b Is Nothing And t > 1500 Then
				HC_RulesLog "to-camp3" : HC_Put b, Camp3, 130 : HCDemoStep = 5 : HCDemoT = GameTime
			ElseIf t > 40000 Then
				HC_RulesLog "FAIL no ball for Camp III" : HCDemoStep = 90
			End If
		Case 5          ' the next climber: the three Pitches, one at a time (the roped party moves up with each), then the Summit
			Set b = HC_Carry(False)
			If HC_O2_TEST = 1 And HCRStage = 3 And Not b Is Nothing And t > 3000 Then
				HC_RulesLog "o2-field"              ' (M15) set down in the open field again and again: moving on the mountain, going nowhere
				HC_Send b, 476, 1420, 25, 0, -2
				HCDemoStep = 55 : HCDemoT = GameTime : HCFlipT = GameTime
			ElseIf HCRStage = 3 And Not b Is Nothing And t > 3000 Then
				HC_RulesLog "to-pitch-1"
				Pitch1.IsDropped = True : HC_Pitch 1
				HCDemoStep = 50 : HCDemoT = GameTime
			ElseIf t > 25000 Then
				HC_RulesLog "FAIL camp3" : HCDemoStep = 90
			End If
		Case 55         ' (M15) ... until the oxygen is gone: everyone comes down, the ball and the three in the camps
			If HCRDescent Then
				HC_RulesLog "o2-out party=" & HCRParty & " fromsummit=" & HCRFromSummit & " after=" & (Round(t / 1000, 1)) & "s"
				If HCRParty <> 4 Or HCRFromSummit Then HC_RulesLog "FAIL o2 party"
				HCDemoStep = 6 : HCDemoT = GameTime : HCCarried = 0
			ElseIf t > HCR_O2_MAX_MS + 30000 Then     ' (60 s until M21 raised the oxygen)
				HC_RulesLog "FAIL o2 never ran out" : HCDemoStep = 90
			ElseIf GameTime - HCFlipT > 1000 Then
				HCFlipT = GameTime
				Set b = HC_Carry(True)
				If Not b Is Nothing Then HC_Send b, 476, 1420, 25, 0, -2
			End If
		Case 50
			If t > 1200 Then
				Pitch2.IsDropped = True : HC_Pitch 2
				HCDemoStep = 51 : HCDemoT = GameTime
			End If
		Case 51
			If t > 1200 Then
				Pitch3.IsDropped = True : HC_Pitch 3
				HCDemoStep = 52 : HCDemoT = GameTime
			End If
		Case 52
			Set b = HC_Carry(False)
			If Not b Is Nothing And t > 1200 Then
				HC_RulesLog "to-shoulder"         ' (M23: set down on the Shoulder; its saucer sends it up the ridge to the top)
				HC_Put b, Ridge, HC_SHOULDER_Z + 45 : HCDemoStep = 6 : HCDemoT = GameTime : HCCarried = 0
			ElseIf t > 20000 Then
				HC_RulesLog "FAIL no ball for the summit" : HCDemoStep = 90
			End If
		Case 6          ' the descent: from 5 s on, every 1.8 s one ball is carried home (M16: all four inside the descent's
		                ' 12 s ball saver; at 9 s and 2.5 s the fourth was sometimes lost)
			' (M17: the first is carried to Camp I, the others to Base Camp; with HC_SEARCH_TEST only two, and the rest
			' are left to fall: two falls they get up from, then they are lost)
			If HCRDescent Then HCO2Lost = HCRLost : HCO2Summit = HCRFromSummit : HCO2Falls = HCRFalls : HCO2Home = HCRHome : HCO2Party = HCRParty      ' (read before the expedition resets them)
			If Not HCRDescent And t > 4000 Then
				' (M19) the last climber lost is counted in the same moment the descent ends: the tick before saw one fewer.
				' Everyone not home is lost by then (HCR_EndDescent), so the count is the party less the ones home.
				HCO2Lost = HCO2Party - HCO2Home
				HC_RulesLog "descent-over home=" & HCO2Home & " lost=" & HCO2Lost & " summit=" & HCO2Summit & " falls-left=" & HCO2Falls
				HCDemoT = GameTime : HCTrial = 0
				If HC_SEARCH_TEST = 1 And (HCO2Falls <> 0 Or HCO2Lost < 1) Then HC_RulesLog "FAIL falls"
				If HCTBDone And HC_TURNBACK_TEST = 1 And HCO2Lost <> 0 Then HC_RulesLog "FAIL turnback lost=" & HCO2Lost
				If HCTBDone And HC_TURNBACK_TEST = 2 And (HCO2Lost < 1 Or HCO2Home < 2) Then HC_RulesLog "FAIL turnback search home=" & HCO2Home & " lost=" & HCO2Lost
				If HCO2Lost = 0 And (HCO2Summit Or HCO2Home >= 2) Then
					HCDemoStep = 60      ' (M16) everyone home: the party (M19: without the summit too, the safe party)
				ElseIf HCO2Home >= 2 Then
					HCDemoStep = 65      ' (M17) the search party (M19: the summit reached or not)
				Else
					HCDemoStep = HCAfterParty
				End If
			ElseIf t > 5000 And GameTime - HCFlipT > 1800 And HCCarried < HCCarryMax And (HCCarried > 0 Or HC_KickerClear(Kicker1)) Then
				' (M24: the first is carried to Camp I only once Camp I's own climber has left it. Set down 80 ms before
				' that one was kicked out, the carried ball was thrown clear and never counted: the search test then had
				' one home and no search.)
				Set b = HC_Carry(True)
				If Not b Is Nothing Then
					HCCarried = HCCarried + 1 : HCFlipT = GameTime
					If HCCarried = 1 Then HC_RulesLog "carry-camp1" : HC_Put b, Kicker1, 30 Else HC_RulesLog "carry-home" : HC_Put b, BaseCamp, 30
				End If
			End If
			If t > 90000 Then HC_RulesLog "FAIL descent" : HCDemoStep = 90
		Case 60         ' (M16) the party: four balls, the ball saver; Base Camp a jackpot, the Icefall re-arms it
			If HCRPartyOn Then
				HC_RulesLog "party-start safe=" & HCRSafe & " music=" & HCA_Now : HCDemoStep = 61 : HCDemoT = GameTime
				If HCRSafe = HCO2Summit Then HC_RulesLog "FAIL party tone safe=" & HCRSafe & " summit=" & HCO2Summit      ' (M19)
			ElseIf t > 12000 Then
				HC_RulesLog "FAIL no party" : HCDemoStep = HCAfterParty : HCDemoT = GameTime
			End If
		Case 61
			Set b = HC_Carry(True)
			If t > 7000 And Not b Is Nothing Then
				HC_RulesLog "party-to-base-1" : HC_Put b, BaseCamp, 30 : HCDemoStep = 62 : HCDemoT = GameTime
			ElseIf t > 30000 Then
				HC_RulesLog "FAIL no party ball" : HCDemoStep = 64 : HCDemoT = GameTime
			End If
		Case 62         ' ... the jackpot taken: up the Icefall until it is re-armed
			If t > 3400 Then
				If HCRPartyJacks <> 1 Then
					HC_RulesLog "FAIL party jackpot 1" : HCDemoStep = 64 : HCDemoT = GameTime
				ElseIf HCRPartyLit Then
					HC_RulesLog "party-relit tries=" & HCTrial : HCDemoStep = 63 : HCDemoT = GameTime
				ElseIf HCTrial >= 6 Then
					HC_RulesLog "FAIL party relight" : HCDemoStep = 64 : HCDemoT = GameTime
				Else
					Set b = HC_Carry(True)
					If Not b Is Nothing Then
						HCTrial = HCTrial + 1
						HC_RulesLog "party-up-the-icefall-" & HCTrial
						HC_Send b, 551, 1000, 25, 7.6, -45
						HCDemoT = GameTime
					End If
				End If
			End If
		Case 63
			Set b = HC_Carry(True)
			If t > 1500 And Not b Is Nothing Then
				HC_RulesLog "party-to-base-2" : HC_Put b, BaseCamp, 30 : HCDemoStep = 64 : HCDemoT = GameTime
			End If
		Case 64         ' ... and nothing more touched: the saver runs out, the balls drain, the party ends with one left
			If Not HCRPartyOn And t > 3000 Then
				HC_RulesLog "party-over jackpots=" & HCRPartyJacks & " score=" & HCRPartyScore
				If HCRPartyJacks <> 2 Then HC_RulesLog "FAIL party jackpot 2"
				HCDemoStep = HCAfterParty : HCDemoT = GameTime
			ElseIf t > 120000 Then
				HC_RulesLog "FAIL party never ended" : HCDemoStep = 90
			End If
		Case 65         ' (M17) the search party: the ones home out again; the crevasse finds the lost, then the party
			If HCRSearch Then
				HC_RulesLog "search-start missing=" & HCRSearchLeft : HCDemoStep = 66 : HCDemoT = GameTime : HCTrial = 0 : HCFlipT = GameTime
			ElseIf t > 12000 Then
				HC_RulesLog "FAIL no search" : HCDemoStep = HCAfterParty : HCDemoT = GameTime
			End If
		Case 66
			If Not HCRSearch Then
				If HCRPartyOn Then
					HC_RulesLog "search-to-party found=" & HCRSearchFound & " of " & HCRSearchLeft & " safe=" & HCRSafe & " music=" & HCA_Now : HCDemoStep = 67 : HCDemoT = GameTime
					If HCRSafe = HCO2Summit Then HC_RulesLog "FAIL party tone safe=" & HCRSafe & " summit=" & HCO2Summit      ' (M19)
				Else
					HC_RulesLog "FAIL search ended found=" & HCRSearchFound & " of " & HCRSearchLeft : HCDemoStep = HCAfterParty : HCDemoT = GameTime
				End If
			ElseIf t > 6000 And GameTime - HCFlipT > 3500 Then
				Set b = HC_Carry(True)
				If Not b Is Nothing Then
					HCTrial = HCTrial + 1 : HCFlipT = GameTime
					' (M24: the search's shot is the crevasse's target; a ball fallen into the pit finds one too)
					HC_RulesLog "search-to-target-" & HCTrial : HC_Send b, 346, HC_PIT_FRONT_Y + 130, 25, 0, -20
				End If
			ElseIf t > 60000 Then
				HC_RulesLog "FAIL search" : HCDemoStep = HCAfterParty : HCDemoT = GameTime
			End If
		Case 67         ' ... the party after the search: nothing more touched, it ends with one left
			If Not HCRPartyOn And t > 3000 Then
				HC_RulesLog "party-over jackpots=" & HCRPartyJacks
				HCDemoStep = HCAfterParty : HCDemoT = GameTime
			ElseIf t > 120000 Then
				HC_RulesLog "FAIL party never ended" : HCDemoStep = 90
			End If
		Case 7          ' the second expedition: its tasks set done, the Wind Horse three prayers off; one wheel hit
			Set b = HC_Carry(True)
			If Not b Is Nothing And t > 5000 Then
				HCRRadio = HCR_RADIO_SPINS : HCRIce = HCR_ICEFALL_CLIMBS : HCRPrayers = HCR_PRAYERS_CAMP3
				HCMHorse = HCR_PRAYERS_HORSE - 3
				HCMRescueP = HCR_RescueNeed(HCR_PRAYERS_HORSE) - 3      ' (M16: the wheels' rescue has its own count)
				HC_RulesLog "exp2-to-wheel"
				HC_Send b, 248, 480, 125, 0, -22
				HCDemoStep = 70 : HCDemoT = GameTime
			ElseIf t > 30000 Then
				HC_RulesLog "FAIL expedition 2" : HCDemoStep = 90
			End If
		Case 70         ' ... the Wind Horse: double scores and a rescue; then Camp I
			If t > 3200 Then
				Set b = HC_Carry(True)
				If HCMBanks <> 1 Or HCRRescues <> 1 Or HCR_Mult <> 2 Then
					HC_RulesLog "FAIL wind horse" : HCDemoStep = 90
				ElseIf Not b Is Nothing Then
					HC_RulesLog "wind-horse earned=" & HCRRescueEarned & " next-need=" & HCR_RescueNeed(HCR_PRAYERS_HORSE) & "/" & HCR_RescueNeed(HCR_ICE_RESCUE)
					If HCR_RescueNeed(HCR_PRAYERS_HORSE) <> 2 * HCR_PRAYERS_HORSE Then HC_RulesLog "FAIL second rescue not doubled"
					HC_Put b, Kicker1, 30 : HCDemoStep = 8 : HCDemoT = GameTime
				ElseIf t > 30000 Then
					HC_RulesLog "FAIL no ball after the wheel" : HCDemoStep = 90
				End If
			End If
		Case 8          ' ... Camp II (whose climber stays); (M24) Base Camp once (a bottle, no question), Camp III, then the next ball twice to Base Camp
			Set b = HC_Carry(True)
			If HCRStage = 1 And t > 4000 And Not b Is Nothing Then
				HC_RulesLog "exp2-to-camp2" : HC_Put b, Camp2, 130 : HCDemoStep = 12 : HCDemoT = GameTime
			ElseIf t > 25000 Then
				HC_RulesLog "FAIL exp2 camp1" : HCDemoStep = 90
			End If
		Case 12         ' (M24) Base Camp with Camp II made: a bottle of oxygen, and nothing asked ...
			Set b = HC_Carry(False)
			If HCRStage = 2 And Not b Is Nothing And t > 3000 Then
				HCO2Before = HCRO2
				HC_RulesLog "to-base-early" : HC_Put b, BaseCamp, 30 : HCDemoStep = 121 : HCDemoT = GameTime
			ElseIf t > 25000 Then
				HC_RulesLog "FAIL exp2 camp2" : HCDemoStep = 90
			End If
		Case 121        ' ... then Camp III (its prayers set said)
			Set b = HC_Carry(True)
			If t > 3000 And Not b Is Nothing Then
				If HCRTurnBackUntil <> 0 Or HCRDescent Then HC_RulesLog "FAIL turn back asked before the summit attempt"
				If HCRO2 <= HCO2Before And HCO2Before < HCR_O2_MAX_MS Then HC_RulesLog "FAIL no bottle at Base Camp with Camp II made o2=" & HCO2Before & "->" & HCRO2
				HCRPrayers = HCR_PRAYERS_CAMP3
				HC_RulesLog "exp2-to-camp3 o2=" & HCO2Before & "->" & HCRO2 : HC_Put b, Camp3, 130 : HCDemoStep = 122 : HCDemoT = GameTime
			ElseIf t > 25000 Then
				HC_RulesLog "FAIL exp2 no ball after Base Camp" : HCDemoStep = 90
			End If
		Case 122        ' ... and on the summit attempt Base Camp twice turns back
			Set b = HC_Carry(False)
			If HCRStage = 3 And Not b Is Nothing And t > 3000 Then
				HC_RulesLog "to-base-1" : HC_Put b, BaseCamp, 30 : HCDemoStep = 9 : HCDemoT = GameTime
			ElseIf t > 25000 Then
				HC_RulesLog "FAIL exp2 camp3" : HCDemoStep = 90
			End If
		Case 9
			Set b = HC_Carry(True)
			If t > 2500 And Not b Is Nothing Then
				HC_RulesLog "to-base-2" : HC_Put b, BaseCamp, 30 : HCDemoStep = 10 : HCDemoT = GameTime
			ElseIf t > 20000 Then
				HC_RulesLog "FAIL turn back" : HCDemoStep = 90
			End If
		Case 10         ' turned back. Nothing more is touched: Camp II's climber is lost, the ball ends, the rescue is spent
			If HC_TURNBACK_TEST > 0 And Not HCTBDone And HCRDescent Then
				' (M19) ... or the climbers are carried home: all of them (the safe party) or one (the search, then the safe party)
				HCTBDone = True : HCAfterParty = 10 : HCCarried = 0 : HCFlipT = GameTime
				If HC_TURNBACK_TEST = 2 Then HCCarryMax = 1 Else HCCarryMax = 99
				HC_RulesLog "turnback-descent carry=" & HCCarryMax
				HCDemoStep = 6 : HCDemoT = GameTime
			ElseIf t > 6000 And Not HCRDescent Then
				Set b = HC_Carry(False)
				If Not b Is Nothing And GameTime - HCFlipT > 4000 Then
					HCFlipT = GameTime
					If Not HCCrevLostTried Then
						' (M22) the first of them falls into the crevasse with no rope left: it must be lost (to the trough)
						HCCrevLostTried = True : HCRRopes = 0 : HCCrevL0 = HCCrevLosts
						HC_RulesLog "to-crevasse-no-rope" : HC_Put b, CrevassePit, 60
					Else
						Table1_KeyDown PlungerKey
						vpmTimer.AddTimer 900, "Table1_KeyUp PlungerKey '"
					End If
				End If
			End If
			If Not HCRGame Then
				If HCCrevLostTried And HCCrevLosts <> HCCrevL0 + 1 Then HC_RulesLog "FAIL crevasse: the ball with no rope was not lost (" & (HCCrevLosts - HCCrevL0) & ")"
				HC_RulesLog "game-over" : HCDemoStep = 11 : HCDemoT = GameTime
			ElseIf t > 300000 Then
				HC_RulesLog "FAIL game never ended" : HCDemoStep = 90
			End If
		Case 11         ' the game is over: the flipper buttons must be dead
			If t > 2500 Then HC_FlipProbe "game-over" : HCDemoStep = 111 : HCDemoT = GameTime
		Case 111
			If t > 3500 Then HC_RulesLog "end" : HCDemoStep = 90
		Case 90
			Debug.Print "hc.test.done"
			HCPhase = 99
			HCTimer.Enabled = False
			HCDemoStep = 91
	End Select
	If GameTime >= HCNextLog Then
		HCNextLog = GameTime + 5000
		HC_RulesLog "tick step=" & HCDemoStep
	End If
End Sub

Sub HC_Button(upper, side, enabled)
	If upper Then
		HC_Flip side, enabled
	ElseIf side = 0 Then
		SolLFlipper enabled
	Else
		SolRFlipper enabled
	End If
End Sub

Function HC_Atan2(dy, dx)
	If dx > 0 Then
		HC_Atan2 = Atn(dy / dx)
	ElseIf dx < 0 Then
		If dy >= 0 Then HC_Atan2 = Atn(dy / dx) + 3.14159265 Else HC_Atan2 = Atn(dy / dx) - 3.14159265
	Else
		If dy > 0 Then HC_Atan2 = 1.5707963 Else HC_Atan2 = -1.5707963
	End If
End Function

' The demo: start a game, plunge, and flip when a ball is over a bat. Logs where the balls are once a second.
Sub HC_Demo
	Dim t, b, i, lf, rf, s
	t = GameTime - HCT0
	Select Case HCDemoStep
		Case 0 : Table1_KeyDown StartGameKey : HCDemoStep = 1 : HCDemoT = t
		Case 1 : If t - HCDemoT > 200 Then Table1_KeyUp StartGameKey : HCDemoStep = 2 : HCDemoT = t
		Case 2 : If t - HCDemoT > 2500 Then Table1_KeyDown PlungerKey : HCDemoStep = 3 : HCDemoT = t
		Case 3 : If t - HCDemoT > 1400 Then Table1_KeyUp PlungerKey : HCDemoStep = 4 : HCDemoT = t
		Case 4 : If t - HCDemoT > 9000 Then HCDemoStep = 2 : HCDemoT = t - 2000   ' plunge again now and then (a new ball, or one that came back)
	End Select
	lf = False : rf = False : s = ""
	For i = 0 To UBound(gBOT)
		Set b = gBOT(i)
		If b.y < 1990 And b.x < 850 Then
			If b.z < 60 Then
				If b.x > 296 And b.x < 392 And b.y > 1770 And b.y < 1880 Then lf = True
				If b.x > 482 And b.x < 578 And b.y > 1770 And b.y < 1880 Then rf = True
			ElseIf b.z > 110 Then
				If b.x > 252 And b.x < 318 And b.y > 700 And b.y < 770 Then lf = True   ' the terrace flippers are on the same buttons
				If b.x > 374 And b.x < 440 And b.y > 700 And b.y < 770 Then rf = True
			End If
			s = s & " " & HC_Where(b) & "(" & Round(b.x) & "," & Round(b.y) & "," & Round(b.z) & ")"
		End If
	Next
	If lf Then
		If HCLFOn = 0 Then SolLFlipper True : HCLFOn = t
	ElseIf HCLFOn <> 0 And t - HCLFOn > 180 Then
		SolLFlipper False : HCLFOn = 0
	End If
	If rf Then
		If HCRFOn = 0 Then SolRFlipper True : HCRFOn = t
	ElseIf HCRFOn <> 0 And t - HCRFOn > 180 Then
		SolRFlipper False : HCRFOn = 0
	End If
	If t >= HCNextLog Then
		Debug.Print "hc.demo t=" & Round(t / 1000) & s
		HCNextLog = HCNextLog + 1000
	End If
	If t > HC_DEMO_MS Then
		Debug.Print "hc.test.done"
		HCPhase = 99
		HCTimer.Enabled = False
	End If
End Sub

If HC_TEST <> 0 Then
	HCTimer.Interval = 10
	HCTimer.Enabled = True
End If

'*******************************************
'	ZHCR: The Mountain Remembers: rules (first pass, 2026-11-10)
'*******************************************
' An expedition. Establish Camp I, II and III in that order, climb the three Pitches and stand on the Summit; then
' bring everyone home.
'   Camp I    the hole behind its windbreak in the middle of the lower field (M14; the saucer at the Couloir's foot
'             until then).
'   Camp II   on the terrace, reached by the Icefall and the terrace's flippers. Its climber stays. (Until M22 a
'             ladder across the crevasse, once fixed, led a ball shot into its mouth straight to it.)
'   Camp III  on the terrace. Its climber stays too. It opens the Pitches.
'   Summit    behind the third Pitch. It starts the descent: everyone who stayed in a camp comes out, and each ball
'             shot into Base Camp is a climber home. All of them home is the big award.
' The mountain remembers: camps and their climbers stay through the end of a ball.
'   Ropes     each catch on a belay (either outlane's gate, the post at the terrace lip) spends one, and so does
'             each haul out of the crevasse (below). They come from the four ROPE targets (R, O, P, E: three until
'             M10), from every camp established and from the skill shot's supply drop, and every one is said on
'             the display (HCR_GainRope). (M25: until then also, unsaid, from the first visit to Base Camp on every
'             ball, and from the mani wheels' blessings. The owner, 2026-11-20: "Seems like we are getting too many
'             rope from another source".)
'   The crevasse (M22) a ball that falls off the terrace's lip falls into the
'             crevasse: one narrow crack under the playfield, with a bat across its foot (the left flipper button
'             swings it once a press). The ball comes down the crack onto the bat and slides off its tip; a swing as
'             it lands sends it back up the crack and out (HCR_CREV_ESCAPE, more for each one in a row): thrown up
'             out of the pit under the lip, over its prow. (M24: nothing falls in from the table. Where the
'             crevasse's mouth was, M22 and M23, a block of ice stands on the prow's front for a ball to strike: a
'             blow pays HCR_CREV_TARGET, shakes what stands in and round the crevasse, and in the search party
'             finds a lost climber.)
'             A ball that is not struck out falls to the bottom: a rope hauls it up
'             and out, and is spent; with no rope it is gone (to the trough: the ball saver, a rescue or a fall on the
'             way down may still give it back). The owner, 2026-11-16: "a small dual table that you have to escape
'             from by making a shot and if you don't it uses one of your ropes ... If no rope it drains ... a timed
'             shot with a single flipper as it falls down through the crevasse".
'   Tasks     a camp must be opened before it can be established (the owner, 2026-11-11: "we need some stuff to
'             unlock each camp also, maybe you have to go through the spinner for some of them, hit the prayer wheels
'             so many times for the final camp, make a few ramp shots for the 2nd camp", and "overall I think the table
'             needs to be more difficult", "camp 3 is too easy"):
'               Camp I    the radio: HCR_RADIO_SPINS spins of the spinner in the left orbit (a full plunge gives about
'                         half of them)
'               Camp II   the Icefall fixed: HCR_ICEFALL_CLIMBS climbs of the ramp (until M22 that also fixed a
'                         ladder across the crevasse, which lifted a ball to Camp II and, later, to the terrace)
'               Camp III  HCR_PRAYERS_CAMP3 prayers: turns of the mani wheels
'             A task counts only while its camp is the next one (M14c; until then a task counted whenever it was
'             done, and lasted the expedition. The owner, 2026-11-12: "we should make it so you can't bank progress
'             during earlier stages, you must unlock the icefall after camp 1 and you must do all necessary prayer
'             wheels after camp 2. If you do repeated ramps or a bunch of prayer wheels we could have other rewards,
'             mainly points and the current extra ball"). Out of its task:
'               an Icefall climb  points that grow with the run (10,000 to 60,000), and every HCR_ICE_RESCUE of them
'                         the rescue (the one extra ball), or 100,000 when a rescue is held already
'               a prayer  points, a blessing every 27 and the Wind Horse at 108 (with its rescue), as before
'   Mani wheels  four prayer wheels at the massif's foot, on the terrace. A hit sets a wheel spinning, the harder the
'             longer, and every turn it makes is a prayer: points, and one toward Camp III. HCR_PRAYERS_HORSE prayers
'             are the WIND HORSE: every score doubled for HCM_HORSE_MS, and a rescue.
'   Rescue    an extra ball: a drained ball is brought back while a rescue is held. (M16) At most HCR_MAX_RESCUES (2) a
'             game, and the second costs twice the first: 108 prayers or 6 Icefall climbs out of task for the first,
'             216 or 12 for the second (the owner, 2026-11-12: "We should make the 2nd extra ball harder to get 2x as
'             many prayer wheel spins and cap at 2 total extra balls"). Until M16 one could be held at a time, and
'             one more was earned each time it was spent.
'             Only the Wind Horse gives one. (Until M6 "supplies" did this: one with each camp, and M6's supply line up
'             the left orbit. The owner, 2026-11-11: "the supply mechanic doesn't really make sense. Let's have some
'             more difficult way to earn a rescue that is an extra ball basically".)
'   Turning back  Base Camp twice within HCR_TURNBACK_MS during the summit attempt (Camp III made; from Camp II on until
'             M24. The owner, 2026-11-19: "The turn back option should only be during the summit attempt, camp 1 any
'             earlier is always oxygen"): the camps
'             bank and the climbers come down. The first visit asks (a horn's question, a radio pulse, the music
'             held down: the owner, 2026-11-11, "we need some audio indicating you are working on the choice to turn
'             back"). Until M6 it cost nothing: the ball in Base Camp counted as home, so the same ball went on to a
'             new expedition whatever became of the others, and each of them home paid as after a summit. Now the ball
'             goes on only if nobody is lost on the way down, and a turn-back pays less than a summit's descent.
'   Oxygen    (M15) the final ascent, from Camp III to the Summit, is climbed on oxygen: HCR_O2_MS of it, and
'             HCR_O2_VISIT_MS more for every visit to Base Camp before it (a bottle carried up). Its clock runs only
'             while a climber is moving on the mountain: not while every ball lies at the plunger or in a saucer. The
'             expedition keeps what is left through the end of a ball. The radio says when it runs low, never the
'             seconds. With none left everyone must go back: the climbers in the camps come out, as in a turn-back
'             (the camps do not bank). The owner, 2026-11-12: "Let's introduce an oxygen mechanic where you start
'             with 20 seconds of oxygen (don't make callouts for the seconds just say running low etc). Each visit to
'             base camp prior to the final ascent earns you 2 more second. If you run out of oxygen everyone has to go
'             back, all balls so far are released". (M16) 35 s to start, at most 90 s, a call for every bottle banked, and the oxygen left at the
'             summit pays HCR_O2_BONUS a second (the owner: "oxygen needs to start at 35 seconds not 20 and there should
'             be a callout when you bank. max 90 seconds total. yes bonus for left over oxygen"). (M21) 60 s to start,
'             at most 120 s (the owner, 2026-11-16: "increase the base time to do the final stage to 60 seconds and
'             the max to 120 seconds").
'   The party (M16) everyone home after a summit: a multiball of HCR_PARTY_BALLS at Base Camp, with a ball saver.
'             Base Camp is the party's jackpot, and a climb of the Icefall re-arms it, each one worth more. When one
'             ball is left the party is over and the next expedition climbs on with it. (The owner: "If everyone gets
'             home there should be a multiball with a big party that rearms".)
'   The way down (M17) two falls on each descent are not fatal: the climber gets back on their feet (the ball is
'             served again), and the third drain loses one. Camp I is a way home as good as Base Camp: its tent goes
'             up over the climber, who goes down the hole's well to the trough. (The owner, 2026-11-13: "Let's give
'             you 2 falls that people recover from during everyone coming home and let you go to either camp 1 or
'             basecamp".)
'   The search party (M17) after a summit with two or more home and some lost: a multiball of the ones home, in the
'             cold and the quiet. The crevasse gives up a lost climber, who joins the search (a ball served); when
'             everyone is found the party starts. When one ball is left the search is called off. (The owner: "let
'             the celebration happen if you get more than one home regardless but have it have a more somber tone if
'             some climbers were lost or maybe we could have a search party challenge instead".)
'   Safe at Base (M19) the party and the search follow every descent, the summit reached or not: turned back, or out of
'             oxygen, with everyone down it is the safe party (lamplight, not fireworks, its own music; jackpots of
'             HCR_SAFE_JACKPOT), and with two or more down and some lost the search, which ends in the safe party when
'             everyone is found. (The owner, 2026-11-13: "rescue and partty need to happen even if you don't get the
'             summit, party should have a different tone though more like glad everyone is safe we'll get it next
'             itme". Until M19 both asked for the summit, and a turn-back with everyone down said SAFE AT BASE and
'             climbed on.)
Const HCR_BALLS = 3
Const HCR_SAVER_MS = 9000
Const HCR_MAX_ROPES = 5
Const HCR_PRAYERS_BLESSING = 27   ' prayers to a blessing (a rope), on the way to the Wind Horse (M12)
Const HCR_MAX_RESCUES = 2          ' rescues a game can earn (M16; until then one held at a time)
Const HCR_TURNBACK_MS = 10000
Const HCR_RADIO_SPINS = 20         ' spins of the radio spinner that open Camp I
Const HCR_ICEFALL_CLIMBS = 3       ' climbs of the Icefall that open Camp II
Const HCR_PRAYERS_CAMP3 = 27       ' turns of the mani wheels that open Camp III
Const HCR_PRAYERS_HORSE = 108      ' turns for the Wind Horse
Const HCR_ICE_RESCUE = 6           ' Icefall climbs out of Camp II's task for a rescue (M14c)
Const HCM_HORSE_MS = 21000         ' (as long as its music: audio_mr.py horse)
Const HCR_O2_MS = 60000            ' oxygen for the final ascent (M15: 20 s; M16: 35; M21: 60)
Const HCR_O2_VISIT_MS = 2000       ' more for each visit to Base Camp before it
Const HCR_O2_MAX_MS = 120000       ' (M16) never more than this (M16: 90 s; M21: 120)
Const HCR_O2_BONUS = 10000         ' (M16) points for every second left at the summit (times the expedition)
Const HCR_PARTY_BALLS = 4          ' (M16) the party's multiball
Const HCR_PARTY_SAVER_MS = 20000
Const HCR_PARTY_JACKPOT = 250000   ' the first jackpot; each one after it this much more
Const HCR_DESCENT_FALLS = 2        ' (M17) drains on each descent a climber gets up from
Const HCR_CAMP1_HOLD_MS = 1700     ' (M17) Camp I on the way down: the tent stands over the climber this long first
Const HCR_SEARCH_SAVER_MS = 15000  ' (M17) the search party's ball saver
Const HCR_FOUND = 250000           ' (M17) a climber found: this, times how many found, times the expedition
Const HCR_SAFE_JACKPOT = 150000    ' (M19) the safe party's first jackpot (the summit's party: HCR_PARTY_JACKPOT)
Const HCR_SAFE_FOUND = 300000      ' (M19) everyone found after a descent without the summit (500,000 after one)
Dim HCRSafe : HCRSafe = False      ' (M19) the party, or the search, follows a descent without the summit
Dim HCRFalls, HCRSearch, HCRSearchLeft, HCRSearchFound, HCRSearchHome, HCRSearchN, HCRSearchMusic
HCRFalls = 0 : HCRSearch = False : HCRSearchLeft = 0 : HCRSearchFound = 0 : HCRSearchHome = 0 : HCRSearchN = 0 : HCRSearchMusic = "search"
Dim HCRRescueEarned, HCMRescueP, HCRIceRescueN, HCRPartyOn, HCRPartyLit, HCRPartyJacks, HCRPartyScore
HCRRescueEarned = 0 : HCMRescueP = 0 : HCRIceRescueN = 0 : HCRPartyOn = False : HCRPartyLit = False : HCRPartyJacks = 0 : HCRPartyScore = 0
Const HCR_O2_LOW_MS = 8000         ' "running low"
Const HCR_O2_LAST_MS = 3000        ' "nearly gone"
Dim HCRO2, HCRO2At, HCRO2On, HCRO2Said, HCRO2Cue
HCRO2 = HCR_O2_MS : HCRO2At = 0 : HCRO2On = False : HCRO2Said = 0 : HCRO2Cue = ""

Dim HCRGame, HCRBall, HCRStage, HCRLocked, HCRRopes, HCRRescues, HCRDescent, HCRHome, HCRLost, HCRParty
Dim HCRSaverUntil, HCRSaverPending, HCRExpedition, HCRTurnBackUntil, HCRHomePending, HCREnding, HCRResupplied
Dim HCRServeQueue, HCRAuto, HCRLastServe, HCRPlungeAt, HCRRaisePending, HCRPitches, HCRStatusAt, HCRSummits
Dim HCRCampLock(3), HCRRopeLit(4), HCRBelayCharged(1), HCRFresh, HCRFromSummit, HCRIdleOkUntil, HCRIdleSince
Dim HCRIceRun : HCRIceRun = 0      ' Icefall climbs out of Camp II's task this game (M14c)
Dim HCRRadio, HCRIce, HCRIceAt, HCRPrayers, HCMHitAt(4), HCMBanks, HCMPrayers, HCMHorse, HCMHorseUntil
HCRRadio = 0 : HCRIce = 0 : HCRIceAt = -10000 : HCRPrayers = 0 : HCMBanks = 0 : HCMPrayers = 0 : HCMHorse = 0 : HCMHorseUntil = 0
HCRFresh = 0 : HCRFromSummit = False : HCRIdleOkUntil = 0 : HCRIdleSince = 0
HCRGame = False : HCRBall = 0 : HCRStage = 0 : HCRLocked = 0 : HCRRopes = 0 : HCRRescues = 0 : HCRDescent = False
HCRHome = 0 : HCRLost = 0 : HCRParty = 0 : HCRSaverUntil = 0 : HCRSaverPending = False : HCRExpedition = 1
HCRTurnBackUntil = 0 : HCRHomePending = 0 : HCREnding = False : HCRResupplied = False : HCRServeQueue = 0
HCRAuto = 0 : HCRLastServe = -10000 : HCRPlungeAt = 0 : HCRRaisePending = False : HCRPitches = 0 : HCRStatusAt = 0
HCRSummits = 0
HCRBelayCharged(0) = False : HCRBelayCharged(1) = False

'---------------------------------------- 2 to 4 players (Rocjr73)
' Start during ball 1 adds a player (up to HCR_MAX_PLAYERS; with Free Play off each one takes a credit). Each player
' climbs their own expedition: their camps, tasks, ropes, rescues, oxygen and the rest are kept for them (HCP) while
' the others play. A climber locked in a camp is a real ball, so when a turn ends the camps let theirs go (they roll
' home as at the end of a game) and the player keeps them as virtual locks (HCRCampVirt): the camp still counts as
' holding a climber, and when that player's descent starts those climbers are served from the trough instead of
' kicked out of the camps. With one player nothing of this happens and the climbers stay in the camps as before.
Const HCR_MAX_PLAYERS = 4
Dim HCRPlayers : HCRPlayers = 1
Dim HCRHandoff : HCRHandoff = False          ' between two players' turns: the camps' balls rolling home
Dim HCRHandoffAt : HCRHandoffAt = 0
Dim HCRNextPlayer : HCRNextPlayer = 1
Dim HCRCampVirt(3)
HCRCampVirt(0) = False : HCRCampVirt(1) = False : HCRCampVirt(2) = False : HCRCampVirt(3) = False
Dim HCP(4, 28)                                ' each player's saved state (HCR_SavePlayer / HCR_LoadPlayer)

' The best score is kept between games (VPX's own store for a table's values). A table that cannot read or write it
' plays on without one.
Dim HCRHigh : HCRHigh = 0
Sub HCR_LoadHigh
	Dim v
	On Error Resume Next
	v = LoadValue("MountainRemembers", "HighScore")
	If v <> "" Then HCRHigh = CDbl(v)
	On Error Goto 0
End Sub
HCR_LoadHigh

Sub HCR_NewHigh
	If HCRGame Then Exit Sub
	HCBNewHigh = True                 ' (0.1.3: the backglass's 50)
	HCD 122, 2                         ' (and the knocker)
	HCR_Msg "HIGH SCORE", 320
	HCF_Play "roll", 0.8
End Sub

' How many balls are free: on the playfield, the terrace, a ramp or in the shooter lane. Not the ones in the trough
' or on their way to it under the apron, and not the climbers waiting in Camp II and III. The rules decide by this
' count, not by a tally of serves and drains: a tally that slips once (a ball that drops back into the outhole and
' is counted twice, say) would end a ball with one still in play, or never end it.
Function HCR_Free
	Dim i, balls, b, n
	n = 0
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.x >= 860 Or Not (b.y > 1935 Or (b.y > 1835 And b.x > 600)) Then
			If HCRCampLock(2) And HC_Near(b, Camp2) Then
			ElseIf HCRCampLock(3) And HC_Near(b, Camp3) Then
			ElseIf HCRCampLock(1) And HC_Near(b, Kicker1) Then      ' (M14: Camp I's climber, under its tent)
			ElseIf HCR_IsLeftover(b) Then                         ' (Rocjr73: still rolling home from the last turn)
			Else
				n = n + 1
			End If
		End If
	Next
	HCR_Free = n
End Function

Function HCR_IsLeftover(b)
	HCR_IsLeftover = False
	On Error Resume Next
	If b.UserValue = "handoff" Then HCR_IsLeftover = True
	Err.Clear
	On Error Goto 0
End Function

' nothing in play, nothing on its way: the moment a ball, a descent or the game ends
Function HCR_Empty
	HCR_Empty = (HCRServeQueue = 0 And GameTime - HCRLastServe > 700 And HCR_Free = 0)
End Function

Function HCR_Min(a, b)
	If a < b Then HCR_Min = a Else HCR_Min = b
End Function

Function HCR_Roman(n)
	Select Case n
		Case 1 : HCR_Roman = "I"
		Case 2 : HCR_Roman = "II"
		Case 3 : HCR_Roman = "III"
		Case Else : HCR_Roman = "" & n
	End Select
End Function

' A line on the display for `frames` of its timer (about 60 a second)
Sub HCR_Msg(text, frames)
	Debug.Print "hcr.msg " & text
	DMDBigText text, frames, 0
End Sub

' A radio call and a change of music: logged here, voiced by the sound pack when it has the cue
Sub HCR_Call(cue)
	Debug.Print "hcr.call " & cue
	HCA_Call cue
End Sub

' (M25) a call for something that happens often (the crevasse, the ice): said at most once in gapMs
Dim HCRSaidAt : Set HCRSaidAt = CreateObject("Scripting.Dictionary")
Sub HCR_CallSome(cue, ms, gapMs)
	If HCRSaidAt.Exists(cue) Then
		If GameTime - HCRSaidAt(cue) < gapMs Then Exit Sub
	End If
	HCRSaidAt(cue) = GameTime
	HCF_CallAfter cue, ms
End Sub

'---------------------------------------- game, balls
' The flipper buttons (and the belay buttons) are live only while a game is on. (A test build's rig works the
' flippers itself, not by the buttons.)
Function HCR_FlippersLive
	HCR_FlippersLive = HCRGame
End Function

'---------------------------------------- credits and Free Play (Rocjr73)
' With Free Play on (the default) Start always starts a game. With it off, each coin adds a credit (up to
' MaxCredits, kept between sessions) and Start uses one. The test rigs (HC_TEST) never need a credit.
Dim HCRCredits : HCRCredits = 0
Sub HCR_LoadCredits
	Dim v
	On Error Resume Next
	v = LoadValue("MountainRemembers", "Credits")
	If v <> "" Then HCRCredits = CInt(v)
	On Error Goto 0
	If HCRCredits < 0 Then HCRCredits = 0
	If HCRCredits > MaxCredits Then HCRCredits = MaxCredits
End Sub
HCR_LoadCredits

Sub HCR_SaveCredits
	On Error Resume Next
	SaveValue "MountainRemembers", "Credits", HCRCredits
	On Error Goto 0
End Sub

Sub HCR_AddCredit
	If FreePlay = 1 Then Exit Sub
	If HCRCredits < MaxCredits Then HCRCredits = HCRCredits + 1 : HCR_SaveCredits
	HCRStatusAt = 0
	If Not HCRGame Then HCR_Msg "CREDITS " & HCRCredits, 100
End Sub

Function HCR_UseCredit
	HCR_UseCredit = True
	If FreePlay = 1 Or HC_TEST <> 0 Then Exit Function
	If HCRCredits < 1 Then
		HCR_UseCredit = False
		HCR_Msg "INSERT COIN", 120
		Exit Function
	End If
	HCRCredits = HCRCredits - 1 : HCR_SaveCredits
End Function

Function HCR_CreditText
	If FreePlay = 1 Then
		HCR_CreditText = "FREE PLAY"
	ElseIf HCRCredits > 0 Then
		HCR_CreditText = "CREDITS " & HCRCredits
	Else
		HCR_CreditText = "INSERT COIN"
	End If
End Function

Dim HCRGameOverAt : HCRGameOverAt = -100000
Sub HCR_StartKey
	If HCRGame Or HCRHandoff Then HCR_AddPlayer : Exit Sub      ' (Rocjr73) a game on: Start adds a player
	If HC_TEST > 1 And HC_TEST <> 9 And HC_TEST <> 12 Then Exit Sub      ' the shot tests have no game (12, the ROPE test, has one)
	' a game just over may still have a climber's ball rolling home from a camp: the next game waits for it (eight
	' seconds at most, so that a ball lying somewhere can never keep the table from starting)
	If HCR_Free > 0 And GameTime - HCRGameOverAt < 8000 Then Exit Sub
	If Not HCR_UseCredit Then Exit Sub
	HCR_NewGame
End Sub

' (Rocjr73) Start pressed with a game on: another player, while ball 1 is still being played (not in the test rigs)
Sub HCR_AddPlayer
	If HC_TEST <> 0 Then Exit Sub
	If HCRBall <> 1 Or HCRPlayers >= HCR_MAX_PLAYERS Then Exit Sub
	If Not HCR_UseCredit Then Exit Sub
	HCRPlayers = HCRPlayers + 1
	PlayerScore(HCRPlayers) = 0
	HCR_InitPlayer HCRPlayers
	Debug.Print "hcr.player added players=" & HCRPlayers
	HCR_Msg "PLAYER " & HCRPlayers & " ADDED", 110
	HCRStatusAt = 0
End Sub

Sub HCR_NewGame
	Dim i
	HCRGame = True : HCRBall = 1 : HCRExpedition = 1 : HCRSummits = 0
	HCATitleAt = 0
	For i = 1 To 4 : PlayerScore(i) = 0 : Next
	CurrentPlayer = 1 : HCRPlayers = 1 : HCRHandoff = False
	HCRRopes = 2 : HCRRescues = 0 : HCRPops = 0
	HCMBanks = 0 : HCMPrayers = 0 : HCMHorse = 0 : HCMHorseUntil = 0 : HCRIceRun = 0
	HCRRescueEarned = 0 : HCMRescueP = 0 : HCRIceRescueN = 0 : HCRPartyOn = False : HCRPartyLit = False
	HCRSearch = False : HCRFalls = 0 : HCRSafe = False
	HCRServeQueue = 0 : HCRAuto = 0 : HCRFresh = 0 : HCRHomePending = 0 : HCREnding = False
	HCR_ResetExpedition
	Debug.Print "hcr.game start"
	If UseFlexDMD = 1 Then
		If FlexMode <> 1 Then ShowScene FlexScenes(0), FlexDMD_RenderMode_DMD_RGB, 1
	End If
	HCRIdleOkUntil = GameTime + 6000 : HCRIdleSince = 0
	HCR_Msg "BASE CAMP", 140
	HCR_Call "start"
	HCF_Start
	HCA_Music "base"
	HCR_QueueServe False
End Sub

Sub HCR_ResetExpedition
	Dim i
	HCRStage = 0 : HCRLocked = 0 : HCRDescent = False : HCRHome = 0 : HCRLost = 0 : HCRParty = 0
	HCRTurnBackUntil = 0 : HCRPitches = 0
	HCRRadio = 0 : HCRIce = 0 : HCRPrayers = 0      ' every expedition does its camps' tasks again
	HCRO2 = HCR_O2_MS : HCRO2On = False : HCRO2Said = 0 : HCRO2Cue = ""      ' and carries its own oxygen up
	LSummit.BlinkInterval = HCRSummitBlink
	HCROpen3Said = False
	For i = 1 To 3
		HCRCampLock(i) = False : HCRRopeLit(i) = False : HCRCampVirt(i) = False
	Next
	HCRRopeLit(4) = False
	HCR_RopeRaise
	HCRRaisePending = True      ' the Pitches stand again as soon as no ball is in their lane
	HCR_Lamps
End Sub

' auto: plunged for the player (a ball given back). A ball the player plunges is a new one and gets the ball saver;
' a ball given back does not get a second one (the saver's clock still runs for it if it had time left).
Sub HCR_QueueServe(auto)
	HCRServeQueue = HCRServeQueue + 1
	If auto Then HCRAuto = HCRAuto + 1 Else HCRFresh = HCRFresh + 1
End Sub

' Any scoring switch starts the ball saver's clock
Sub HCR_Touch
	If HCRSaverPending Then
		HCRSaverPending = False
		HCRSaverUntil = GameTime + HCR_SAVER_MS
	End If
End Sub

' From the kit's Drain_Hit, after it has taken the ball off its count of balls in play
Sub HCR_Drain
	If Not HCRGame Then Exit Sub
	If HCR_LeftoverDrained Then Debug.Print "hcr.drain leftover t=" & GameTime : Exit Sub      ' (Rocjr73)
	If HCRHomePending > 0 Then
		If HCR_HomeArrived Then
			HCRHomePending = HCRHomePending - 1
			HCR_DescentCheck
			Exit Sub
		End If
	End If
	If HCRSaverPending Or GameTime < HCRSaverUntil Then
		HCR_Msg "BALL SAVED", 100
		HCF_Saved
		HCR_QueueServe True
		Exit Sub
	End If
	If HCRPartyOn Then
		HCR_PartyCheck
		If HCRPartyOn Or Not HCR_Empty Then Exit Sub      ' (the last of them gone: a rescue, or the end of the ball)
	End If
	If HCRDescent Then
		If HCRFalls > 0 Then
			' (M17) a fall: the climber gets back on their feet, and comes on (served again)
			HCRFalls = HCRFalls - 1
			Debug.Print "hcr.descent fall recovered left=" & HCRFalls & " t=" & GameTime
			If HCRFalls > 0 Then
				HCR_Msg "A FALL  BACK ON THEIR FEET  " & HCRFalls & " MORE", 140
			Else
				HCR_Msg "A FALL  BACK ON THEIR FEET  NO MORE", 140
			End If
			HCF_Recover
			If HCRFalls = 0 And InStr(HCA_CUES, "|call_last_fall|") > 0 Then HCF_CallAfter "last_fall", 800 Else HCF_CallAfter "recover", 800      ' (M18)
			HCR_QueueServe True
			HCR_Lamps
			Exit Sub
		End If
		HCRLost = HCRLost + 1
		HCR_Msg "CLIMBER LOST", 130
		HCF_Lost
		HCF_CallAfter "lost", 900
		HCR_DescentCheck
		Exit Sub
	End If
	If HCRRescues > 0 Then
		HCRRescues = HCRRescues - 1
		Debug.Print "hcr.rescue used t=" & GameTime
		HCR_Msg "RESCUE", 150
		HCF_Rescue
		HCF_CallAfter "rescue", 900
		HCR_QueueServe True
		HCR_Lamps
		Exit Sub
	End If
	If HCR_Empty Then HCR_EndBall
End Sub

Sub HCR_EndBall
	Dim bonus
	If HCREnding Then Exit Sub
	HCREnding = True
	bonus = (HCRStage * 25000 + HCRPitches * 5000 + HCMPrayers * 500) * HCRExpedition
	HCMPrayers = 0
	PlayerScore(CurrentPlayer) = PlayerScore(CurrentPlayer) + bonus
	Debug.Print "hcr.ball end ball=" & HCRBall & " bonus=" & bonus & " score=" & PlayerScore(CurrentPlayer)
	HCR_Msg "BONUS " & FormatNumber(bonus, 0), 150
	HCF_BallEnd 2 + 2 * HCRStage
	HCRIdleOkUntil = GameTime + 6000
	vpmTimer.AddTimer 2600, "HCR_NextBall '"
End Sub

Sub HCR_NextBall
	HCREnding = False
	If Not HCRGame Then Exit Sub
	If HCRPlayers > 1 Then HCR_NextTurn : Exit Sub      ' (Rocjr73) 2 to 4 players: the next player's turn
	If HCRBall >= HCR_BALLS Then
		HCR_GameOver
		Exit Sub
	End If
	HCRBall = HCRBall + 1
	HCR_Msg "BALL " & HCRBall, 100
	HCR_QueueServe False
End Sub

'---------------------------------------- 2 to 4 players: turns (Rocjr73)
' A new player's expedition, as HCR_NewGame and HCR_ResetExpedition start one
Sub HCR_InitPlayer(p)
	Dim i
	HCP(p, 0) = 0 : HCP(p, 1) = 0 : HCP(p, 2) = 1 : HCP(p, 3) = 0 : HCP(p, 4) = 2 : HCP(p, 5) = 0 : HCP(p, 6) = 0
	HCP(p, 7) = 0 : HCP(p, 8) = 0 : HCP(p, 9) = 0 : HCP(p, 10) = 0 : HCP(p, 11) = 0 : HCP(p, 12) = 0
	HCP(p, 13) = 0 : HCP(p, 14) = 0 : HCP(p, 15) = 0 : HCP(p, 16) = HCR_O2_MS : HCP(p, 17) = 0 : HCP(p, 18) = 0
	HCP(p, 19) = 0 : HCP(p, 20) = False : HCP(p, 21) = 0
	For i = 22 To 28 : HCP(p, i) = False : Next
End Sub

' The playing player's state into HCP. A climber held in a camp now (a real ball) is kept as a virtual lock.
Sub HCR_SavePlayer(p)
	Dim i
	HCP(p, 0) = HCRStage : HCP(p, 1) = HCRLocked : HCP(p, 2) = HCRExpedition : HCP(p, 3) = HCRSummits
	HCP(p, 4) = HCRRopes : HCP(p, 5) = HCRRescues : HCP(p, 6) = HCRPops : HCP(p, 7) = HCMBanks : HCP(p, 8) = HCMHorse
	HCP(p, 9) = HCRIceRun : HCP(p, 10) = HCRRescueEarned : HCP(p, 11) = HCMRescueP : HCP(p, 12) = HCRIceRescueN
	HCP(p, 13) = HCRRadio : HCP(p, 14) = HCRIce : HCP(p, 15) = HCRPrayers : HCP(p, 16) = HCRO2 : HCP(p, 17) = HCRO2Said
	HCP(p, 18) = HCRPitches : HCP(p, 19) = HCRCrevRun : HCP(p, 20) = HCROpen3Said : HCP(p, 21) = HCRSearchN
	For i = 1 To 3 : HCP(p, 21 + i) = (HCRCampLock(i) Or HCRCampVirt(i)) : Next
	For i = 1 To 4 : HCP(p, 24 + i) = HCRRopeLit(i) : Next
End Sub

' Player p's state back, and the table set for it: no climber in any camp (the ones held are virtual), the Pitches
' standing, the ROPE targets as that player left them, nothing running (descent, party, Wind Horse, turn back)
Sub HCR_LoadPlayer(p)
	Dim i
	HCRStage = HCP(p, 0) : HCRLocked = HCP(p, 1) : HCRExpedition = HCP(p, 2) : HCRSummits = HCP(p, 3)
	HCRRopes = HCP(p, 4) : HCRRescues = HCP(p, 5) : HCRPops = HCP(p, 6) : HCMBanks = HCP(p, 7) : HCMHorse = HCP(p, 8)
	HCRIceRun = HCP(p, 9) : HCRRescueEarned = HCP(p, 10) : HCMRescueP = HCP(p, 11) : HCRIceRescueN = HCP(p, 12)
	HCRRadio = HCP(p, 13) : HCRIce = HCP(p, 14) : HCRPrayers = HCP(p, 15) : HCRO2 = HCP(p, 16) : HCRO2Said = HCP(p, 17)
	HCRPitches = HCP(p, 18) : HCRCrevRun = HCP(p, 19) : HCROpen3Said = HCP(p, 20) : HCRSearchN = HCP(p, 21)
	For i = 1 To 3 : HCRCampLock(i) = False : HCRCampVirt(i) = HCP(p, 21 + i) : Next
	For i = 1 To 4 : HCRRopeLit(i) = HCP(p, 24 + i) : Next
	Rope1.IsDropped = HCRRopeLit(1) : Rope2.IsDropped = HCRRopeLit(2) : Rope3.IsDropped = HCRRopeLit(3) : Rope4.IsDropped = HCRRopeLit(4)
	HCRDescent = False : HCRHome = 0 : HCRLost = 0 : HCRParty = 0 : HCRFalls = 0 : HCRFromSummit = False
	HCRPartyOn = False : HCRPartyLit = False : HCRSearch = False : HCRSafe = False
	HCRTurnBackUntil = 0 : HCMHorseUntil = 0 : HCMPrayers = 0 : HCRO2On = False : HCRO2Cue = ""
	HCRResupplied = False : HCRServeQueue = 0 : HCRAuto = 0 : HCRFresh = 0 : HCRHomePending = 0
	If HCRO2Said >= 2 Then LSummit.BlinkInterval = 70 Else LSummit.BlinkInterval = HCRSummitBlink
	Camp1Tent.IsDropped = True
	HCRRaisePending = True                       ' the Pitches stand again as soon as no ball is in their lane
End Sub

' A ball has ended (and its bonus been counted) with two or more playing: the next player, or the end of the game
Sub HCR_NextTurn
	Dim p, b
	p = CurrentPlayer + 1 : b = HCRBall
	If p > HCRPlayers Then p = 1 : b = b + 1
	If b > HCR_BALLS Then
		HCR_GameOver
		Exit Sub
	End If
	HCR_SavePlayer CurrentPlayer
	HCRNextPlayer = p : HCRBall = b
	' the camps let their climbers go (kept for this player as virtual locks): the flippers drop and stay dead, and
	' the balls roll home by themselves, as at the end of a game
	HCRHandoff = True : HCRHandoffAt = GameTime
	HCRGame = False
	SolLFlipper False
	SolRFlipper False
	If HCRCampLock(2) Then HCRCampLock(2) = False : HC_Kick Camp2, 156, 5
	If HCRCampLock(3) Then HCRCampLock(3) = False : HC_Kick Camp3, 180, 3
	If HCRCampLock(1) Then HCRCampLock(1) = False : HC_Camp1Out
	HCA_Duck False
	If HCA_Horse Then StopSound "MR_music_horse" : HCA_Horse = False
	HCMHorseUntil = 0
	Debug.Print "hcr.turn over player=" & CurrentPlayer & " next=" & p & " ball=" & b & " t=" & GameTime
	HCR_Msg "PLAYER " & p & " UP", 160
	HCR_Lamps
	vpmTimer.AddTimer 300, "HCR_HandoffWait '"
End Sub

' wait for the camps' balls to come home, HCR_HANDOFF_MS at most. A ball still out after that is tagged "handoff":
' it does not count as the next player's ball in play (HCR_Free), and its drain is ignored (HCR_Drain), so it can
' neither be "saved" nor end the next player's ball. The tag is cleared at its drain, or when it is served again.
Const HCR_HANDOFF_MS = 8000
Sub HCR_HandoffWait
	If Not HCRHandoff Then Exit Sub
	If HCR_Free > 0 And GameTime - HCRHandoffAt < HCR_HANDOFF_MS Then
		vpmTimer.AddTimer 100, "HCR_HandoffWait '"
		Exit Sub
	End If
	If HCR_Free > 0 Then HCR_TagLeftovers
	HCR_BeginTurn
End Sub

Sub HCR_BeginTurn
	If Not HCRHandoff Then Exit Sub
	HCRHandoff = False
	CurrentPlayer = HCRNextPlayer
	HCR_LoadPlayer CurrentPlayer
	HCRGame = True
	HCREnding = False
	Debug.Print "hcr.turn start player=" & CurrentPlayer & " ball=" & HCRBall & " stage=" & HCRStage & " t=" & GameTime
	HCRIdleOkUntil = GameTime + 6000 : HCRIdleSince = 0
	HCR_Msg "PLAYER " & CurrentPlayer & "  BALL " & HCRBall, 140
	If HCRStage >= 1 And HCRStage <= 3 Then HCA_Music "camp" & HCRStage Else HCA_Music "base"
	HCR_Lamps
	HCRStatusAt = 0
	HCR_QueueServe False
End Sub

' the balls still out from the last turn (free, by HCR_Free's own test) are tagged as left over
Sub HCR_TagLeftovers
	Dim i, balls, b
	On Error Resume Next
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.x >= 860 Or Not (b.y > 1935 Or (b.y > 1835 And b.x > 600)) Then
			If b.UserValue <> "home" Then b.UserValue = "handoff" : Debug.Print "hcr.handoff leftover x=" & Int(b.x) & " y=" & Int(b.y)
		End If
	Next
	Err.Clear
	On Error Goto 0
End Sub

' Is the ball now in the drain one left over from the last turn? (its tag is cleared)
Function HCR_LeftoverDrained
	Dim i, balls, b
	HCR_LeftoverDrained = False
	On Error Resume Next
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.UserValue = "handoff" Then
			If Abs(b.x - Drain.x) < 40 And Abs(b.y - Drain.y) < 40 Then b.UserValue = "" : HCR_LeftoverDrained = True
		End If
	Next
	Err.Clear
	On Error Goto 0
End Function

' a ball about to be served from the trough is never a leftover (a drain the kit did not see leaves the tag on)
Sub HCR_UntagServed
	Dim i, balls
	On Error Resume Next
	balls = GetBalls
	For i = 0 To UBound(balls)
		If balls(i).UserValue = "handoff" Then
			If Abs(balls(i).x - swTrough1.x) < 40 And Abs(balls(i).y - swTrough1.y) < 40 Then balls(i).UserValue = ""
		End If
	Next
	Err.Clear
	On Error Goto 0
End Sub

' the display's ball line: "BALL 2", or "P3 BALL 2" with more than one playing
Function HCR_BallText
	If HCRPlayers > 1 Then
		If HCRHandoff Then HCR_BallText = "P" & HCRNextPlayer & " BALL " & HCRBall Else HCR_BallText = "P" & CurrentPlayer & " BALL " & HCRBall
	Else
		HCR_BallText = "BALL " & HCRBall
	End If
End Function

' after a game of two or more: who won
Sub HCR_Winner
	Dim i, w, tie
	If HCRGame Or HCRPlayers < 2 Then Exit Sub
	w = 1 : tie = False
	For i = 2 To HCRPlayers
		If PlayerScore(i) > PlayerScore(w) Then
			w = i : tie = False
		ElseIf PlayerScore(i) = PlayerScore(w) Then
			tie = True
		End If
	Next
	If tie Then HCR_Msg "TIE GAME", 220 Else HCR_Msg "PLAYER " & w & " WINS", 220
End Sub

Sub HCR_GameOver
	Dim n, i, best
	Debug.Print "hcr.game over score=" & PlayerScore(CurrentPlayer) & " summits=" & HCRSummits & " stage=" & HCRStage & " players=" & HCRPlayers
	HCRGame = False
	HCRHandoff = False
	For i = 1 To 3 : HCRCampVirt(i) = False : Next
	HCRGameOverAt = GameTime
	' the flippers drop, and stay dead: the climbers let out of the camps below roll home by themselves
	SolLFlipper False
	SolRFlipper False
	n = 0
	If HCRCampLock(2) Then n = n + 1 : HCRCampLock(2) = False : HC_Kick Camp2, 156, 5
	If HCRCampLock(3) Then n = n + 1 : HCRCampLock(3) = False : HC_Kick Camp3, 180, 3
	If HCRCampLock(1) Then n = n + 1 : HCRCampLock(1) = False : HC_Camp1Out
	HCRLocked = 0 : HCRDescent = False : HCRStage = 0 : HCRServeQueue = 0 : HCRAuto = 0
	HCMHorseUntil = 0 : HCRTurnBackUntil = 0 : HCRPartyOn = False : HCRPartyLit = False : HCRSearch = False : HCRSafe = False
	HCA_Duck False
	If HCA_Horse Then StopSound "MR_music_horse" : HCA_Horse = False
	HCR_Msg "GAME OVER", 500
	HCF_GameOver
	If HCRPlayers > 1 Then vpmTimer.AddTimer 2600, "HCR_Winner '"      ' (Rocjr73)
	best = PlayerScore(1)                ' (Rocjr73: the best of everyone who played)
	For i = 2 To HCRPlayers
		If PlayerScore(i) > best Then best = PlayerScore(i)
	Next
	If best > HCRHigh Then
		HCRHigh = best
		Debug.Print "hcr.high " & HCRHigh
		If HC_TEST = 0 Then              ' (a scripted test game must not leave its score in the player's store)
			On Error Resume Next
			SaveValue "MountainRemembers", "HighScore", HCRHigh
			On Error Goto 0
		End If
		vpmTimer.AddTimer 4200, "HCR_NewHigh '"
	End If
	HCF_CallAfter "game_over", 1500
	HCA_Music "none"
	HCATitleAt = GameTime + 14000
	HCR_Lamps
End Sub

'---------------------------------------- the ascent
' A ball has come to rest in camp n's saucer (1 to 3). The mechanics have already started its kick-out timer.
' Is camp n's task done? (1 the radio, 2 the Icefall, 3 the prayers)
Function HCR_CampOpen(n)
	Select Case n
		Case 1 : HCR_CampOpen = (HCRRadio >= HCR_RADIO_SPINS)
		Case 2 : HCR_CampOpen = (HCRIce >= HCR_ICEFALL_CLIMBS)
		Case 3 : HCR_CampOpen = (HCRPrayers >= HCR_PRAYERS_CAMP3)
		Case Else : HCR_CampOpen = True
	End Select
End Function

' what camp n still asks for, short enough for the display's big line
Function HCR_TaskLine(n)
	Select Case n
		Case 1 : HCR_TaskLine = "RADIO " & HCRRadio & " OF " & HCR_RADIO_SPINS
		Case 2 : HCR_TaskLine = "ICEFALL " & HCRIce & " OF " & HCR_ICEFALL_CLIMBS
		Case 3 : HCR_TaskLine = "PRAYER " & HCRPrayers & " OF " & HCR_PRAYERS_CAMP3
		Case Else : HCR_TaskLine = ""
	End Select
End Function

' Base Camp says over the radio what a camp still asks for: not more than once in 25 s for a camp
Dim HCRNeedAt(3)
Sub HCR_Need(n)
	If HCRNeedAt(n) > 0 And GameTime - HCRNeedAt(n) < 25000 Then Exit Sub
	HCRNeedAt(n) = GameTime
	HCF_CallAfter "need" & n, 600
End Sub

Sub HCR_Camp(n)
	If HCRPartyOn Then
		Addscore 25000 * HCRExpedition          ' (M16) the party is on: a camp passes the ball on
		If HCRSearch Then HCR_Msg "NOT AT CAMP " & HCR_Roman(n) & ": SEARCH THE CREVASSE", 90 Else HCR_Msg "PARTY AT CAMP " & HCR_Roman(n), 70
		Exit Sub
	End If
	If HCRDescent Then
		If n = 1 Then
			HCR_Camp1Home                ' (M17) Camp I is a way home
		Else
			Addscore 10000               ' on the way down Camps II and III only pass the ball on
		End If
		Exit Sub
	End If
	If n = HCRStage + 1 And Not HCR_CampOpen(n) Then
		Addscore 2500
		HCR_Msg HCR_TaskLine(n), 130     ' its task first: the display says how far it is
		HCF_NotYet
		HCR_Need n
	ElseIf n = HCRStage + 1 Then
		HCRStage = n
		Addscore 50000 * n * HCRExpedition
		If HCR_GainRope("camp" & n) Then HCR_Msg "CAMP " & HCR_Roman(n) & "  A ROPE", 170 Else HCR_Msg "CAMP " & HCR_Roman(n), 170
		HCF_Camp n
		HCF_CallAfter "camp" & n, 1100
		HCL_Burst 2
		HCA_Music "camp" & n            ' the music climbs a step with every camp
		Debug.Print "hcr.camp " & n & " established t=" & GameTime
		If n = 2 And HCR_CampOpen(3) And Not HCROpen3Said Then vpmTimer.AddTimer 2600, "HCR_Open3Say '"      ' (the prayers were said before: now it matters)
		If n = 1 Then
			Kicker1.TimerEnabled = False    ' (M14: its climber stays under Camp I's tent until the summit, as II's and III's do)
			Camp1Tent.IsDropped = False
			HCR_Lock 1
		ElseIf n = 2 Then
			Camp2.TimerEnabled = False      ' its climber stays until the summit is reached
			HCR_Lock 2
		ElseIf n = 3 Then
			Camp3.TimerEnabled = False
			HCR_Lock 3
		End If
	ElseIf n <= HCRStage Then
		Addscore 5000
		HCR_Msg "CAMP " & HCR_Roman(n), 80          ' (it said RESUPPLY, and gave no supply)
		HCF_Resupply
	Else
		Addscore 2500
		HCR_Msg "CAMP " & HCR_Roman(HCRStage + 1) & " FIRST", 120
		HCF_NotYet
	End If
	HCR_Lamps
End Sub

Sub HCR_Lock(n)
	HCRCampLock(n) = True : HCRLocked = HCRLocked + 1
	HCR_QueueServe False          ' the next climber sets out from the bottom
End Sub

' Are the Icefall's ladders fixed? Camp I made and the Icefall fixed (Camp II's task), and always on the way down.
' (Until M22 this also fixed a ladder across the crevasse, by which a ball shot into its mouth was hoisted to the
' terrace: the owner, 2026-11-16: "Take out the ladder from there and the option to get up that way". The Icefall is
' now the only way up.)
Function HCR_Ladder
	HCR_Ladder = (HCRDescent Or HCRPartyOn Or HCRStage >= 2 Or (HCRStage = 1 And HCR_CampOpen(2)))     ' (M17: and in a party)
End Function

' (M24) The block of ice at the crevasse's head has been struck (hc_game.vbs CrevTarget_Hit: what stands in and
' round the crevasse shakes). It pays, and in the search party it finds a lost climber, as a ball in the crevasse does. (M22 and M23: the
' mouth stood here, and a ball shot into it fell into the crevasse. The owner, 2026-11-19: "we shouldn't have the
' ability to fall into the crevasse from the table, just make target we can hit that will cause things in and around
' it to shake a bit". Until M22 the ladder, once fixed, hoisted a ball from here to the terrace.)
Const HCR_CREV_ESCAPE = 25000      ' out of the crevasse by the bat: this, times the expedition; twice, three, four times for as many in a row
Const HCR_CREV_TARGET = 5000       ' a blow on the crevasse's block of ice (times the expedition)
Dim HCRCrevRun : HCRCrevRun = 0
Dim HCRCrevFoundAt : HCRCrevFoundAt = -100000
Sub HCR_CrevTarget
	Addscore HCR_CREV_TARGET * HCRExpedition
	If HCRSearch And GameTime - HCRCrevFoundAt > 1500 Then      ' (one climber a blow, and not two from one ball's rattle)
		HCRCrevFoundAt = GameTime
		HCR_SearchFind
	ElseIf Not HCRSearch And HCRGame Then
		HCR_CallSome "ice", 600, 45000               ' (M25) "Watch that ice. It's moving."
	End If
End Sub

' A ball has been set down in the crevasse, from the pit
Sub HCR_CrevIn
	If HCRSearch Then                ' (M17) the search party: the crevasse gives up a lost climber
		HCR_SearchFind
	Else
		HCR_Msg "IN THE CREVASSE: LEFT FLIPPER, ONE SWING OF THE AXE", 120
		HCR_CallSome "crev_in", 300, 30000          ' (M25) "Climber in the crevasse! Swing the axe!"
	End If
End Sub

' Out by the bat
Sub HCR_CrevEscape
	Dim v
	HCRCrevRun = HCRCrevRun + 1
	v = HCR_CREV_ESCAPE * HCR_Min(HCRCrevRun, 4) * HCRExpedition
	Addscore v
	Debug.Print "hcr.crev escape run=" & HCRCrevRun & " t=" & GameTime
	HCR_Msg "OUT OF THE CREVASSE  " & FormatNumber(v, 0), 120
	HCF_CrevOut
	If HCRCrevRun >= 2 Then HCF_CallAfter "out_again", 400 Else HCR_CallSome "crev_out", 400, 20000      ' (M25)
End Sub

' At the bottom: a rope hauls the climber up, and is spent; with no rope the climber is gone (the ball goes to the
' trough, and the drain's own rules follow: the ball saver, a rescue, a fall on the way down)
Sub HCR_CrevDeep
	HCRCrevRun = 0
	If HCRRopes > 0 Then
		HCRRopes = HCRRopes - 1
		Debug.Print "hcr.crev rope used ropes=" & HCRRopes & " t=" & GameTime
		If HCRRopes = 0 Then
			HCR_Msg "HAULED OUT ON THE LAST ROPE", 130
		ElseIf HCRRopes = 1 Then
			HCR_Msg "HAULED OUT ON A ROPE  1 ROPE LEFT", 130
		Else
			HCR_Msg "HAULED OUT ON A ROPE  " & HCRRopes & " ROPES LEFT", 130
		End If
		HCF_Belay
		If HCRRopes = 0 Then HCF_CallAfter "last_rope", 500 Else HCF_CallAfter "crev_haul", 500      ' (M25: "On belay!" until then)
		HC_CrevHaul
	Else
		Debug.Print "hcr.crev lost no rope t=" & GameTime
		HCR_Msg "NO ROPE: LOST IN THE CREVASSE", 130
		HCF_CrevLost
		HCF_CallAfter "crev_lost", 600              ' (M25)
		HC_CrevLose
	End If
	HCR_Lamps
End Sub

Sub HCR_Fall
	HCF_Fell
	If HCRDescent Then Exit Sub
	HCR_Msg "A FALL", 80
End Sub

Sub HCR_Pitch(n)
	HCRPitches = HCRPitches + 1
	If HCRStage = 3 And Not HCRDescent Then
		Addscore 20000 * n * HCRExpedition
		HCR_Msg "PITCH " & n, 80
		HCF_Pitch n
		HCF_CallAfter "pitch" & n, 700
		HCA_Music "push"                ' the last push: from the first Pitch climbed
	Else
		Addscore 2000
		HCF_Axe
		If Not HCRDescent Then
			HCR_Msg "CAMP " & HCR_Roman(HCRStage + 1) & " FIRST", 110
			HCRRaisePending = True     ' not yet climbable: it stands again once the lane is clear
		End If
	End If
End Sub

' (M23) A ball on the Shoulder, at the gully ramp's head: may it go up the summit ridge?
Function HCR_Ridge
	HCR_Ridge = (HCRStage = 3 And Not HCRDescent)
	If HCR_Ridge Then
		Addscore 25000
		HCR_Msg "THE SUMMIT RIDGE", 200
		HCF_Ridge
		HCF_CallAfter "ridge", 700                  ' (M25)
		Debug.Print "hcr.ridge go t=" & GameTime
	Else
		Addscore 5000
		HCF_NotYet
	End If
End Function

Sub HCR_Summit
	If HCRStage = 3 And Not HCRDescent Then
		HCRStage = 4 : HCRSummits = HCRSummits + 1
		Addscore 500000 * HCRExpedition
		HCR_Msg "SUMMIT!", 260
		HCF_Summit
		HCF_CallAfter "summit", 1600
		HCL_Burst 5
		Debug.Print "hcr.summit t=" & GameTime & " o2=" & HCRO2
		If HCRO2 > 0 Then                    ' (M16) the oxygen not breathed pays, a second at a time
			HCRO2Bonus = HCR_O2Secs * HCR_O2_BONUS * HCRExpedition
			Addscore HCRO2Bonus
			vpmTimer.AddTimer 2900, "HCR_O2BonusMsg '"
		End If
		Summit.TimerInterval = 3200          ' a moment on top before the climber starts down
		HCR_StartDescent True
	Else
		Addscore 5000
		HCF_NotYet
	End If
End Sub

'---------------------------------------- the descent
Sub HCR_StartDescent(fromSummit)
	Dim n, c1, i
	HCRDescent = True : HCRHome = 0 : HCRLost = 0 : HCRTurnBackUntil = 0 : HCRFromSummit = fromSummit
	HCRFalls = HCR_DESCENT_FALLS
	n = 0
	If HCRCampLock(3) Then n = n + 1 : HCRCampLock(3) = False : vpmTimer.AddTimer 1300, "HC_Kick Camp3, 180, 3 '"
	If HCRCampLock(2) Then n = n + 1 : HCRCampLock(2) = False : vpmTimer.AddTimer 2100, "HC_Kick Camp2, 156, 5 '"
	' (M14: Camp I's climber waits under its tent and comes out once it is down; until M13 a new ball was served to stand
	' for it)
	c1 = HCRCampLock(1)
	If c1 Then n = n + 1 : HCRCampLock(1) = False : vpmTimer.AddTimer 2900, "HC_Camp1Out '"
	' (Rocjr73) climbers this player left in the camps while the others played (virtual locks): they set out from
	' the trough, plunged for the player
	For i = 1 To 3
		If HCRCampVirt(i) Then
			HCRCampVirt(i) = False : n = n + 1
			If i = 1 Then c1 = True
			HCR_QueueServe True
			Debug.Print "hcr.descent virtual climber camp=" & i & " t=" & GameTime
		End If
	Next
	HCRLocked = 0
	HCRParty = 1 + n
	If fromSummit And Not c1 Then
		HCRParty = HCRParty + 1       ' Camp I's climber comes up from the bottom to meet them
		HCR_QueueServe True
	End If
	HCRSaverUntil = GameTime + 12000 : HCRSaverPending = False
	Debug.Print "hcr.descent party=" & HCRParty & " t=" & GameTime
	If fromSummit Then
		' the summit's own sound has the stage for a moment (hc_fx.vbs starts the way down's music after it)
		HCA_Music "none"
		HCFMusicNext = "descent" : HCFMusicAt = GameTime + 3000
		' (with the summit's own fanfare in the pack, nine seconds of brass and choir, the way down waits for it)
		If InStr(HCA_CUES, "|music_summit|") > 0 Then
			PlaySound "MR_music_summit", 0, HCA_MUSIC_VOL * 1.1
			HCFMusicAt = GameTime + 7500
		End If
	Else
		HCA_Music "descent"
	End If
	HCR_Lamps
End Sub

' (M14b) The skill shot: a soft plunge that drops through the launch rail's gap into Base Camp. A supply drop: a rope
' and points; it is not a visit (no rope for the visit, no turn back, not home on the way down). Then the VUK sends the
' ball back up the rail.
Sub HCR_BaseCampSkill
	Addscore 25000 * HCRExpedition
	If HCR_GainRope("skill") Then HCR_Msg "SUPPLY DROP: A ROPE", 160 Else HCR_Msg "SKILL SHOT: SUPPLY DROP", 160
	HCF_Resupply
	HCF_CallAfter "supply_drop", 700        ' (M18)
	Debug.Print "hcr.skill basecamp t=" & GameTime
	HCR_Lamps
End Sub

' A ball is in Base Camp's saucer
Sub HCR_BaseCamp
	If HCRPartyOn Then
		HCR_PartyBase
		Exit Sub
	End If
	If HCRDescent Then
		HCR_HomeCount False
		HCR_SendHome
	ElseIf HCRStage >= 3 And GameTime < HCRTurnBackUntil Then
		Addscore 50000 * HCRStage * HCRExpedition       ' the camps bank
		HCR_Msg "TURNING BACK", 170
		HCF_TurnBack
		HCF_CallAfter "turn_back", 900
		Debug.Print "hcr.turnback stage=" & HCRStage & " t=" & GameTime
		HCR_StartDescent False
		HCRHome = 1
		HCR_SendHome
	Else
		Addscore 5000
		' (M24) Before the summit attempt a visit is always a bottle of oxygen, and nothing is asked; "turn back?" is
		' the summit attempt's alone. The owner, 2026-11-19: "The turn back option should only be during the summit
		' attempt, camp 1 any earlier is always oxygen". (M7 to M23: asked from Camp II on, and with the question to
		' ask its horn spoke alone: no bottle's call.)
		If HCRStage < 3 Then                   ' (M15) a bottle of oxygen for the final ascent (M16: at most HCR_O2_MAX_MS, and said)
			HCF_Base
			If HCRO2 < HCR_O2_MAX_MS Then
				HCRO2 = HCRO2 + HCR_O2_VISIT_MS
				If HCRO2 > HCR_O2_MAX_MS Then HCRO2 = HCR_O2_MAX_MS
				HCF_O2Bottle
				HCF_CallAfter "oxygen_bank", 800
			Else
				HCF_CallAfter "oxygen_full", 800
			End If
			Debug.Print "hcr.o2 bottle left=" & HCRO2 & " t=" & GameTime
		End If
		' (M25: until then the first visit on every ball also gave a rope, which nothing said)
		If HCRStage >= 3 Then           ' the summit attempt: the three camps hold climbers to bring down
			HCRTurnBackUntil = GameTime + HCR_TURNBACK_MS
			HCR_Msg "TURN BACK?", 220
			HCF_TurnAsk                    ' the question, heard: a horn, the radio's pulse, the music held down
			HCF_CallAfter "turn_ask", 700
			Debug.Print "hcr.turnask t=" & GameTime
		Else
			If HCRO2 >= HCR_O2_MAX_MS Then
				HCR_Msg "BASE CAMP  OXYGEN FULL " & HCR_O2Secs & " S", 110
			Else
				HCR_Msg "BASE CAMP  OXYGEN " & HCR_O2Secs & " S", 110
			End If
		End If
	End If
	HCR_Lamps
End Sub

' A climber home on the way down, in Base Camp or (M17) in Camp I. (A climber home after a summit; one brought down
' by turning back is worth less; Camp I less than Base Camp.)
Sub HCR_HomeCount(camp1)
	Dim v
	HCRHome = HCRHome + 1
	If HCRFromSummit Then v = 250000 Else v = 100000
	If camp1 Then v = v * 3 / 5
	Addscore v * HCRHome * HCRExpedition
	If camp1 Then HCR_Msg HCRHome & " HOME  CAMP I", 150 Else HCR_Msg HCRHome & " HOME", 150
	HCF_Home HCRHome
	If camp1 And InStr(HCA_CUES, "|call_camp1_home|") > 0 Then HCF_CallAfter "camp1_home", 900 Else HCF_CallAfter "home" & HCRHome, 900
	HCL_Burst 1
	Debug.Print "hcr.home " & HCRHome & " of " & HCRParty & " camp1=" & camp1 & " t=" & GameTime
End Sub

' (M17) Camp I on the way down. Its tent goes up over the climber; under it the ball goes down the hole's well to the
' trough (as Base Camp's goes under the apron: the drain counts it in, HCR_HomeArrived), and the tent folds away.
' The ball counts as home at once; the descent ends when it reaches the drain, as Base Camp's does.
Sub HCR_Camp1Home
	Kicker1.TimerEnabled = False
	Camp1Tent.IsDropped = False
	HCR_HomeCount True
	vpmTimer.AddTimer HCR_CAMP1_HOLD_MS, "HCR_Camp1Down '"
	HCR_Lamps
End Sub
Sub HCR_Camp1Down
	If HCRCampLock(1) Then Exit Sub         ' (a climber of a new expedition: it stays)
	HCR_SendDown Kicker1
	vpmTimer.AddTimer 500, "HCR_Camp1TentDown '"
End Sub
Sub HCR_Camp1TentDown
	If Not HCRCampLock(1) Then Camp1Tent.IsDropped = True
End Sub

' (M16) Is the ball now in the drain one sent home from Base Camp? It was tagged when it was sent (UserValue "home").
' Until M16 any drain while a ball was on its way home under the apron was taken for it: the drained climber went
' uncounted (neither home nor lost), and the one sent home, arriving after, was taken for a drain. If no ball carries
' the tag (it could not be set), the next drain is taken for it, as before.
Function HCR_HomeArrived
	Dim i, balls, b, near, tagged
	HCR_HomeArrived = True
	On Error Resume Next
	balls = GetBalls
	near = False : tagged = False
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.UserValue = "home" Then
			tagged = True
			If Abs(b.x - Drain.x) < 40 And Abs(b.y - Drain.y) < 40 Then near = True : b.UserValue = ""
		End If
	Next
	If Err.Number <> 0 Then Err.Clear : On Error Goto 0 : Exit Function
	On Error Goto 0
	If tagged And Not near Then HCR_HomeArrived = False : Debug.Print "hcr.drain not the home ball t=" & GameTime
End Function

' The ball in Base Camp has come home: it goes under the apron to the trough
Sub HCR_SendHome
	HCR_SendDown BaseCamp
End Sub

' A ball home in hole k goes down to the trough, out of sight (Base Camp's under the apron, Camp I's down its well
' under the tent): tagged, so the drain knows it (HCR_HomeArrived)
Sub HCR_SendDown(k)
	Dim i, balls
	On Error Resume Next
	balls = GetBalls
	For i = 0 To UBound(balls)
		If Abs(balls(i).x - k.x) < 30 And Abs(balls(i).y - k.y) < 30 Then balls(i).UserValue = "home"
	Next
	Err.Clear
	On Error Goto 0
	k.TimerEnabled = False
	Set HCHeld = Nothing
	HCRHomePending = HCRHomePending + 1
	Debug.Print "hcr.senddown " & k.Name & " t=" & GameTime
	k.KickXYZ 180, 1, 0, Drain.x - k.x, Drain.y - 34 - k.y, 0
End Sub

Sub HCR_DescentCheck
	If Not HCRDescent Then Exit Sub
	If HCRHome + HCRLost >= HCRParty Then
		HCR_EndDescent
	ElseIf HCR_Empty Then
		' Nobody left on the mountain, and climbers not yet counted. (M16) The kit's drain holds one ball at a time: a ball
		' that drains while another lies in it goes to the trough unseen. While the descent's ball saver runs, the ones
		' not counted are saved (served again); after it they are lost (HCR_EndDescent). Until M16 they were neither,
		' and the descent ended without them.
		Dim i, n, k
		n = HCRParty - HCRHome - HCRLost
		If GameTime < HCRSaverUntil And n > 0 Then
			Debug.Print "hcr.descent saved uncounted=" & n & " t=" & GameTime
			HCR_Msg "BALL SAVED", 100
			HCF_Saved
			For i = 1 To n
				HCR_QueueServe True
			Next
		ElseIf HCRFalls > 0 And n > 0 Then
			k = HCR_Min(n, HCRFalls)               ' (M17) falls: as many as are left get back on their feet
			HCRFalls = HCRFalls - k
			HCRLost = HCRLost + n - k
			Debug.Print "hcr.descent falls for uncounted=" & k & " lost=" & (n - k) & " t=" & GameTime
			HCR_Msg "A FALL  BACK ON THEIR FEET", 120
			HCF_Recover
			For i = 1 To k
				HCR_QueueServe True
			Next
			HCR_Lamps
		Else
			HCR_EndDescent              ' (a count gone wrong must not hang the game)
		End If
	End If
End Sub

Sub HCR_EndDescent
	Dim home, lost, summit
	' (M16) ended by the fallback (nobody left on the mountain) before every climber was counted: the ones not home are
	' lost. (A ball can go uncounted: the kit's drain holds one ball at a time, and a drain while a ball is on its way
	' home under the apron is taken for that ball. Until M16 they counted for nothing, and "everyone home" could not be
	' told from "3 of 4 home"; the party asks for everyone.)
	If HCRHome + HCRLost < HCRParty Then
		Debug.Print "hcr.descent uncounted=" & (HCRParty - HCRHome - HCRLost) & " t=" & GameTime
		HCRLost = HCRParty - HCRHome
	End If
	home = HCRHome : lost = HCRLost : summit = HCRFromSummit
	Debug.Print "hcr.descent over home=" & HCRHome & " lost=" & HCRLost & " party=" & HCRParty & " t=" & GameTime
	If HCRLost = 0 And HCRHome >= HCRParty And HCRFromSummit Then
		Addscore 1000000 * HCRExpedition
		HCR_Msg "EVERYONE HOME", 320
		HCF_EveryoneHome
		HCF_CallAfter "everyone_home", 1800
		HCL_Burst 6
		HCA_Music "home"
	ElseIf HCRLost = 0 And HCRHome >= HCRParty And HCRHome >= 2 Then
		' (M19) turned back, or out of oxygen, and everyone came down: glad they are safe, the summit next time
		HCR_Msg "EVERYONE SAFE", 260
		HCF_Safe
		If InStr(HCA_CUES, "|call_safe|") > 0 Then HCF_CallAfter "safe", 1800
		If InStr(HCA_CUES, "|music_safe|") > 0 Then HCA_Music "safe" Else HCA_Music "base"
		HCL_Burst 2
	ElseIf HCRLost = 0 And HCRHome >= HCRParty Then
		HCR_Msg "SAFE AT BASE", 220          ' turned back, and everyone came down
		HCA_Music "base"
	Else
		HCR_Msg HCRHome & " OF " & HCRParty & " HOME", 260
		HCA_Music "base"
	End If
	If HCRStage = 4 Then HCRExpedition = HCRExpedition + 1
	HCR_ResetExpedition
	If home > 0 And lost = 0 And (summit Or home >= 2) Then
		' (M16) everyone home: the party, whatever is still in play (a ball saved on the way down may be: the party
		' serves only as many as it lacks). (M19) Without the summit too: the safe party.
		HCRSafe = Not summit
		HCRIdleOkUntil = GameTime + 12000
		HCRSaverUntil = GameTime + 6000 : HCRSaverPending = False      ' (a ball lost while the party gathers comes back)
		vpmTimer.AddTimer 4200, "HCR_PartyStart '"
	ElseIf home >= 2 Then
		' (M17) two or more home and some lost: the ones home go out again to search for them. (M19: the summit reached
		' or not; without it, everyone found is the safe party.)
		HCRSafe = Not summit
		HCRSearchLeft = lost : HCRSearchHome = home
		HCRIdleOkUntil = GameTime + 12000
		HCRSaverUntil = GameTime + 6000 : HCRSaverPending = False
		HCRSearchN = HCRSearchN + 1                     ' (M18) two laments, in turn
		If HCRSearchN Mod 2 = 0 And InStr(HCA_CUES, "|music_search2|") > 0 Then HCRSearchMusic = "search2" Else HCRSearchMusic = "search"
		HCA_Music HCRSearchMusic
		vpmTimer.AddTimer 4200, "HCR_SearchStart '"
	ElseIf HCR_Empty Then
		' The next expedition sets out on the same ball: after a summit if anyone came home, after turning back only
		' if nobody was lost (the ball that turned back in Base Camp is home at once, so "anyone" would always hold).
		If home > 0 And (summit Or lost = 0) Then
			HCRIdleOkUntil = GameTime + 6000
			vpmTimer.AddTimer 3500, "HCR_NextExpedition '"
		Else
			HCR_EndBall
		End If
	End If
End Sub

Sub HCR_NextExpedition
	If Not HCRGame Then Exit Sub
	HCR_Msg "EXPEDITION " & HCRExpedition, 140
	If HCA_Now <> "home" Then HCA_Music "base"
	HCR_QueueServe False
End Sub

'---------------------------------------- ropes
' (M25) A rope gained, and from where (the log says, for the counts): False when the ropes are full already
Function HCR_GainRope(why)
	HCR_GainRope = (HCRRopes < HCR_MAX_ROPES)
	If HCR_GainRope Then HCRRopes = HCRRopes + 1
	If HCR_GainRope And why <> "targets" Then HCH_RopeGain      ' (seen where ropes are: the coils light, the inserts blink)
	Debug.Print "hcr.rope gain why=" & why & " ropes=" & HCRRopes & " t=" & GameTime
End Function
Function HCR_RopeWord
	If HCRRopes = 1 Then HCR_RopeWord = "1 ROPE" Else HCR_RopeWord = HCRRopes & " ROPES"
End Function
' (M12: drop targets. Each drops when hit; when the fourth is down a rope is fixed and all four stand again.)
Sub Rope1_Dropped : HCR_Rope 1 : End Sub
Sub Rope2_Dropped : HCR_Rope 2 : End Sub
Sub Rope3_Dropped : HCR_Rope 3 : End Sub
Sub Rope4_Dropped : HCR_Rope 4 : End Sub
Sub HCR_RopeRaise
	Rope1.IsDropped = False : Rope2.IsDropped = False : Rope3.IsDropped = False : Rope4.IsDropped = False
End Sub
Sub HCR_Rope(n)
	Debug.Print "hc.rope " & n & " t=" & GameTime
	If Not HCRGame Then Exit Sub
	Addscore 3000
	HCF_Rope n
	HCRRopeLit(n) = True
	If HCRRopeLit(1) And HCRRopeLit(2) And HCRRopeLit(3) And HCRRopeLit(4) Then
		HCRRopeLit(1) = False : HCRRopeLit(2) = False : HCRRopeLit(3) = False : HCRRopeLit(4) = False
		If HCR_GainRope("targets") Then
			Addscore 25000
			HCR_Msg "ROPE FIXED  " & HCR_RopeWord, 120
		Else
			Addscore 100000                 ' (M25) ropes full: the set pays instead
			HCR_Msg "ROPES FULL  100,000", 120
		End If
		HCF_RopeFixed
		vpmTimer.AddTimer 1400, "HCR_RopeRaise '"       ' (the four stand again once the call has rung)
		HCF_CallAfter "rope", 600
	End If
	HCR_Lamps
End Sub

' A belay costs a rope when it catches a ball, not when the button is pressed
Sub HCR_BelayTick
	Dim side, balls, i, b, caught
	If Not HCRGame Then Exit Sub
	For side = 0 To 1
		If HCBelayUp(side) Then
			If Not HCRBelayCharged(side) Then
				caught = False
				balls = GetBalls
				For i = 0 To UBound(balls)
					Set b = balls(i)
					If b.z < 60 And b.y > 1570 And b.y < 1665 Then     ' (M14: on the gate, in the outlane; M13's line, 1385 to 1475)
						If side = 0 And b.x < 104 Then caught = True
						If side = 1 And b.x > 769 And b.x < 856 Then caught = True
					ElseIf b.z > 110 And b.x > 304 And b.x < 388 And b.y > 725 And b.y < 775 Then
						caught = True
					End If
				Next
				If caught Then
					HCRBelayCharged(side) = True
					HCRRopes = HCRRopes - 1
					If HCRRopes < 0 Then HCRRopes = 0
					Addscore 10000
					HCR_Msg "ON BELAY", 80
					HCF_Belay
					If HCRRopes = 0 Then HCF_CallAfter "last_rope", 500 Else HCF_CallAfter "belay", 500      ' (M25: the last rope said)
					Debug.Print "hcr.belay catch side=" & side & " ropes=" & HCRRopes
					HCR_Lamps
				End If
			End If
		Else
			HCRBelayCharged(side) = False
		End If
	Next
End Sub

'---------------------------------------- the camps' tasks
' Camp I: the radio. Every spin of the spinner in the left orbit counts (from HC_Spin), a plunge's included.
Sub HCR_Spin
	If Not HCRGame Or HCRDescent Then Exit Sub
	If HCRStage > 0 Or HCRRadio >= HCR_RADIO_SPINS Then Exit Sub
	HCRRadio = HCRRadio + 1
	If HCRRadio >= HCR_RADIO_SPINS Then
		Addscore 25000 * HCRExpedition
		HCR_Msg "CAMP I OPEN", 160
		HCF_TaskDone 1
		HCF_CallAfter "open1", 1300
		Debug.Print "hcr.open camp=1 t=" & GameTime
	ElseIf HCRRadio Mod 5 = 0 Then
		HCR_Msg HCR_TaskLine(1), 70
	End If
	HCR_Lamps
End Sub

' Camp II: the Icefall. A ball on the ramp's last rise, coming up it, is a climb. Seen from the 10 ms timer (the wind's):
' at 50 ms a fast ball crossed the place between two looks, and one climb in four went uncounted.
Sub HCR_IcefallTick
	Dim i, balls, b
	If Not HCRGame Then Exit Sub
	If GameTime - HCRIceAt < 2500 Then Exit Sub
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.z > 118 And b.z < 150 And b.x > 528 And b.x < 618 And b.y > 536 And b.y < 628 And b.vely < 1 And b.velx < 2 Then
			HCRIceAt = GameTime
			HCR_Icefall
			Exit For
		End If
	Next
End Sub

Sub HCR_Icefall
	Debug.Print "hcr.icefall climbs=" & HCRIce & " stage=" & HCRStage & " run=" & HCRIceRun & " t=" & GameTime & " rbat_up=" & HCTRDown
	If HCRDescent Or HCRStage <> 1 Or HCRIce >= HCR_ICEFALL_CLIMBS Then      ' (M14c: Camp II's task only after Camp I)
		HCR_IceRun
		HCR_Lamps
		Exit Sub
	End If
	Addscore 10000 * HCRExpedition
	HCRIce = HCRIce + 1
	If HCRIce >= HCR_ICEFALL_CLIMBS Then
		Addscore 25000 * HCRExpedition
		HCR_Msg "CAMP II OPEN", 160
		HCF_TaskDone 2
		HCF_CallAfter "open2", 1300
		Debug.Print "hcr.open camp=2 t=" & GameTime
	Else
		HCR_Msg HCR_TaskLine(2), 110
		HCF_TaskStep HCRIce
	End If
	HCR_Lamps
End Sub

' (M14c) a climb out of Camp II's task: points that grow with the run (10,000 to 60,000 and round again), and the
' rescue every HCR_ICE_RESCUE climbs (M16: twice as many for the second, none after it)
Sub HCR_IceRun
	Dim k, pts, need
	If HCRSearch Then                          ' (M17) the search: nobody is on the Icefall
		Addscore 10000 * HCRExpedition
		HCR_Msg "NOBODY ON THE ICEFALL: SEARCH THE CREVASSE", 100
		Exit Sub
	End If
	If HCRPartyOn Then                         ' (M16) the party's Icefall re-arms its jackpot
		HCR_PartyRelight
		Exit Sub
	End If
	HCRIceRun = HCRIceRun + 1
	k = 1 + (HCRIceRun - 1) Mod HCR_ICE_RESCUE
	pts = 10000 * k * HCRExpedition
	Addscore pts
	Debug.Print "hcr.icerun run=" & HCRIceRun & " k=" & k & " pts=" & pts & " t=" & GameTime
	If HCRRescueEarned >= HCR_MAX_RESCUES Then
		HCR_Msg "ICEFALL " & FormatNumber(pts, 0), 90
		Exit Sub
	End If
	HCRIceRescueN = HCRIceRescueN + 1
	need = HCR_RescueNeed(HCR_ICE_RESCUE)
	If HCRIceRescueN < need Then
		HCR_Msg "ICEFALL " & FormatNumber(pts, 0) & "  RESCUE " & HCRIceRescueN & " OF " & need, 110
	Else
		HCRIceRescueN = 0
		HCR_Msg "ICEFALL " & FormatNumber(pts, 0), 90
		HCR_EarnRescue 1600
	End If
End Sub

' (M16) what the next rescue costs: base for the first, twice that for the second
Function HCR_RescueNeed(base)
	HCR_RescueNeed = base
	If HCRRescueEarned >= 1 Then HCR_RescueNeed = 2 * base
End Function

' (M16) a rescue earned (at most HCR_MAX_RESCUES a game); said after ms
Sub HCR_EarnRescue(ms)
	If HCRRescueEarned >= HCR_MAX_RESCUES Then Exit Sub
	HCRRescueEarned = HCRRescueEarned + 1
	HCRRescues = HCRRescues + 1
	Debug.Print "hcr.rescue earned n=" & HCRRescueEarned & " held=" & HCRRescues & " t=" & GameTime
	vpmTimer.AddTimer ms, "HCR_RescueReady '"
	HCR_Lamps
End Sub

'---------------------------------------- the mani wheels (the terrace)
' A hit sets a wheel spinning (hc_fx.vbs turns it: the harder the hit, the faster and longer), and every full turn it
' makes comes back here as a prayer. (M6 lit a wheel on a hit and asked for all four: the owner, 2026-11-11, "the
' prayer wheels seem good, what do they do as far as mechanic? Maybe we could find a way to make spinning them work
' better in the upper table so you have an incentive just to do them?")
Sub Mani1_Hit : HCR_Mani 1, Sqr(ActiveBall.VelX * ActiveBall.VelX + ActiveBall.VelY * ActiveBall.VelY) : End Sub
Sub Mani2_Hit : HCR_Mani 2, Sqr(ActiveBall.VelX * ActiveBall.VelX + ActiveBall.VelY * ActiveBall.VelY) : End Sub
Sub Mani3_Hit : HCR_Mani 3, Sqr(ActiveBall.VelX * ActiveBall.VelX + ActiveBall.VelY * ActiveBall.VelY) : End Sub
Sub Mani4_Hit : HCR_Mani 4, Sqr(ActiveBall.VelX * ActiveBall.VelX + ActiveBall.VelY * ActiveBall.VelY) : End Sub

Sub HCR_Mani(n, v)
	If GameTime - HCMHitAt(n) < 200 Then Exit Sub
	HCMHitAt(n) = GameTime
	Debug.Print "hc.mani " & n & " v=" & Round(v, 1) & " t=" & GameTime
	If InStr(HCSaw, "mani" & n) = 0 Then HCSaw = HCSaw & "mani" & n & "+"
	HCF_ManiHit n, v
	If Not HCRGame Then Exit Sub
	Addscore 5000 * HCRExpedition
	HCR_PrayerMsg 80
End Sub

Sub HCR_PrayerMsg(frames)
	If Not HCRDescent And HCRStage = 2 And HCRPrayers < HCR_PRAYERS_CAMP3 Then
		HCR_Msg HCR_TaskLine(3), frames
	Else
		HCR_Msg "PRAYERS " & HCMHorse, frames
	End If
End Sub

' wheel n has made a full turn
Sub HCR_Prayer(n)
	If Not HCRGame Then Exit Sub
	Addscore 1000 * HCRExpedition
	HCMPrayers = HCMPrayers + 1                 ' this ball's, for the bonus
	HCF_Prayer n
	If Not HCRDescent And HCRStage = 2 And HCRPrayers < HCR_PRAYERS_CAMP3 Then      ' (M14c: Camp III's task only after Camp II)
		HCRPrayers = HCRPrayers + 1
		If HCRPrayers >= HCR_PRAYERS_CAMP3 Then
			Addscore 25000 * HCRExpedition
			Debug.Print "hcr.open camp=3 t=" & GameTime
			HCR_Lamps
			' (M12: said only when Camp III is the next camp. The owner, 2026-11-11: "the note about camp 3 being open can
			' fire when it shouldn't": it was said at Base Camp, before Camp I. From M14c the prayers count only while
			' Camp III is the next camp.)
			If HCRStage = 2 Then HCR_Open3Say
		ElseIf HCRPrayers Mod 9 = 0 And HCRStage = 2 Then
			HCR_PrayerMsg 60
		End If
	End If
	If HCRRescueEarned < HCR_MAX_RESCUES Then      ' (M16) the wheels' rescue: 108 prayers, then 216
		HCMRescueP = HCMRescueP + 1
		If HCMRescueP >= HCR_RescueNeed(HCR_PRAYERS_HORSE) Then
			HCMRescueP = 0
			HCR_EarnRescue 3000
		End If
	End If
	HCMHorse = HCMHorse + 1
	If HCMHorse >= HCR_PRAYERS_HORSE Then
		HCMHorse = 0
		HCR_WindHorse
	ElseIf HCMHorse Mod HCR_PRAYERS_BLESSING = 0 Then
		HCR_Blessing
	ElseIf HCMHorse Mod 9 = 0 And HCRStage <> 2 Then
		HCR_PrayerMsg 60
	End If
End Sub

Dim HCROpen3Said : HCROpen3Said = False
Sub HCR_Open3Say
	If Not HCRGame Or HCROpen3Said Or Not HCR_CampOpen(3) Or HCRStage <> 2 Then Exit Sub
	HCROpen3Said = True
	HCR_Msg "CAMP III OPEN", 160
	HCF_TaskDone 3
	HCF_CallAfter "open3", 1300
End Sub

' A blessing (M12; the owner, 2026-11-11: "We should add some other reward for prayer wheels earlier"): every
' HCR_PRAYERS_BLESSING prayers on the way to the Wind Horse (27, 54, 81 of its 108) pays. About three good wheel
' hits. (M12 to M24 it gave a rope while the ropes were not full; M25 keeps the ropes to the ROPE targets, the
' camps and the supply drop.)
Dim HCRBlessText : HCRBlessText = ""
Sub HCR_Blessing
	Addscore 50000 * HCRExpedition
	HCRBlessText = "BLESSING " & FormatNumber(50000 * HCRExpedition, 0)
	HCF_Blessing
	HCB_Flash 27, 1500                 ' (0.1.3: the backglass)
	If HCFCallCue = "" Then HCF_CallAfter "blessing", 1000      ' (M25; a camp's call the same turn goes first)
	Debug.Print "hcr.blessing ropes=" & HCRRopes & " prayers=" & HCMHorse & " t=" & GameTime
	vpmTimer.AddTimer 900, "HCR_BlessMsg '"       ' (after a camp's call that the same turn may have made)
	HCR_Lamps
End Sub
Sub HCR_BlessMsg
	If HCRBlessText <> "" Then HCR_Msg HCRBlessText, 120 : HCRBlessText = ""
End Sub

Sub HCR_WindHorse
	HCMBanks = HCMBanks + 1
	Addscore 100000 * HCR_Min(HCMBanks, 4) * HCRExpedition
	HCMHorseUntil = GameTime + HCM_HORSE_MS
	HCR_Msg "WIND HORSE  2X", 200
	HCF_ManiAll
	HCA_HorseOn
	HCF_CallAfter "wind_horse", 1500
	Debug.Print "hcr.windhorse banks=" & HCMBanks & " rescues=" & HCRRescues & " t=" & GameTime
	' (M16: the rescue is the wheels' own count's, HCR_Prayer: 108 prayers for the first, 216 for the second)
	HCR_Lamps
End Sub

Sub HCR_RescueReady
	If Not HCRGame Then Exit Sub
	HCR_Msg "RESCUE READY", 170
	HCD 122, 2                         ' (0.1.3: DOF, the knocker)
	HCF_RescueReady
	HCF_CallAfter "rescue_ready", 600
End Sub

' every score is doubled while the Wind Horse runs (Addscore asks)
Function HCR_Mult
	If HCRGame And GameTime < HCMHorseUntil Then HCR_Mult = 2 Else HCR_Mult = 1
End Function

'---------------------------------------- the Storm
' HCR_THUNDER_POPS hits on the pop bumpers are a thunderclap: points, the loudest thunder, lightning (from HC_Bump).
Const HCR_THUNDER_POPS = 30
Dim HCRPops : HCRPops = 0
Sub HCR_Pop
	If Not HCRGame Then Exit Sub
	HCRPops = HCRPops + 1
	If HCRPops < HCR_THUNDER_POPS Then Exit Sub
	HCRPops = 0
	Addscore 30000 * HCRExpedition
	HCR_Msg "THUNDERCLAP", 110
	HCF_Thunderclap
	Debug.Print "hcr.thunderclap t=" & GameTime
End Sub

'---------------------------------------- the weather window
Sub HCR_Window(open)
	If open Then
		LWindow.State = 2
		If HCRGame Then
			Addscore 20000
			HCR_Msg "WEATHER WINDOW", 150
			HCF_Window True
			HCF_CallAfter "window", 900
		End If
	Else
		LWindow.State = 0
		If HCRGame Then
			HCF_Window False
			If Not HCRDescent Then HCR_CallSome "weather_shut", 300, 25000      ' (M25) "The weather is closing in."
		End If
	End If
End Sub

'---------------------------------------- lamps
Sub HCR_Lamps
	HCR_CampLamp LCamp1, 1
	HCR_CampLamp LCamp2, 2
	HCR_CampLamp LCamp3, 3
	If Not HCRGame Then
		LSummit.State = 0 : LCrevasse.State = 0 : LBase.State = 0
	Else
		If HCRStage = 3 And Not HCRDescent Then
			LSummit.State = 2
		ElseIf HCRStage = 4 Then
			LSummit.State = 1
		Else
			LSummit.State = 0
		End If
		If HCRSearch Then LCrevasse.State = 2 Else LCrevasse.State = 0     ' (M22: it stood for the ladder until then)
		If HCRDescent Or GameTime < HCRTurnBackUntil Or HCRPartyLit Then LBase.State = 2 Else LBase.State = 1
	End If
	HCR_Lit LTent2, (HCRGame And HCRStage >= 2)        ' the camps' tents are lit from inside once they stand
	HCR_Lit LTent3, (HCRGame And HCRStage >= 3)
	HCR_Lit LRope1, HCRRopeLit(1)
	HCR_Lit LRope2, HCRRopeLit(2)
	HCR_Lit LRope3, HCRRopeLit(3)
	HCR_Lit LRope4, HCRRopeLit(4)
	HCR_Lit LBelayL, (HCRGame And HCRRopes > 0)
	HCR_Lit LBelayR, (HCRGame And HCRRopes > 0)
	HCR_Lit LRescue, (HCRGame And HCRRescues >= 1)
	' the tasks: the radio's lamp at the orbit's mouth blinks while Camp I asks for it; the Icefall's three lamps
	' count its climbs, the next one blinking while Camp II asks for them
	If Not HCRGame Or HCRDescent Or HCRStage >= 1 Then
		LRadio.State = 0
	ElseIf HCRRadio >= HCR_RADIO_SPINS Then
		LRadio.State = 1
	Else
		LRadio.State = 2
	End If
	HCR_IceLamp LIce1, 1
	HCR_IceLamp LIce2, 2
	HCR_IceLamp LIce3, 3
End Sub

Sub HCR_IceLamp(lamp, n)
	If Not HCRGame Or HCRDescent Or HCRStage >= 2 Then
		lamp.State = 0
	ElseIf HCRIce >= n Then
		lamp.State = 1
	ElseIf HCRIce = n - 1 And HCRStage = 1 Then
		lamp.State = 2
	Else
		lamp.State = 0
	End If
End Sub

Sub HCR_Lit(lamp, lit)
	If lit Then lamp.State = 1 Else lamp.State = 0
End Sub

Sub HCR_CampLamp(lamp, n)
	If Not HCRGame Then
		lamp.State = 0
	ElseIf HCRDescent And n = 1 Then
		lamp.BlinkPattern = "10" : lamp.BlinkInterval = 160      ' (M17) a way home
		lamp.State = 2
	ElseIf HCRDescent Then
		lamp.State = 1
	ElseIf n <= HCRStage Then
		lamp.State = 1
	ElseIf n = HCRStage + 1 Then
		' the next camp: a quick blink once its task is done, one short flash a second while it is not
		If HCR_CampOpen(n) Then
			lamp.BlinkPattern = "10" : lamp.BlinkInterval = 160
		Else
			lamp.BlinkPattern = "1000" : lamp.BlinkInterval = 250
		End If
		lamp.State = 2
	Else
		lamp.State = 0
	End If
End Sub

'---------------------------------------- with no game on: the lamps walk the route
' Base Camp, the radio, Camp I, the Icefall's three, the ladder, Camp II, the ropes, Camp III, the summit; all of them
' hold, blink twice, and it starts again.
Dim HCRAttractAt, HCRAttractStep
HCRAttractAt = 0 : HCRAttractStep = 0
Sub HCR_AttractTick
	Dim k, all
	If GameTime < HCRAttractAt Then Exit Sub
	HCRAttractAt = GameTime + 240
	HCRAttractStep = (HCRAttractStep + 1) Mod 17
	k = HCRAttractStep
	all = (k = 11 Or k = 12 Or k = 14)
	HCR_Lit LBase, (k = 0 Or all)
	HCR_Lit LRadio, (k = 1 Or all)
	HCR_Lit LCamp1, (k = 2 Or all)
	HCR_Lit LIce1, (k = 3 Or all)
	HCR_Lit LIce2, (k = 4 Or all)
	HCR_Lit LIce3, (k = 5 Or all)
	HCR_Lit LCrevasse, (k = 6 Or all)
	HCR_Lit LCamp2, (k = 7 Or all)
	HCR_Lit LRope1, (k = 8 Or all)
	HCR_Lit LRope2, (k = 8 Or all)
	HCR_Lit LRope3, (k = 8 Or all)
	HCR_Lit LRope4, (k = 8 Or all)
	HCR_Lit LCamp3, (k = 9 Or all)
	HCR_Lit LSummit, (k = 10 Or all)
	HCR_Lit LRescue, all
	HCR_Lit LWindow, all
	HCR_Lit LBelayL, all
	HCR_Lit LBelayR, all
End Sub

'---------------------------------------- every 50 ms (from the mechanics' timer)
Function HCR_LaneClear
	Dim i, balls
	HCR_LaneClear = True
	balls = GetBalls
	For i = 0 To UBound(balls)
		If balls(i).z > 110 And balls(i).x > 262 And balls(i).x < 392 And balls(i).y > 225 And balls(i).y < 470 Then HCR_LaneClear = False
		' (M23) and the climb above it: the Shoulder, the summit ridge, the top (a ball up there comes back down the gully)
		If balls(i).z > 120 And balls(i).x > 250 And balls(i).x < 512 And balls(i).y > 168 And balls(i).y < 300 Then HCR_LaneClear = False
	Next
End Function

Function HCR_Next
	If HCRSearch Then
		HCR_Next = "SEARCH PARTY: THE CREVASSE  FOUND " & HCRSearchFound & " OF " & HCRSearchLeft
		Exit Function
	ElseIf HCRPartyOn Then
		If HCRPartyLit Then
			HCR_Next = "PARTY AT BASE CAMP: JACKPOT " & FormatNumber(HCR_PartyValue, 0) & " AT BASE CAMP"
		Else
			HCR_Next = "PARTY AT BASE CAMP: THE ICEFALL RE-ARMS THE JACKPOT"
		End If
		If HCRSafe Then HCR_Next = "EVERYONE SAFE  -  " & HCR_Next      ' (M19)
		Exit Function
	ElseIf HCRDescent Then
		HCR_Next = "BRING THEM HOME: CAMP I OR BASE CAMP  " & HCRHome & " OF " & HCRParty & "  FALLS " & HCRFalls
		Exit Function
	ElseIf GameTime < HCRTurnBackUntil Then
		HCR_Next = "TURN BACK? BASE CAMP AGAIN BRINGS THEM DOWN"
		Exit Function
	ElseIf HCRStage = 0 Then
		If HCR_CampOpen(1) Then
			HCR_Next = "CAMP I IS OPEN: THE COULOIR, UP THE RIGHT SIDE"
		Else
			HCR_Next = "THE RADIO, LEFT ORBIT: SPIN " & HCRRadio & " OF " & HCR_RADIO_SPINS & " OPENS CAMP I"
		End If
	ElseIf HCRStage = 1 Then
		If HCR_CampOpen(2) Then
			HCR_Next = "CAMP II IS OPEN: UP THE ICEFALL, ON THE LEFT OF THE TERRACE"
		Else
			HCR_Next = "FIX THE ICEFALL: CLIMB " & HCRIce & " OF " & HCR_ICEFALL_CLIMBS & " OPENS CAMP II"
		End If
	ElseIf HCRStage = 2 Then
		If HCR_CampOpen(3) Then
			HCR_Next = "CAMP III IS OPEN: THE TERRACE, ON THE RIGHT"
		Else
			HCR_Next = "THE MANI WHEELS: PRAYER " & HCRPrayers & " OF " & HCR_PRAYERS_CAMP3 & " OPENS CAMP III"
		End If
	Else
		HCR_Next = "OXYGEN " & HCR_O2Secs & " S: THE PITCHES AND THE SUMMIT  -  BASE CAMP TWICE TURNS BACK"
	End If
	If HCRStage < 3 Then HCR_Next = HCR_Next & "  -  OXYGEN FOR THE SUMMIT " & HCR_O2Secs & " S, BASE CAMP ADDS " & (HCR_O2_VISIT_MS \ 1000)
	If GameTime < HCMHorseUntil Then
		HCR_Next = "WIND HORSE: ALL SCORES DOUBLE  -  " & HCR_Next
	Else
		If HCRRescues > 0 Then HCR_Next = HCR_Next & "  -  " & HCRRescues & " RESCUE READY"
		If HCRRescueEarned < HCR_MAX_RESCUES Then
			HCR_Next = HCR_Next & "  -  A RESCUE: PRAYER " & HCMRescueP & " OF " & HCR_RescueNeed(HCR_PRAYERS_HORSE) & ", OR ICEFALL " & _
				HCRIceRescueN & " OF " & HCR_RescueNeed(HCR_ICE_RESCUE)
		End If
	End If
End Function

' Is a ball lying in the shooter lane, at the plunger? Read from the balls themselves and not from the lane's switch
' (the kit's BIPL): the switch answers a ball that was lifted out of the lane without rolling off it the wrong way
' round the next time that ball comes (it takes its coming for its going). The test rig lifts balls so, and an
' auto-plunge that waited on the switch then never fired: the ball lay in the lane for good (M7's first scripted game).
Function HCR_InLane
	Dim i, balls
	HCR_InLane = False
	balls = GetBalls
	For i = 0 To UBound(balls)
		If balls(i).x > 880 And balls(i).y > 1860 And balls(i).y < 2120 Then HCR_InLane = True
	Next
End Function

' a ball lying at rest on the plunger
Function HCR_AtPlunger
	Dim i, balls, b
	HCR_AtPlunger = False
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.x > 880 And b.y > 1900 And b.y < 2120 Then
			If b.velx * b.velx + b.vely * b.vely < 0.4 Then HCR_AtPlunger = True
		End If
	Next
End Function

' a ball anywhere in the shooter lane, lying or travelling (below the gate at its top)
Function HCR_LaneBusy
	Dim i, balls
	HCR_LaneBusy = False
	balls = GetBalls
	For i = 0 To UBound(balls)
		If balls(i).x > 862 And balls(i).y > 460 And balls(i).y < 2120 Then HCR_LaneBusy = True
	Next
End Function

' Camp I and the Couloir (M10). The owner, 2026-11-11: "it also seems like camp 1 blocks the orbit": Camp I's saucer
' sat in the Couloir's mouth and took every shot up it (3 of the left flipper's 26 fan timings, all caught at the
' saucer, gate open or shut). Their choice of three: while the radio task is unfinished the saucer is shut and its
' gate held open, so the Couloir is an orbit (a shot hit hard runs round the top and down the left orbit through the
' radio: 1 timing of 26 in the fan, 9 spins; 1 more reached the top). Once the radio has its spins the saucer opens
' and the gate drops: the next Couloir shot stops in Camp I. The launch gate (layout_hc.py) stands open for such an
' orbit and shuts for a launch: a ball seen rising in the shooter lane closes it for 2.5 s.
Dim HCRCouloirOpen : HCRCouloirOpen = False
Dim HCRLaunchGateOpen : HCRLaunchGateOpen = False
Dim HCRLaunchAt : HCRLaunchAt = -100000
' (M14c) the skill shot's plunge: when a ball last left the plunger lane going up, and whether one has since gone on
' past the launch rail's far end into the shooter lane above (then a ball into Base Camp has fallen back down the
' lane, not dropped through the Jump's gap). Watched from the 10 ms timer.
Dim HCRPlungedAt : HCRPlungedAt = -100000
Dim HCRPlungeCrossed : HCRPlungeCrossed = True
Sub HCR_LaunchWatch
	Dim i, balls
	balls = GetBalls
	For i = 0 To UBound(balls)
		If balls(i).x > 875 And balls(i).y > 1250 And balls(i).y < 1800 And balls(i).vely < -4 Then
			HCRPlungedAt = GameTime : HCRPlungeCrossed = False
		ElseIf balls(i).x > 875 And balls(i).y < 870 And balls(i).y > 500 Then
			HCRPlungeCrossed = True
		End If
	Next
End Sub
Function HCR_SkillDrop(z, vz, vy, x)
	' a ball into Base Camp within 4 s of a plunge that has not gone on past the rail's far end: it fell through the
	' gap, straight in (high, falling) or after a bounce down the passage behind the hole (moving down the table)
	HCR_SkillDrop = (GameTime - HCRPlungedAt < 4000 And Not HCRPlungeCrossed And (z > 32 Or vz < -2 Or (vy > 0.5 And x > 850)))
End Function
Sub HCR_CouloirTick
	Dim want, i, balls, lg
	want = HCRGame             ' (M14: Camp I is no longer in the Couloir: it is the loop's way down for the whole game)
	If want <> HCRCouloirOpen Then
		HCRCouloirOpen = want
		Debug.Print "hcr.couloir orbit=" & want & " t=" & GameTime
	End If
	balls = GetBalls
	For i = 0 To UBound(balls)
		If balls(i).x > 875 And balls(i).y > 460 And balls(i).y < 1700 And balls(i).vely < -4 Then HCRLaunchAt = GameTime
	Next
	lg = (HCRCouloirOpen And GameTime - HCRLaunchAt > 2500)
	If lg <> HCRLaunchGateOpen Then HCRLaunchGateOpen = lg : LaunchGate.Open = lg
End Sub

Dim HCRFiredAt : HCRFiredAt = 0
Sub HCR_Tick
	Dim s, lane, rest
	HCR_CouloirTick
	HCR_BelayTick
	HCR_O2Tick
	HCA_Tick
	HCF_Tick
	If HCMHorseUntil > 0 And GameTime > HCMHorseUntil Then
		HCMHorseUntil = 0
		HCA_HorseOff
		If HCRGame Then HCR_Msg "WIND HORSE OVER", 80
	End If
	' Serving and auto-plunging. A ball is served only into an empty shooter lane (no ball anywhere in it: one
	' plunged weakly and on its way back down would otherwise get the next ball on top of it). A ball given back is
	' plunged for the player, but only once it lies at rest on the plunger; and if it comes back down the lane the
	' plunge is made again. (M7's final battery, on a starved machine: an auto-plunge fired before its ball had
	' settled, the ball fell back, the next was served onto it, and both lay in the lane with no plunge owed.)
	lane = HCR_InLane
	rest = HCR_AtPlunger
	If HCRServeQueue > 0 Then
		If swTrough1.BallCntOver > 0 And Not HCR_LaneBusy And GameTime - HCRLastServe > 1500 Then
			HCRServeQueue = HCRServeQueue - 1 : HCRLastServe = GameTime
			If HCRFresh > 0 Then
				HCRFresh = HCRFresh - 1
				If HCRGame And Not HCRDescent Then HCRSaverPending = True : HCRSaverUntil = 0 : HCRResupplied = False
			End If
			SolRelease True
		End If
	End If
	If HCRPlungeAt <> 0 Then
		If Not lane Then
			' the ball left the lane before the plunge fired (the player plunged it): let the plunger go, forget the plunge
			Plunger.Fire
			HCRPlungeAt = 0
			If HCRAuto > 0 Then HCRAuto = HCRAuto - 1
		ElseIf GameTime > HCRPlungeAt Then
			Plunger.Fire
			HCRPlungeAt = 0 : HCRAuto = HCRAuto - 1
			HCRFiredAt = GameTime
		End If
	ElseIf HCRAuto > 0 And rest Then
		HCRPlungeAt = GameTime + 900
		Plunger.Pullback
	ElseIf HCRFiredAt > 0 Then
		If GameTime - HCRFiredAt > 4000 Then
			HCRFiredAt = 0
		ElseIf GameTime - HCRFiredAt > 1200 And rest And HCRLastServe < HCRFiredAt Then
			' the ball that was plunged lies on the plunger again: it did not get away. Plunge it again.
			Debug.Print "hcr.replunge t=" & GameTime
			HCRFiredAt = 0
			HCRAuto = HCRAuto + 1
		End If
	End If
	If Not HCRGame And Not HCRHandoff Then HCR_AttractTick : HCA_TitleTick
	If HCRGame Then
		BIP = HCR_Free              ' the kit's own tally, kept true
		' the watchdog: a game on, nothing in play, nothing coming and nothing scheduled, for four seconds
		If HCR_Empty And Not HCREnding And GameTime > HCRIdleOkUntil Then
			If HCRIdleSince = 0 Then HCRIdleSince = GameTime
			If GameTime - HCRIdleSince > 4000 Then
				Debug.Print "hcr.watchdog serve t=" & GameTime
				HCRIdleSince = 0
				HCR_QueueServe False
			End If
		Else
			HCRIdleSince = 0
		End If
	End If
	If HCRRaisePending Then
		If HCR_LaneClear Then
			HC_PitchReset
			HCRRaisePending = False
		End If
	End If
	If HCRGame And HCRTurnBackUntil > 0 And GameTime > HCRTurnBackUntil Then
		HCRTurnBackUntil = 0             ' the question lapses: the climb goes on
		If Not HCRDescent Then
			HCR_Msg "CLIMB ON", 100
			HCF_ClimbOn
			HCF_CallAfter "climb_on", 500
		End If
		HCR_Lamps
	End If
	If GameTime > HCRStatusAt Then
		HCRStatusAt = GameTime + 500
		If UseFlexDMD = 1 Then
			If FlexMode = 1 Then
				FlexDMD.LockRenderThread
				If HCRGame Or HCRHandoff Then
					FlexDMD.Stage.GetLabel("Ball").Text = HCR_BallText
					FlexDMD.Stage.GetLabel("Credit").Text = "ROPE " & HCRRopes & " RESC " & HCRRescues
					s = "EXPEDITION " & HCRExpedition & "  -  " & HCR_Next
				Else
					FlexDMD.Stage.GetLabel("Ball").Text = " "
					FlexDMD.Stage.GetLabel("Credit").Text = HCR_CreditText
					s = "THE MOUNTAIN REMEMBERS  -  HIGH CAMP"
					If HCRHigh > 0 Then s = s & "  -  HIGH SCORE " & FormatNumber(HCRHigh, 0)
				End If
				If FlexDMD.Stage.GetLabel("TitleScroller").Text <> s Then FlexDMD.Stage.GetLabel("TitleScroller").Text = s
				FlexDMD.UnlockRenderThread
			End If
		End If
	End If
End Sub

'---------------------------------------- sound: radio calls and music
' HCA_CUES lists the sounds the table carries, each name between two bars (build_hc.py fills it in from the sound
' pack); a cue it does not list is only logged. Music is a ladder: one looping piece for each height reached (base,
' camp1, camp2, camp3, push from the first Pitch), then descent and home. Each step up is a harder, louder reworking of
' the step below (the owner, 2026-11-10: "a way to build more tension as they get higher"), and the camps stay when a
' ball ends, so the music does too. A new state fades the old piece out and starts the new one.
Const HCA_CUES_A = "|music_title|music_summit|music_camp3|music_home|music_party|music_search|music_base|music_camp1|music_camp2|music_push|music_descent|music_search2|music_horse|music_safe|call_start|call_camp1|call_camp2|call_camp3|call_pitch1|call_pitch2|call_pitch3|call_summit|call_home1|call_home2|call_home3|call_home4|call_everyone_home|call_lost|call_rescue|call_belay|call_rope|call_window|call_turn_back|call_game_over|call_need1|call_open1|call_need2|call_open2|call_need3|call_open3|call_turn_ask|call_climb_on|call_wind_horse|call_rescue_ready|call_oxygen_on|call_oxygen_low|call_oxygen_last|call_oxygen_out|call_oxygen_bank|call_oxygen_full|call_party|call_jackpot|call_recover|call_camp1_home|call_search|call_found|call_search_off|call_jackpot_lit|call_jackpot_more|call_last_fall|call_supply_drop|call_oxygen_bonus|call_safe|call_safe_party|call_next_time|call_crev_in|call_crev_out|call_crev_haul|call_last_rope|call_crev_lost|call_ridge|call_ice|call_blessing|call_weather_shut|call_out_again|fx_pop1|fx_pop2|fx_pop3|fx_pop4|fx_pop5|fx_pop6|fx_pop7|fx_pop8|fx_pop9|fx_pop10|fx_pop11|fx_roll|fx_rise|fx_fall|fx_icefall|fx_ladder|fx_crevasse|fx_rope1|" 
Const HCA_CUES_B = "|fx_rope2|fx_rope3|fx_lane1|fx_lane2|fx_lane3|fx_base|fx_home1|fx_home2|fx_home3|fx_home4|fx_tick|fx_tock|fx_count1|fx_count2|fx_count3|fx_count4|fx_count5|fx_count6|fx_count7|fx_count8|fx_beep1|fx_beep2|fx_beep3|fx_beep4|fx_beep5|fx_beep6|fx_beep7|fx_beep8|fx_window|fx_window_shut|fx_thunder1|fx_thunder2|fx_thunder3|fx_thunder4|fx_crack1|fx_crack2|fx_crack3|fx_groan|fx_avalanche|fx_gust|fx_belay|fx_thud|fx_fell|fx_pitch1|fx_pitch2|fx_pitch3|fx_axe|fx_camp1|fx_camp2|fx_camp3|fx_summit|fx_everyone_home|fx_rescue|fx_launch|fx_turnback|fx_gameover|fx_lost|fx_load1|fx_load2|fx_supply|fx_mani1|fx_mani2|fx_mani3|fx_mani4|fx_mani_turn|fx_mani_all|fx_prayer1|fx_prayer2|fx_prayer3|fx_prayer4|fx_turnask|fx_turnpulse|fx_climbon|fx_rescue_ready|fx_party|fx_jackpot|fx_jackpot_lit|fx_breath1|fx_breath_hard1|fx_breath2|fx_breath_hard2|fx_o2_bottle|fx_o2_out|fx_recover|fx_search|fx_found|fx_search_off|fx_safe|fx_safe_party|fx_blessing|amb_wind|amb_heart|" 
' (M19) the list in two halves, each a line of its own: VPX 10.8.0's editor balks at a script line over 2048 bytes,
' and the whole list on one line was 1888 in M18. Read through this function, it is one list again.
Function HCA_CUES : HCA_CUES = HCA_CUES_A & HCA_CUES_B : End Function
Const HCA_MUSIC_VOL = 0.55
Const HCA_CALL_VOL = 1.0
Const HCA_CALL_DUCK = 0.5          ' (M25) the music under a radio call (until M25 the calls spoke over it at its full level)
Const HCA_CALL_DUCK_MS = 2600      ' how long a call holds it down (the calls are 1.5 to 4 s)
Dim HCACallUntil, HCADuckK : HCACallUntil = 0 : HCADuckK = 1.0
Dim HCA_Now, HCA_Fading, HCA_FadeVol, HCA_Ducked, HCA_Horse, HCA_Deep
HCA_Now = "none" : HCA_Fading = "" : HCA_FadeVol = 0 : HCA_Ducked = False : HCA_Horse = False : HCA_Deep = False
' the level the ladder's piece plays at: held down while a question stands, and far down under the Wind Horse's music
Function HCA_Vol
	HCA_Vol = HCA_MUSIC_VOL
	If HCA_Horse Then HCA_Vol = HCA_Vol * 0.12
	If HCA_Ducked Then HCA_Vol = HCA_Vol * 0.35
	If HCA_Deep Then HCA_Vol = HCA_Vol * 0.3        ' (M22) a ball in the crevasse: the music is far off (hc_fx.vbs)
	HCA_Vol = HCA_Vol * HCADuckK                     ' (M25) under a call
End Function

Sub HCA_Apply          ' the piece playing goes on at the level now asked for
	If InStr(HCA_CUES, "|music_" & HCA_Now & "|") > 0 Then PlaySound "MR_music_" & HCA_Now, -1, HCA_Vol, 0, 0, 0, 1, 0
End Sub

Sub HCA_Duck(down)
	If down = HCA_Ducked Then Exit Sub
	HCA_Ducked = down
	HCA_Apply
End Sub

' The Wind Horse has music of its own: twenty-two seconds at a gallop, in the major, which end by themselves as the
' double scores end (the close of a Suno cover of E, audio_mr.py horse). The ladder's piece is held under it.
Sub HCA_HorseOn
	If InStr(HCA_CUES, "|music_horse|") = 0 Then Exit Sub
	StopSound "MR_music_horse"
	HCA_Horse = True
	HCA_Apply
	PlaySound "MR_music_horse", 0, HCA_MUSIC_VOL
	Debug.Print "hcr.music horse"
End Sub

Sub HCA_HorseOff
	If Not HCA_Horse Then Exit Sub
	HCA_Horse = False
	HCA_Apply
End Sub
' With no game on, the title piece plays once: a few seconds after the table is loaded, and again a while after a
' game is over (a flute over a drone, a slow cover of C: audio_mr.py title). A game starting fades it out as it does
' any piece. Never in a test build.
Dim HCATitleAt : HCATitleAt = 5000
Sub HCA_TitleTick
	If HCRGame Or HCATitleAt = 0 Or HC_TEST <> 0 Then Exit Sub
	If GameTime < HCATitleAt Then Exit Sub
	HCATitleAt = 0
	HCA_Music "title"
End Sub

Sub HCA_Call(cue)
	If InStr(HCA_CUES, "|call_" & cue & "|") > 0 Then
		PlaySound "MR_call_" & cue, 0, HCA_CALL_VOL
		HCACallUntil = GameTime + HCA_CALL_DUCK_MS
	End If
End Sub

Sub HCA_Music(state)
	If state = HCA_Now Then Exit Sub
	Debug.Print "hcr.music " & state
	HCL_Mood state
	If HCA_Fading <> "" Then StopSound "MR_music_" & HCA_Fading
	HCA_Fading = "" : HCA_FadeVol = 0
	If InStr(HCA_CUES, "|music_" & HCA_Now & "|") > 0 Then HCA_Fading = HCA_Now : HCA_FadeVol = HCA_Vol
	HCA_Ducked = False                  ' a new piece starts at its full level (under the Wind Horse's, if that plays)
	HCA_Now = state
	If InStr(HCA_CUES, "|music_" & state & "|") > 0 Then
		' (the title piece plays once and is not a loop: a table left standing is not to sing for ever)
		If state = "title" Then PlaySound "MR_music_title", 0, HCA_MUSIC_VOL * 0.85 Else PlaySound "MR_music_" & state, -1, HCA_Vol
	End If
End Sub

' every 50 ms: the old piece fades out over about a second; (M25) the music eases down under a radio call in a
' quarter of a second and back up over half a second after it
Sub HCA_Tick
	Dim k
	If GameTime < HCACallUntil Then k = HCADuckK - 0.1 Else k = HCADuckK + 0.05
	If k < HCA_CALL_DUCK Then k = HCA_CALL_DUCK
	If k > 1 Then k = 1
	If k <> HCADuckK Then HCADuckK = k : HCA_Apply
	If HCA_Fading = "" Then Exit Sub
	HCA_FadeVol = HCA_FadeVol - 0.03
	If HCA_FadeVol <= 0.02 Then
		StopSound "MR_music_" & HCA_Fading
		HCA_Fading = ""
	Else
		PlaySound "MR_music_" & HCA_Fading, -1, HCA_FadeVol, 0, 0, 0, 1, 0
	End If
End Sub

'---------------------------------------- oxygen (M15)
Dim HCRSummitBlink : HCRSummitBlink = LSummit.BlinkInterval

Function HCR_O2Secs           ' whole seconds left, rounded up (the display's; never said)
	HCR_O2Secs = Int((HCRO2 + 999) / 1000)
End Function

' Is a climber moving on the mountain? A free ball that is not lying at the plunger (or on its way down the lower
' lane) and not held in a saucer or on the hoist.
Function HCR_O2Climbing
	Dim i, balls, b
	HCR_O2Climbing = False
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.x >= 860 Or Not (b.y > 1935 Or (b.y > 1835 And b.x > 600)) Then
			If Not (b.x > 860 And b.y > 1800) And Not HC_InSaucer(b) Then
				HCR_O2Climbing = True
				Exit Function
			End If
		End If
	Next
End Function

' every 50 ms: the clock runs through the final ascent while a climber moves
Sub HCR_O2Tick
	Dim dt, run
	dt = GameTime - HCRO2At : HCRO2At = GameTime
	If dt > 200 Then dt = 200                ' (a stalled timer is not oxygen breathed)
	If Not HCRGame Or HCRDescent Or HCRStage <> 3 Then
		HCRO2On = False
		Exit Sub
	End If
	run = HCR_O2Climbing
	If run <> HCRO2On Then
		HCRO2On = run
		Debug.Print "hcr.o2 run=" & run & " left=" & HCRO2 & " t=" & GameTime
	End If
	If HCRO2Cue <> "" Then
		' its call waits for any other call to finish (the radio has one voice)
		If HCFCallCue = "" And GameTime > HCFCallAt + 2200 Then HCF_CallAfter HCRO2Cue, 0 : HCRO2Cue = ""
	End If
	If Not run Then Exit Sub
	If HCRO2Said = 0 Then
		HCRO2Said = 1
		HCR_Msg "ON OXYGEN", 110
		HCRO2Cue = "oxygen_on"
	End If
	' (M23) the clock stands while the ball is on its way from the Shoulder to the top: once the summit ridge is given
	' (HCR_Ridge) the summit is reached, and the oxygen must not run out under a ball no flipper can touch
	If HCRidgeGo Then
		If HCHeld Is Ridge Or GameTime - HCRidgeUpAt < 3000 Then Exit Sub
	End If
	HCRO2 = HCRO2 - dt
	If HCRO2 <= 0 Then
		HCR_O2Out
	ElseIf HCRO2 <= HCR_O2_LAST_MS And HCRO2Said < 3 Then
		HCRO2Said = 3
		HCR_Msg "OXYGEN NEARLY GONE", 120
		HCRO2Cue = "oxygen_last"
		Debug.Print "hcr.o2 last t=" & GameTime
	ElseIf HCRO2 <= HCR_O2_LOW_MS And HCRO2Said < 2 Then
		HCRO2Said = 2
		HCR_Msg "OXYGEN LOW", 120
		HCRO2Cue = "oxygen_low"
		LSummit.BlinkInterval = 70              ' the summit's lamp hurries
		Debug.Print "hcr.o2 low t=" & GameTime
	End If
End Sub

' None left: everyone goes back down. The climbers come out of the camps, and each ball shot into Base Camp is one
' home, as after a turn-back; nothing banks.
Sub HCR_O2Out
	Dim free, party
	HCRO2 = 0 : HCRO2On = False : HCRO2Cue = ""
	free = HCR_Free                           ' (before the camps let their climbers go: then they count as free)
	HCR_Msg "OUT OF OXYGEN", 220
	HCF_O2Out
	HCR_StartDescent False
	party = free + HCRParty - 1
	If party < 1 Then party = 1
	HCRParty = party
	HCF_CallAfter "oxygen_out", 700
	Debug.Print "hcr.o2 out party=" & HCRParty & " t=" & GameTime
End Sub

Dim HCRO2Bonus : HCRO2Bonus = 0
Sub HCR_O2BonusMsg
	If HCRO2Bonus > 0 Then
		HCR_Msg "OXYGEN BONUS " & FormatNumber(HCRO2Bonus, 0), 150
		HCF_CallAfter "oxygen_bonus", 2600      ' (M18) after the summit's own call
	End If
	HCRO2Bonus = 0
End Sub

'---------------------------------------- the party (M16)
' Everyone home after a summit: HCR_PARTY_BALLS climbers plunged one after another from the trough, a ball saver for
' all of them. Base Camp is the jackpot while it is lit; a climb of the Icefall re-arms it, worth more each time.
Function HCR_PartyValue
	If HCRSafe Then
		HCR_PartyValue = HCR_SAFE_JACKPOT * (1 + HCRPartyJacks) * HCRExpedition       ' (M19)
	Else
		HCR_PartyValue = HCR_PARTY_JACKPOT * (1 + HCRPartyJacks) * HCRExpedition
	End If
End Function

Sub HCR_PartyStart
	Dim i
	If Not HCRGame Then Exit Sub
	HCRPartyOn = True : HCRPartyLit = True : HCRPartyJacks = 0 : HCRPartyScore = 0
	Debug.Print "hcr.party start balls=" & HCR_PARTY_BALLS & " safe=" & HCRSafe & " t=" & GameTime
	If HCRSafe Then
		' (M19) no summit, but everyone down safe: glad of it, and the summit next time. Lamplight, its own music.
		HCR_Msg "EVERYONE SAFE: PARTY AT BASE CAMP", 220
		HCF_SafeParty
		If InStr(HCA_CUES, "|call_safe_party|") > 0 Then HCF_CallAfter "safe_party", 900 Else HCF_CallAfter "party", 900
		If InStr(HCA_CUES, "|music_safe|") > 0 Then
			HCA_Music "safe"
		ElseIf InStr(HCA_CUES, "|music_party|") > 0 Then
			HCA_Music "party"
		End If
	Else
		HCR_Msg "PARTY AT BASE CAMP", 220
		HCF_Party
		HCF_CallAfter "party", 900
		If InStr(HCA_CUES, "|music_party|") > 0 Then HCA_Music "party"      ' (without its own piece the homecoming's plays on)
	End If
	For i = 1 To HCR_PARTY_BALLS - HCR_Free - HCRServeQueue
		HCR_QueueServe True
	Next
	HCRSaverUntil = GameTime + HCR_PARTY_SAVER_MS : HCRSaverPending = False
	HCRIdleOkUntil = GameTime + 8000
	HCR_Lamps
End Sub

Sub HCR_PartyBase
	Dim v
	If HCRSearch Then                          ' (M17) not here: the crevasse
		Addscore 25000 * HCRExpedition
		HCR_Msg "NOT AT BASE CAMP: SEARCH THE CREVASSE", 110
		HCF_Base
		HCR_Lamps
		Exit Sub
	End If
	If HCRPartyLit Then
		v = HCR_PartyValue
		HCRPartyJacks = HCRPartyJacks + 1
		HCRPartyLit = False
		Addscore v
		HCRPartyScore = HCRPartyScore + v
		HCR_Msg "JACKPOT " & FormatNumber(v, 0), 170
		HCF_Jackpot
		If HCRPartyJacks > 1 And InStr(HCA_CUES, "|call_jackpot_more|") > 0 Then HCF_CallAfter "jackpot_more", 500 Else HCF_CallAfter "jackpot", 500      ' (M18)
		HCL_Burst 3
		Debug.Print "hcr.party jackpot n=" & HCRPartyJacks & " v=" & v & " t=" & GameTime
	Else
		Addscore 25000 * HCRExpedition
		HCR_Msg "THE ICEFALL RE-ARMS THE JACKPOT", 110
		HCF_Base
	End If
	HCR_Lamps
End Sub

Sub HCR_PartyRelight
	If HCRPartyLit Then
		Addscore 50000 * HCRExpedition
		HCR_Msg "PARTY 50,000", 70
		Exit Sub
	End If
	HCRPartyLit = True
	Addscore 50000 * HCRExpedition
	HCR_Msg "JACKPOT RE-ARMED " & FormatNumber(HCR_PartyValue, 0), 130
	HCF_PartyRelight
	HCF_CallAfter "jackpot_lit", 500
	Debug.Print "hcr.party relit t=" & GameTime
	HCR_Lamps
End Sub

' a party ball has drained (and was not saved): the party ends when one is left, the ball when none is
Sub HCR_PartyCheck
	If HCRServeQueue > 0 Then Exit Sub         ' (the party's climbers still coming)
	If HCR_Free <= 1 Then HCR_PartyEnd
End Sub

Sub HCR_PartyEnd
	If Not HCRPartyOn Then Exit Sub
	HCRPartyOn = False : HCRPartyLit = False
	If HCRSearch Then
		' (M17) the search called off, with one climber left on the mountain to carry on
		HCRSearch = False
		Debug.Print "hcr.search over found=" & HCRSearchFound & " of " & HCRSearchLeft & " t=" & GameTime
		HCR_Msg "SEARCH CALLED OFF  " & (HCRSearchLeft - HCRSearchFound) & " NOT FOUND", 240
		HCF_SearchOff
		HCF_CallAfter "search_off", 900
	Else
		Debug.Print "hcr.party over jackpots=" & HCRPartyJacks & " score=" & HCRPartyScore & " safe=" & HCRSafe & " t=" & GameTime
		If HCRSafe Then
			HCR_Msg "PARTY " & FormatNumber(HCRPartyScore, 0) & "  THE SUMMIT NEXT TIME", 200       ' (M19)
			If InStr(HCA_CUES, "|call_next_time|") > 0 Then HCF_CallAfter "next_time", 900
		Else
			HCR_Msg "PARTY " & FormatNumber(HCRPartyScore, 0), 160
		End If
	End If
	HCRSafe = False
	HCA_Music "base"
	vpmTimer.AddTimer 2600, "HCR_PartyNext '"       ' (with none left, HCR_Drain goes on to a rescue or the end of the ball)
	HCR_Lamps
End Sub

' (M17) the search party: the ones home go out again, in the cold and the quiet, for the ones lost
Sub HCR_SearchStart
	Dim i
	If Not HCRGame Then Exit Sub
	HCRPartyOn = True : HCRSearch = True : HCRPartyLit = False : HCRPartyJacks = 0 : HCRPartyScore = 0
	HCRSearchFound = 0
	Debug.Print "hcr.search start missing=" & HCRSearchLeft & " balls=" & HCRSearchHome & " t=" & GameTime
	If HCRSearchLeft = 1 Then HCR_Msg "SEARCH PARTY: ONE MISSING", 220 Else HCR_Msg "SEARCH PARTY: " & HCRSearchLeft & " MISSING", 220
	HCF_Search
	HCF_CallAfter "search", 1400
	HCA_Music HCRSearchMusic
	For i = 1 To HCR_Min(HCRSearchHome, HCR_PARTY_BALLS) - HCR_Free - HCRServeQueue
		HCR_QueueServe True
	Next
	HCRSaverUntil = GameTime + HCR_SEARCH_SAVER_MS : HCRSaverPending = False
	HCRIdleOkUntil = GameTime + 8000
	HCR_Lamps
End Sub

' (M17) the crevasse has given up a lost climber: they join the search (a ball served). The last one found starts
' the party.
Sub HCR_SearchFind
	Dim v
	If HCRSearchFound >= HCRSearchLeft Then Exit Sub
	HCRSearchFound = HCRSearchFound + 1
	v = HCR_FOUND * HCRSearchFound * HCRExpedition
	Addscore v
	Debug.Print "hcr.search found " & HCRSearchFound & " of " & HCRSearchLeft & " t=" & GameTime
	HCR_QueueServe True
	If HCRSaverUntil < GameTime + 6000 Then HCRSaverUntil = GameTime + 6000 : HCRSaverPending = False
	If HCRSearchFound >= HCRSearchLeft Then
		HCRSearch = False
		If HCRSafe Then Addscore HCR_SAFE_FOUND * HCRExpedition Else Addscore 500000 * HCRExpedition
		HCF_Found True
		HCR_PartyStart
		If HCRSafe Then HCR_Msg "EVERYONE FOUND, EVERYONE SAFE: PARTY AT BASE CAMP", 280 Else HCR_Msg "EVERYONE FOUND: PARTY AT BASE CAMP", 280
	Else
		HCR_Msg "CLIMBER FOUND  " & HCRSearchFound & " OF " & HCRSearchLeft, 170
		HCF_Found False
		HCF_CallAfter "found", 900
		HCL_Burst 2
	End If
	HCR_Lamps
End Sub

Sub HCR_PartyNext
	If HCRGame And Not HCRPartyOn Then HCR_Msg "EXPEDITION " & HCRExpedition, 140
End Sub

'---------------------------------------- light: the table's general light follows the expedition
' Daylight on the glacier on the way up, the thin blue of high altitude above Camp III, a storm's orange on the way
' down, gold when everyone is home. The two flasher domes at the back mark the big moments.
Sub HCL_Mood(state)
	Dim xx, c
	Select Case state
		Case "camp2" : c = RGB(184, 210, 255)
		Case "camp3" : c = RGB(150, 190, 255)
		Case "push" : c = RGB(126, 164, 255)
		Case "descent" : c = RGB(255, 168, 112)        ' (255, 128, 64 until M5: with the red shade it was too much)
		Case "home" : c = RGB(255, 214, 150)
		Case "party" : c = RGB(255, 196, 150)
		Case "safe" : c = RGB(255, 186, 120)            ' (M19) the safe party: lamplight
		Case "search", "search2" : c = RGB(150, 172, 224)        ' (M17) night on the glacier, lanterns
		Case Else : c = RGB(205, 228, 255)
	End Select
	For Each xx In GI
		xx.Color = c
		xx.ColorFull = c
	Next
End Sub

Dim HCLBurst : HCLBurst = 0
Sub HCL_Burst(n)          ' n flashes of the back domes, alternating
	HCLBurst = n * 2
	HCL_BurstStep
End Sub
Sub HCL_BurstStep
	If HCLBurst <= 0 Then
		Flash3 False
		Flash4 False
		Exit Sub
	End If
	If HCLBurst Mod 2 = 0 Then
		Flash3 True
		Flash4 False
	Else
		Flash3 False
		Flash4 True
	End If
	HCLBurst = HCLBurst - 1
	vpmTimer.AddTimer 170, "HCL_BurstStep '"
End Sub
HCL_Mood "base"

'---------------------------------------- the backglass (0.1.3)
' A B2S backglass gets the table's states by B2SSetData, each sent only when it changes. A player making a B2SPro
' backglass asked for the table's lamp numbers (2026-11-24): with no ROM it had none, and sent nothing. The B2S server
' is started by controller.vbs's LoadEM, as for any table without a ROM: only where the player has B2S and has not
' switched it off (ForceDisableB2S), under cGameName ("mountainremembers"). The IDs, listed in release/README.txt:
'   1 a game on          2 to 4 ball 1 to 3 in play     10 to 12 Camp I to III established
'   13 to 15 Pitch 1 to 3 down on the summit attempt    16 the summit reached (until the expedition ends)
'   20 oxygen running    21 the descent    22 the party multiball    23 the search party    24 a ball in the crevasse
'   25 the Wind Horse (double scoring)     26 the weather window      27 a blessing (1.5 s)
'   30 lightning in the Storm (with the table's own flashes)          40 to 44 the ropes held, one each
'   50 a new high score (after the game, until the next one starts)
' and the score by B2SSetScorePlayer 1. With no game on, every one but 50 is off.
LoadEM
If HC_TEST > 0 Then Debug.Print "hcb b2s=" & B2SOn
Dim HCBLast(50), HCBUntil(50), HCBScore, HCBNewHigh
For HCBScore = 0 To 50 : HCBLast(HCBScore) = 0 : HCBUntil(HCBScore) = 0 : Next
HCBScore = -1 : HCBNewHigh = False

Sub HCB_Set(id, lit)
	Dim v
	If lit Then v = 1 Else v = 0
	If HCBLast(id) = v Then Exit Sub
	HCBLast(id) = v
	If HC_TEST > 0 Then Debug.Print "hcb id=" & id & " v=" & v & " t=" & GameTime
	If B2SOn Then Controller.B2SSetData id, v
End Sub

Sub HCB_Flash(id, ms)
	HCBUntil(id) = GameTime + ms
	HCB_Set id, True
End Sub

Sub HCB_Tick
	Dim g, i, crev, balls, s
	g = HCRGame Or HCRHandoff            ' (Rocjr73: still a game between two players' turns)
	If g Then HCBNewHigh = False
	HCB_Set 1, g
	For i = 1 To 3
		HCB_Set 1 + i, g And HCRBall = i
		HCB_Set 9 + i, g And HCRStage >= i
	Next
	HCB_Set 13, g And HCRStage >= 3 And Pitch1.IsDropped
	HCB_Set 14, g And HCRStage >= 3 And Pitch2.IsDropped
	HCB_Set 15, g And HCRStage >= 3 And Pitch3.IsDropped
	HCB_Set 16, g And HCRStage = 4
	HCB_Set 20, g And HCRO2On
	HCB_Set 21, g And HCRDescent
	HCB_Set 22, g And HCRPartyOn
	HCB_Set 23, g And HCRSearch
	crev = False
	balls = GetBalls
	For i = 0 To UBound(balls)
		If balls(i).z < -20 Then crev = True
	Next
	HCB_Set 24, g And crev
	HCB_Set 25, g And GameTime < HCMHorseUntil
	HCB_Set 26, g And Not HCWindOn
	If HCBLast(27) = 1 And GameTime >= HCBUntil(27) Then HCB_Set 27, False
	If HCBLast(30) = 1 And GameTime >= HCBUntil(30) Then HCB_Set 30, False
	For i = 1 To 5
		HCB_Set 39 + i, g And HCRRopes >= i
	Next
	HCB_Set 50, HCBNewHigh And Not g
	s = PlayerScore(CurrentPlayer)
	If s <> HCBScore Then
		HCBScore = s
		If B2SOn Then Controller.B2SSetScorePlayer 1, s
	End If
End Sub

'---------------------------------------- DOF (0.1.3)
' DirectOutput Framework events for a cabinet's toys, sent by controller.vbs's DOF, which for a table without a ROM
' goes through the B2S server as B2SSetData: the backglass's channel, so these are numbered from 101, clear of its 1 to
' 50 (which DOF may use too, for the table's states). A player hoped "that someone can add DOF to it" (2026-11-25);
' which toy each number drives is the DOF Config Tool's, under "mountainremembers". Listed in release/README.txt:
'   101, 102 the left, right flippers (on and off; both levels)       103, 104 the left, right slingshots
'   105, 106, 107 the Storm's bumpers (Bumper1, Bumper4, Bumper5)       108 Camp I's saucer   109 Base Camp's kick up
'   110 Camp II's saucer   111 Camp III's saucer   112 the Shoulder's kick up the ridge   113 the Summit's saucer
'   114 the crevasse pit's throw   115 the ice axe   116 the Pitches reset   117, 118 the left, right belay (on and off)
'   120 a ball served to the plunger   122 the knocker (a rescue earned, a new high score)
'   125 shaker (a fall into the crevasse, the block of ice struck)   130 lightning (a strobe)
' 2 is a pulse (on, then off); the flippers and belays follow their coils, each sent only when it changes.
' (HCDLast is declared at the top of hc_game.vbs: HC_BelaySet calls HCD while the script loads, before this line)
Sub HCD(n, state)
	Dim s
	If state = 2 Then
		s = 2
	ElseIf state Then
		s = 1
	Else
		s = 0
	End If
	If s < 2 Then
		If HCDLast(n) = s Then Exit Sub
		HCDLast(n) = s
	End If
	If HC_TEST > 0 Then Debug.Print "hcd " & n & "=" & s & " t=" & GameTime
	DOF n, s
End Sub

Sub HCD_Kick(k)
	If k Is Kicker1 Then
		HCD 108, 2
	ElseIf k Is Camp2 Then
		HCD 110, 2
	ElseIf k Is Camp3 Then
		HCD 111, 2
	ElseIf k Is Summit Then
		HCD 113, 2
	End If
End Sub

'*******************************************
'	ZHCF: The Mountain Remembers: a sound and a light for every switch (2026-11-10)
'*******************************************
' Until M4 only the camps, the pitches and a few moments had a voice (the radio calls) and nothing else answered the
' ball: no switch had a sound of the table's own. The owner, after the first full game on M4: "it just wasn't
' exciting yet. Maybe we just need more of the sounds". Symphony IX answers every switch in the key of its music;
' this does the same. Every piece of the music ladder stands on D, so one set of sounds (tools/sfx_mr.py, tuned to
' D E G A C) fits them all:
'   pop bumpers    a santoor climbing the scale while the ball stays in the Storm, thunder, lightning
'   slingshots     cracking ice
'   radio spinner  marks from a field radio, climbing
'   lanes          hand cymbals
'   ROPE targets   a piton driven, three notes up
'   the Icefall    a run up three octaves; the wind takes over while a ball is on the terrace
'   the crevasse   falling notes and an echo; the ladder's six rungs
'                  (M24) its block of ice struck: the ice cracking, settling and creaking, chips coming down
'   camps          long horns, more of them with each camp
'   the Pitches    an ice axe and a shawm one step higher each time; a heartbeat once all three are climbed
'   the summit     gong, cymbals, four horns
'   home           one more bell for each climber; a peal for everyone
'   oxygen (M15)   a bottle's valve at Base Camp; a breath through the mask on the final ascent, quicker as the
'                  oxygen runs low; the regulator sputtering out
'   the party (M16) a peal of everything at its start, a gong and horns for a jackpot, bells when it re-arms; every
'                  camp's lamp lit and the warm light swinging to the beat while it lasts
' and light: the block of ice the terrace is made of is lit from inside (ice.py's MR_Glow* pools, whose Opacity is
' set here), and a shade lies on the playfield (HCVeil). On white ice an added flash shows nothing, so the field's
' moments are made by shading it, in a colour, and lightning is the shade lifting for a moment.
'
' M6 (the owner, 2026-11-11: "some of the flashes were a bit much, I like the idea of the whole table light flashing
' but it seems like we overdid it to unrealistic levels at times"). What was too much, and what it is now:
'   every hit on the lowest pop bumper switched the whole general light off and on (the kit's own demonstration,
'     ToggleGI in Bumper1_Hit, never taken out): gone (assemble_hc.py)
'   every pop bumper hit lifted the Storm's shade and struck the white light: now only the thunder does (at most
'     once in 2.6 s), and a hit lights its own bumper's ice and a little blue in the block
'   the shade lay 30 per cent dark in the Storm and up to 55 per cent in a colour at the big moments: every shade
'     and every strike of the white light is scaled by HCL_FIELD and HCL_WHITE, and no shade is deeper than HCL_DEEPEST
'   the back domes flashed 12 times for the summit and 16 for everyone home: 5 and 6 (hc_rules.vbs)
Const HCF_VOL = 0.85            ' switch music and effects (the music plays at HCA_MUSIC_VOL)
Const HCL_FIELD = 0.55          ' every shade laid on the field, as a share of what M5 laid
Const HCL_WHITE = 0.6           ' every strike of the white light in the ice
Const HCL_DEEPEST = 0.26        ' no shade on the field is deeper than this

Sub HCF_Play(name, vol)
	Dim v
	v = vol * HCF_VOL
	If v > 1 Then v = 1
	If InStr(HCA_CUES, "|fx_" & name & "|") > 0 Then PlaySound "MR_fx_" & name, 0, v
End Sub

'---------------------------------------- light
' Channels: 0 the blue in the ice, 1 Camp II, 2 Camp III, 3 the summit, 4 red, 5 white, 6 the shade on the field,
' 7 the warm lamps in the block's face, 8 how bright the block's own deep blue is (lowered on the way down, so that
' the red has the ice to itself). Each has a level it rests at (set from the state of the climb, every tick) and the
' level it is at now; a strike jumps it, and it comes back to rest at its own rate (levels a second).
Dim HCLNow(8), HCLRest(8), HCLRate(8), HCLShown(8), HCLLast, HCLVeilStruck, HCLVeilState, HCLVeilColor
HCLLast = 0 : HCLVeilStruck = False : HCLVeilState = RGB(0, 0, 1) : HCLVeilColor = -1
Dim HCLi
For HCLi = 0 To 8
	HCLNow(HCLi) = 0 : HCLRest(HCLi) = 0 : HCLRate(HCLi) = 1.5 : HCLShown(HCLi) = -1
Next
HCLNow(8) = 0.85

Sub HCL_Strike(ch, ByVal level, rate)
	If ch = 5 Then level = level * HCL_WHITE
	If level > HCLNow(ch) Then HCLNow(ch) = level
	HCLRate(ch) = rate
End Sub

' the field shaded in a colour for a moment
Sub HCL_Tint(r, g, b, ByVal level, rate)
	level = level * HCL_FIELD
	If level > HCL_DEEPEST Then level = HCL_DEEPEST
	HCLVeilColor = RGB(r, g, b)
	HCVeil.Color = HCLVeilColor
	HCLVeilStruck = True
	HCLNow(6) = level
	HCLRate(6) = rate
End Sub

' lightning: the shade is gone for an instant and the ice is white
Sub HCL_Lightning(strength)
	HCB_Flash 30, 150                  ' (0.1.3: the backglass)
	HCD 130, 2                         ' (and DOF's strobe)
	If Not HCLVeilStruck Then HCLNow(6) = HCLNow(6) * (1 - strength) : HCLRate(6) = 4
	HCL_Strike 5, 0.5 * strength, 5
	HCL_Strike 0, 0.7 * strength, 3
End Sub

Sub HCL_Show(ch, v)
	Dim o
	If v < 0 Then v = 0
	If v > 1 Then v = 1
	o = 100 * Sqr(v)             ' an additive part's light goes with the square of its Opacity
	Select Case ch
		Case 0 : MR_GlowBlue.Opacity = o
		Case 1 : MR_GlowCamp2.Opacity = o
		Case 2 : MR_GlowCamp3.Opacity = o
		Case 3 : MR_GlowSummit.Opacity = o
		Case 4
			MR_GlowRed.Opacity = o
			MR_IceTint.Opacity = 80 * v
			If v > 0.01 Then MR_IceTint.Visible = True Else MR_IceTint.Visible = False
		Case 5 : MR_GlowWhite.Opacity = o
		Case 6
			HCVeil.IntensityScale = v
			If v > 0.01 Then HCVeil.Visible = True Else HCVeil.Visible = False
		Case 7 : MR_GlowWarm.Opacity = o
		Case 8 : MR_IceCore.BlendDisableLighting = v
	End Select
End Sub

Sub HCL_Rest
	Dim breath, storm
	breath = Sin(GameTime / 1300)
	storm = (GameTime - HCFPopAt < 2500)
	HCLRest(1) = 0 : HCLRest(2) = 0 : HCLRest(3) = 0 : HCLRest(4) = 0 : HCLRest(5) = 0 : HCLRest(6) = 0
	HCLRest(7) = 0.8 + 0.06 * Sin(GameTime / 370)
	HCLRest(8) = 0.85
	HCLVeilState = RGB(0, 0, 1)
	If Not HCRGame Then
		HCLRest(0) = 0.30 + 0.10 * breath
		Exit Sub
	End If
	HCLRest(0) = 0.36 + 0.08 * breath
	If HCRStage >= 2 Then HCLRest(1) = 0.8
	If HCRStage >= 3 Then HCLRest(2) = 0.8
	If HCRSearch Then
		' (M17) the search party: night on the glacier; the field dark under a cold shade, the camps' lamps low, and the
		' ice lit as if by lanterns moving across it
		HCLRest(1) = 0.3 : HCLRest(2) = 0.3
		HCLRest(0) = 0.18 + 0.12 * Sin(GameTime / 900) * Sin(GameTime / 2300)
		HCLRest(7) = 0.25 + 0.08 * Sin(GameTime / 610)
		HCLRest(8) = 0.35
		HCLRest(6) = 0.16
		HCLVeilState = RGB(10, 24, 70)
	ElseIf HCRPartyOn And HCRSafe Then
		' (M19) the safe party: lamplight in the tents. The camps' lamps glow, the warm light breathes slowly, the summit's
		' lamp is low (still up there), and an amber shade lies on the field
		HCLRest(1) = 0.6 : HCLRest(2) = 0.6
		HCLRest(3) = 0.22 + 0.08 * Sin(GameTime / 900)
		HCLRest(7) = 0.72 + 0.12 * Sin(GameTime / 520)
		HCLRest(0) = 0.26 + 0.08 * Sin(GameTime / 1100)
		HCLRest(6) = 0.07
		HCLVeilState = RGB(110, 56, 14)
	ElseIf HCRPartyOn Then
		' (M16) the party: every camp lit, the warm light and the summit's swinging to the beat, a rose shade
		HCLRest(1) = 0.9 : HCLRest(2) = 0.9
		HCLRest(3) = 0.5 + 0.45 * Sin(GameTime / 140)
		HCLRest(7) = 0.85 + 0.15 * Sin(GameTime / 70)
		HCLRest(0) = 0.3 + 0.2 * Sin(GameTime / 280)
		HCLRest(6) = 0.06
		HCLVeilState = RGB(120, 40, 70)
	ElseIf HCRDescent Then
		' the way down: the ice goes red, in time with the music's half bars
		HCLRest(0) = 0.05
		HCLRest(8) = 0.22
		HCLRest(7) = 0.3
		HCLRest(4) = 0.5 + 0.22 * Sin(GameTime / 227)
		HCLRest(6) = 0.08 + 0.025 * Sin(GameTime / 227)      ' (0.14 and 0.05 in M5)
		HCLVeilState = RGB(120, 16, 0)
	ElseIf HCRStage = 3 Then
		' the push: the field darkens, the summit calls
		HCLRest(6) = 0.14                                    ' (0.24, and 0.34 with the heartbeat)
		HCLRest(3) = 0.55 + 0.4 * Sin(GameTime / 160)
		If HCFHeart Then HCLRest(3) = 0.6 + 0.4 * Sin(GameTime / 80) : HCLRest(6) = 0.2
	ElseIf storm Then
		HCLRest(6) = 0.15               ' the Storm: a shade, so that lightning has something to light (0.30 in M5)
		HCLVeilState = RGB(0, 6, 22)
	End If
	If Not HCWindOn Then HCLRest(0) = HCLRest(0) + 0.25      ' the weather window: the ice clears
End Sub

Sub HCFxTimer_Timer
	If HCG_LAMP_TEST = 1 Then HCG_LampTest
	Dim dt, ch, d
	dt = (GameTime - HCLLast) / 1000 : HCLLast = GameTime
	If dt > 0.1 Then dt = 0.1
	If dt <= 0 Then Exit Sub
	HCL_Rest
	For ch = 0 To 8
		d = HCLRest(ch) - HCLNow(ch)
		If d < 0 Then
			HCLNow(ch) = HCLNow(ch) - HCLRate(ch) * dt
			If HCLNow(ch) < HCLRest(ch) Then HCLNow(ch) = HCLRest(ch)
		ElseIf d > 0 Then
			HCLNow(ch) = HCLNow(ch) + 2.5 * dt
			If HCLNow(ch) > HCLRest(ch) Then HCLNow(ch) = HCLRest(ch)
		End If
		If ch = 6 And HCLVeilStruck And Abs(HCLNow(6) - HCLRest(6)) < 0.012 Then
			HCLVeilStruck = False            ' a tint has run out: back to the state's own shade
		End If
		If Abs(HCLNow(ch) - HCLShown(ch)) > 0.004 Then
			HCLShown(ch) = HCLNow(ch)
			HCL_Show ch, HCLNow(ch)
		End If
	Next
	If Not HCLVeilStruck And HCLVeilColor <> HCLVeilState Then
		HCLVeilColor = HCLVeilState
		HCVeil.Color = HCLVeilColor
	End If
	HCT_Tick dt
	HCS_Tick dt          ' the pop bumpers and the Storm (hc_storm.vbs)
	HCC_Tick dt          ' the camps (hc_camps.vbs)
	HCH_Tick dt          ' the Icefall, the ladder, targets and lines (hc_hardware.vbs)
End Sub

'---------------------------------------- things that turn and glow (models.py)
' (The pop bumpers' look is hc_storm.vbs's, the camps' hc_camps.vbs's.) The four
' mani wheels turn (MR_Mani1 to 4) over a pool of light (MR_GlowMani1 to 4). The anemometer on the rock tower above
' the Storm spins with the weather. One statement an object: the Mac's VPX 10.8.0 is fragile with arrays of objects.
Const HCT_POSE = 0              ' 1: every bumper and wheel held lit, for a capture (never in a table that is played)
Const HCT_MANI_HOLD = -1        ' 0 to 359: every wheel held at this angle, for a capture (which way do they turn?)
Dim HCTManiAng(4), HCTManiSpin(4), HCTManiTurn(4), HCTManiGlow(4), HCTManiShown(4), HCTAnemoAng, HCTAnemoSpeed
HCTAnemoAng = 0 : HCTAnemoSpeed = 40
Sub HCT_Tick(dt)
	Dim n, target, g, show, horse
	' The mani wheels. A hit gives a wheel its spin (HCF_ManiHit); it runs down by itself, quickly at first and then for
	' a long while, as a weighted drum does: a hard hit (2800 degrees a second) turns about fifteen times in six
	' seconds, a touch (1250) about six. Every full turn is a prayer (the rules count it). While the Wind Horse runs
	' all four are kept whirling for show; that turning earns nothing.
	horse = (HCRGame And GameTime < HCMHorseUntil)
	For n = 1 To 4
		If HCTManiSpin(n) > 0 Then
			HCTManiTurn(n) = HCTManiTurn(n) + HCTManiSpin(n) * dt
			HCTManiSpin(n) = HCTManiSpin(n) - (90 + 0.4 * HCTManiSpin(n)) * dt
			If HCTManiSpin(n) < 0 Then HCTManiSpin(n) = 0
			If HCTManiTurn(n) >= 360 Then
				HCTManiTurn(n) = HCTManiTurn(n) - 360
				HCR_Prayer n
			End If
		End If
		show = HCTManiSpin(n)
		If horse And show < 560 Then show = 560
		If show > 0 Then
			HCTManiAng(n) = HCTManiAng(n) + show * dt
			If HCTManiAng(n) >= 360 Then HCTManiAng(n) = HCTManiAng(n) - 360
			Select Case n
				Case 1 : MR_Mani1.ObjRotZ = HCTManiAng(n)
				Case 2 : MR_Mani2.ObjRotZ = HCTManiAng(n)
				Case 3 : MR_Mani3.ObjRotZ = HCTManiAng(n)
				Case 4 : MR_Mani4.ObjRotZ = HCTManiAng(n)
			End Select
		End If
		If HCT_MANI_HOLD >= 0 Then
			Select Case n
				Case 1 : MR_Mani1.ObjRotZ = HCT_MANI_HOLD
				Case 2 : MR_Mani2.ObjRotZ = HCT_MANI_HOLD
				Case 3 : MR_Mani3.ObjRotZ = HCT_MANI_HOLD
				Case 4 : MR_Mani4.ObjRotZ = HCT_MANI_HOLD
			End Select
		End If
		' a wheel glows with its spin
		g = HCTManiSpin(n) / 1500
		If g > 0.85 Then g = 0.85
		If horse Then g = 0.7 + 0.15 * Sin(GameTime / 140 + n)
		If HCT_POSE = 1 Then g = 0.9
		If HCTManiGlow(n) > g Then
			HCTManiGlow(n) = HCTManiGlow(n) - 1.2 * dt
			If HCTManiGlow(n) < g Then HCTManiGlow(n) = g
		Else
			HCTManiGlow(n) = g
		End If
		If Abs(HCTManiGlow(n) - HCTManiShown(n)) > 0.01 Then
			HCTManiShown(n) = HCTManiGlow(n)
			g = 100 * Sqr(HCTManiGlow(n))
			' (and the wheel itself is lit: a wheel that is turning for the row stands out from one that is not)
			' (to 0.8 at most: over 1.2 the painted drums of M9 lose their round shading and read as flat labels)
			Select Case n
				Case 1 : MR_GlowMani1.Opacity = g : MR_Mani1.BlendDisableLighting = 0.25 + 0.65 * HCTManiGlow(n)
				Case 2 : MR_GlowMani2.Opacity = g : MR_Mani2.BlendDisableLighting = 0.25 + 0.65 * HCTManiGlow(n)
				Case 3 : MR_GlowMani3.Opacity = g : MR_Mani3.BlendDisableLighting = 0.25 + 0.65 * HCTManiGlow(n)
				Case 4 : MR_GlowMani4.Opacity = g : MR_Mani4.BlendDisableLighting = 0.25 + 0.65 * HCTManiGlow(n)
			End Select
		End If
	Next
	' the anemometer: a breeze at rest, fast in the Storm, nearly still in a weather window
	target = 50
	If HCRGame Then target = 110
	If GameTime - HCFPopAt < 2500 Then target = 900
	If Not HCWindOn Then target = 12
	HCTAnemoSpeed = HCTAnemoSpeed + (target - HCTAnemoSpeed) * 1.5 * dt
	HCTAnemoAng = HCTAnemoAng + HCTAnemoSpeed * dt
	If HCTAnemoAng >= 360 Then HCTAnemoAng = HCTAnemoAng - 360
	MR_Anemometer.ObjRotZ = HCTAnemoAng
End Sub

'---------------------------------------- switches
Dim HCFPopStep, HCFPopAt, HCFThunderAt, HCFSpinAt, HCFLaunchAt, HCFSlingAt
HCFPopStep = 0 : HCFPopAt = -10000 : HCFThunderAt = -10000 : HCFSpinAt = 0 : HCFLaunchAt = -10000 : HCFSlingAt = 0

' A pop bumper (from HC_Bump: a hit, or a ball leaning on a skirt). The santoor climbs while the hits keep coming;
' at the top it turns on the last four notes.
Sub HCF_Pop(n)
	If GameTime - HCFPopAt > 1500 Then HCFPopStep = 0
	HCFPopAt = GameTime
	HCFPopStep = HCFPopStep + 1
	If HCFPopStep > 11 Then HCFPopStep = 8
	HCF_Play "pop" & HCFPopStep, 0.62
	HCS_Hit n                                          ' the bumper's own look answers (hc_storm.vbs)
	HCL_Strike 0, 0.5, 3                               ' and a little of the blue in the block
	If GameTime - HCFThunderAt > 2600 Then
		' thunder, and lightning over the whole field: the Storm's shade lifts for a moment
		HCFThunderAt = GameTime
		HCF_Play "thunder" & CStr(1 + Int(Rnd * 4)), 0.6
		HCL_Lightning 0.8
		vpmTimer.AddTimer 140, "HCL_Lightning 0.5 '"
		HCS_Thunder 0.8
	End If
End Sub

' a thunderclap (the rules: so many bumper hits): the nearest thunder, at once, with lightning
Sub HCF_Thunderclap
	HCFThunderAt = GameTime
	HCF_Play "thunder4", 0.95
	HCF_Play "thunder2", 0.6
	HCL_Lightning 1
	vpmTimer.AddTimer 120, "HCL_Lightning 0.7 '"
	vpmTimer.AddTimer 300, "HCL_Lightning 0.4 '"
	HCS_Thunder 1
End Sub

Sub HCF_Sling(side)
	If GameTime - HCFSlingAt < 90 Then Exit Sub
	HCFSlingAt = GameTime
	HCF_Play "crack" & CStr(1 + Int(Rnd * 3)), 0.7
End Sub

' The radio spinner: each spin is the next mark up the scale (from HC_Spin, which has counted it)
Sub HCF_Spin
	If HCSpins = 0 Then Exit Sub            ' the window has just opened: its own sound plays
	If GameTime - HCFSpinAt < 45 Then Exit Sub
	HCFSpinAt = GameTime
	HCF_Play "beep" & CStr(1 + ((HCSpins - 1) Mod 8)), 0.5
End Sub

Sub HCF_Lane(n)
	HCF_Play "lane" & n, 0.6
End Sub

' a step of a camp's task (an Icefall climb): yak bells and a load set down
Sub HCF_TaskStep(n)
	If n > 2 Then n = 2
	HCF_Play "load" & n, 0.85
	HCL_Strike 7, 1, 1.5
End Sub

' a camp's task is done and the camp is open: horns, santoor and bells, and the camp's own light in the ice
Sub HCF_TaskDone(n)
	HCF_Play "supply", 0.95
	HCL_Tint 255, 170, 50, 0.3, 0.6
	HCL_Strike 7, 1, 0.8
	If n = 2 Then HCL_Strike 1, 0.9, 0.7
	If n = 3 Then HCL_Strike 2, 0.9, 0.7
End Sub

' The mani wheels. A hit: the wheel takes its spin from the ball's speed and rings its own bowl. Each turn after
' that: a small bell of the wheel's own note (never more than one in 70 ms, all wheels together).
Dim HCFPrayerAt : HCFPrayerAt = 0
Sub HCF_ManiHit(n, v)
	Dim spin
	' v is the ball's speed as it leaves the wheel. In the owner's first games on M7 (2026-11-11) it was 2 to 4 for
	' most hits and 9 to 12 for a good one (the test rig's are 6 to 13), and at 600 + 110 v a touch earned three
	' prayers: four hits made 18 of the 27. Now a touch turns a wheel about six times and a good hit ten to twelve.
	spin = 1000 + 110 * v
	If spin > 2800 Then spin = 2800
	If spin > HCTManiSpin(n) Then HCTManiSpin(n) = spin
	HCTManiGlow(n) = 1
	HCF_Play "mani" & n, 0.85
End Sub

Sub HCF_Prayer(n)
	If GameTime - HCFPrayerAt < 70 Then Exit Sub
	HCFPrayerAt = GameTime
	HCF_Play "prayer" & n, 0.5
End Sub

' the Wind Horse: the four bowls, a gong, two horns; the four wheels whirl while it runs (HCT_Tick)
Sub HCF_ManiAll
	Dim n
	' (under the Wind Horse's own music the bowls and the gong stand back: together at full they overran the mix)
	If InStr(HCA_CUES, "|music_horse|") > 0 Then HCF_Play "mani_all", 0.55 Else HCF_Play "mani_all", 0.95
	For n = 1 To 4
		HCTManiGlow(n) = 1
	Next
	HCL_Tint 255, 200, 70, 0.36, 0.4
	HCL_Strike 5, 0.6, 0.8
	HCL_Strike 7, 1, 0.5
End Sub

Sub HCF_RescueReady
	If InStr(HCA_CUES, "|music_horse|") > 0 Then HCF_Play "rescue_ready", 0.7 Else HCF_Play "rescue_ready", 0.95
	HCL_Tint 255, 190, 60, 0.25, 0.6
	HCL_Strike 7, 1, 0.8
End Sub
Sub RightInlane_Hit : HCF_Lane 2 : End Sub        ' (the kit's own routine for this trigger is misspelt and never runs)

Sub HCF_Launch
	If Not HCRGame Then Exit Sub
	If GameTime - HCFLaunchAt < 2500 Then Exit Sub
	HCFLaunchAt = GameTime
	HCF_Play "launch", 0.75
End Sub

'---------------------------------------- the climb (called by the rules)
Dim HCFCallCue, HCFCallAt, HCFMusicNext, HCFMusicAt
HCFCallCue = "" : HCFCallAt = 0 : HCFMusicNext = "" : HCFMusicAt = 0

' a radio call a moment after its stinger's first stroke, so the two do not start on top of each other
Sub HCF_CallAfter(cue, ms)
	HCFCallCue = cue : HCFCallAt = GameTime + ms
End Sub

Sub HCF_Start
	HCF_Play "roll", 0.7
	HCL_Strike 5, 0.6, 1.2
End Sub

Sub HCF_Camp(n)
	HCF_Play "camp" & n, 0.92
	HCL_Tint 255, 150, 40, 0.34, 0.45
	HCL_Strike 5, 0.75, 1.2
	If n = 2 Then HCL_Strike 1, 1, 0.6
	If n = 3 Then HCL_Strike 2, 1, 0.6
End Sub

Sub HCF_Resupply
	HCF_Play "roll", 0.55
	HCL_Strike 7, 1, 1.5
End Sub

' a shot the mountain will not take yet (a camp out of turn, the summit before the pitches, no ladder)
Sub HCF_NotYet
	HCF_Play "thud", 0.6
End Sub

Sub HCF_CrevasseIn
	HCF_Play "crevasse", 0.75
	HCL_Strike 0, 1, 1.2
End Sub

' (M24) the crevasse's block of ice struck (k: 0.35 a roll to 1 a flipper's shot): the ice cracks and settles, a little
' snow comes down, the blue in the ice lifts for a moment
Sub HCF_CrevTarget(k)
	If InStr(HCA_CUES, "|fx_groan|") > 0 Then
		HCF_Play "groan", 0.55 + 0.45 * k      ' (sfx_mr.py ice_groan: the crack, the settling, the creaks and the chips in one)
	Else
		HCF_Play "crack" & CStr(1 + Int(Rnd * 3)), 0.55 + 0.4 * k
		HCF_Play "thud", 0.45 + 0.4 * k
	End If
	HCL_Strike 0, 0.5 + 0.5 * k, 1.4
End Sub

Sub HCF_Ladder
	HCF_Play "ladder", 0.8
	HCL_Strike 5, 0.4, 1.5
End Sub

' (M22) out of the crevasse by the bat (the climb's six rungs, as the ladder's until then); lost in it
Sub HCF_CrevOut
	HCF_Play "ladder", 0.85
	HCL_Strike 5, 0.6, 1.5
End Sub
Sub HCF_CrevLost
	HCF_Play "fall", 0.7
	HCL_Tint 20, 40, 90, 0.4, 0.45
End Sub

Sub HCF_Fell
	HCF_Play "fell", 0.85
	HCL_Strike 4, 0.9, 1.4
	HCL_Tint 150, 10, 0, 0.3, 0.6
End Sub

Sub HCF_Pitch(n)
	HCF_Play "pitch" & n, 0.95
	HCL_Strike 5, 0.4 + 0.2 * n, 1.6
	HCL_Strike 3, 1, 1
End Sub

Sub HCF_Axe
	HCF_Play "axe", 0.85
End Sub

Sub HCF_Summit
	' (the gong and the four horns stand back when the summit has its fanfare: audio_mr.py summit)
	If InStr(HCA_CUES, "|music_summit|") > 0 Then HCF_Play "summit", 0.55 Else HCF_Play "summit", 0.95
	HCL_Tint 255, 255, 255, 0.55, 0.5       ' a white-out
	HCL_Strike 5, 1, 0.3
	HCL_Strike 3, 1, 0.3
	HCL_Strike 0, 1, 0.3
End Sub

' (M23) a ball on the Shoulder, about to go up the summit ridge: the drum's roll under it, a low light on the massif
Sub HCF_Ridge
	HCF_Play "roll", 0.85
	HCL_Strike 5, 0.5, 1.3
End Sub

Sub HCF_Base
	HCF_Play "base", 0.7
	HCL_Strike 7, 1, 1.2
End Sub

' (M15) a bottle of oxygen for the final ascent: its valve cracked open
Sub HCF_O2Bottle
	HCF_Play "o2_bottle", 0.6
End Sub

' (M15) the oxygen gone: the regulator sputters out, a gasp, and the turn-back's horn
Sub HCF_O2Out
	HCA_Duck False
	HCF_Play "o2_out", 0.95
	vpmTimer.AddTimer 1500, "HCF_O2Horn '"
	HCL_Tint 120, 150, 255, 0.3, 0.45
End Sub
Sub HCF_O2Horn
	HCF_Play "turnback", 0.8
End Sub

Sub HCF_Home(n)
	If n > 4 Then n = 4
	HCF_Play "home" & n, 0.95
	HCL_Tint 255, 190, 60, 0.3, 0.5
	HCL_Strike 5, 0.6, 1.2
	HCL_Strike 7, 1, 0.8
End Sub

' (M17) a fall on the way down, and back on their feet
Sub HCF_Recover
	HCF_Play "recover", 0.9
	HCL_Strike 4, 0.6, 1.4
	HCL_Tint 255, 190, 60, 0.18, 0.7
End Sub

' (M17) the search party sets out: the music stops for a low horn into the dark
Sub HCF_Search
	HCF_Play "search", 0.95
	HCL_Tint 40, 70, 160, 0.4, 0.35
End Sub

' (M17) a lost climber found (all: the last of them, and the party follows)
Sub HCF_Found(all)
	HCF_Play "found", 1.0
	HCL_Tint 255, 210, 120, 0.35, 0.5
	HCL_Strike 5, 0.8, 0.8
	If Not all Then HCL_Strike 7, 1, 0.8
End Sub

' (M17) the search called off
Sub HCF_SearchOff
	HCF_Play "search_off", 0.9
	HCL_Tint 20, 30, 80, 0.4, 0.25
End Sub

' (M19) everyone down safe without the summit: the turn-back's question answered, its horn come home to D
Sub HCF_Safe
	HCA_Duck False
	HCF_Play "safe", 0.95
	HCL_Tint 255, 176, 96, 0.3, 0.45
	HCL_Strike 7, 1, 0.9
	HCL_Strike 0, 0.6, 1.2
End Sub

' (M19) the safe party: lamplight and hand drums, not fireworks
Sub HCF_SafeParty
	HCF_Play "safe_party", 0.95
	HCL_Tint 255, 160, 70, 0.3, 0.4
	HCL_Strike 7, 1, 0.6
	HCL_Strike 1, 0.7, 0.7
	HCL_Strike 2, 0.7, 0.7
End Sub

' (M16) the party: everyone home after a summit
Sub HCF_Party
	HCF_Play "party", 1.0
	HCL_Tint 255, 170, 90, 0.4, 0.3
	HCL_Strike 5, 1, 0.4
	HCL_Strike 1, 1, 0.4
	HCL_Strike 2, 1, 0.4
	HCL_Strike 3, 1, 0.4
End Sub

Sub HCF_Jackpot
	HCF_Play "jackpot", 1.0
	HCL_Tint 255, 200, 70, 0.35, 0.4
	HCL_Strike 5, 1, 0.5
	HCL_Strike 3, 1, 0.5
End Sub

Sub HCF_PartyRelight
	HCF_Play "jackpot_lit", 0.8
	HCL_Strike 7, 1, 1.0
	HCL_Strike 0, 0.8, 1.2
End Sub

Sub HCF_EveryoneHome
	HCF_Play "everyone_home", 1.0
	HCL_Tint 255, 200, 70, 0.5, 0.2
	HCL_Strike 5, 1, 0.3
	HCL_Strike 1, 1, 0.3
	HCL_Strike 2, 1, 0.3
	HCL_Strike 3, 1, 0.3
End Sub

' "Turn back?": a horn asks (two notes that do not come home), the music is held down, and the radio pulses once a
' second until the question is answered (HCF_Tick). The owner, 2026-11-11: "we need some audio indicating you are
' working on the choice to turn back if you hit basecamp and are on your way to turn back".
Sub HCF_TurnAsk
	HCA_Duck True
	HCF_Play "turnask", 0.9
	HCL_Tint 255, 70, 20, 0.3, 0.5
	HCFTickAt = GameTime + 500          ' the first pulse a moment after the horn's first note
End Sub

' the question was let lapse: the climb goes on
Sub HCF_ClimbOn
	HCA_Duck False
	HCF_Play "climbon", 0.8
End Sub

Sub HCF_TurnBack
	HCA_Duck False
	HCF_Play "turnback", 0.9
	HCL_Tint 255, 150, 40, 0.3, 0.5
End Sub

Sub HCF_Rope(n)
	HCF_Play "rope" & n, 0.7
	HCL_Strike 7, 1, 2
End Sub

Sub HCF_RopeFixed
	HCF_Play "roll", 0.7
	HCL_Strike 5, 0.5, 1.5
End Sub

' (M25) a blessing of the mani wheels: points now, not a rope; a bowl, tingsha and the scale rising, and a warm lift of light
Sub HCF_Blessing
	If InStr(HCA_CUES, "|fx_blessing|") > 0 Then HCF_Play "blessing", 0.85 Else HCF_Play "prayer" & CStr(1 + Int(Rnd * 4)), 0.8      ' (sfx_mr.py blessing_sound)
	HCL_Tint 255, 190, 80, 0.22, 0.5
	HCL_Strike 7, 0.6, 1.2
End Sub

Sub HCF_Belay
	HCF_Play "belay", 0.9
	HCL_Strike 5, 0.7, 1.5
End Sub

Sub HCF_Window(open)
	If open Then
		HCF_Play "window", 0.9
		HCL_Tint 60, 220, 255, 0.3, 0.4
	Else
		HCF_Play "window_shut", 0.7
	End If
End Sub

Sub HCF_Saved
	HCF_Play "rise", 0.7
	HCL_Tint 255, 190, 60, 0.2, 0.8
End Sub

Sub HCF_Rescue
	HCF_Play "rescue", 0.85
	HCL_Tint 255, 150, 40, 0.3, 0.5
End Sub

Sub HCF_Lost
	HCF_Play "lost", 0.9
	HCL_Tint 60, 0, 0, 0.5, 0.35
End Sub

' a ball over: the snow comes down, then the bonus counts up a step for each camp held
Dim HCFCountLeft, HCFCountStep
HCFCountLeft = 0 : HCFCountStep = 0
Sub HCF_BallEnd(steps)
	HCF_Play "avalanche", 0.9
	HCF_Play "fall", 0.6
	HCL_Tint 0, 0, 1, 0.5, 0.3
	HCFCountLeft = steps : HCFCountStep = 0
	If steps > 0 Then vpmTimer.AddTimer 900, "HCF_Count '"
End Sub
Sub HCF_Count
	If HCFCountLeft <= 0 Then Exit Sub
	HCFCountLeft = HCFCountLeft - 1
	HCFCountStep = HCFCountStep + 1
	If HCFCountStep > 8 Then HCFCountStep = 8
	HCF_Play "count" & HCFCountStep, 0.6
	HCL_Strike 7, 1, 4
	vpmTimer.AddTimer 170, "HCF_Count '"
End Sub

Sub HCF_GameOver
	HCF_Play "gameover", 0.9
	HCFMusicNext = ""
End Sub

'---------------------------------------- every 50 ms (from the rules' tick): the wind, the heart, the clock
Dim HCFWind, HCFWindShown, HCFHeart, HCFOnDisc, HCFIcefallAt, HCFGustAt, HCFTickAt, HCFTickN
HCFWind = 0 : HCFWindShown = 0 : HCFHeart = False : HCFOnDisc = False : HCFIcefallAt = -10000 : HCFGustAt = -10000
HCFTickAt = 0 : HCFTickN = 0
Dim HCFBreathAt, HCFBreathN : HCFBreathAt = 0 : HCFBreathN = 0

Sub HCF_Tick
	Dim i, balls, b, up, ramp, disc, target, want, left, period, dx, dy, asking
	up = 0 : ramp = False : disc = False
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.z > 105 And b.x > 100 And b.x < 524 And b.y < 795 Then
			If HCRCampLock(2) And HC_Near(b, Camp2) Then
			ElseIf HCRCampLock(3) And HC_Near(b, Camp3) Then
			Else
				up = up + 1
				dx = b.x - HC_WIND_X : dy = b.y - HC_WIND_Y
				If HCWindOn And dx * dx + dy * dy < HC_WIND_R * HC_WIND_R Then disc = True
			End If
		End If
		If b.z > 22 And b.z < 100 And b.x > 540 And b.x < 640 And b.y > 640 And b.y < 890 And b.vely < -4 Then ramp = True
	Next
	' the Icefall climbed
	If ramp And GameTime - HCFIcefallAt > 2500 Then
		HCFIcefallAt = GameTime
		HCF_Play "icefall", 0.8
		HCL_Strike 5, 0.4, 1.5
	End If
	' the wind takes a ball at the Col
	If disc And Not HCFOnDisc And GameTime - HCFGustAt > 1800 Then
		HCFGustAt = GameTime
		HCF_Play "gust", 0.9
	End If
	HCFOnDisc = disc
	' the wind itself: loud with a ball on the terrace or in the Storm, a breath otherwise, nearly still in a window
	If Not HCRGame Then
		target = 0
	ElseIf up > 0 Then
		target = 0.55
	Else
		target = 0.08
	End If
	If HCRGame And GameTime - HCFPopAt < 2500 Then target = 0.65
	If Not HCWindOn Then target = target * 0.25
	HCFWind = HCFWind + (target - HCFWind) * 0.1
	If Abs(HCFWind - HCFWindShown) > 0.01 Then
		HCFWindShown = HCFWind
		If InStr(HCA_CUES, "|amb_wind|") > 0 Then
			If HCFWind < 0.012 Then
				StopSound "MR_amb_wind"
			Else
				PlaySound "MR_amb_wind", -1, HCFWind * HCF_VOL, 0, 0, 0, 1, 0
			End If
		End If
	End If
	' a heartbeat once the three Pitches are climbed and only the summit is left
	want = False
	If HCRGame And HCRStage = 3 And Not HCRDescent Then
		If Pitch1.IsDropped And Pitch2.IsDropped And Pitch3.IsDropped Then want = True
	End If
	' (M22) and with a ball down in the crevasse, where the music is heard from far off
	If HCRGame And HC_CrevCount(0, 2000, 0, 2200) > 0 Then
		want = True
		If Not HCA_Deep Then HCA_Deep = True : HCA_Apply
	ElseIf HCA_Deep Then
		HCA_Deep = False : HCA_Apply
	End If
	If want <> HCFHeart Then
		HCFHeart = want
		If InStr(HCA_CUES, "|amb_heart|") > 0 Then
			If want Then PlaySound "MR_amb_heart", -1, 0.9 * HCF_VOL Else StopSound "MR_amb_heart"
		End If
	End If
	' (M15) a breath through the mask while the oxygen clock runs: every 2.6 s, 1.7 s once it runs low, 1.1 s at the last
	If HCRO2On Then
		period = 2600
		If HCRO2 <= HCR_O2_LOW_MS Then period = 1700
		If HCRO2 <= HCR_O2_LAST_MS Then period = 1100
		If GameTime - HCFBreathAt >= period Then
			HCFBreathAt = GameTime
			HCFBreathN = HCFBreathN + 1
			If HCRO2 <= HCR_O2_LOW_MS Then
				HCF_Play "breath_hard" & (1 + HCFBreathN Mod 2), 0.62
			Else
				HCF_Play "breath" & (1 + HCFBreathN Mod 2), 0.48
			End If
		End If
	End If
	' While "turn back?" stands the radio pulses, once a second and twice a second through the last three. A clock
	' ticks through the last four seconds of a weather window and of the Wind Horse.
	left = 0 : asking = False
	If HCRGame And Not HCWindOn And HCWindowUntil - GameTime < 4000 And HCWindowUntil > GameTime Then left = HCWindowUntil - GameTime
	If HCRGame And HCMHorseUntil - GameTime < 4000 And HCMHorseUntil > GameTime Then left = HCMHorseUntil - GameTime
	If HCRGame And HCRTurnBackUntil > 0 And GameTime < HCRTurnBackUntil Then left = HCRTurnBackUntil - GameTime : asking = True
	If left > 0 Then
		period = 1000
		If asking And left < 3000 Then period = 500
		If Not asking And left < 4000 Then period = 500
		If GameTime - HCFTickAt >= period Then
			HCFTickAt = GameTime
			HCFTickN = HCFTickN + 1
			If asking Then
				HCF_Play "turnpulse", 0.75
				HCL_Strike 4, 0.5, 2.5         ' and the ice blinks red with it
			ElseIf HCFTickN Mod 2 = 0 Then
				HCF_Play "tick", 0.7
			Else
				HCF_Play "tock", 0.7
			End If
		End If
	End If
	' a radio call or a change of music that was put off
	If HCFCallCue <> "" And GameTime >= HCFCallAt Then
		HCR_Call HCFCallCue
		HCFCallCue = ""
	End If
	If HCFMusicNext <> "" And GameTime >= HCFMusicAt Then
		If HCRGame Then HCA_Music HCFMusicNext
		HCFMusicNext = ""
	End If
End Sub

'*******************************************
'	ZHCS: The Mountain Remembers: the pop bumpers and the Storm, as they look (models: tools/storm.py)
'*******************************************
' This file owns everything that is seen of the three pop bumpers (kit numbers 1, 4 and 5) and of the Storm round
' them. The rest of the script calls three routines and nothing else here:
'   HCS_Hit n          a bumper has fired (n = 1, 4 or 5). Called from a ball's hit and also from a timer (a ball leaning
'                      on a skirt), so it must never use ActiveBall.
'   HCS_Thunder s      thunder has struck (at most once in 2.6 s), strength 0 to 1: the moment for lightning
'   HCS_Tick dt        every 20 ms, dt in seconds
' It may read (never write) the game's state: HCRGame, HCRStage (0 to 4), HCRDescent, HCWindOn (False in a weather
' window), HCFPopAt (GameTime of the last bumper hit), HCT_POSE (1: hold everything lit, for a capture).
' One statement an object: the Mac's VPX 10.8.0 is fragile with arrays of objects.
'
' The Storm is a ridge of rock gendarmes where the weather breaks (storm.py). Each bumper is a dark spire of banded
' gneiss, MR_Spire1/4/5, with snow on its ledges (MR_SpireSnow) and on its top a thing that draws lightning: an iron
' summit cross (5), a cached ice axe (4), a bamboo marker wand and what is left of its flag (1). Behind them the rock
' tower on the island (MR_StormIsland, with the anemometer on its summit), and the pocket's walls as ribs of the same
' rock (MR_StormRib21/22/23): all still. What the script moves:
'   MR_SpireVein1/4/5   the fissures alight from inside (additive, a hair outside the rock): a bumper's own hit
'   MR_Corona1/4/5/M    St. Elmo's fire at each tip, and at the anemometer's mast on the rock tower: a hit, a strike,
'                       and a faint irregular flicker for as long as the Storm is live
'   MR_Bolt1-7          lightning from above the glass onto a tip (1, 2 onto the cross; 3, 4 the axe; 5, 6 the wand;
'                       7 the mast): the first stroke with its forks
'   MR_BoltCore1-7      the same channel without the forks: the restrikes
'   MR_Arc1-6           short arcs from tip to tip (1, 2 cross to axe; 3, 4 axe to wand; 5 cross to wand; 6 mast to cross)
'   MR_StormFlag        the wand's flag, flying with the weather
'   MR_StormRing1/4/5   the bumper's ring, a hoop of brass: down and up with the kit's own ring
' In a weather window the Storm is calm: no flicker at the tips, the flag hangs, and if thunder is still heard its
' stroke falls on the mast of the rock tower up the ridge, alone: no arcs, no third stroke.
' Added light is (Opacity / 100) squared, so every level is set as 100 * Sqr(level).
' All of it is local: nothing here touches the field's shade or the general light.

' Everything the kit draws of a bumper stands down: cap, screws, printed disc, base, bulb, the highlight on the cap and
' the small lamp in it, its round shadow on the field (storm.py lays the spire's own), and its ring too (a wide dark
' dish, which cut each spire in two). The ring that is seen is a hoop of brass wire, MR_StormRing1/4/5, which goes
' down and up with the kit's own unseen ring when a bumper fires. The kit's big lamp still lights the snow round a
' bumper that fires, in the lightning's colour and at half strength; at rest it is dark (the kit starts with every
' bumper lit), and a stroke that lands on a spire lights it too (FlBumperFadeTarget, the kit's own switch for it: the
' one thing outside this file that is written here).
bumperbase1.Visible = False
bumperbase4.Visible = False
bumperbase5.Visible = False
bumperbulb1.Visible = False
bumperbulb4.Visible = False
bumperbulb5.Visible = False
bumperhighlight1.Visible = False
bumperhighlight4.Visible = False
bumperhighlight5.Visible = False
bumpersmalllight1.Visible = False
bumpersmalllight4.Visible = False
bumpersmalllight5.Visible = False
bumpertop1.Visible = False
bumpertop4.Visible = False
bumpertop5.Visible = False
bumperscrews1.Visible = False
bumperscrews4.Visible = False
bumperscrews5.Visible = False
bumperdisk1.Visible = False
bumperdisk4.Visible = False
bumperdisk5.Visible = False
' The rock tower on the island between the two top lanes is storm.py's too now (MR_StormIsland, the largest of the
' ridge): the first one, a toy of the scenery set, stands down. (Guarded: if that set drops it, nothing is lost.)
On Error Resume Next
MR_IslandRock.Visible = False
On Error GoTo 0
bumpershadow1.Visible = False
bumpershadow4.Visible = False
bumpershadow5.Visible = False
Bumper1.RingVisible = False
Bumper4.RingVisible = False
Bumper5.RingVisible = False
FlBumperFadeTarget(1) = 0
FlBumperFadeTarget(4) = 0
FlBumperFadeTarget(5) = 0
bumperbiglight1.Color = RGB(140, 180, 255)
bumperbiglight1.ColorFull = RGB(215, 230, 255)
bumperbiglight1.IntensityScale = 0.5
bumperbiglight4.Color = RGB(140, 180, 255)
bumperbiglight4.ColorFull = RGB(215, 230, 255)
bumperbiglight4.IntensityScale = 0.5
bumperbiglight5.Color = RGB(140, 180, 255)
bumperbiglight5.ColorFull = RGB(215, 230, 255)
bumperbiglight5.IntensityScale = 0.5

' By kit bumper number (1, 4, 5): the fissures' light and what is shown of it; the corona at the tip (0 is the mast)
Dim HCSGlow(5), HCSGlowShown(5), HCSCor(5), HCSCorShown(5), HCSFlick(5)
' The stroke in hand: which bolt (0: none), where it lands, the arcs that go with it, when it began, how strong, and
' the ends of its parts in ms: first stroke, dark, restrike, dark, a third
Dim HCSBolt, HCSTo, HCSArcA, HCSArcB, HCSBoltAt, HCSStr, HCSEnd1, HCSEnd2, HCSEnd3, HCSEnd4, HCSEnd5
Dim HCSFullShown, HCSCoreShown, HCSArcAShown, HCSArcBShown
Dim HCSFlagSwing, HCSFlagPhase
HCSBolt = 0 : HCSTo = 0 : HCSArcA = 0 : HCSArcB = 0 : HCSBoltAt = 0 : HCSStr = 0
HCSFullShown = 0 : HCSCoreShown = 0 : HCSArcAShown = 0 : HCSArcBShown = 0
HCSFlagSwing = 4 : HCSFlagPhase = 0

' The ring: the kit's own ring travels 87 down and back in about 0.17 s (ring drop offset 52.3 plus half the bumper's
' height scale); the hoop rests at 51 (storm.py RING_Z) and goes half as far, to the snow at the spire's foot.
Sub Bumper1_Animate
	MR_StormRing1.Z = 51 + 0.5 * Bumper1.CurrentRingOffset
End Sub

Sub Bumper4_Animate
	MR_StormRing4.Z = 51 + 0.5 * Bumper4.CurrentRingOffset
End Sub

Sub Bumper5_Animate
	MR_StormRing5.Z = 51 + 0.5 * Bumper5.CurrentRingOffset
End Sub

' A bumper has fired: its fissures flash from inside and its tip crackles. Fast up, about 0.3 s down.
Sub HCS_Hit(n)
	If n <> 1 And n <> 4 And n <> 5 Then Exit Sub
	HCSGlow(n) = 1
	If HCSCor(n) < 0.8 Then HCSCor(n) = 0.8
End Sub

' Thunder: a forked stroke from above the glass onto one of the tips, restruck once or twice down the same channel
' as real lightning is, 80 to 200 ms in all, and an arc or two between the tips.
Sub HCS_Thunder(strength)
	Dim r
	If HCT_POSE = 1 Then Exit Sub
	If HCSBolt > 0 Then HCS_Stroke 0, 0, 0, 0
	r = Rnd
	If r < 0.30 Then
		HCSTo = 5 : HCSBolt = 1 + Int(Rnd * 2)
	ElseIf r < 0.56 Then
		HCSTo = 4 : HCSBolt = 3 + Int(Rnd * 2)
	ElseIf r < 0.82 Then
		HCSTo = 1 : HCSBolt = 5 + Int(Rnd * 2)
	Else
		HCSTo = 0 : HCSBolt = 7
	End If
	HCSArcA = 1 + Int(Rnd * 6)
	HCSArcB = 0
	If Rnd < 0.6 Then HCSArcB = 1 + Int(Rnd * 6)
	If HCSArcB = HCSArcA Then HCSArcB = 0
	If Not HCWindOn Then
		' a weather window: the storm has drawn off up the ridge
		HCSTo = 0 : HCSBolt = 7 : HCSArcA = 0 : HCSArcB = 0
	End If
	HCSStr = strength
	If HCSStr < 0.45 Then HCSStr = 0.45
	If HCSStr > 1 Then HCSStr = 1
	HCSBoltAt = GameTime
	HCSEnd1 = 40 + 20 * Int(Rnd * 2)             ' the first stroke, forks and all
	HCSEnd2 = HCSEnd1 + 20 + 20 * Int(Rnd * 2)   ' dark
	HCSEnd3 = HCSEnd2 + 40                       ' the restrike
	HCSEnd4 = HCSEnd3 + 20                       ' dark
	HCSEnd5 = HCSEnd4
	If HCWindOn Then
		If Rnd < 0.6 Then HCSEnd5 = HCSEnd4 + 40     ' and often a third, weaker
	End If
End Sub

Sub HCS_Tick(dt)
	Dim n, t, full, core, a, b, live, lv, g, swing, rate
	' ---- the stroke in hand
	If HCT_POSE = 1 Then
		HCSGlow(5) = 0.9 : HCSGlow(4) = 0.75 : HCSGlow(1) = 0.6
		HCSCor(5) = 0.9 : HCSCor(4) = 0.7 : HCSCor(1) = 0.6 : HCSCor(0) = 0.5
		HCSBolt = 1 : HCSArcA = 3 : HCSArcB = 0
		HCS_Stroke 1, 0.3, 1, 0
		MR_StormRing4.Z = 22                         ' (and one ring caught on its way down)
	ElseIf HCSBolt > 0 Then
		t = GameTime - HCSBoltAt
		full = 0 : core = 0 : a = 0 : b = 0
		If t < HCSEnd1 Then
			full = HCSStr : core = 0.45 * HCSStr : a = HCSStr
		ElseIf t < HCSEnd2 Then
			core = 0.04                              ' between strokes the channel still glows
		ElseIf t < HCSEnd3 Then
			core = HCSStr : b = 0.8 * HCSStr
		ElseIf t < HCSEnd4 Then
			core = 0.03
		ElseIf t < HCSEnd5 Then
			core = 0.55 * HCSStr : a = 0.45 * HCSStr
		End If
		HCS_Stroke full, core, a, b
		If full > 0 Or core > 0.2 Then
			' where it lands: the tip burns, and the spire under it lights as if its own bumper had fired
			HCSCor(HCSTo) = 1
			If HCSTo > 0 Then
				If HCSGlow(HCSTo) < 0.85 Then HCSGlow(HCSTo) = 0.85
				FlBumperFadeTarget(HCSTo) = 1            ' and the kit's lamp under it lights the snow round its foot
			End If
		ElseIf HCSTo > 0 Then
			FlBumperFadeTarget(HCSTo) = 0
		End If
		If t >= HCSEnd5 Then HCSBolt = 0
	End If
	' ---- the spires
	live = False
	If HCWindOn Then
		If GameTime - HCFPopAt < 2500 Then live = True
	End If
	For n = 0 To 5
		If n = 0 Or n = 1 Or n = 4 Or n = 5 Then
			If HCT_POSE <> 1 Then
				If HCSGlow(n) > 0 Then
					HCSGlow(n) = HCSGlow(n) - dt / 0.3
					If HCSGlow(n) < 0 Then HCSGlow(n) = 0
				End If
				If HCSCor(n) > 0 Then
					HCSCor(n) = HCSCor(n) - dt / 0.4
					If HCSCor(n) < 0 Then HCSCor(n) = 0
				End If
			End If
			' the fissures: bright at once, then falling away quickly
			g = HCSGlow(n) * Sqr(HCSGlow(n))
			If Abs(g - HCSGlowShown(n)) > 0.008 Then
				HCSGlowShown(n) = g
				Select Case n
					Case 1 : MR_SpireVein1.Opacity = 100 * Sqr(g) : MR_Spire1.BlendDisableLighting = 0.12 + 0.25 * g
					Case 4 : MR_SpireVein4.Opacity = 100 * Sqr(g) : MR_Spire4.BlendDisableLighting = 0.12 + 0.25 * g
					Case 5 : MR_SpireVein5.Opacity = 100 * Sqr(g) : MR_Spire5.BlendDisableLighting = 0.12 + 0.25 * g
				End Select
			End If
			' the tip: while the Storm is live (a bumper hit in the last 2.5 s, and no weather window) it keeps a
			' faint, irregular flicker
			lv = HCSCor(n)
			If live And n > 0 Then
				If Rnd < 0.3 Then
					HCSFlick(n) = 0.03 + 0.22 * Rnd * Rnd
				Else
					HCSFlick(n) = HCSFlick(n) * 0.7
				End If
				If HCSFlick(n) > lv Then lv = HCSFlick(n)
			Else
				HCSFlick(n) = 0
			End If
			If Abs(lv - HCSCorShown(n)) > 0.008 Or (lv > 0.02 And HCT_POSE <> 1) Then
				HCSCorShown(n) = lv
				' (the brush is turned to a new place every tick: it crackles)
				Select Case n
					Case 0 : MR_CoronaM.Opacity = 100 * Sqr(lv) : MR_CoronaM.ObjRotZ = 360 * Rnd
					Case 1 : MR_Corona1.Opacity = 100 * Sqr(lv) : MR_Corona1.ObjRotZ = 360 * Rnd
					Case 4 : MR_Corona4.Opacity = 100 * Sqr(lv) : MR_Corona4.ObjRotZ = 360 * Rnd
					Case 5 : MR_Corona5.Opacity = 100 * Sqr(lv) : MR_Corona5.ObjRotZ = 360 * Rnd
				End Select
			End If
		End If
	Next
	' ---- the wand's flag: stirring at rest, cracking in the Storm, hanging in a weather window
	swing = 4 : rate = 9
	If live Then swing = 10 : rate = 26
	If Not HCWindOn Then swing = 1 : rate = 3
	HCSFlagSwing = HCSFlagSwing + (swing - HCSFlagSwing) * 2 * dt
	HCSFlagPhase = HCSFlagPhase + rate * dt
	If HCSFlagPhase > 6283 Then HCSFlagPhase = HCSFlagPhase - 6283
	MR_StormFlag.ObjRotZ = HCSFlagSwing * (Sin(HCSFlagPhase) + 0.45 * Sin(2.7 * HCSFlagPhase + 1))
End Sub

' What is shown of the stroke in hand: its first stroke (the forked bolt), its channel (the restrike), its two arcs.
Sub HCS_Stroke(full, core, a, b)
	If full <> HCSFullShown Then
		HCSFullShown = full
		HCS_Bolt HCSBolt, full
	End If
	If core <> HCSCoreShown Then
		HCSCoreShown = core
		HCS_Core HCSBolt, core
	End If
	If a <> HCSArcAShown Then
		HCSArcAShown = a
		HCS_Arc HCSArcA, a
	End If
	If b <> HCSArcBShown Then
		HCSArcBShown = b
		HCS_Arc HCSArcB, b
	End If
End Sub

Sub HCS_Bolt(k, lv)
	Dim o, v
	o = 100 * Sqr(lv) : v = (lv > 0.003)
	Select Case k
		Case 1 : MR_Bolt1.Opacity = o : MR_Bolt1.Visible = v
		Case 2 : MR_Bolt2.Opacity = o : MR_Bolt2.Visible = v
		Case 3 : MR_Bolt3.Opacity = o : MR_Bolt3.Visible = v
		Case 4 : MR_Bolt4.Opacity = o : MR_Bolt4.Visible = v
		Case 5 : MR_Bolt5.Opacity = o : MR_Bolt5.Visible = v
		Case 6 : MR_Bolt6.Opacity = o : MR_Bolt6.Visible = v
		Case 7 : MR_Bolt7.Opacity = o : MR_Bolt7.Visible = v
	End Select
End Sub

Sub HCS_Core(k, lv)
	Dim o, v
	o = 100 * Sqr(lv) : v = (lv > 0.003)
	Select Case k
		Case 1 : MR_BoltCore1.Opacity = o : MR_BoltCore1.Visible = v
		Case 2 : MR_BoltCore2.Opacity = o : MR_BoltCore2.Visible = v
		Case 3 : MR_BoltCore3.Opacity = o : MR_BoltCore3.Visible = v
		Case 4 : MR_BoltCore4.Opacity = o : MR_BoltCore4.Visible = v
		Case 5 : MR_BoltCore5.Opacity = o : MR_BoltCore5.Visible = v
		Case 6 : MR_BoltCore6.Opacity = o : MR_BoltCore6.Visible = v
		Case 7 : MR_BoltCore7.Opacity = o : MR_BoltCore7.Visible = v
	End Select
End Sub

Sub HCS_Arc(k, lv)
	Dim o, v
	o = 100 * Sqr(lv) : v = (lv > 0.003)
	Select Case k
		Case 1 : MR_Arc1.Opacity = o : MR_Arc1.Visible = v
		Case 2 : MR_Arc2.Opacity = o : MR_Arc2.Visible = v
		Case 3 : MR_Arc3.Opacity = o : MR_Arc3.Visible = v
		Case 4 : MR_Arc4.Opacity = o : MR_Arc4.Visible = v
		Case 5 : MR_Arc5.Opacity = o : MR_Arc5.Visible = v
		Case 6 : MR_Arc6.Opacity = o : MR_Arc6.Visible = v
	End Select
End Sub

'*******************************************
'	ZHCC: The Mountain Remembers: the camps, as they look (models: tools/camps.py)
'*******************************************
' This file owns everything that is seen of Base Camp, Camp I, II and III and the summit beyond the terrain itself.
' The rest of the script calls one routine here:
'   HCC_Tick dt        every 20 ms, dt in seconds
' It may read (never write) the game's state: HCRGame (a game is on), HCRStage (0 to 4: camp n stands when
' HCRStage >= n, 4 is the summit reached), HCRDescent (the climbers are coming down), HCRCampLock(2) and (3) (a
' climber's ball is waiting in that camp), HCRHome (climbers home), HCRTurnBackUntil (> GameTime while "turn back?"
' stands at Base Camp), HCMHorseUntil (> GameTime while the Wind Horse rides), Pitch1.IsDropped to Pitch3.IsDropped
' (the Pitches climbed), HCT_POSE (1: hold everything lit and every camp standing, for a capture). One statement an
' object: the Mac's VPX 10.8.0 is fragile with arrays of objects.
'
' Nothing appears, vanishes or jumps (M12, the owner: "a physically plausible way in the table for the placements on
' the ramp to show up"). Everything that changes is a toy a machine of about 1980 could build, or a lamp:
'   Camp I, II, III   the platform, its walls and stores are always there (MR_Camp1Site to 3Site). The tents stand in
'                     slots in the platform, under a dark floor, and rise out of them in most of a second when the
'                     camp is established (MR_Camp1 to 3 with their lamps' light MR_Camp1Glow to 3Glow, by TransZ);
'                     struck, they go down again. The lamp in a tent breathes once it is up, and burns full and steady
'                     while a climber waits in that camp. (M14) Camp I is the hole behind the windbreak in the open
'                     table, and its tent stands over the hole while, and only while, the rules hold Camp1Tent up (the
'                     wall the ball strikes there): a ridge tent with bell ends (M16: a Meade, where a bell tent
'                     stood) whose walls rise out of a slot in the floor round the hole with the eight panels of its
'                     roof upright on them (MR_Camp1Roof1 to 8, by Z; two slopes, three panels to each bell end, the
'                     A-frames' legs on four of them), which then fold in about their hinges over the climber, each
'                     by its own angle (RotY, HCCC1Fold), till the slopes meet at the ridge and the legs cross. Down,
'                     it is all under the playfield.
'                     MR_CampHoles (the floor round the two holes, Camp I's slot), MR_CampWells (the holes: brass
'                     saucers, M15) and MR_CampLids never change.
'   The roped party   three climbers (MR_Party1 to 3) clipped to the fixed rope above Camp III and carried along it as
'                     by a cable, a rope length apart (MR_PartyRope1, 2 between their harnesses). They wait at the foot
'                     of the rope, climb to the camp's station when Camp III stands and one station higher for each
'                     Pitch that is down, reach the top at the summit, stay a few seconds and climb down again. They
'                     ride at a cable's pace (HCC_CLIMB_SPEED), easing in and out.
'   The summit        the pole always stands; its red pennant (MR_SummitFlag) waits at the pole's foot and is run up
'                     on its halyard when the summit is reached, in hauls, and turns a little in the wind
'                     (MR_SummitGlow lights it at the top).
'                     (M23) The summit is the top of the summit climb: the pole stands on the crest behind its
'                     saucer, the fixed rope and the party go up the face under it and round its far side, outside
'                     the ball's room (tools/summit.py gives the places; its own lights and show: hc_summit.vbs).
'   Base Camp         (M14b: round its side scoop on the right, low; the mess tent beside the hole, between the
'                     launch rail and the valley wall) always stands: nothing of it moves but its lamps and its flag.
'                     Its lamp breathes (MR_BaseGlow, with the radio tent's and the puja altar's embers; MR_OutGlow in
'                     the tents on the slingshots' shelves). One more of the four lanterns at its door is lit for
'                     each climber home (MR_BaseLamp1 to 4). The red signal lamp on its mast blinks while "turn
'                     back?" stands (MR_BaseRed). Its flag (MR_BasePennant) turns about its pole in the wind.
'   Prayer flags      seven stiff strings (MR_Flags1 to 7, their cords MR_FlagLine1 to 7), each swung by the wind about
'                     the line between its two poles (RotZ, after ObjRotZ and RotY turn it into place at load). While
'                     the Wind Horse rides they are lifted further out, sway harder and faster, and are lit brighter.
' Nothing here is told of an event: every change is found by comparing with what was last seen.

Const HCC_ATTRACT = 1          ' with no game on: 1 = every camp stands, lit, the party on top (the table at rest shows what it has); 0 = only what an expedition starts with
Const HCC_FORCE = -1           ' captures: 0 to 4 shows the camps as a game at that stage would (-1: follow the game)
Const HCC_SHOW = 0             ' captures and tests: 1 = as if "turn back?" stood and the Wind Horse rode
Const HCC_STATION = -1         ' captures: 0 to 5 holds the roped party at that station, fractions between (0 the foot of the rope, 1 Camp III, 2 to 4 a Pitch each, 5 the summit; -1: follow the game)
Const HCC_HOLD = -1            ' captures: 0 to 1 holds every camp's tents and the summit's pennant that far up (-1: follow the game)
Const HCC_RISE = 0.9           ' seconds for a camp's tents to rise out of their slots
Const HCC_FALL = 0.7           ' and to go down into them
Const HCC_HOIST = 2.6          ' seconds to run the summit's pennant up its pole
Const HCC_LOWER = 1.6          ' and down
Const HCC_LINGER = 6           ' seconds the camps, the summit's pennant and the lanterns stay when a new expedition wipes them (the party is just home)
Const HCC_CLIMB_SPEED = 16     ' the roped party's cable: VPU of route a second, at most
Const HCC_CLIMB_ACCEL = 20     ' and how quickly it gets up to that and stops
Const HCC_SUMMIT_STAY = 5      ' seconds the party stands on top before it climbs down

' ---- written by camps.py: do not edit between these lines
Const HCC_STROKE1 = 80.7          ' how far Camp 1's tents go down into their slots
Const HCC_STROKE2 = 35.8          ' how far Camp 2's tents go down into their slots
Const HCC_STROKE3 = 35.8          ' how far Camp 3's tents go down into their slots
Const HCC_C1_SPLIT = 0.7          ' of Camp I's rise, the share that lifts its tent (the rest folds its roof in)
Const HCC_C1_HINGE = 32.0         ' the panels' hinges (their Z) when the tent is up
Dim HCCC1Rot(8), HCCC1Fold(8)          ' each roof panel: the way its face looks (ObjRotZ), its turn (RotY) when shut
HCCC1Fold(1) = -23.20 : HCCC1Fold(2) = -16.98 : HCCC1Fold(3) = -23.20 : HCCC1Fold(4) = -35.99 : HCCC1Fold(5) = -23.20 : HCCC1Fold(6) = -16.98 : HCCC1Fold(7) = -23.20 : HCCC1Fold(8) = -35.99
HCCC1Rot(1) = 45.0 : HCCC1Rot(2) = 90.0 : HCCC1Rot(3) = 135.0 : HCCC1Rot(4) = 180.0 : HCCC1Rot(5) = 225.0 : HCCC1Rot(6) = 270.0 : HCCC1Rot(7) = 315.0 : HCCC1Rot(8) = 360.0
Const HCC_FLAG_STROKE = 27.9       ' how far the summit's pennant runs down its pole
Const HCC_ROPE = 17.0              ' the rope between two climbers, along the route
Const HCC_ROUTE_N = 52
Dim HCCRS(52), HCCRX(52), HCCRY(52), HCCRZ(52), HCCRH(52)
HCCRS(0) = 0.0 : HCCRX(0) = 471.2 : HCCRY(0) = 307.1 : HCCRZ(0) = 108.44 : HCCRH(0) = -73.6
HCCRS(1) = 5.68 : HCCRX(1) = 472.61 : HCCRY(1) = 302.3 : HCCRZ(1) = 110.65 : HCCRH(1) = -73.6
HCCRS(2) = 11.62 : HCCRX(2) = 473.46 : HCCRY(2) = 299.43 : HCCRZ(2) = 115.76 : HCCRH(2) = -73.6
HCCRS(3) = 17.37 : HCCRX(3) = 471.25 : HCCRY(3) = 300.56 : HCCRZ(3) = 112.32 : HCCRH(3) = 141.3
HCCRS(4) = 24.15 : HCCRX(4) = 470.62 : HCCRY(4) = 297.72 : HCCRZ(4) = 118.43 : HCCRH(4) = -101.3
HCCRS(5) = 29.98 : HCCRX(5) = 470.23 : HCCRY(5) = 295.76 : HCCRZ(5) = 123.91 : HCCRH(5) = -101.3
HCCRS(6) = 36.47 : HCCRX(6) = 469.84 : HCCRY(6) = 293.8 : HCCRZ(6) = 130.08 : HCCRH(6) = -101.3
HCCRS(7) = 43.52 : HCCRX(7) = 469.45 : HCCRY(7) = 291.84 : HCCRZ(7) = 136.85 : HCCRH(7) = -101.3
HCCRS(8) = 50.29 : HCCRX(8) = 469.07 : HCCRY(8) = 289.87 : HCCRZ(8) = 143.31 : HCCRH(8) = -100.3
HCCRS(9) = 56.27 : HCCRX(9) = 468.71 : HCCRY(9) = 287.9 : HCCRZ(9) = 148.94 : HCCRH(9) = -100.3
HCCRS(10) = 62.16 : HCCRX(10) = 468.17 : HCCRY(10) = 284.95 : HCCRZ(10) = 153.95 : HCCRH(10) = -100.3
HCCRS(11) = 67.85 : HCCRX(11) = 467.64 : HCCRY(11) = 282.0 : HCCRZ(11) = 155.73 : HCCRH(11) = -100.3
HCCRS(12) = 74.01 : HCCRX(12) = 467.06 : HCCRY(12) = 278.05 : HCCRZ(12) = 160.02 : HCCRH(12) = -95.2
HCCRS(13) = 80.58 : HCCRX(13) = 466.79 : HCCRY(13) = 275.06 : HCCRZ(13) = 165.83 : HCCRH(13) = -95.2
HCCRS(14) = 87.25 : HCCRX(14) = 466.52 : HCCRY(14) = 272.07 : HCCRZ(14) = 171.77 : HCCRH(14) = -95.2
HCCRS(15) = 92.63 : HCCRX(15) = 466.33 : HCCRY(15) = 270.08 : HCCRZ(15) = 176.7 : HCCRH(15) = -95.2
HCCRS(16) = 99.46 : HCCRX(16) = 466.36 : HCCRY(16) = 266.09 : HCCRZ(16) = 182.11 : HCCRH(16) = -86.3
HCCRS(17) = 104.59 : HCCRX(17) = 466.56 : HCCRY(17) = 263.1 : HCCRZ(17) = 185.55 : HCCRH(17) = -86.3
HCCRS(18) = 110.98 : HCCRX(18) = 466.76 : HCCRY(18) = 260.1 : HCCRZ(18) = 191.19 : HCCRH(18) = -86.3
HCCRS(19) = 117.2 : HCCRX(19) = 466.89 : HCCRY(19) = 258.11 : HCCRZ(19) = 197.08 : HCCRH(19) = -86.3
HCCRS(20) = 122.29 : HCCRX(20) = 471.68 : HCCRY(20) = 257.6 : HCCRZ(20) = 196.78 : HCCRH(20) = -3.6
HCCRS(21) = 127.57 : HCCRX(21) = 475.67 : HCCRY(21) = 257.34 : HCCRZ(21) = 196.44 : HCCRH(21) = -3.6
HCCRS(22) = 133.13 : HCCRX(22) = 480.66 : HCCRY(22) = 257.03 : HCCRZ(22) = 194.73 : HCCRH(22) = -3.6
HCCRS(23) = 138.93 : HCCRX(23) = 484.42 : HCCRY(23) = 255.7 : HCCRZ(23) = 191.0 : HCCRH(23) = -21.4
HCCRS(24) = 145.11 : HCCRX(24) = 488.14 : HCCRY(24) = 254.25 : HCCRZ(24) = 191.17 : HCCRH(24) = -21.4
HCCRS(25) = 150.15 : HCCRX(25) = 491.87 : HCCRY(25) = 252.79 : HCCRZ(25) = 188.81 : HCCRH(25) = -21.4
HCCRS(26) = 155.16 : HCCRX(26) = 493.73 : HCCRY(26) = 252.06 : HCCRZ(26) = 193.18 : HCCRH(26) = -21.4
HCCRS(27) = 161.01 : HCCRX(27) = 496.15 : HCCRY(27) = 250.34 : HCCRZ(27) = 192.48 : HCCRH(27) = -39.9
HCCRS(28) = 167.53 : HCCRX(28) = 498.46 : HCCRY(28) = 248.41 : HCCRZ(28) = 191.45 : HCCRH(28) = -39.9
HCCRS(29) = 173.5 : HCCRX(29) = 500.76 : HCCRY(29) = 246.49 : HCCRZ(29) = 193.61 : HCCRH(29) = -39.9
HCCRS(30) = 182.8 : HCCRX(30) = 503.06 : HCCRY(30) = 244.57 : HCCRZ(30) = 187.81 : HCCRH(30) = -39.9
HCCRS(31) = 192.24 : HCCRX(31) = 504.6 : HCCRY(31) = 243.29 : HCCRZ(31) = 178.58 : HCCRH(31) = -39.9
HCCRS(32) = 198.18 : HCCRX(32) = 505.89 : HCCRY(32) = 241.79 : HCCRZ(32) = 173.75 : HCCRH(32) = -57.3
HCCRS(33) = 204.11 : HCCRX(33) = 506.97 : HCCRY(33) = 240.1 : HCCRZ(33) = 168.88 : HCCRH(33) = -57.3
HCCRS(34) = 210.13 : HCCRX(34) = 508.05 : HCCRY(34) = 238.42 : HCCRZ(34) = 163.65 : HCCRH(34) = -57.3
HCCRS(35) = 239.48 : HCCRX(35) = 509.13 : HCCRY(35) = 236.74 : HCCRZ(35) = 183.51 : HCCRH(35) = -57.3
HCCRS(36) = 259.4 : HCCRX(36) = 509.67 : HCCRY(36) = 235.9 : HCCRZ(36) = 163.61 : HCCRH(36) = -57.3
HCCRS(37) = 289.56 : HCCRX(37) = 510.21 : HCCRY(37) = 235.05 : HCCRZ(37) = 193.75 : HCCRH(37) = -57.3
HCCRS(38) = 306.74 : HCCRX(38) = 510.75 : HCCRY(38) = 234.21 : HCCRZ(38) = 210.9 : HCCRH(38) = -57.3
HCCRS(39) = 312.28 : HCCRX(39) = 513.2 : HCCRY(39) = 229.9 : HCCRZ(39) = 211.11 : HCCRH(39) = -75.8
HCCRS(40) = 317.51 : HCCRX(40) = 514.19 : HCCRY(40) = 226.02 : HCCRZ(40) = 214.42 : HCCRH(40) = -75.8
HCCRS(41) = 322.55 : HCCRX(41) = 515.42 : HCCRY(41) = 221.18 : HCCRZ(41) = 214.61 : HCCRH(41) = -75.8
HCCRS(42) = 327.56 : HCCRX(42) = 516.46 : HCCRY(42) = 216.31 : HCCRZ(42) = 214.29 : HCCRH(42) = -93.6
HCCRS(43) = 332.57 : HCCRX(43) = 516.15 : HCCRY(43) = 211.32 : HCCRZ(43) = 214.66 : HCCRH(43) = -93.6
HCCRS(44) = 337.57 : HCCRX(44) = 515.83 : HCCRY(44) = 206.33 : HCCRZ(44) = 214.64 : HCCRH(44) = -93.6
HCCRS(45) = 342.57 : HCCRX(45) = 515.1 : HCCRY(45) = 201.43 : HCCRZ(45) = 214.58 : HCCRH(45) = -111.4
HCCRS(46) = 347.6 : HCCRX(46) = 513.28 : HCCRY(46) = 196.78 : HCCRZ(46) = 215.01 : HCCRH(46) = -111.4
HCCRS(47) = 352.6 : HCCRX(47) = 511.46 : HCCRY(47) = 192.12 : HCCRZ(47) = 215.07 : HCCRH(47) = -111.4
HCCRS(48) = 357.62 : HCCRX(48) = 509.1 : HCCRY(48) = 187.77 : HCCRZ(48) = 215.25 : HCCRH(48) = -128.6
HCCRS(49) = 362.64 : HCCRX(49) = 505.98 : HCCRY(49) = 183.87 : HCCRZ(49) = 215.58 : HCCRH(49) = -128.6
HCCRS(50) = 367.64 : HCCRX(50) = 502.87 : HCCRY(50) = 179.96 : HCCRZ(50) = 215.76 : HCCRH(50) = -128.6
HCCRS(51) = 373.64 : HCCRX(51) = 498.25 : HCCRY(51) = 176.14 : HCCRZ(51) = 215.97 : HCCRH(51) = -141.7
HCCRS(52) = 375.64 : HCCRX(52) = 496.68 : HCCRY(52) = 174.9 : HCCRZ(52) = 216.06 : HCCRH(52) = -141.7
Dim HCCStation(5)
HCCStation(0) = 64.0 : HCCStation(1) = 125.5 : HCCStation(2) = 187.0 : HCCStation(3) = 248.6 : HCCStation(4) = 310.1 : HCCStation(5) = 371.6
Dim HCCHipX(3), HCCHipY(3), HCCHipZ(3)
HCCHipX(1) = 0.64 : HCCHipY(1) = 0.0 : HCCHipZ(1) = 7.84
HCCHipX(2) = 0.61 : HCCHipY(2) = 0.0 : HCCHipZ(2) = 7.57
HCCHipX(3) = 0.59 : HCCHipY(3) = 0.0 : HCCHipZ(3) = 7.31
Dim HCCFlagPsi(7), HCCFlagBeta(7), HCCFlagSign(7), HCCFlagScale(7)
HCCFlagPsi(1) = -41.842 : HCCFlagBeta(1) = 90.0 : HCCFlagSign(1) = 1 : HCCFlagScale(1) = 1.0
HCCFlagPsi(2) = -157.348 : HCCFlagBeta(2) = 118.567 : HCCFlagSign(2) = 1 : HCCFlagScale(2) = 1.0
HCCFlagPsi(3) = 162.962 : HCCFlagBeta(3) = 97.178 : HCCFlagSign(3) = 1 : HCCFlagScale(3) = 1.0
HCCFlagPsi(4) = -132.368 : HCCFlagBeta(4) = 125.105 : HCCFlagSign(4) = 1 : HCCFlagScale(4) = 1.0
HCCFlagPsi(5) = -14.581 : HCCFlagBeta(5) = 117.172 : HCCFlagSign(5) = -1 : HCCFlagScale(5) = 1.0
HCCFlagPsi(6) = 29.932 : HCCFlagBeta(6) = 102.025 : HCCFlagSign(6) = -1 : HCCFlagScale(6) = 1.0
HCCFlagPsi(7) = -32.26 : HCCFlagBeta(7) = 148.867 : HCCFlagSign(7) = 1 : HCCFlagScale(7) = 1.0
Const HCC_WIND_LEAN = 0.05 : Const HCC_WIND_SWAY = 0.1 : Const HCC_WIND_LIFT = 0.35 : Const HCC_WIND_GUST = 0.16
' ---- end of what camps.py writes

Dim HCCInit, HCCClock, HCCWindFast, HCCTurnSeen, HCCHomeSeen, HCCWelcome
Dim HCCUp(4), HCCGrow(4), HCCGrowShown(4), HCCLamp(4), HCCLampShown(4), HCCHomeLamp(4), HCCHomeShown(4)
Dim HCCBase, HCCBaseShown, HCCOutShown, HCCRedShown, HCCStageHeld, HCCStageUntil, HCCHomeHeld, HCCHomeUntil
HCCStageHeld = 0 : HCCStageUntil = 0 : HCCHomeHeld = 0 : HCCHomeUntil = 0
HCCInit = False : HCCClock = 0 : HCCWindFast = False : HCCTurnSeen = False : HCCHomeSeen = 0 : HCCWelcome = 0
HCCBase = 0 : HCCBaseShown = -1 : HCCOutShown = -1 : HCCRedShown = -1
Dim HCCLead, HCCVel, HCCLeadShown, HCCPartyGoal, HCCSummitAt
HCCLead = 0 : HCCVel = 0 : HCCLeadShown = -1000 : HCCPartyGoal = -1 : HCCSummitAt = -1
Dim HCCWind, HCCWindPhase, HCCFlagShown(7), HCCFlagLit
HCCWind = 0 : HCCWindPhase = 0 : HCCFlagLit = -1
Dim HCCPX, HCCPY, HCCPZ, HCCPH       ' (HCC_RouteAt's answer)

' a camp (1 to 3) or the summit's pennant (4) at g of the way up (0: down in its slot, at the pole's foot; 1: up)
Sub HCC_Stand(n, g)
	Dim e
	e = g * g * (3 - 2 * g)                      ' a motor's run: easing out and in
	Select Case n
		Case 1 : HCC_Camp1 g
		Case 2 : MR_Camp2.TransZ = -HCC_STROKE2 * (1 - e) : MR_Camp2Glow.TransZ = -HCC_STROKE2 * (1 - e)
		Case 3 : MR_Camp3.TransZ = -HCC_STROKE3 * (1 - e) : MR_Camp3Glow.TransZ = -HCC_STROKE3 * (1 - e)
		Case 4 : MR_SummitFlag.TransZ = -HCC_FLAG_STROKE * (1 - g)
	End Select
End Sub

' Camp I's ridge tent (M14, M16) at g of the way up: its walls rise out of the slot round the hole with the eight
' panels of its roof standing upright on them (they pass through the same slot), then the panels fold in about their
' hinges, each by its own angle, to the ridge and the two bell ends. Going down it opens first, then sinks. The panels
' are toys of their own: Z lifts each, RotY turns it.
Sub HCC_Camp1(g)
	Dim r, f, z
	r = g / HCC_C1_SPLIT
	If r > 1 Then r = 1
	r = r * r * (3 - 2 * r)
	f = (g - HCC_C1_SPLIT) / (1 - HCC_C1_SPLIT)
	If f < 0 Then f = 0
	f = f * f * (3 - 2 * f)
	z = -HCC_STROKE1 * (1 - r)
	MR_Camp1.TransZ = z : MR_Camp1Glow.TransZ = z
	z = HCC_C1_HINGE + z
	MR_Camp1Roof1.Z = z : MR_Camp1Roof1.RotY = HCCC1Fold(1) * f
	MR_Camp1Roof2.Z = z : MR_Camp1Roof2.RotY = HCCC1Fold(2) * f
	MR_Camp1Roof3.Z = z : MR_Camp1Roof3.RotY = HCCC1Fold(3) * f
	MR_Camp1Roof4.Z = z : MR_Camp1Roof4.RotY = HCCC1Fold(4) * f
	MR_Camp1Roof5.Z = z : MR_Camp1Roof5.RotY = HCCC1Fold(5) * f
	MR_Camp1Roof6.Z = z : MR_Camp1Roof6.RotY = HCCC1Fold(6) * f
	MR_Camp1Roof7.Z = z : MR_Camp1Roof7.RotY = HCCC1Fold(7) * f
	MR_Camp1Roof8.Z = z : MR_Camp1Roof8.RotY = HCCC1Fold(8) * f
End Sub

' (each panel is built shut in its own frame, its hinge along its local y: turned to its face at load)
Sub HCC_Camp1Place
	MR_Camp1Roof1.ObjRotZ = HCCC1Rot(1) : MR_Camp1Roof2.ObjRotZ = HCCC1Rot(2)
	MR_Camp1Roof3.ObjRotZ = HCCC1Rot(3) : MR_Camp1Roof4.ObjRotZ = HCCC1Rot(4)
	MR_Camp1Roof5.ObjRotZ = HCCC1Rot(5) : MR_Camp1Roof6.ObjRotZ = HCCC1Rot(6)
	MR_Camp1Roof7.ObjRotZ = HCCC1Rot(7) : MR_Camp1Roof8.ObjRotZ = HCCC1Rot(8)
End Sub

' added light: its strength is (Opacity / 100) squared
Function HCC_Op(level)
	If level <= 0 Then
		HCC_Op = 0
	ElseIf level >= 1 Then
		HCC_Op = 100
	Else
		HCC_Op = 100 * Sqr(level)
	End If
End Function

Function HCC_Atn2(y, x)
	If x > 0 Then
		HCC_Atn2 = Atn(y / x)
	ElseIf x < 0 Then
		If y >= 0 Then
			HCC_Atn2 = Atn(y / x) + 3.14159265358979
		Else
			HCC_Atn2 = Atn(y / x) - 3.14159265358979
		End If
	ElseIf y > 0 Then
		HCC_Atn2 = 1.5707963267949
	ElseIf y < 0 Then
		HCC_Atn2 = -1.5707963267949
	Else
		HCC_Atn2 = 0
	End If
End Function

' ---- the roped party
' the climbers' line at s along the route (three dimensions): -> HCCPX, HCCPY, HCCPZ, HCCPH (heading, degrees)
Sub HCC_RouteAt(s)
	Dim i, f
	If s <= HCCRS(0) Then
		HCCPX = HCCRX(0) : HCCPY = HCCRY(0) : HCCPZ = HCCRZ(0) : HCCPH = HCCRH(0)
		Exit Sub
	End If
	If s >= HCCRS(HCC_ROUTE_N) Then
		HCCPX = HCCRX(HCC_ROUTE_N) : HCCPY = HCCRY(HCC_ROUTE_N) : HCCPZ = HCCRZ(HCC_ROUTE_N) : HCCPH = HCCRH(HCC_ROUTE_N)
		Exit Sub
	End If
	i = 0
	Do While i < HCC_ROUTE_N - 1 And HCCRS(i + 1) < s
		i = i + 1
	Loop
	f = (s - HCCRS(i)) / (HCCRS(i + 1) - HCCRS(i))
	HCCPX = HCCRX(i) + (HCCRX(i + 1) - HCCRX(i)) * f
	HCCPY = HCCRY(i) + (HCCRY(i + 1) - HCCRY(i)) * f
	HCCPZ = HCCRZ(i) + (HCCRZ(i + 1) - HCCRZ(i)) * f
	HCCPH = HCCRH(i) + (HCCRH(i + 1) - HCCRH(i)) * f
End Sub

' a station (0 to 5, fractions between) as a distance along the route
Function HCC_StationAt(st)
	Dim i, f
	If st <= 0 Then
		HCC_StationAt = HCCStation(0)
	ElseIf st >= 5 Then
		HCC_StationAt = HCCStation(5)
	Else
		i = Int(st) : f = st - i
		HCC_StationAt = HCCStation(i) + (HCCStation(i + 1) - HCCStation(i)) * f
	End If
End Function

' the three climbers and the two ropes, the leader at s
Sub HCC_PlaceParty(s)
	Dim k, hx(3), hy(3), hz(3), c, sn, dx, dy, dz, ln
	For k = 1 To 3
		HCC_RouteAt s - HCC_ROPE * (k - 1)
		c = Cos(HCCPH * 0.0174532925199433) : sn = Sin(HCCPH * 0.0174532925199433)
		hx(k) = HCCPX + HCCHipX(k) * c - HCCHipY(k) * sn
		hy(k) = HCCPY + HCCHipX(k) * sn + HCCHipY(k) * c
		hz(k) = HCCPZ + HCCHipZ(k)
		Select Case k
			Case 1 : MR_Party1.X = HCCPX : MR_Party1.Y = HCCPY : MR_Party1.Z = HCCPZ : MR_Party1.ObjRotZ = HCCPH
			Case 2 : MR_Party2.X = HCCPX : MR_Party2.Y = HCCPY : MR_Party2.Z = HCCPZ : MR_Party2.ObjRotZ = HCCPH
			Case 3 : MR_Party3.X = HCCPX : MR_Party3.Y = HCCPY : MR_Party3.Z = HCCPZ : MR_Party3.ObjRotZ = HCCPH
		End Select
	Next
	For k = 1 To 2
		dx = hx(k + 1) - hx(k) : dy = hy(k + 1) - hy(k) : dz = hz(k + 1) - hz(k)
		ln = Sqr(dx * dx + dy * dy + dz * dz)
		If ln < 0.5 Then ln = 0.5
		' (a rope length along +x as built: turned to the next climber, Rz(az) Ry(-el), and stretched to reach)
		Select Case k
			Case 1
				MR_PartyRope1.X = hx(1) : MR_PartyRope1.Y = hy(1) : MR_PartyRope1.Z = hz(1) : MR_PartyRope1.Size_X = ln / 10
				MR_PartyRope1.ObjRotZ = HCC_Atn2(dy, dx) * 57.2957795130823 : MR_PartyRope1.RotY = -HCC_Atn2(dz, Sqr(dx * dx + dy * dy)) * 57.2957795130823
			Case 2
				MR_PartyRope2.X = hx(2) : MR_PartyRope2.Y = hy(2) : MR_PartyRope2.Z = hz(2) : MR_PartyRope2.Size_X = ln / 10
				MR_PartyRope2.ObjRotZ = HCC_Atn2(dy, dx) * 57.2957795130823 : MR_PartyRope2.RotY = -HCC_Atn2(dz, Sqr(dx * dx + dy * dy)) * 57.2957795130823
		End Select
	Next
End Sub

' ---- the prayer flags: string k swung th degrees about the line between its poles
Sub HCC_FlagSwing(k, th)
	Select Case k
		Case 1 : MR_Flags1.RotZ = th : MR_FlagLine1.RotZ = th
		Case 2 : MR_Flags2.RotZ = th : MR_FlagLine2.RotZ = th
		Case 3 : MR_Flags3.RotZ = th : MR_FlagLine3.RotZ = th
		Case 4 : MR_Flags4.RotZ = th : MR_FlagLine4.RotZ = th
		Case 5 : MR_Flags5.RotZ = th : MR_FlagLine5.RotZ = th
		Case 6 : MR_Flags6.RotZ = th : MR_FlagLine6.RotZ = th
		Case 7 : MR_Flags7.RotZ = th : MR_FlagLine7.RotZ = th
	End Select
End Sub

' (each string is built with the line between its poles along its own z: turned into place once, at load)
Sub HCC_FlagPlace(k)
	Select Case k
		Case 1 : MR_Flags1.ObjRotZ = HCCFlagPsi(1) : MR_Flags1.RotY = HCCFlagBeta(1) : MR_FlagLine1.ObjRotZ = HCCFlagPsi(1) : MR_FlagLine1.RotY = HCCFlagBeta(1)
		Case 2 : MR_Flags2.ObjRotZ = HCCFlagPsi(2) : MR_Flags2.RotY = HCCFlagBeta(2) : MR_FlagLine2.ObjRotZ = HCCFlagPsi(2) : MR_FlagLine2.RotY = HCCFlagBeta(2)
		Case 3 : MR_Flags3.ObjRotZ = HCCFlagPsi(3) : MR_Flags3.RotY = HCCFlagBeta(3) : MR_FlagLine3.ObjRotZ = HCCFlagPsi(3) : MR_FlagLine3.RotY = HCCFlagBeta(3)
		Case 4 : MR_Flags4.ObjRotZ = HCCFlagPsi(4) : MR_Flags4.RotY = HCCFlagBeta(4) : MR_FlagLine4.ObjRotZ = HCCFlagPsi(4) : MR_FlagLine4.RotY = HCCFlagBeta(4)
		Case 5 : MR_Flags5.ObjRotZ = HCCFlagPsi(5) : MR_Flags5.RotY = HCCFlagBeta(5) : MR_FlagLine5.ObjRotZ = HCCFlagPsi(5) : MR_FlagLine5.RotY = HCCFlagBeta(5)
		Case 6 : MR_Flags6.ObjRotZ = HCCFlagPsi(6) : MR_Flags6.RotY = HCCFlagBeta(6) : MR_FlagLine6.ObjRotZ = HCCFlagPsi(6) : MR_FlagLine6.RotY = HCCFlagBeta(6)
		Case 7 : MR_Flags7.ObjRotZ = HCCFlagPsi(7) : MR_Flags7.RotY = HCCFlagBeta(7) : MR_FlagLine7.ObjRotZ = HCCFlagPsi(7) : MR_FlagLine7.RotY = HCCFlagBeta(7)
	End Select
End Sub

Sub HCC_FlagLight(lv)
	MR_Flags1.BlendDisableLighting = lv : MR_Flags2.BlendDisableLighting = lv : MR_Flags3.BlendDisableLighting = lv
	MR_Flags4.BlendDisableLighting = lv : MR_Flags5.BlendDisableLighting = lv : MR_Flags6.BlendDisableLighting = lv
	MR_Flags7.BlendDisableLighting = lv : MR_BasePennant.BlendDisableLighting = lv
End Sub

' at load, before the first frame: the strings turned into place, the party where the table at rest has it
Sub HCC_Load
	Dim k
	For k = 1 To 7
		HCC_FlagPlace k
		HCC_FlagSwing k, 0
		HCCFlagShown(k) = 0
	Next
	If HCC_STATION >= 0 Then
		HCCLead = HCC_StationAt(HCC_STATION)
	ElseIf HCT_POSE = 1 Or HCC_FORCE >= 4 Then
		HCCLead = HCCStation(5)
	ElseIf HCC_FORCE = 3 Then
		HCCLead = HCCStation(1)
	ElseIf HCC_FORCE >= 0 Then
		HCCLead = HCCStation(0)
	ElseIf HCC_ATTRACT = 1 Then
		HCCLead = HCCStation(5)
	Else
		HCCLead = HCCStation(0)
	End If
	HCC_PlaceParty HCCLead
	HCCLeadShown = HCCLead
	' the tents and the pennant where the first tick will find them (they are built up: no frame may show them so
	' before the first tick lowers them)
	HCC_Camp1Place
	For k = 1 To 4
		If HCC_HOLD >= 0 Then
			HCC_Stand k, HCC_HOLD
		ElseIf HCT_POSE = 1 Then
			HCC_Stand k, 1
		ElseIf HCC_FORCE >= 0 Then
			If HCC_FORCE >= k Then HCC_Stand k, 1 Else HCC_Stand k, 0
		ElseIf HCC_ATTRACT = 1 Then
			HCC_Stand k, 1
		Else
			HCC_Stand k, 0
		End If
	Next
End Sub

Sub HCC_Tick(dt)
	Dim n, game, stage, want, lvl, t, ease, turn, home, goal, dist, vmax, vstop, w, th, k, rate, e, thr
	HCCClock = HCCClock + dt
	t = HCCClock
	game = HCRGame
	stage = HCRStage
	If HCC_FORCE >= 0 Then game = True : stage = HCC_FORCE
	' when a new expedition begins the game's stage falls to 0 at once: what stood stays a few seconds longer
	If Not game Or stage >= HCCStageHeld Then
		HCCStageHeld = stage : HCCStageUntil = 0
	ElseIf HCCStageUntil = 0 Then
		HCCStageUntil = t + HCC_LINGER
	ElseIf t >= HCCStageUntil Then
		HCCStageHeld = stage : HCCStageUntil = 0
	End If
	stage = HCCStageHeld
	ease = dt * 6
	If ease > 1 Then ease = 1

	' ---- the camps' tents and the summit's pennant: which are up
	For n = 1 To 4
		If HCT_POSE = 1 Then
			want = True
		ElseIf game Then
			want = (stage >= n)
		Else
			want = (HCC_ATTRACT = 1)
		End If
		' (M14: Camp I's tent stands over its hole, and a ball strikes it there: it is up when, and only when, its wall
		' is, Camp1Tent, which the rules raise while its climber waits)
		' (a capture's pose shows it standing whatever the wall does)
		If n = 1 And HCC_HOLD < 0 And HCT_POSE <> 1 Then want = Not Camp1Tent.IsDropped
		If Not HCCInit Then
			HCCUp(n) = want
			If want Then HCCGrow(n) = 1 Else HCCGrow(n) = 0
			HCCGrowShown(n) = -1 : HCCLampShown(n) = -1 : HCCLamp(n) = 0
		ElseIf want <> HCCUp(n) Then
			HCCUp(n) = want
			If n = 4 Then
				Debug.Print "hcc.summit flag=" & want & " t=" & GameTime
			Else
				Debug.Print "hcc.camp " & n & " stands=" & want & " t=" & GameTime
			End If
		End If
		If n = 4 Then
			' the pennant is hauled up hand over hand: in pulls, not at one speed
			rate = (0.35 + 1.3 * Sin(t * 7.5) ^ 2) / HCC_HOIST
			If HCCUp(4) And HCCGrow(4) < 1 Then
				HCCGrow(4) = HCCGrow(4) + dt * rate
				If HCCGrow(4) > 1 Then HCCGrow(4) = 1
			ElseIf Not HCCUp(4) And HCCGrow(4) > 0 Then
				HCCGrow(4) = HCCGrow(4) - dt / HCC_LOWER
				If HCCGrow(4) < 0 Then HCCGrow(4) = 0
			End If
		ElseIf HCCUp(n) And HCCGrow(n) < 1 Then
			HCCGrow(n) = HCCGrow(n) + dt / HCC_RISE
			If HCCGrow(n) > 1 Then HCCGrow(n) = 1
		ElseIf Not HCCUp(n) And HCCGrow(n) > 0 Then
			HCCGrow(n) = HCCGrow(n) - dt / HCC_FALL
			If HCCGrow(n) < 0 Then HCCGrow(n) = 0
		End If
		e = HCCGrow(n)
		If HCC_HOLD >= 0 Then e = HCC_HOLD
		If e <> HCCGrowShown(n) Then
			HCCGrowShown(n) = e
			HCC_Stand n, e
		End If

		' ---- its lamp: lit once it is up
		If Not HCCUp(n) And HCC_HOLD < 0 Then
			lvl = 0
		ElseIf HCT_POSE = 1 Then
			lvl = 1
		ElseIf n = 4 Then
			lvl = 0.5 + 0.22 * Sin(t * 2.1)
		ElseIf HCRGame And (HCRCampLock(n Mod 4) Or HCRCampVirt(n Mod 4)) Then
			lvl = 1                                   ' a climber waits here: the lamp burns full and steady
		Else
			lvl = 0.5 + 0.13 * Sin(t * 1.3 + n * 2.1) + 0.05 * Sin(t * 7.3 + n)
		End If
		thr = 0.85
		If n = 1 Then thr = 0.97                      ' (Camp I's lamp lights once its roof is shut)
		If e < thr Then lvl = 0 Else lvl = lvl * (e - thr) / (1 - thr)
		HCCLamp(n) = HCCLamp(n) + (lvl - HCCLamp(n)) * ease
		If Abs(HCCLamp(n) - HCCLampShown(n)) > 0.012 Then
			HCCLampShown(n) = HCCLamp(n)
			Select Case n
				Case 1 : MR_Camp1Glow.Opacity = HCC_Op(HCCLamp(n))
				Case 2 : MR_Camp2Glow.Opacity = HCC_Op(HCCLamp(n))
				Case 3 : MR_Camp3Glow.Opacity = HCC_Op(HCCLamp(n))
				Case 4 : MR_SummitGlow.Opacity = HCC_Op(HCCLamp(n))
			End Select
		End If
	Next
	MR_SummitFlag.ObjRotZ = 9 * Sin(t * 2.3) + 4 * Sin(t * 5.9)

	' ---- the roped party: at the foot of the fixed rope; at Camp III's station once it stands, a station higher for
	' each Pitch climbed; on top at the summit, and down again after a few seconds there
	If HCRGame And HCRStage >= 4 Then
		If HCCSummitAt < 0 Then HCCSummitAt = t
	Else
		HCCSummitAt = -1
	End If
	goal = 0
	If HCT_POSE = 1 Then
		goal = 5
	ElseIf HCC_FORCE >= 4 Then
		goal = 5
	ElseIf HCC_FORCE = 3 Then
		goal = 1
	ElseIf HCC_FORCE >= 0 Then
		goal = 0
	ElseIf HCRGame Then
		If HCRStage >= 4 Then
			If HCRDescent And t - HCCSummitAt > HCC_SUMMIT_STAY Then goal = 0 Else goal = 5
		ElseIf HCRStage = 3 And Not HCRDescent Then
			goal = 1
			If Pitch1.IsDropped Then goal = goal + 1
			If Pitch2.IsDropped Then goal = goal + 1
			If Pitch3.IsDropped Then goal = goal + 1
		End If
	ElseIf HCC_ATTRACT = 1 Then
		goal = 5
	End If
	If HCC_STATION >= 0 Then goal = HCC_STATION
	If goal <> HCCPartyGoal Then
		If HCCInit Then Debug.Print "hcc.party station=" & goal & " from=" & Round(HCCLead, 1) & " t=" & GameTime
		HCCPartyGoal = goal
	End If
	dist = HCC_StationAt(goal) - HCCLead
	If Abs(dist) > 0.02 Or Abs(HCCVel) > 0.01 Then
		' a cable drive: it runs up to its speed, and slows so as to stop at the station
		vstop = Sqr(2 * HCC_CLIMB_ACCEL * Abs(dist))
		vmax = HCC_CLIMB_SPEED
		If vstop < vmax Then vmax = vstop
		If dist < 0 Then vmax = -vmax
		If HCCVel < vmax Then
			HCCVel = HCCVel + HCC_CLIMB_ACCEL * dt
			If HCCVel > vmax Then HCCVel = vmax
		Else
			HCCVel = HCCVel - HCC_CLIMB_ACCEL * dt
			If HCCVel < vmax Then HCCVel = vmax
		End If
		HCCLead = HCCLead + HCCVel * dt
		If Abs(HCC_StationAt(goal) - HCCLead) < 0.05 And Abs(HCCVel) < 1.5 Then HCCLead = HCC_StationAt(goal) : HCCVel = 0
	End If
	If Abs(HCCLead - HCCLeadShown) > 0.01 Then
		HCCLeadShown = HCCLead
		HCC_PlaceParty HCCLead
	End If

	' ---- Base Camp: a climber home lights one more lantern, and the camp's own lamp leaps
	home = 0
	If HCRGame Then home = HCRHome
	If home > 4 Then home = 4
	If home >= HCCHomeHeld Or Not HCRGame Then
		HCCHomeHeld = home : HCCHomeUntil = 0
	ElseIf HCCHomeUntil = 0 Then
		HCCHomeUntil = t + HCC_LINGER
	ElseIf t >= HCCHomeUntil Then
		HCCHomeHeld = home : HCCHomeUntil = 0
	End If
	home = HCCHomeHeld
	If home <> HCCHomeSeen Then
		If home > HCCHomeSeen Then HCCWelcome = 1
		Debug.Print "hcc.home lanterns=" & home & " t=" & GameTime
		HCCHomeSeen = home
	End If
	If HCCWelcome > 0 Then
		HCCWelcome = HCCWelcome - dt / 1.4
		If HCCWelcome < 0 Then HCCWelcome = 0
	End If
	For n = 1 To 4
		If HCT_POSE = 1 Then
			lvl = 1
		ElseIf game Then
			If n <= home Then lvl = 0.86 + 0.14 * HCCWelcome Else lvl = 0
		ElseIf HCC_ATTRACT = 1 Then
			lvl = 0.42 + 0.1 * Sin(t * 1.7 + n * 1.9)
		Else
			lvl = 0
		End If
		If Not HCCInit Then HCCHomeLamp(n) = lvl : HCCHomeShown(n) = -1
		HCCHomeLamp(n) = HCCHomeLamp(n) + (lvl - HCCHomeLamp(n)) * ease
		If Abs(HCCHomeLamp(n) - HCCHomeShown(n)) > 0.012 Then
			HCCHomeShown(n) = HCCHomeLamp(n)
			Select Case n
				Case 1 : MR_BaseLamp1.Opacity = HCC_Op(HCCHomeLamp(n))
				Case 2 : MR_BaseLamp2.Opacity = HCC_Op(HCCHomeLamp(n))
				Case 3 : MR_BaseLamp3.Opacity = HCC_Op(HCCHomeLamp(n))
				Case 4 : MR_BaseLamp4.Opacity = HCC_Op(HCCHomeLamp(n))
			End Select
		End If
	Next
	If HCT_POSE = 1 Then
		lvl = 1
	Else
		lvl = 0.58 + 0.12 * Sin(t * 1.1) + 0.04 * Sin(t * 6.7) + 0.3 * HCCWelcome
	End If
	HCCBase = HCCBase + (lvl - HCCBase) * ease
	If Abs(HCCBase - HCCBaseShown) > 0.012 Then
		HCCBaseShown = HCCBase
		MR_BaseGlow.Opacity = HCC_Op(HCCBase)
	End If
	If HCT_POSE = 1 Then lvl = 1 Else lvl = 0.5 + 0.12 * Sin(t * 0.9 + 1.2) + 0.04 * Sin(t * 5.9)
	If Abs(lvl - HCCOutShown) > 0.012 Then
		HCCOutShown = lvl
		MR_OutGlow.Opacity = HCC_Op(lvl)
	End If

	' ---- "turn back?": the red signal lamp on the mast blinks
	turn = (HCRGame And HCRTurnBackUntil > GameTime) Or (HCC_SHOW = 1)
	If turn <> HCCTurnSeen Then
		HCCTurnSeen = turn
		Debug.Print "hcc.turnback signal=" & turn & " t=" & GameTime
	End If
	If HCT_POSE = 1 Then
		lvl = 0.5
	ElseIf turn Then
		If (GameTime Mod 520) < 300 Then lvl = 1 Else lvl = 0.06
	Else
		lvl = 0
	End If
	If lvl <> HCCRedShown Then
		HCCRedShown = lvl
		MR_BaseRed.Opacity = HCC_Op(lvl)
	End If

	' ---- the wind: the prayer flags sway on their strings, lifted out and lit while the Wind Horse rides
	turn = (HCRGame And HCMHorseUntil > GameTime) Or (HCC_SHOW = 1)
	If turn <> HCCWindFast Then
		HCCWindFast = turn
		Debug.Print "hcc.wind horse=" & turn & " t=" & GameTime
	End If
	If HCCWindFast Then w = 1 Else w = 0
	HCCWind = HCCWind + (w - HCCWind) * dt * 1.2
	HCCWindPhase = HCCWindPhase + dt * (1.1 + 1.6 * HCCWind)
	For k = 1 To 7
		th = HCC_WIND_LEAN + HCC_WIND_LIFT * HCCWind + (HCC_WIND_SWAY + HCC_WIND_GUST * HCCWind) * (Sin(HCCWindPhase + 1.3 * k) + 0.35 * Sin(2.3 * HCCWindPhase + 2.6 * k))
		th = th * HCCFlagSign(k) * HCCFlagScale(k) * 57.2957795130823
		If Abs(th - HCCFlagShown(k)) > 0.05 Then
			HCCFlagShown(k) = th
			HCC_FlagSwing k, th
		End If
	Next
	MR_BasePennant.ObjRotZ = (10 + 8 * HCCWind) * Sin(HCCWindPhase * 1.4 + 0.7) + 4 * Sin(HCCWindPhase * 3.3)
	lvl = 0.38 + 0.3 * HCCWind
	If Abs(lvl - HCCFlagLit) > 0.01 Then
		HCCFlagLit = lvl
		HCC_FlagLight lvl
	End If

	If Not HCCInit Then
		HCCInit = True
		Debug.Print "hcc.init attract=" & HCC_ATTRACT & " pose=" & HCT_POSE & " force=" & HCC_FORCE & " lead=" & Round(HCCLead, 1)
	End If
End Sub

HCC_Load
'*******************************************
'	ZHCH: The Mountain Remembers: the hardware, as it looks (models: tools/hardware.py)
'*******************************************
' This file owns what is seen of the Icefall ramp, the crevasse (the toy ball in its crack), the ROPE
' targets, the Pitches, the Fixed Line's wire, the lip's belay post and the terrace's two bats. The rest of the
' script calls one routine here:
'   HCH_Tick dt        every 20 ms, dt in seconds
' and the terrace's flippers' own timers are here (TLFlipper_Timer, TRFlipper_Timer: every 10 ms, layout_hc.py).
' It may read (never write) the game's state: HCRGame, HCRStage (0 to 4), HCRDescent, HCRIce (Icefall climbs made
' this expedition, 0 to HCR_ICEFALL_CLIMBS), HCR_Ladder (True once the Icefall's ladders are all fixed),
' HCRRopeLit(1) to (4) (a ROPE target has been hit since the last rope was fixed; four since M10), Rope1.IsDropped to
' Rope4.IsDropped (drop targets since M12), HCRRopes (ropes in hand),
' HCBelayUp(0) and (1) (the left and right belay are raised: either raises the post at the terrace lip),
' Pitch1.IsDropped to Pitch3.IsDropped, HCHeld (hc_game.vbs: the saucer holding a ball; Nothing or a kicker, compared
' with Is), HCT_POSE (1: the capture pose). One statement an object: the Mac's VPX
' 10.8.0 is fragile with arrays of objects.
'
' What is shown (hardware.py names the parts):
'   The Icefall       Three aluminium ladders, drawbridges hinged on the chute's left bank (MR_FallLadder1-3 with
'                     MR_FallRig1-3: their handlines turn with them). Each stands stowed upright until its climb is
'                     made, the lowest first; then it swings down across the chute above the ball in 0.6 s, lands,
'                     and its light strikes and settles (MR_FallLamp1-3); a new expedition swings them back up.
'                     The ice under the chute breathes and surges at a climb (MR_FallGlow). With the ladder across
'                     the crevasse fixed (and on the way down) all three lie across.
'   The crevasse      (M22: its ladder is gone, and the hoist with it.) The ball in the crack: a ball on its way out
'                     of the crevasse lies 0.5 s at the way out (CrevOut, hc_game.vbs), unseen, and then is in the
'                     pit's kicker (M24; the mouth's until then), from which it is thrown out over the prow. In the
'                     last 0.4 s of that a toy ball (MR_CrevRiser) comes up in the pit from under its floor, and is
'                     hidden when the real ball takes its place. A ball that has fallen into the pit is seen to go
'                     down: the toy ball, where the real one sat, sinks under the floor in 0.3 s. Both read HCHeld
'                     (the kicker holding a ball: CrevOut, CrevIn) and HCCrevVia.
'   The block         (M24) What a ball strikes at the crevasse's head: a block of blue ice on the prow's front
'                     (MR_CrevBlock; what stops the ball is the wall CrevTarget). No made target: the owner, on a
'                     first version with a red and white roundel, "looks like you took target a little too literally
'                     I just meant something you could hit with the ball". At a blow (HCCrevShakeAt, its strength
'                     HCCrevShakeK: hc_game.vbs) the block is knocked back in its seat and shivers, the light in the
'                     ice strikes and fades (MR_CrevBlockGlow), and what
'                     stands round it shakes and settles in a second and a half: the snow on the prow shudders
'                     (MR_CrevCap), the icicles under its cornice swing from their roots (MR_CrevFringe), the two
'                     wands on the right lip whip (MR_CrevWands), and a breath of spindrift comes down off the
'                     cornice (MR_CrevPuff: added light, let down and faded). The climber in the crevasse and its
'                     plug are hc_crevasse.vbs's. While the search party is out the light in the block breathes: it
'                     is the search's shot. (The owner, 2026-11-19: "just make target we can hit that will cause
'                     things in and around it to shake a bit".)
'   The Pitches       MR_Pitch1-3 sink into their slots in the terrace (MR_PitchSlots) with their drop targets and
'                     stand again with them.
'   The ROPE targets  Drop targets since M12. MR_RopeTgt1-4 (a coil of rope on an ash stake) sinks into the snow
'                     with its target (Rope1 to Rope4, read each tick) and stands again with it; its light
'                     (MR_RopeGlow1-4) is lit while the rules hold it lit. When the fourth is hit the rules put all
'                     four out at once: seen here as all going dark together, which flashes the four.
'   The terrace's bats (M22) MR_TBatL and MR_TBatR, varnished ash with a red band and a black rubber as the ground
'                     floor's: each is drawn on its pivot and turns with its flipper (TLFlipper, TRFlipper, which keep
'                     the ball and are not drawn: the manifest).
'   On belay          MR_BelayPost (the post at the terrace lip) rises out of its sleeve while either belay is up.
'                     (The lower belays' ropes, MR_BelayL and MR_BelayR, went in M14: the lower belay is a gate in the
'                     lane guides, hc_lower.vbs's.)
'   The Fixed Line    its wireform never changes (MR_WireFixed and its rig; Camp I's line went in M14).
'   The launch rail   (M14b) the rope rail over Base Camp's scoop never changes: the wireform along LaunchRailA and
'                     LaunchRailB (MR_RailSteel) with its red rope, the Jump's frayed bridge ropes, stakes and wands
'                     (MR_RailRig); the scoop as a cave (MR_ScoopCave, MR_ScoopStone: the blocks' sides, which the
'                     manifest stands down; MR_ScoopBrow, MR_ScoopIcicles: the brow over its mouth).
'   Never changed     the Icefall's ice, its landing rail (MR_FallRail), the wands and the red fixed rope up its left
'                     bank (MR_FallWands), the ladders' hinges and pickets (MR_FallHinge, MR_FallPickets), the
'                     crevasse's ice, floors, its lips' banks of snow, the icicles under the
'                     terrace's floor in it (MR_CrevWalls, MR_CrevDeep, MR_CrevLip, MR_CrevIcicles).
' Nothing appears or vanishes (M12): each moving part turns on a hinge, sinks into the snow or into a slot or sleeve,
' or rides with what carries it; only the toy balls (the lifts', the crevasse's) are shown and hidden, out of sight
' or in the moment the real ball takes their place.
' Nothing here is told of an event: every change is found by comparing with what was last seen.

Const HCH_ATTRACT = 1          ' with no game on: 1 = the Icefall's ladders stand fixed (the table at rest shows what it has)
Const HCH_SHOW_BELAY = 0       ' captures: 1 raises the three belays
Const HCH_LADDER_S = 0.6       ' seconds for an Icefall ladder to swing down across the chute
Const HCH_LADDER_UP_S = 1.1    ' and to be swung back up (a new expedition)
Const HCH_FALL_UP = -92        ' ObjRotY of a stowed Icefall ladder: just past upright beside the chute (hardware.py HINGE_UP)
Const HCH_FALL_HOLD = -1       ' captures: 0 to 1 holds the Icefall's ladders that far down (-1: follow the game)
Const HCH_ROPE_DROP = 56       ' how far a ROPE coil and its stake sink into the snow with the drop target
Const HCH_PITCH_HOLD = -1      ' captures: 0 to 1 holds the three Pitches that high (0: sunk in their slots; -1: follow the targets)
Const HCH_RISE_AFTER = 100     ' ms after a ball is at the crevasse's way out that the toy ball starts up the crack (hc_game.vbs: in the pit at 500)
Const HCH_RISE_MS = 400        ' and how long it takes to come up in the pit
Const HCH_SINK_MS = 300        ' a ball that has fallen into the pit: how long it takes to go down
Const HCH_RISE_DY = 0          ' where the toy ball comes from, under the floor, from its rest in the pit's kicker (hardware.py RISER_AT)
Const HCH_RISE_DZ = -52
Const HCH_RISE_HOLD = -1       ' captures: 0 to 1 holds the toy ball that far up in the pit (-1: follow the game)
Const HCH_SHAKE_MS = 1500      ' (M24) how long what stands round the crevasse's block of ice shakes after a blow
Const HCH_SHAKE_HOLD = -1      ' captures: ms after a full blow to hold everything at (-1: follow the game)

' the first models of these, which stand in the static pass (meshes.py: scenery.json)
MR_Ladder.Visible = False
MR_RopeFixed.Visible = False
MR_RopeCamp1.Visible = False

Dim HCHInit, HCHClock, HCHIceSeen, HCHSurge, HCHFallShown
Dim HCHIceUp(3), HCHIceG(3), HCHIceShown(3), HCHIceFlash(3), HCHIceLampShown(3)
Dim HCHPitG(3), HCHPitShown(3), HCHPitUp(3)
Dim HCHRopeOn(4), HCHRopeLvl(4), HCHRopeFlash(4), HCHRopeShown(4), HCHRopeG(4), HCHRopeGShown(4), HCHRopeCount
Dim HCHBelG(2), HCHBelShown(2)
Dim HCHPitAt, HCHSinkAt, HCHRiseG, HCHRiseOn
HCHPitAt = -1 : HCHSinkAt = -1 : HCHRiseG = -1 : HCHRiseOn = False
Dim HCHShaking, HCHPress, HCHTgtGlow, HCHPuff
HCHShaking = False : HCHPress = 0 : HCHTgtGlow = -1 : HCHPuff = -1
HCHInit = False : HCHClock = 0 : HCHIceSeen = 0 : HCHSurge = 0 : HCHFallShown = -1
HCHRopeCount = 0

' added light: its strength is (Opacity / 100) squared
Function HCH_Op(level)
	If level <= 0 Then
		HCH_Op = 0
	ElseIf level >= 1 Then
		HCH_Op = 100
	Else
		HCH_Op = 100 * Sqr(level)
	End If
End Function

' move g toward 1 (up) or 0 in so many seconds each way
Function HCH_Move(ByVal g, ByVal up, ByVal dt, ByVal riseS, ByVal fallS)
	If up Then
		g = g + dt / riseS
		If g > 1 Then g = 1
	Else
		g = g - dt / fallS
		If g < 0 Then g = 0
	End If
	HCH_Move = g
End Function

' an Icefall ladder (1 to 3) at g of its way down: a drawbridge hinged on the left bank, swung from upright (g 0)
' across the chute (g 1); it falls faster and faster, lands, kicks up a little and settles
Sub HCH_FallLadder(n, g)
	Dim e, a
	If g < 0.8 Then
		e = (g / 0.8) * (g / 0.8)
	Else
		e = 1 - 0.05 * Sin((g - 0.8) / 0.2 * 3.14159)
	End If
	a = HCH_FALL_UP * (1 - e)
	Select Case n
		Case 1 : MR_FallLadder1.ObjRotY = a : MR_FallRig1.ObjRotY = a
		Case 2 : MR_FallLadder2.ObjRotY = a : MR_FallRig2.ObjRotY = a
		Case 3 : MR_FallLadder3.ObjRotY = a : MR_FallRig3.ObjRotY = a
	End Select
End Sub

Sub HCH_FallLamp(n, level)
	Select Case n
		Case 1 : MR_FallLamp1.Opacity = HCH_Op(level)
		Case 2 : MR_FallLamp2.Opacity = HCH_Op(level)
		Case 3 : MR_FallLamp3.Opacity = HCH_Op(level)
	End Select
End Sub

' a Pitch (1 to 3) at g of its height (0: sunk into its slot in the terrace's floor with its target, MR_PitchSlots
' hiding it there; never hidden)
Sub HCH_Pitch(n, g)
	Dim z
	z = -60 * (1 - g) * (1 - g)
	Select Case n
		Case 1 : MR_Pitch1.TransZ = z
		Case 2 : MR_Pitch2.TransZ = z
		Case 3 : MR_Pitch3.TransZ = z
	End Select
End Sub

' (M25) a rope gained from a camp or the supply drop: the four coils flash as for a set of the targets, and the four
' inserts blink until the rules light them again
Sub HCH_RopeGain
	Dim n
	For n = 1 To 4
		HCHRopeFlash(n) = 1
	Next
	LRope1.State = 2 : LRope2.State = 2 : LRope3.State = 2 : LRope4.State = 2
	vpmTimer.AddTimer 1500, "HCR_Lamps '"
End Sub

' a ROPE target's light (0 to 1)
Sub HCH_Rope(n, level)
	Select Case n
		Case 1 : MR_RopeTgt1.BlendDisableLighting = 0.22 + 0.7 * level : MR_RopeGlow1.Opacity = HCH_Op(0.85 * level)
		Case 2 : MR_RopeTgt2.BlendDisableLighting = 0.22 + 0.7 * level : MR_RopeGlow2.Opacity = HCH_Op(0.85 * level)
		Case 3 : MR_RopeTgt3.BlendDisableLighting = 0.22 + 0.7 * level : MR_RopeGlow3.Opacity = HCH_Op(0.85 * level)
		Case 4 : MR_RopeTgt4.BlendDisableLighting = 0.22 + 0.7 * level : MR_RopeGlow4.Opacity = HCH_Op(0.85 * level)
	End Select
End Sub

' a ROPE coil at g of its way down into the snow with its drop target (0 standing, 1 down)
Sub HCH_RopeDrop(n, g)
	Dim z
	z = -HCH_ROPE_DROP * g
	Select Case n
		Case 1 : MR_RopeTgt1.TransZ = z
		Case 2 : MR_RopeTgt2.TransZ = z
		Case 3 : MR_RopeTgt3.TransZ = z
		Case 4 : MR_RopeTgt4.TransZ = z
	End Select
End Sub

' the post at the lip at g of its height: it sinks into its steel sleeve in the terrace's ice (MR_BelaySleeve); never
' hidden
Sub HCH_Belay(g)
	MR_BelayPost.TransZ = -47 * (1 - g)
End Sub

' the crevasse's toy ball at g of its way up in the pit (0: under the floor, out of sight; 1: in the pit's kicker,
' where the real ball sits): it comes up fast and slows, as a ball pushed up a steep slope does
Sub HCH_Riser(g, show)
	Dim e
	e = 1 - (1 - g) * (1 - g)
	MR_CrevRiser.TransY = HCH_RISE_DY * (1 - e)
	MR_CrevRiser.TransZ = HCH_RISE_DZ * (1 - e)
	MR_CrevRiser.Visible = show
End Sub

Const HCH_TRACE = 0            ' tests: 1 logs every ball near the crevasse each tick ("hch.trace")
Sub HCH_LogBalls
	Dim balls, i, b
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.x > 270 And b.x < 420 And b.y > 760 And b.y < 1000 Then
			Debug.Print "hch.trace t=" & GameTime & " " & Round(b.x, 1) & "," & Round(b.y, 1) & "," & Round(b.z, 1) & " v=" & Round(b.velx, 1) & "," & Round(b.vely, 1) & "," & Round(b.velz, 1)
		End If
	Next
End Sub

' ---- the terrace's bats (M22): each turns with its flipper. (A bat is drawn pointing up the table from its pivot,
' as a flipper at angle 0 lies; RotZ turns it as the flipper's angle does: hc_lower.vbs's gates do the same.)
Sub TLFlipper_Timer
	MR_TBatL.RotZ = TLFlipper.CurrentAngle
End Sub

Sub TRFlipper_Timer
	MR_TBatR.RotZ = TRFlipper.CurrentAngle
End Sub

Sub HCH_Tick(dt)
	Dim n, want, count, lvl, t, lit, show
	HCHClock = HCHClock + dt
	t = HCHClock
	If HCH_TRACE = 1 Then HCH_LogBalls

	' ---- the Icefall: how many of its ladders are fixed
	If HCT_POSE = 1 Then
		count = 3
	ElseIf Not HCRGame Then
		count = 3 * HCH_ATTRACT
	ElseIf HCR_Ladder Then
		count = 3
	Else
		count = HCRIce
	End If
	If count > 3 Then count = 3
	If Not HCHInit Then
		HCHIceSeen = count
	ElseIf count <> HCHIceSeen Then
		If count > HCHIceSeen And HCRGame Then HCHSurge = 1
		Debug.Print "hch.icefall ladders=" & count & " t=" & GameTime
		HCHIceSeen = count
	End If
	For n = 1 To 3
		want = (count >= n)
		If Not HCHInit Then
			HCHIceUp(n) = want : HCHIceShown(n) = -1 : HCHIceLampShown(n) = -1 : HCHIceFlash(n) = 0
			If want Then HCHIceG(n) = 1 Else HCHIceG(n) = 0
		ElseIf want <> HCHIceUp(n) Then
			HCHIceUp(n) = want
		End If
		If HCHIceUp(n) And HCHIceG(n) < 1 Then
			HCHIceG(n) = HCH_Move(HCHIceG(n), True, dt, HCH_LADDER_S, HCH_LADDER_UP_S)
			If HCHIceG(n) >= 0.8 And HCHIceFlash(n) < 0.5 And HCRGame Then HCHIceFlash(n) = 1     ' it lands: its light strikes
		ElseIf Not HCHIceUp(n) And HCHIceG(n) > 0 Then
			HCHIceG(n) = HCH_Move(HCHIceG(n), False, dt, HCH_LADDER_S, HCH_LADDER_UP_S)
		End If
		If HCH_FALL_HOLD >= 0 Then HCHIceG(n) = HCH_FALL_HOLD
		If HCHIceG(n) <> HCHIceShown(n) Then
			HCHIceShown(n) = HCHIceG(n)
			HCH_FallLadder n, HCHIceG(n)
		End If
		If HCHIceFlash(n) > 0 Then
			HCHIceFlash(n) = HCHIceFlash(n) - dt / 1.4
			If HCHIceFlash(n) < 0 Then HCHIceFlash(n) = 0
		End If
		lvl = 0
		If HCHIceG(n) >= 0.8 Then lvl = 0.16 + 0.03 * Sin(t * 1.7 + n * 2.1) + 0.84 * HCHIceFlash(n) * HCHIceFlash(n)
		If Abs(lvl - HCHIceLampShown(n)) > 0.008 Then
			HCHIceLampShown(n) = lvl
			HCH_FallLamp n, lvl
		End If
	Next
	If HCHSurge > 0 Then
		HCHSurge = HCHSurge - dt / 1.1
		If HCHSurge < 0 Then HCHSurge = 0
	End If
	lvl = 0.09 + 0.025 * Sin(t * 0.9) + 0.6 * HCHSurge * HCHSurge
	If HCT_POSE = 1 Then lvl = 0.12
	If Abs(lvl - HCHFallShown) > 0.005 Then
		HCHFallShown = lvl
		MR_FallGlow.Opacity = HCH_Op(lvl)
	End If

	' ---- the Pitches: each follows its drop target
	For n = 1 To 3
		want = True                 ' (IsDropped answers 1, not True: "Not" of it is still true)
		Select Case n
			Case 1 : If Pitch1.IsDropped Then want = False
			Case 2 : If Pitch2.IsDropped Then want = False
			Case 3 : If Pitch3.IsDropped Then want = False
		End Select
		If HCT_POSE = 1 Then want = True
		If Not HCHInit Then
			HCHPitUp(n) = want : HCHPitShown(n) = -1
			If want Then HCHPitG(n) = 1 Else HCHPitG(n) = 0
		ElseIf want <> HCHPitUp(n) Then
			HCHPitUp(n) = want
			Debug.Print "hch.pitch " & n & " stands=" & want & " t=" & GameTime
		End If
		If (want And HCHPitG(n) < 1) Or (Not want And HCHPitG(n) > 0) Then HCHPitG(n) = HCH_Move(HCHPitG(n), want, dt, 0.16, 0.1)
		If HCH_PITCH_HOLD >= 0 Then HCHPitG(n) = HCH_PITCH_HOLD
		If HCHPitG(n) <> HCHPitShown(n) Then
			HCHPitShown(n) = HCHPitG(n)
			HCH_Pitch n, HCHPitG(n)
		End If
	Next

	' ---- the ROPE targets: each coil follows its drop target down and up
	For n = 1 To 4
		want = False                ' (IsDropped answers 1, not True)
		Select Case n
			Case 1 : If Rope1.IsDropped Then want = True
			Case 2 : If Rope2.IsDropped Then want = True
			Case 3 : If Rope3.IsDropped Then want = True
			Case 4 : If Rope4.IsDropped Then want = True
		End Select
		If HCT_POSE = 1 Then want = (n = 2)
		If Not HCHInit Then
			HCHRopeGShown(n) = -1
			If want Then HCHRopeG(n) = 1 Else HCHRopeG(n) = 0
		End If
		If (want And HCHRopeG(n) < 1) Or (Not want And HCHRopeG(n) > 0) Then HCHRopeG(n) = HCH_Move(HCHRopeG(n), want, dt, 0.09, 0.18)
		If HCHRopeG(n) <> HCHRopeGShown(n) Then
			HCHRopeGShown(n) = HCHRopeG(n)
			HCH_RopeDrop n, HCHRopeG(n)
		End If
	Next
	count = 0
	For n = 1 To 4
		lit = False
		If HCT_POSE = 1 Then
			lit = (n = 2)
		ElseIf HCRGame Then
			lit = HCRRopeLit(n)
		End If
		If lit Then count = count + 1
		If Not HCHInit Then
			HCHRopeOn(n) = lit : HCHRopeLvl(n) = 0 : HCHRopeFlash(n) = 0 : HCHRopeShown(n) = -1
		ElseIf lit And Not HCHRopeOn(n) Then
			HCHRopeFlash(n) = 0.7
		End If
		HCHRopeOn(n) = lit
	Next
	If HCHInit And HCHRopeCount >= 3 And count = 0 And HCRGame Then          ' the last was hit: a rope is fixed, all four go out together
		HCHRopeFlash(1) = 1 : HCHRopeFlash(2) = 1 : HCHRopeFlash(3) = 1 : HCHRopeFlash(4) = 1
		Debug.Print "hch.rope fixed t=" & GameTime
	End If
	HCHRopeCount = count
	For n = 1 To 4
		If HCHRopeOn(n) Then
			HCHRopeLvl(n) = HCHRopeLvl(n) + (1 - HCHRopeLvl(n)) * 0.3
		Else
			HCHRopeLvl(n) = HCHRopeLvl(n) * 0.8
			If HCHRopeLvl(n) < 0.004 Then HCHRopeLvl(n) = 0
		End If
		If HCHRopeFlash(n) > 0 Then
			HCHRopeFlash(n) = HCHRopeFlash(n) - dt / 0.8
			If HCHRopeFlash(n) < 0 Then HCHRopeFlash(n) = 0
		End If
		lvl = HCHRopeLvl(n) * (0.5 + 0.06 * Sin(t * 4.1 + n * 1.9)) + HCHRopeFlash(n) * HCHRopeFlash(n)
		If HCT_POSE = 1 And n = 2 Then lvl = 0.75
		If lvl > 1 Then lvl = 1
		If Abs(lvl - HCHRopeShown(n)) > 0.01 Then
			HCHRopeShown(n) = lvl
			HCH_Rope n, lvl
		End If
	Next

	t = HCHClock

	' ---- on belay: the post at the lip
	want = HCBelayUp(0) Or HCBelayUp(1) Or (HCH_SHOW_BELAY = 1)
	If Not HCHInit Then
		HCHBelShown(2) = -1
		If want Then HCHBelG(2) = 1 Else HCHBelG(2) = 0
	End If
	If (want And HCHBelG(2) < 1) Or (Not want And HCHBelG(2) > 0) Then HCHBelG(2) = HCH_Move(HCHBelG(2), want, dt, 0.07, 0.12)
	If HCHBelG(2) <> HCHBelShown(2) Then
		HCHBelShown(2) = HCHBelG(2)
		HCH_Belay HCHBelG(2)
	End If

	' ---- the ball in the crack (M22): up in the pit on its way out of the crevasse (it lies at the way out,
	' CrevOut, 0.5 s, then is in the pit's kicker), and down when it has fallen into the pit (set down in CrevIn).
	' (While another ball lies in the pit the toy is not shown: that ball is thrown clear first.)
	lvl = 0 : show = False
	If HCHeld Is CrevOut Then
		If HCHPitAt < 0 Then HCHPitAt = GameTime
		n = GameTime - HCHPitAt - HCH_RISE_AFTER
		If n >= 0 And Not HC_PitTaken Then
			lvl = n / HCH_RISE_MS : show = True
			If lvl > 1 Then lvl = 1
		End If
	ElseIf HCHPitAt >= 0 Then
		HCHPitAt = -1                       ' the real ball is in the pit now: the toy gives way to it
	End If
	If HCHeld Is CrevIn And HCCrevVia = "pit" Then
		If HCHSinkAt < 0 Then HCHSinkAt = GameTime
		n = GameTime - HCHSinkAt
		If n < HCH_SINK_MS Then
			lvl = 1 - n / HCH_SINK_MS        ' (HCH_Riser eases its way up, so its way down falls faster and faster)
			show = True
		End If
	Else
		HCHSinkAt = -1
	End If
	If HCH_RISE_HOLD >= 0 Then lvl = HCH_RISE_HOLD : show = True
	If lvl <> HCHRiseG Or show <> HCHRiseOn Then
		If HCHInit And show <> HCHRiseOn Then Debug.Print "hch.riser shown=" & show & " t=" & GameTime
		HCHRiseG = lvl : HCHRiseOn = show
		HCH_Riser lvl, show
	End If

	' ---- (M24) the crevasse's block of ice: a blow shakes what stands round it, each thing its own way, and it settles
	n = GameTime - HCCrevShakeAt
	want = HCCrevShakeK
	If HCH_SHAKE_HOLD >= 0 Then n = HCH_SHAKE_HOLD : want = 1
	If n >= 0 And n < HCH_SHAKE_MS Then
		lvl = want * (1 - n / HCH_SHAKE_MS)
		lvl = lvl * (0.4 + 0.6 * lvl)                      ' (hard at first, then a long tremble)
		MR_CrevCap.TransX = 1.3 * lvl * Sin(n / 13)        ' the snow on the prow: a shudder
		MR_CrevCap.TransZ = 0.9 * lvl * Sin(n / 9 + 1)
		MR_CrevFringe.RotX = 8 * lvl * Sin(n / 38)         ' the icicles under the cornice: swinging from their roots
		MR_CrevFringe.RotY = 5 * lvl * Sin(n / 29 + 2)
		MR_CrevWands.RotX = 7 * lvl * Sin(n / 55)          ' the wands on the right lip: whipped
		MR_CrevWands.RotY = 6 * lvl * Sin(n / 47 + 1)
		HCHShaking = True
	ElseIf HCHShaking Then
		HCHShaking = False
		MR_CrevCap.TransX = 0 : MR_CrevCap.TransZ = 0
		MR_CrevFringe.RotX = 0 : MR_CrevFringe.RotY = 0
		MR_CrevWands.RotX = 0 : MR_CrevWands.RotY = 0
	End If
	' the block itself: knocked back in its seat and tipped a little, shivering, home again in a third of a second
	lvl = 0
	If n >= 0 And n < 330 Then lvl = want * (1 - n / 330)
	If lvl <> HCHPress Then
		HCHPress = lvl
		MR_CrevBlock.TransY = -1.5 * lvl * lvl
		MR_CrevBlock.TransX = 0.5 * lvl * Sin(n / 7)
		MR_CrevBlock.RotX = 1.6 * lvl * lvl
	End If
	' the light in it: struck and fading in 0.7 s; while the search party is out it breathes (the search's shot)
	lvl = 0
	If HCRSearch Then lvl = 0.22 + 0.16 * Sin(t * 3.4)
	If n >= 0 And n < 700 Then lvl = lvl + (0.3 + 0.35 * want) * (1 - n / 700)
	If HCT_POSE = 1 Then lvl = 0.25
	If lvl > 1 Then lvl = 1
	If Abs(lvl - HCHTgtGlow) > 0.004 Then
		HCHTgtGlow = lvl
		MR_CrevBlockGlow.Opacity = HCH_Op(lvl)
		MR_CrevBlock.BlendDisableLighting = 0.34 + 0.4 * lvl
	End If
	' the spindrift off the cornice: up in a tenth of a second, let down 26 and thinning over the rest of a second
	lvl = 0
	If n >= 0 And n < 1000 Then
		If n < 110 Then lvl = n / 110 Else lvl = 1 - (n - 110) / 890
		lvl = 0.34 * want * lvl
		MR_CrevPuff.TransZ = -26 * n / 1000
	End If
	If Abs(lvl - HCHPuff) > 0.003 Then
		HCHPuff = lvl
		MR_CrevPuff.Opacity = HCH_Op(lvl)
	End If
	HCHInit = True
End Sub
'*******************************************
'	ZHCK: The Mountain Remembers: the cabinet's inner walls, as the walls of the valley (models: tools/cabinet.py)
'*******************************************
' The kit's black side blades are gone: each side of the cabinet is a wall of the valley the expedition climbs, near
' rock and ice in relief standing on the table's side wall, the far ranges and the sky behind it, and a sky at the
' back (MR_CabWallL/R, MR_CabBack: still, drawn once). This file owns what moves on them:
'   MR_CabGlowL/R          added light over a whole wall: the Storm's lightning (picture MR_CabinetB) or the
'                          alpenglow (MR_CabinetA); the picture is changed to suit, and the layer is hidden at rest
'   MR_CabGlowBack         the same on the back sky: its own picture, tinted blue-white or gold
'   MR_CabShadeL1-7/R1-7   a cloud's shadow, handed from pane to pane down a wall (alpha, not added light): seven
'                          panes a wall, 446 long, 223 apart, the first starting at 372 along the wall (cabinet.py)
' Nothing calls in here. It runs on the timer of Wall3 (the table's right side wall, stood down by
' cabinet.manifest.json, which turns that timer on at 20 ms; the wall still stops the ball) and reads, never writes:
'   HCSFullShown, HCSCoreShown   hc_storm.vbs: the stroke being drawn, 0 to 1 (its first stroke, its restrikes)
'   HCSBolt                      hc_storm.vbs: 7 is the stroke up the ridge onto the mast (further off, weaker)
'   HCRGame, HCRStage, HCRDescent, HCRFromSummit   hc_rules.vbs: on the summit (stage 4), and the way down from it
'   HCWindOn, HCFPopAt           hc_game.vbs, hc_fx.vbs: a weather window; the last bumper hit (the Storm is live)
'   HCT_POSE                     hc_fx.vbs: 1 holds the alpenglow and a cloud's shadow on each wall, for a capture
' HCK_LOOK (here) holds one state for a capture: 0 follows the game, 1 the lightning at full, 2 the alpenglow at
' full, 3 a cloud's shadow on each wall and nothing added.
' Added light is (Opacity / 100) squared, so a level is set as 100 * Sqr(level). The shadows are plain alpha.
' One statement an object (the Mac's VPX 10.8.0): no arrays of objects.
Const HCK_LOOK = 0
Const HCK_FLASH = 0.45        ' a full stroke's light on the walls (the pictures fall away with distance from the Storm)
Const HCK_GLOW = 0.85         ' the alpenglow at its height, on the summit
Const HCK_SHADE = 0.4         ' a cloud's shadow at its darkest
Const HCK_S0 = 372
Const HCK_D = 223
Const HCK_SL = 2156

Dim HCKLast, HCKGlow, HCKFlashShown, HCKGlowShown, HCKPic, HCKCover, HCKVis
Dim HCKShown(14)
Dim HCKP1, HCKP2, HCKP3, HCKP4, HCKA1, HCKA2, HCKA3, HCKA4     ' four clouds: two a wall, where and how thick
HCKLast = 0 : HCKGlow = 0 : HCKFlashShown = 0 : HCKGlowShown = 0 : HCKPic = 0 : HCKCover = 1 : HCKVis = False
HCKP1 = 700 : HCKP2 = -300 : HCKP3 = 1500 : HCKP4 = 300
HCKA1 = 0.9 : HCKA2 = 0.7 : HCKA3 = 0.8 : HCKA4 = 1

Sub Wall3_Timer
	HCK_Tick
End Sub

Sub HCK_Tick
	Dim dt, tnow, flash, target, speed, cover, k, c, lv, gl, mode
	tnow = GameTime
	dt = (tnow - HCKLast) / 1000
	HCKLast = tnow
	If dt < 0 Or dt > 0.2 Then dt = 0.02
	mode = HCK_LOOK
	If mode = 0 And HCT_POSE = 1 Then mode = 4

	' ---- the lightning: the walls light with the Storm's own strokes, as they are drawn
	flash = 0
	If mode = 0 Then
		flash = HCSFullShown
		If 0.75 * HCSCoreShown > flash Then flash = 0.75 * HCSCoreShown
		If HCSBolt = 7 Then flash = 0.55 * flash
		flash = HCK_FLASH * flash
	ElseIf mode = 1 Then
		flash = HCK_FLASH
	End If

	' ---- the alpenglow: on the summit the high snow turns gold, and stays so on the way down; with no game on it
	' comes and goes slowly, an evening's light, once a minute
	target = 0
	If mode = 0 Then
		If HCRGame Then
			If HCRStage = 4 Then
				target = 1
			ElseIf HCRDescent And HCRFromSummit Then
				target = 0.7
			End If
		Else
			lv = Sin(6.2832 * tnow / 60000)
			If lv > 0 Then target = 0.55 * lv * Sqr(lv)
		End If
	ElseIf mode = 2 Then
		target = 1
	ElseIf mode = 4 Then
		target = 0.6
	End If
	If mode = 0 Then
		If HCKGlow < target Then
			HCKGlow = HCKGlow + 0.5 * dt
			If HCKGlow > target Then HCKGlow = target
		ElseIf HCKGlow > target Then
			HCKGlow = HCKGlow - 0.2 * dt
			If HCKGlow < target Then HCKGlow = target
		End If
	Else
		HCKGlow = target
	End If
	gl = HCK_GLOW * HCKGlow

	' ---- one layer of added light a wall: lightning over the alpenglow while a stroke lasts
	If flash > 0.004 Then
		If HCKPic <> 2 Then
			HCKPic = 2
			MR_CabGlowL.Image = "MR_CabinetB"
			MR_CabGlowR.Image = "MR_CabinetB"
			MR_CabGlowBack.Color = RGB(190, 212, 255)
		End If
		If Abs(flash - HCKFlashShown) > 0.004 Then
			HCKFlashShown = flash
			MR_CabGlowL.Opacity = 100 * Sqr(flash)
			MR_CabGlowR.Opacity = 100 * Sqr(flash)
			MR_CabGlowBack.Opacity = 100 * Sqr(0.8 * flash)
		End If
		HCKGlowShown = -1
	ElseIf gl > 0.004 Then
		If HCKPic <> 1 Then
			HCKPic = 1
			MR_CabGlowL.Image = "MR_CabinetA"
			MR_CabGlowR.Image = "MR_CabinetA"
			MR_CabGlowBack.Color = RGB(255, 150, 85)
		End If
		If Abs(gl - HCKGlowShown) > 0.004 Then
			HCKGlowShown = gl
			MR_CabGlowL.Opacity = 100 * Sqr(gl)
			MR_CabGlowR.Opacity = 100 * Sqr(gl)
			MR_CabGlowBack.Opacity = 100 * Sqr(gl)
		End If
		HCKFlashShown = 0
	ElseIf HCKPic <> 0 Then
		HCKPic = 0 : HCKFlashShown = 0 : HCKGlowShown = 0
		MR_CabGlowL.Opacity = 0
		MR_CabGlowR.Opacity = 0
		MR_CabGlowBack.Opacity = 0
	End If
	If (HCKPic <> 0) <> HCKVis Then
		HCKVis = (HCKPic <> 0)
		MR_CabGlowL.Visible = HCKVis
		MR_CabGlowR.Visible = HCKVis
		MR_CabGlowBack.Visible = HCKVis
	End If

	' ---- the clouds' shadows drift down the valley toward the player: faster while the Storm is live, thin and
	' slow in a weather window
	speed = 24 : cover = 1
	If mode = 0 Then
		If Not HCWindOn Then
			speed = 12 : cover = 0.45
		ElseIf tnow - HCFPopAt < 2500 Then
			speed = 48 : cover = 1.15
		End If
		HCKCover = HCKCover + (cover - HCKCover) * dt / 2
		HCKP1 = HCKP1 + speed * dt : HCKP2 = HCKP2 + speed * 1.15 * dt
		HCKP3 = HCKP3 + speed * 0.9 * dt : HCKP4 = HCKP4 + speed * 1.05 * dt
		If HCKP1 > HCK_SL + HCK_D Then HCKP1 = HCK_S0 - HCK_D - 900 * Rnd : HCKA1 = 0.55 + 0.45 * Rnd
		If HCKP2 > HCK_SL + HCK_D Then HCKP2 = HCK_S0 - HCK_D - 900 * Rnd : HCKA2 = 0.55 + 0.45 * Rnd
		If HCKP3 > HCK_SL + HCK_D Then HCKP3 = HCK_S0 - HCK_D - 900 * Rnd : HCKA3 = 0.55 + 0.45 * Rnd
		If HCKP4 > HCK_SL + HCK_D Then HCKP4 = HCK_S0 - HCK_D - 900 * Rnd : HCKA4 = 0.55 + 0.45 * Rnd
	Else
		HCKCover = 1
		HCKP1 = 1040 : HCKA1 = 1 : HCKP2 = -2000
		HCKP3 = 1480 : HCKA3 = 1 : HCKP4 = -2000
		If mode = 1 Or mode = 2 Then HCKCover = 0
	End If
	For k = 1 To 7
		c = HCK_S0 + HCK_D * k
		lv = HCK_Over(HCKP1, c) * HCKA1 + HCK_Over(HCKP2, c) * HCKA2
		HCK_Pane k, HCK_SHADE * HCKCover * lv
		lv = HCK_Over(HCKP3, c) * HCKA3 + HCK_Over(HCKP4, c) * HCKA4
		HCK_Pane 7 + k, HCK_SHADE * HCKCover * lv
	Next
End Sub

' How much of a cloud at p lies over the pane centred at c: the panes' own windows, so that two neighbours add to one
Function HCK_Over(p, c)
	Dim d
	d = Abs(p - c) / HCK_D
	If d >= 1 Then
		HCK_Over = 0
	Else
		HCK_Over = Cos(1.5708 * d) ^ 2
	End If
End Function

Sub HCK_Pane(n, lv)
	Dim o, v
	If lv > 1 Then lv = 1
	If Abs(lv - HCKShown(n)) < 0.004 Then Exit Sub
	HCKShown(n) = lv
	o = 100 * lv : v = (lv > 0.004)
	Select Case n
		Case 1 : MR_CabShadeL1.Opacity = o : MR_CabShadeL1.Visible = v
		Case 2 : MR_CabShadeL2.Opacity = o : MR_CabShadeL2.Visible = v
		Case 3 : MR_CabShadeL3.Opacity = o : MR_CabShadeL3.Visible = v
		Case 4 : MR_CabShadeL4.Opacity = o : MR_CabShadeL4.Visible = v
		Case 5 : MR_CabShadeL5.Opacity = o : MR_CabShadeL5.Visible = v
		Case 6 : MR_CabShadeL6.Opacity = o : MR_CabShadeL6.Visible = v
		Case 7 : MR_CabShadeL7.Opacity = o : MR_CabShadeL7.Visible = v
		Case 8 : MR_CabShadeR1.Opacity = o : MR_CabShadeR1.Visible = v
		Case 9 : MR_CabShadeR2.Opacity = o : MR_CabShadeR2.Visible = v
		Case 10 : MR_CabShadeR3.Opacity = o : MR_CabShadeR3.Visible = v
		Case 11 : MR_CabShadeR4.Opacity = o : MR_CabShadeR4.Visible = v
		Case 12 : MR_CabShadeR5.Opacity = o : MR_CabShadeR5.Visible = v
		Case 13 : MR_CabShadeR6.Opacity = o : MR_CabShadeR6.Visible = v
		Case 14 : MR_CabShadeR7.Opacity = o : MR_CabShadeR7.Visible = v
	End Select
End Sub
'---------------------------------------- the lower set's moving parts (tools/lower.py)
' The belay gates (M14): each leaf, MR_LowGateL/R, is drawn shut on its hinge and turns with its flipper, BelayGateL/R
' (layout_hc.py: not drawn; their timer runs every 10 ms from the table). The buttons swing the flippers (HC_BelaySet).
' Each sill, MR_LowSillL/R, sinks under the playfield while its wall (BelaySillL/R) is down and rises when it is up.
' The bats (M23): MR_LowBatL/R, each drawn on its pivot pointing up the table, turn with the kit's flippers (LeftFlipper,
' RightFlipper: not drawn; read here from the belay gates' timer, every 10 ms). The kit's own bats stand down.
LFLogo.Visible = False
RFLogo.Visible = False
MR_LowBatL.RotZ = LeftFlipper.StartAngle
MR_LowBatR.RotZ = RightFlipper.StartAngle
Dim MRLowSillZ(1)
MRLowSillZ(0) = 0 : MRLowSillZ(1) = 0

Sub BelayGateL_Timer
	MR_LowGateL.RotZ = BelayGateL.CurrentAngle
	MR_LowGateR.RotZ = BelayGateR.CurrentAngle
	MR_LowBatL.RotZ = LeftFlipper.CurrentAngle
	MR_LowBatR.RotZ = RightFlipper.CurrentAngle
	If BelaySillL.IsDropped Then MRLowSillZ(0) = MRLowSillZ(0) - 8 Else MRLowSillZ(0) = MRLowSillZ(0) + 5
	If BelaySillR.IsDropped Then MRLowSillZ(1) = MRLowSillZ(1) - 8 Else MRLowSillZ(1) = MRLowSillZ(1) + 5
	If MRLowSillZ(0) < -54 Then MRLowSillZ(0) = -54
	If MRLowSillZ(0) > 0 Then MRLowSillZ(0) = 0
	If MRLowSillZ(1) < -54 Then MRLowSillZ(1) = -54
	If MRLowSillZ(1) > 0 Then MRLowSillZ(1) = 0
	MR_LowSillL.TransZ = MRLowSillZ(0)
	MR_LowSillR.TransZ = MRLowSillZ(1)
End Sub
'*******************************************
'	ZHCV: The Mountain Remembers: the crevasse's lower level, as it looks (models: tools/crevasse.py)
'*******************************************
' This file owns what is seen of the crevasse under the playfield: the ice axe that is its bat, the light in its
' depth, the climber's rope and lamp. Its clock is the bat's own timer (CrevFlipper_Timer, every 10 ms).
' It reads the game's state and never writes it: CrevFlipper.CurrentAngle; CrevPlug.IsDropped (the plug of snow at
' the crack's top has given way); HCCrevFlipAt (the bat's last swing),
' HCCrevHaulAt (a rope took the ball at the bottom; -100000 again once that ball is in the mouth), HCCrevOuts (out by
' the bat or hauled: with no haul on, a rise is a ball struck out), HCCrevLosts (a ball gone, no rope), HCRSearch
' (the search party is out), HCT_POSE (1: the capture pose); and the balls themselves (GetBalls: one below z -30 is
' in the crevasse). One statement an object: the Mac's VPX 10.8.0 is fragile with arrays of objects.
'
' What is shown (crevasse.py names the parts):
'   The bat           MR_CvAxe turns with CrevFlipper (which is not drawn).
'   The plug          MR_CvPlug, the block of snow wedged across the crack's top (CrevPlug, a wall that drops). When
'                     it gives way (CrevPlug.IsDropped) it falls, as a thing falls, into the depth under the floor,
'                     out of sight in a fifth of a second: that is what the player times his swing by. When the
'                     game stands it again (the ball is out, or at the bottom) it comes up out of the depth in
'                     half a second.
'   The depth         The owner's picture is a slot whose colour is its depth's, not a glow: so little is lit.
'                     MR_CvBlue lifts the blue of the lower walls a little while a ball is down there, breathes
'                     slowly, and goes out for a few seconds when a ball is lost.
'   Out by the bat    MR_CvStrike1-5: a pale strike up the crack from the bat to the dark at its top, 150 ms end to
'                     end, as the struck ball flies (seen flying up after a swing; or, failing that, when it is
'                     counted out).
'   A haul            MR_CvLine, the tail of the climber's second rope down the wall, is drawn up taut and shivers
'                     while a rope has the ball (HCCrevHaulAt), and settles after.
'   The search party  The climber's lamp is lit (MR_CvLamp) and its light wanders over the wall below him, up the
'                     crack and down it (MR_CvTorch1, MR_CvTorch2), while HCRSearch.
'   A blow above      (M24) When the block of ice at the crevasse's head is struck (HCCrevShakeAt, its strength HCCrevShakeK:
'                     hc_game.vbs) the climber swings on his ropes along the crack and comes to rest in two and a
'                     half seconds (MR_CvClimber; MR_CvRopes and MR_CvLine go half as far: their upper ends are
'                     staked), and the plug of snow, while it stands, shifts in its seat (MR_CvPlug).
'   (The mouth on the playfield, MR_CvMouth, is gone with the hole itself: M24.)
' Nothing appears or vanishes: lights only brighten and fade.

Const HCV_BLUE_REST = 0.03     ' the lift of blue with no ball in the crevasse (0 to 1: added light)
Const HCV_BLUE_BALL = 0.12     ' with a ball down there
Const HCV_STRIKE_MAX = 0.45    ' the strike up the crack at its brightest
Const HCV_TORCH = 0.4          ' the search party's lamp on the wall under him
Const HCV_POSE = -1            ' captures: -1 follows HCT_POSE; 0 the table at rest; 1 every light held lit
Const HCV_LINE_UP = 3.2        ' how far the rope's tail is drawn up at a haul
Const HCV_PLUG_FALL = 126      ' how far the plug falls to be out of sight under the crack's floor (crevasse.py prints it)
Const HCV_PLUG_G = 6000        ' and how fast it gathers way (units a second, a second)

Const HCV_SWING_MS = 2500      ' (M24) how long the climber swings after a blow on the block of ice at the crevasse's head
Const HCV_SWING_HOLD = -1      ' captures: ms after a full blow to hold the swing at (-1: follow the game)

Dim HCVLast, HCVBlue, HCVOuts, HCVLosts, HCVStrikeAt, HCVLostAt, HCVBallIn, HCVScanN, HCVLineZ, HCVHaulOff, HCVTorch
HCVLast = -1 : HCVBlue = 0 : HCVOuts = 0 : HCVLosts = 0 : HCVStrikeAt = -100000 : HCVLostAt = -100000
HCVBallIn = False : HCVScanN = 0 : HCVLineZ = 0 : HCVHaulOff = -100000 : HCVTorch = 0
Dim HCVPlugZ, HCVPlugV : HCVPlugZ = 0 : HCVPlugV = 0
Dim HCVSwinging, HCVSwingY : HCVSwinging = False : HCVSwingY = 0
Dim HCVStr(5)
HCVStr(1) = -1 : HCVStr(2) = -1 : HCVStr(3) = -1 : HCVStr(4) = -1 : HCVStr(5) = -1

' added light: its strength is (Opacity / 100) squared
Function HCV_Op(level)
	If level <= 0 Then
		HCV_Op = 0
	ElseIf level >= 1 Then
		HCV_Op = 100
	Else
		HCV_Op = 100 * Sqr(level)
	End If
End Function

' one length of the strike (1 at the bat to 5 in the dark at the crack's top)
Sub HCV_StrikeSet(n, level)
	If Abs(HCVStr(n) - level) < 0.004 Then Exit Sub
	HCVStr(n) = level
	Select Case n
		Case 1 : MR_CvStrike1.Opacity = HCV_Op(level)
		Case 2 : MR_CvStrike2.Opacity = HCV_Op(level)
		Case 3 : MR_CvStrike3.Opacity = HCV_Op(level)
		Case 4 : MR_CvStrike4.Opacity = HCV_Op(level)
		Case 5 : MR_CvStrike5.Opacity = HCV_Op(level)
	End Select
End Sub

' is a ball in the crevasse? And one seen flying up the crack just after a swing starts the strike.
Function HCV_Scan(t)
	Dim i, balls, b
	HCV_Scan = False
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.z < -30 Then
			HCV_Scan = True
			If b.VelY < -7 And t - HCCrevFlipAt < 450 And t - HCVStrikeAt > 900 And HCCrevHaulAt < 0 Then HCVStrikeAt = t
		End If
	Next
End Function

Sub CrevFlipper_Timer
	Dim t, dt, pose, want, n, e, a, lvl, w
	MR_CvAxe.RotZ = CrevFlipper.CurrentAngle
	t = GameTime
	If HCVLast < 0 Then
		HCVLast = t : HCVOuts = HCCrevOuts : HCVLosts = HCCrevLosts
	End If
	dt = (t - HCVLast) / 1000 : HCVLast = t
	If dt > 0.1 Then dt = 0.1
	pose = (HCT_POSE = 1)
	If HCV_POSE = 0 Then pose = False
	If HCV_POSE = 1 Then pose = True

	' the plug: gone the moment it gives way, back when the game stands it
	If CrevPlug.IsDropped And Not pose Then
		HCVPlugV = HCVPlugV + HCV_PLUG_G * dt
		HCVPlugZ = HCVPlugZ - HCVPlugV * dt
		If HCVPlugZ < -HCV_PLUG_FALL Then HCVPlugZ = -HCV_PLUG_FALL
	Else
		HCVPlugV = 0
		HCVPlugZ = HCVPlugZ + 2 * HCV_PLUG_FALL * dt
		If HCVPlugZ > 0 Then HCVPlugZ = 0
	End If
	MR_CvPlug.TransZ = HCVPlugZ

	' (M24) a blow on the block of ice above: the climber swings on his ropes, the standing plug shifts in its seat
	n = t - HCCrevShakeAt
	w = HCCrevShakeK
	If HCV_SWING_HOLD >= 0 Then n = HCV_SWING_HOLD : w = 1
	If n >= 0 And n < HCV_SWING_MS Then
		lvl = w * (1 - n / HCV_SWING_MS)
		lvl = lvl * lvl
		a = 3.2 * lvl * Sin(n / 140)                       ' along the crack (it leans 21 degrees from the table's length)
		MR_CvClimber.TransY = a * 0.93 : MR_CvClimber.TransX = -a * 0.36
		MR_CvRopes.TransY = a * 0.47 : MR_CvRopes.TransX = -a * 0.18
		HCVSwingY = a * 0.47
		If HCVPlugZ = 0 And n < 700 Then MR_CvPlug.TransX = 0.8 * w * (1 - n / 700) * Sin(n / 11) Else MR_CvPlug.TransX = 0
		HCVSwinging = True
	ElseIf HCVSwinging Then
		HCVSwinging = False
		MR_CvClimber.TransY = 0 : MR_CvClimber.TransX = 0
		MR_CvRopes.TransY = 0 : MR_CvRopes.TransX = 0
		MR_CvPlug.TransX = 0
		HCVSwingY = 0
	End If

	HCVScanN = HCVScanN + 1
	If HCVScanN >= 2 Then
		HCVScanN = 0
		HCVBallIn = HCV_Scan(t)
	End If
	' counted out with no haul on: struck out by the bat (the strike, if the ball was not seen flying)
	If HCCrevOuts <> HCVOuts Then
		If HCCrevOuts > HCVOuts And HCCrevHaulAt < 0 And t - HCVStrikeAt > 900 Then HCVStrikeAt = t
		HCVOuts = HCCrevOuts
	End If
	If HCCrevLosts <> HCVLosts Then
		If HCCrevLosts > HCVLosts Then HCVLostAt = t
		HCVLosts = HCCrevLosts
	End If

	' the depth's blue: a little with a ball down there, a slow breath, out for a while when a ball is lost
	want = HCV_BLUE_REST * (0.8 + 0.2 * Sin(t / 1100))
	If HCVBallIn Then want = HCV_BLUE_BALL
	If t - HCVLostAt < 2600 Then want = 0
	If t - HCVStrikeAt < 700 Then want = want + 0.15 * (1 - (t - HCVStrikeAt) / 700)
	If pose Then want = HCV_BLUE_BALL
	If want > HCVBlue Then
		HCVBlue = HCVBlue + 2.2 * dt
		If HCVBlue > want Then HCVBlue = want
	Else
		HCVBlue = HCVBlue - 0.5 * dt
		If HCVBlue < want Then HCVBlue = want
	End If
	MR_CvBlue.Opacity = HCV_Op(HCVBlue)

	' the strike: each length comes up in 40 ms as the one before it peaks, and fades in 300
	e = t - HCVStrikeAt
	For n = 1 To 5
		lvl = 0
		a = e - (n - 1) * 30
		If e < 1000 And a >= 0 Then
			If a < 40 Then lvl = a / 40 Else lvl = 1 - (a - 40) / 300
			If lvl < 0 Then lvl = 0
		End If
		If pose Then lvl = 0.12
		HCV_StrikeSet n, HCV_STRIKE_MAX * lvl
	Next

	' the rope's tail: drawn up and shivering while a rope has the ball, settling after
	If HCCrevHaulAt > 0 Then
		HCVHaulOff = t
		HCVLineZ = HCVLineZ + 40 * dt
		If HCVLineZ > HCV_LINE_UP Then HCVLineZ = HCV_LINE_UP
	Else
		HCVLineZ = HCVLineZ - 5 * dt
		If HCVLineZ < 0 Then HCVLineZ = 0
	End If
	w = 0
	If t - HCVHaulOff < 900 Then w = 1 - (t - HCVHaulOff) / 900
	MR_CvLine.TransZ = HCVLineZ
	MR_CvLine.TransX = 0.7 * w * Sin(t / 21)
	MR_CvLine.TransY = 0.5 * w * Sin(t / 17 + 1) + HCVSwingY

	' the search party's lamp
	If HCRSearch Or pose Then want = 1 Else want = 0
	If want > HCVTorch Then
		HCVTorch = HCVTorch + 2 * dt
		If HCVTorch > 1 Then HCVTorch = 1
	Else
		HCVTorch = HCVTorch - 1.2 * dt
		If HCVTorch < 0 Then HCVTorch = 0
	End If
	a = 0.5 + 0.5 * Sin(t / 1300)
	If pose Then a = 0.75
	MR_CvTorch1.Opacity = HCV_Op(HCV_TORCH * HCVTorch * a)
	MR_CvTorch2.Opacity = HCV_Op(HCV_TORCH * HCVTorch * (1 - a))
	MR_CvLamp.Opacity = HCV_Op(HCVTorch * (0.85 + 0.15 * Sin(t / 90)))
End Sub

'*******************************************
'	ZHSM: The Mountain Remembers: the summit climb, as it looks (models: tools/summit.py)
'*******************************************
' This file owns the light and the show of the summit climb (M23): the lamps under the snow along the ridge and in
' the gully, the lantern on the ledge by the Shoulder, the sunrise on the top, the spindrift.
' (The summit's pole, its pennant and the roped party are the camps': tools/camps.py, hc_camps.vbs.)
' Its clock is the table's HCSummitTimer (layout_hc.py: 10 ms, always on): Sub HCSummitTimer_Timer below calls
' HCSM_Tick, which works every 20 ms. (Named HCSM_, not HCS_: hc_storm.vbs already has a Sub HCS_Tick.)
' It reads (never writes) the game's state: HCHeld (Is Ridge: a ball on the Shoulder; Is Summit: on the top),
' HCRidgeGo, HCRidgeUpAt, HCRidgeDown, HCRGame, HCRStage, HCRDescent, HCT_POSE, and the balls on the climb (GetBalls,
' from this routine only: never ActiveBall).
'
' Nothing appears or vanishes: every change is a lamp's light, or snow carried by the wind.
'   calm            the lamps barely glow; the lantern burns; a little spindrift blows off the top
'   the attempt     (HCRStage = 3) a slow wave of light climbs the gully and the ridge: the way is lit
'   on the Shoulder (HCHeld Is Ridge And HCRidgeGo) the build-up: the ridge's lamps chase toward the top, faster and
'                   brighter the longer the ball waits; the lantern swells; the top begins to glow, first light
'                   shows behind it
'   going up        the lamps go with the ball: full where it is, a fading tail behind it
'   on the top      (HCHeld Is Summit, with HCRStage = 4 or no game on) the big moment: sunrise gold on the summit's
'                   snow, first light behind the top, a halo round the ball, spindrift lit gold, a gust of it,
'                   every lamp lit. (The pennant runs up its pole in hc_camps.vbs.) When the ball leaves it all fades, in
'                   seconds, to an afterglow that stays while the summit is held.
' --const HCT_POSE=1 (a capture) holds the top's celebration.

Const HCSM_POSE = -1           ' captures: 1 holds the celebration, 0 the calm table (-1: follow HCT_POSE and the game)
Const HCSM_LOG = 1             ' 1: Debug.Print each change of state ("hcsm.state=")
' How strong the added light may be at its fullest (1 = all the model has).
Const HCSM_MAX_GOLD = 0.8          ' the sunrise on the summit's snow
Const HCSM_MAX_HALO = 0.55         ' the halo behind a ball on the top
Const HCSM_MAX_LAMP = 0.9          ' the lamps under the snow
Const HCSM_ALONE = 0           ' captures only: 1 stands the massif's body down, to see the climb's own parts (never in a table that is played)
If HCSM_ALONE = 1 Then MR_Massif.Visible = False

' ---- written by tools/summit.py: do not edit between these lines
Const HCSM_N = 8                 ' pairs of lamps along the ridge
Const HCSM_SX = 294.48 : Const HCSM_SY = 225.94        ' the Shoulder
Const HCSM_RX = 0.99679 : Const HCSM_RY = -0.08010     ' along the ridge, toward the top
Const HCSM_A = 18.00 : Const HCSM_LEN = 148.07       ' the ridge ramp: where it starts from the Shoulder, its length
Const HCSM_L0 = 42.00 : Const HCSM_L1 = 130.07       ' the first and last pair, from the Shoulder along the ridge
Const HCSM_TOP = 174.07                 ' the top, from the Shoulder
Const HCSM_WX = 0.8535 : Const HCSM_WY = -0.4962 : Const HCSM_WZ = 0.1588       ' the wind the spindrift rides
' ---- end of what tools/summit.py writes

Dim HCSMLast, HCSMState, HCSMSince, HCSMPhase, HCSMCel, HCSMGold, HCSMLan, HCSMPos, HCSMDawn
HCSMLast = -1 : HCSMState = -1 : HCSMSince = 0 : HCSMPhase = 0 : HCSMCel = 0 : HCSMGold = 0 : HCSMLan = 0 : HCSMPos = -1 : HCSMDawn = 0
Dim HCSMLamp(8), HCSMGul(3)
HCSMLamp(1) = 0 : HCSMLamp(2) = 0 : HCSMLamp(3) = 0 : HCSMLamp(4) = 0 : HCSMLamp(5) = 0 : HCSMLamp(6) = 0 : HCSMLamp(7) = 0 : HCSMLamp(8) = 0
HCSMGul(1) = 0 : HCSMGul(2) = 0 : HCSMGul(3) = 0

Sub HCSummitTimer_Timer
	HCSM_Tick
End Sub

' an additive toy's Opacity for a light level 0 to 1 (its strength is (Opacity / 100) squared)
Function HCSM_Op(lv)
	If lv <= 0 Then
		HCSM_Op = 0
	ElseIf lv >= 1 Then
		HCSM_Op = 100
	Else
		HCSM_Op = 100 * Sqr(lv)
	End If
End Function

' a level moved toward its goal: quickly up, slowly down
Function HCSM_Ease(ByVal have, ByVal want, ByVal dt, ByVal up, ByVal down)
	If want > have Then
		have = have + dt * up
		If have > want Then have = want
	Else
		have = have - dt * down
		If have < want Then have = want
	End If
	HCSM_Ease = have
End Function

Sub HCSM_Lamp(k, lv)
	Select Case k
		Case 1 : MR_SmtLamp1.Opacity = HCSM_Op(lv)
		Case 2 : MR_SmtLamp2.Opacity = HCSM_Op(lv)
		Case 3 : MR_SmtLamp3.Opacity = HCSM_Op(lv)
		Case 4 : MR_SmtLamp4.Opacity = HCSM_Op(lv)
		Case 5 : MR_SmtLamp5.Opacity = HCSM_Op(lv)
		Case 6 : MR_SmtLamp6.Opacity = HCSM_Op(lv)
		Case 7 : MR_SmtLamp7.Opacity = HCSM_Op(lv)
		Case 8 : MR_SmtLamp8.Opacity = HCSM_Op(lv)
	End Select
End Sub

Sub HCSM_Gully(k, lv)
	Select Case k
		Case 1 : MR_SmtGully1.Opacity = HCSM_Op(lv)
		Case 2 : MR_SmtGully2.Opacity = HCSM_Op(lv)
		Case 3 : MR_SmtGully3.Opacity = HCSM_Op(lv)
	End Select
End Sub

' a veil of spindrift (1 to 3) at ph of its way downwind (0 to 1), amp bright at its middle
Sub HCSM_Plume(k, ph, amp)
	Dim s, d, o
	s = Sin(3.14159265 * ph)
	d = 40 * ph - 8
	o = HCSM_Op(amp * s * s)
	Select Case k
		Case 1 : MR_SmtPlume1.TransX = HCSM_WX * d : MR_SmtPlume1.TransY = HCSM_WY * d : MR_SmtPlume1.TransZ = HCSM_WZ * d : MR_SmtPlume1.Opacity = o
		Case 2 : MR_SmtPlume2.TransX = HCSM_WX * d : MR_SmtPlume2.TransY = HCSM_WY * d : MR_SmtPlume2.TransZ = HCSM_WZ * d : MR_SmtPlume2.Opacity = o
		Case 3 : MR_SmtPlume3.TransX = HCSM_WX * d : MR_SmtPlume3.TransY = HCSM_WY * d : MR_SmtPlume3.TransZ = HCSM_WZ * d : MR_SmtPlume3.Opacity = o
	End Select
End Sub

' a veil of gold spindrift (1, 2) at ph of its way downwind
Sub HCSM_Drift(k, ph, amp)
	Dim s, d, o
	s = Sin(3.14159265 * ph)
	d = 36 * ph - 10
	o = HCSM_Op(amp * s * s)
	If k = 1 Then
		MR_SmtDriftA.TransX = HCSM_WX * d : MR_SmtDriftA.TransY = HCSM_WY * d : MR_SmtDriftA.TransZ = HCSM_WZ * d : MR_SmtDriftA.Opacity = o
	Else
		MR_SmtDriftB.TransX = HCSM_WX * d : MR_SmtDriftB.TransY = HCSM_WY * d : MR_SmtDriftB.TransZ = HCSM_WZ * d : MR_SmtDriftB.Opacity = o
	End If
End Sub

' the ball on the ridge: how far along it from the Shoulder (VPU), or -1 when there is none
Function HCSM_BallAt()
	Dim balls, i, b
	HCSM_BallAt = -1
	balls = GetBalls
	For i = 0 To UBound(balls)
		Set b = balls(i)
		If b.z > 120 And b.x > 250 And b.x < 510 And b.y > 170 And b.y < 300 Then
			HCSM_BallAt = (b.x - HCSM_SX) * HCSM_RX + (b.y - HCSM_SY) * HCSM_RY
		End If
	Next
End Function

Sub HCSM_Tick
	Dim t, dt, pose, st, k, lv, at, head, w, celWant, goldWant, lanWant, floorG, base, amp, ph, sp, d
	t = GameTime
	If HCSMLast < 0 Then HCSMLast = t - 20
	If t - HCSMLast < 18 Then Exit Sub
	dt = (t - HCSMLast) / 1000 : HCSMLast = t
	If dt > 0.1 Then dt = 0.1
	pose = (HCT_POSE = 1)
	If HCSM_POSE = 0 Then pose = False
	If HCSM_POSE = 1 Then pose = True

	' ---- what is going on: 0 calm, 1 the attempt is on, 2 a ball waits on the Shoulder to go up, 3 it is on its way
	' up, 4 it is on the top, 5 it is coming down
	st = 0
	If HCRGame Then
		If HCRStage = 3 And Not HCRDescent Then st = 1
	End If
	If HCRidgeDown Then st = 5
	If t - HCRidgeUpAt < 2500 Then st = 3
	If HCHeld Is Ridge Then
		' (back on the Shoulder: about to go up, again if it fell short; or caught on its way down)
		If HCRidgeGo Then
			st = 2
		ElseIf st = 3 Then
			st = 0
		End If
	End If
	If HCHeld Is Summit Then st = 4
	If pose Then st = 4
	If st <> HCSMState Then
		If HCSM_LOG = 1 Then Debug.Print "hcsm.state=" & st & " from=" & HCSMState & " stage=" & HCRStage & " t=" & t
		HCSMState = st : HCSMSince = 0
	End If
	HCSMSince = HCSMSince + dt

	' ---- where the ball is on the ridge
	HCSMPos = -1
	If st = 3 Or st = 5 Then
		HCSMPos = HCSM_BallAt()
		If HCSMPos < 0 And st = 3 Then HCSMPos = HCSM_TOP * (t - HCRidgeUpAt) / 450
		If HCSMPos > HCSM_TOP Then HCSMPos = HCSM_TOP
	End If

	' ---- the top: the celebration, and the glow that stays
	celWant = 0
	If st = 4 Then
		If pose Or HCRStage = 4 Or Not HCRGame Then celWant = 1
	End If
	If pose Then HCSMCel = 1
	HCSMCel = HCSM_Ease(HCSMCel, celWant, dt, 2.4, 0.3)
	floorG = 0.1
	If HCRGame Then
		floorG = 0.04
		If HCRStage = 4 Then floorG = 0.24
	End If
	goldWant = floorG
	If st = 2 Then goldWant = 0.16 + 0.12 * HCSMSince
	If st = 3 And HCSMPos > 0 Then goldWant = 0.25 + 0.4 * HCSMPos / HCSM_TOP
	If st = 4 Then goldWant = 0.6
	If HCSMCel > goldWant Then goldWant = HCSMCel
	HCSMGold = HCSM_Ease(HCSMGold, goldWant, dt, 3, 0.35)
	MR_SmtGold.Opacity = HCSM_Op(HCSM_MAX_GOLD * HCSMGold * (0.94 + 0.06 * Sin(t * 0.004)))
	w = HCSMCel * HCSMCel
	' (first light behind the top while a ball waits to go up and while it climbs)
	d = 0
	If st = 2 Then d = 0.05 + 0.05 * HCSMSince
	If st = 3 Then d = 0.22
	If d > 0.25 Then d = 0.25
	HCSMDawn = HCSM_Ease(HCSMDawn, d, dt, 0.8, 0.25)
	lv = HCSMCel * w * (0.85 + 0.15 * Sin(t * 0.0031))
	If lv < HCSMDawn Then lv = HCSMDawn
	MR_SmtSun.Opacity = HCSM_Op(lv)
	MR_SmtHalo.Opacity = HCSM_Op(HCSM_MAX_HALO * w * (0.9 + 0.1 * Sin(t * 0.0047)))

	' ---- spindrift: three veils, one after another, down the wind; a gust on the top
	amp = 0.13 + 0.8 * HCSMCel
	If st = 3 Then amp = amp + 0.15
	sp = 0.22 + 0.5 * HCSMCel
	HCSMPhase = HCSMPhase + dt * sp
	If HCSMPhase > 1000 Then HCSMPhase = HCSMPhase - 1000
	For k = 1 To 3
		ph = HCSMPhase + (k - 1) / 3
		ph = ph - Int(ph)
		HCSM_Plume k, ph, amp
	Next
	' (and on the top: spindrift lit gold by the low sun, two veils turn about)
	ph = HCSMPhase * 1.4
	ph = ph - Int(ph)
	HCSM_Drift 1, ph, w
	ph = ph + 0.5
	ph = ph - Int(ph)
	HCSM_Drift 2, ph, w

	' ---- the lantern by the Shoulder
	lanWant = 0.5 + 0.06 * Sin(t * 0.011) + 0.04 * Sin(t * 0.023)
	If st = 2 Then lanWant = 0.65 + 0.35 * (0.5 + 0.5 * Sin(HCSMSince * (6 + 6 * HCSMSince)))
	If st = 3 Or st = 4 Then lanWant = 1
	HCSMLan = HCSM_Ease(HCSMLan, lanWant, dt, 6, 1.5)
	MR_SmtShoulder.Opacity = HCSM_Op(HCSM_MAX_LAMP * HCSMLan)

	' ---- the ridge's lamps
	base = 0.09
	If HCRGame Then base = 0.05
	For k = 1 To HCSM_N
		at = HCSM_L0 + (HCSM_L1 - HCSM_L0) * (k - 1) / (HCSM_N - 1)
		Select Case st
			Case 1
				w = Sin(t * 0.0042 - k * 0.8)
				If w < 0 Then w = 0
				lv = 0.1 + 0.3 * w * w
			Case 2
				' the chase: a head of light running from the Shoulder to the top, again and again, quicker each time
				head = HCSMSince * (1.2 + 0.8 * HCSMSince)
				head = (head - Int(head)) * (HCSM_N + 2) - 0.5
				d = Abs(k - head)
				lv = 0.14 + 0.2 * HCSMSince
				If d < 1.7 Then lv = lv + 0.9 * (1 - d / 1.7)
			Case 3
				d = HCSMPos - at
				If d < -16 Then
					lv = 0.22
				ElseIf d < 16 Then
					lv = 1
				Else
					lv = 0.2 + 0.8 * Exp(-(d - 16) / 45)
				End If
			Case 4
				lv = 0.2 + 0.8 * celWant + 0.12 * Sin(t * 0.013 + k * 1.3)
			Case 5
				lv = 0.16
				If HCSMPos >= 0 Then lv = 0.16 + 0.6 * Exp(-Abs(HCSMPos - at) / 26)
			Case Else
				lv = base * (0.75 + 0.25 * Sin(t * 0.0013 - k * 0.6))
		End Select
		HCSMLamp(k) = HCSM_Ease(HCSMLamp(k), lv, dt, 16, 3.5)
		HCSM_Lamp k, HCSM_MAX_LAMP * HCSMLamp(k)
	Next

	' ---- the gully's lamps: the way in
	For k = 1 To 3
		Select Case st
			Case 1
				w = Sin(t * 0.0042 - (k - 4) * 0.8)
				If w < 0 Then w = 0
				lv = 0.16 + 0.5 * w * w
			Case 2, 3
				lv = 0.55
			Case 4
				lv = 0.3 + 0.5 * celWant
			Case 5
				lv = 0.3
			Case Else
				lv = base * 1.3
		End Select
		HCSMGul(k) = HCSM_Ease(HCSMGul(k), lv, dt, 8, 2.5)
		HCSM_Gully k, HCSM_MAX_LAMP * HCSMGul(k)
	Next
End Sub
'*******************************************
'	ZHCY: The Mountain Remembers: the VR room's night sky (models: tools/room_sky.py)
'*******************************************
' The sky round the VR cabinet: VR_SkyDome, VR_SkyMilky1/2, VR_SkyStars, VR_SkyRanges, VR_SkyGround, VR_SkyField
' (still) and what moves, all of it added light (a level is set as Opacity = 100 * Sqr(level)):
'   VR_SkyTwinkle1-4   the brightest stars in four groups (1: the four lowest, which twinkle most); each group's light
'                      dips at random, a little, 25 times a second
'   VR_SkyMeteor1-4    a meteor's path in four pieces (ahead, a little right, falling toward the backbox's right)
'   VR_SkyMeteor5-8    another (behind on the left, through Cygnus); one of the two now and then, about once in a
'                      minute and a half: the pieces light one after another in 0.3 s and fade, gone within a second
'   VR_SkyGlint1-4     glints in the moonlit snow round the player's feet, four groups; each group's light drifts
'                      slowly between faint and full (a facet's light also changes as the head moves: that is geometry)
' Nothing calls in here and nothing here is read elsewhere. It runs only when the VR room is shown (the kit's VRRoom = 1)
' on the kit's LampTimer, a Timer object no other part of the script uses, at 40 ms.
' HCY_LOOK holds one state for a capture: 0 follows the clock, 1 holds the first meteor in flight, 2 holds every
' twinkle group at its dimmest, 3 holds every glint at full.
' The same file serves both tiers of the sky (room_sky.json for the Frame, room_sky_aaa.json for a desktop): the
' meshes it touches have the same names in both.
' One statement an object (the Mac's VPX 10.8.0): no arrays of objects.
Const HCY_LOOK = 0
Const HCY_TW_LOW = 0.32       ' how far the low stars' light dips at most (0 to 1)
Const HCY_TW_HIGH = 0.14      ' and the others'
Const HCY_MET_GAP = 50000     ' ms: a meteor at least this long after the last ...
Const HCY_MET_SPAN = 90000    ' ... and at most this much longer
Const HCY_MET_PEAK = 0.85     ' a meteor piece's light at its brightest

Dim HCYOn, HCYNext, HCYMet, HCYMetAt, HCYW1, HCYW2, HCYW3, HCYW4
Dim HCYG1, HCYG2, HCYG3, HCYG4, HCYT1, HCYT2, HCYT3, HCYT4
HCYOn = (VRRoom = 1)
HCYNext = -1 : HCYMet = 0 : HCYMetAt = 0
HCYW1 = 0 : HCYW2 = 0 : HCYW3 = 0 : HCYW4 = 0
HCYG1 = 0.5 : HCYG2 = 0.5 : HCYG3 = 0.5 : HCYG4 = 0.5
HCYT1 = 0.3 : HCYT2 = 0.8 : HCYT3 = 0.2 : HCYT4 = 0.6
VR_SkyMeteor1.Visible = False
VR_SkyMeteor2.Visible = False
VR_SkyMeteor3.Visible = False
VR_SkyMeteor4.Visible = False
VR_SkyMeteor5.Visible = False
VR_SkyMeteor6.Visible = False
VR_SkyMeteor7.Visible = False
VR_SkyMeteor8.Visible = False
If HCYOn Then
	LampTimer.Interval = 40
	LampTimer.Enabled = True
	If HCY_LOOK = 1 Then HCY_MeteorShow 1, True
End If

Sub LampTimer_Timer
	HCY_Tick
End Sub

Sub HCY_Tick
	Dim t, e
	If Not HCYOn Then Exit Sub
	t = GameTime
	' twinkle: each group's dip wanders at random, quickly
	If HCY_LOOK = 2 Then
		HCYW1 = 1 : HCYW2 = 1 : HCYW3 = 1 : HCYW4 = 1
	Else
		HCYW1 = 0.4 * HCYW1 + 0.6 * Rnd
		HCYW2 = 0.5 * HCYW2 + 0.5 * Rnd
		HCYW3 = 0.5 * HCYW3 + 0.5 * Rnd
		HCYW4 = 0.5 * HCYW4 + 0.5 * Rnd
	End If
	VR_SkyTwinkle1.Opacity = 100 * Sqr(1 - HCY_TW_LOW * HCYW1)
	VR_SkyTwinkle2.Opacity = 100 * Sqr(1 - HCY_TW_HIGH * HCYW2)
	VR_SkyTwinkle3.Opacity = 100 * Sqr(1 - HCY_TW_HIGH * HCYW3)
	VR_SkyTwinkle4.Opacity = 100 * Sqr(1 - HCY_TW_HIGH * HCYW4)
	' glints: each group drifts toward a level it picks now and then (mostly faint, sometimes full)
	If HCY_LOOK = 3 Then
		HCYG1 = 1 : HCYG2 = 1 : HCYG3 = 1 : HCYG4 = 1
	Else
		If Rnd < 0.03 Then HCYT1 = 0.12 + 0.88 * Rnd * Rnd
		If Rnd < 0.03 Then HCYT2 = 0.12 + 0.88 * Rnd * Rnd
		If Rnd < 0.03 Then HCYT3 = 0.12 + 0.88 * Rnd * Rnd
		If Rnd < 0.03 Then HCYT4 = 0.12 + 0.88 * Rnd * Rnd
		HCYG1 = HCYG1 + 0.08 * (HCYT1 - HCYG1)
		HCYG2 = HCYG2 + 0.08 * (HCYT2 - HCYG2)
		HCYG3 = HCYG3 + 0.08 * (HCYT3 - HCYG3)
		HCYG4 = HCYG4 + 0.08 * (HCYT4 - HCYG4)
	End If
	VR_SkyGlint1.Opacity = 100 * Sqr(HCYG1)
	VR_SkyGlint2.Opacity = 100 * Sqr(HCYG2)
	VR_SkyGlint3.Opacity = 100 * Sqr(HCYG3)
	VR_SkyGlint4.Opacity = 100 * Sqr(HCYG4)
	' a meteor now and then
	If HCY_LOOK = 1 Then
		HCY_MeteorAt 1, 330
		Exit Sub
	End If
	If HCYNext < 0 Then HCYNext = t + 20000 + Rnd * 40000
	If HCYMet = 0 Then
		If t > HCYNext Then
			HCYMet = 1 + Int(Rnd * 2)
			HCYMetAt = t
			HCY_MeteorShow HCYMet, True
			Debug.Print "hc.sky meteor " & HCYMet & " at " & t
		End If
	Else
		e = t - HCYMetAt
		If e > 1200 Or e < 0 Then
			HCY_MeteorShow HCYMet, False
			HCYMet = 0
			HCYNext = t + HCY_MET_GAP + Rnd * HCY_MET_SPAN
		Else
			HCY_MeteorAt HCYMet, e
		End If
	End If
End Sub

' a piece's opacity e ms after the meteor began: piece k lights 90 ms after the one before, in 40 ms, and fades
Function HCY_Piece(e, k)
	Dim a, lv
	a = e - 90 * k
	If a <= 0 Then
		lv = 0
	ElseIf a < 40 Then
		lv = a / 40
	Else
		lv = Exp(-(a - 40) / 170)
	End If
	HCY_Piece = 100 * Sqr(HCY_MET_PEAK * lv)
End Function

Sub HCY_MeteorAt(m, e)
	If m = 1 Then
		VR_SkyMeteor1.Opacity = HCY_Piece(e, 0)
		VR_SkyMeteor2.Opacity = HCY_Piece(e, 1)
		VR_SkyMeteor3.Opacity = HCY_Piece(e, 2)
		VR_SkyMeteor4.Opacity = HCY_Piece(e, 3)
	Else
		VR_SkyMeteor5.Opacity = HCY_Piece(e, 0)
		VR_SkyMeteor6.Opacity = HCY_Piece(e, 1)
		VR_SkyMeteor7.Opacity = HCY_Piece(e, 2)
		VR_SkyMeteor8.Opacity = HCY_Piece(e, 3)
	End If
End Sub

Sub HCY_MeteorShow(m, show)
	If m = 1 Then
		VR_SkyMeteor1.Opacity = 0
		VR_SkyMeteor2.Opacity = 0
		VR_SkyMeteor3.Opacity = 0
		VR_SkyMeteor4.Opacity = 0
		VR_SkyMeteor1.Visible = show
		VR_SkyMeteor2.Visible = show
		VR_SkyMeteor3.Visible = show
		VR_SkyMeteor4.Visible = show
	Else
		VR_SkyMeteor5.Opacity = 0
		VR_SkyMeteor6.Opacity = 0
		VR_SkyMeteor7.Opacity = 0
		VR_SkyMeteor8.Opacity = 0
		VR_SkyMeteor5.Visible = show
		VR_SkyMeteor6.Visible = show
		VR_SkyMeteor7.Visible = show
		VR_SkyMeteor8.Visible = show
	End If
End Sub
'*******************************************
'	ZHCB: The Mountain Remembers: the VR room "Base Camp under the mountain", desktop tier (models: tools/room_basecamp.py,
'	tools/room_bcwheel.py)
'*******************************************
' Built with HC_ROOM=basecamp HC_ROOM_TIER=aaa (assemble_hc.py takes this file in place of hc_room_basecamp.vbs).
' As that file: room_sky's near snow disc (VR_SkyGround) and its glints (VR_SkyGlint1-4) are hidden, the snow round
' the cabinet being this room's own. And (M21) the prayer wheel at the camp turns with the table's big one: the owner,
' 2026-11-16, "make the AAA basecamp scene have a pray wheel also and make it spin when the player spins the big one".
' VR_BCWheel (room_bcwheel.py) stands about its own upright axis, tilted by RotX to the room's frame; RotZ turns it
' (a positive angle clockwise seen from above, as the table's wheels and as prayer wheels are turned). It follows
' MR_Mani4's turning (HCTManiAng(4), hc_fx.vbs), at HCB_WHEEL_K of its speed: a hard hit sets the table's wheel going at
' 2,800 degrees a second, and this drum, 0.72 m across, at about one turn a second. It is heavier: it takes
' HCB_WHEEL_UP s to come up to speed and HCB_WHEEL_DOWN s to fall back. It runs on HCBWheelTimer (layout_hc.py adds it to
' this tier's builds only), at 20 ms, and only when the VR room is shown.
' (M23) VR_BCBanner1 to 4 (room_basecamp.py: snow and thin cloud streaming off the summit ridge, added light) run on the
' same timer: a level is set as Opacity = 100 * Sqr(level); 2 to 4 turn about the player's eye by RotZ (their RotX is
' the room's tilt, as the wheel's).
Const HCB_WHEEL_K = 0.13
Const HCB_WHEEL_UP = 0.4
Const HCB_WHEEL_DOWN = 1.6
Const HCB_WHEEL_LOG = 0          ' 1: the wheel's angle and speed in the log twice a second (a test build's)
Const HCB_BANNER_DRIFT = 7      ' degrees a streaming sheet of the summit's banner goes down the wind ...
Const HCB_BANNER_MS = 27000     ' ... in this long (ms), from dark to full to dark
Dim HCBWOn, HCBWAng, HCBWSpd, HCBWLast, HCBWAt, HCBWLogAt
HCBWOn = (VRRoom <> 0)
HCBWAng = 0 : HCBWSpd = 0 : HCBWLast = 0 : HCBWAt = 0 : HCBWLogAt = 0
If VRRoom <> 0 Then
	On Error Resume Next
	VR_SkyGround.Visible = False
	VR_SkyGlint1.Visible = False
	VR_SkyGlint2.Visible = False
	VR_SkyGlint3.Visible = False
	VR_SkyGlint4.Visible = False
	On Error Goto 0
	HCBWheelTimer.Interval = 20
	HCBWheelTimer.Enabled = True
End If

Sub HCBWheelTimer_Timer
	Dim dt, d, target, k, bp
	If Not HCBWOn Then Exit Sub
	' (M23) the banner of snow off the summit ridge: the sheet at the ridge breathes; the three streaming sheets go
	' down the wind one after another, each HCB_BANNER_DRIFT degrees in HCB_BANNER_MS while its light comes up and dies
	' (levels a third of a turn apart: Sin squared, so the three always add up to the same light)
	VR_BCBanner1.Opacity = 100 * Sqr(0.80 + 0.20 * Sin(GameTime / 2900))
	bp = (GameTime Mod HCB_BANNER_MS) / HCB_BANNER_MS
	VR_BCBanner2.RotZ = HCB_BANNER_DRIFT * (bp - 0.5)
	VR_BCBanner2.Opacity = 100 * Abs(Sin(3.14159265 * bp))
	bp = bp + 1 / 3 : If bp >= 1 Then bp = bp - 1
	VR_BCBanner3.RotZ = HCB_BANNER_DRIFT * (bp - 0.5)
	VR_BCBanner3.Opacity = 100 * Abs(Sin(3.14159265 * bp))
	bp = bp + 1 / 3 : If bp >= 1 Then bp = bp - 1
	VR_BCBanner4.RotZ = HCB_BANNER_DRIFT * (bp - 0.5)
	VR_BCBanner4.Opacity = 100 * Abs(Sin(3.14159265 * bp))
	dt = (GameTime - HCBWAt) / 1000
	HCBWAt = GameTime
	If dt <= 0 Then Exit Sub
	If dt > 0.1 Then dt = 0.1
	' how far the table's big wheel turned since the last look (it turns at most 56 degrees in 20 ms)
	d = HCTManiAng(4) - HCBWLast
	If d < 0 Then d = d + 360
	If d > 180 Then d = 0
	HCBWLast = HCTManiAng(4)
	target = HCB_WHEEL_K * d / dt
	If target > HCBWSpd Then k = dt / HCB_WHEEL_UP Else k = dt / HCB_WHEEL_DOWN
	If k > 1 Then k = 1
	HCBWSpd = HCBWSpd + (target - HCBWSpd) * k
	If HCBWSpd < 1 And target = 0 Then HCBWSpd = 0
	If HCBWSpd > 0 Then
		HCBWAng = HCBWAng + HCBWSpd * dt
		If HCBWAng >= 360 Then HCBWAng = HCBWAng - 360
		VR_BCWheel.RotZ = HCBWAng
	End If
	If HCB_WHEEL_LOG = 1 And GameTime - HCBWLogAt >= 500 Then
		HCBWLogAt = GameTime
		If HCBWSpd > 0 Or d > 0 Then Debug.Print "hcb.wheel t=" & GameTime & " big=" & Round(HCTManiAng(4)) & " ang=" & Round(HCBWAng) & " spd=" & Round(HCBWSpd) & " rotz=" & Round(VR_BCWheel.RotZ) & " rotx=" & Round(VR_BCWheel.RotX, 2)
	End If
End Sub
' hc_glass.vbs (generated by relief_glass.py): the raised relief under the glass, for the ball's shadow
Const HCG_STEP = 16
Const HCG_COLS = 60
Dim HCGRow(135)
HCGRow(0) = "3333333348<@AAAAAA@@@@@AAAAAAAAAAAAAAAABBBBBBBCC<43333333333"
HCGRow(1) = "333333335:>AAAAA@@@@@@@AAAAAAAAAAAAAAAABBBBBBBCC>63333333333"
HCGRow(2) = "337;99;ABBAAAAA@@@@@@@AAAAAABAAAAAAAAABBBBBBBBBCCD<889<==>33"
HCGRow(3) = "337EDCBBAAAAA@@@@@@@AAAAAAABBBAAABBBBBBBBBBBBBBBCCDEEFFGII43"
HCGRow(4) = "337CCBBAAAAA@@@@@@@AAAAABBBBBBBBBBBBBBBBBBBBBBBBBCDDDDEFGG43"
HCGRow(5) = "34>BBAAAAAA@@@@@@@AAAAABBBBBBBBBBBBBBBBCCCCBBBBBBCCCCCDEFF33"
HCGRow(6) = ":;BBAAAA@@@@@@@@@AAAAAABBBBBBBBBBBBBBBCDCCDCCBBBBBBCCCCDEF33"
HCGRow(7) = "@BBAAA@@@@@@@@@AAAAAABBBBBBBBBBBBBBBBCB645ADCCCBBBBBBBCDEE33"
HCGRow(8) = "AAAAA@@@@@@@@AAAAAAAABBBBBBBBBBBBBBBC?43334=DDCCBBBBBBCDEE33"
HCGRow(9) = "AAAAA@@@@@@@AAAABAAABBBBBBBBBBBBBBBBD=333336EDCBBBBBBBCDEE43"
HCGRow(10) = "@AAA@@@@@@AAAAABBBBBBBBBBBBBBBBBBBBCD=333334FDCBBBBBBBCDEE43"
HCGRow(11) = "@@A@@@@@@AAAAAABBBBBBBBBBBBBBBBBBBBCD>333334GECBBBBBBBCDEE43"
HCGRow(12) = "@@@@@@@@AAAAAABBBBBBBBBBBBBBBBBBBBBCE=333334FECCBBBBBBCDEE53"
HCGRow(13) = "@@@@@@@@AAAAAAABBBBBBBBBBBBBBBBB;;@CD:333334EDDCCCCCCCCDEE53"
HCGRow(14) = "@@@@@@AAAAAAAAABBBBBBBBBBBBBBBBB:77CD:333334EDDCCCCCCCCDEE43"
HCGRow(15) = "@@@@AAAAAAAAAAABBBBBBBBBBBBBBBBB955AC<:::989DDD;9;CCCCCDEE43"
HCGRow(16) = "@@@AAAAAAAAAAAABBBBBBBBBBBBBBBBB955ACCDDEEDDCCC:8:CCCCCDEE43"
HCGRow(17) = "@@@AAAAAABAAAAABBBBBBBBBBBBBBBBB;9:CCCCCCCCCCCC98:DCCCCDEF43"
HCGRow(18) = "@@@AAAAABAAAAAABBBBBBBBBBBBBBBBB>>BBBBBBBBBBBCC978DCCCCDEF33"
HCGRow(19) = "@@@AAAABBAAAAAABBBBBBBBBBBBBBBBBBBCBBBBBBBBBBCC978DCCCCDEF33"
HCGRow(20) = "@@@AAABBAAAAAAABBBBBBBBBBBBBBBBBBBCBBBBBBBBBBCC989DCCCCDEE33"
HCGRow(21) = "@@@AAABBAAAAAAABBBBBBBBBBBBBBBBBBBBBBBBBBBBBBCC:89DCCCCDFE33"
HCGRow(22) = "@@@AAABAAAAAAABBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBCC:9:DCCCCDFE33"
HCGRow(23) = "@@@AAABAAAAAAABBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBCC:9:DCCCCDFE33"
HCGRow(24) = "@@@AAABAAAAAABBBBBBBBBBBBBBBBBBBBBCBBBBBBBBBBCC:9:DCCCDEFF43"
HCGRow(25) = "@@@AAABAAAAAABBBBBBBBBBBBBBBBBBBBBCCBBBBBBBBCC@44:DDDDBACF43"
HCGRow(26) = "@@@AAABAAAAABBBBBBBBBBBBBBBBBBBBBBCCBBBBBBBBCC8338EDDD::=F43"
HCGRow(27) = "@@@AAABAAAABBBBBBBBBBBBBBBBBBBBBBBCCBBBBBBBCCD7337EEE>33;F43"
HCGRow(28) = "@@AAAABAAABBBBBBBBBBBBBBBBBBBBBBBBCCBBBBBBBCCD9338EEE733;F43"
HCGRow(29) = "@@AAAABBBBBBBBBBBBBBBBBBBBBBBBBBBBCBBBBAABBBCCB55:EEE533<G53"
HCGRow(30) = "@@AAAAABBBBBBBBBBBBBBBBBBBBBBBBBBBCBBBBAABBBCCD:8:EEE533>G43"
HCGRow(31) = "@@AAAAABBBBBBBBBBBBBBBBBBBBBBBBBBCCBBBBAABBBCCD:8:EEE633>G33"
HCGRow(32) = "@@AAAAABBBBBBBBBBBBBBBBBBBBBBCCCCCCBBBBAABBBCCD:8:EEF833>H33"
HCGRow(33) = "@@@AAAABBBBBBBBBBBBBBBBBBBBBCCCCCCCBBBBAABBBCCD979EEF844?H33"
HCGRow(34) = "@@@AAAABBBBBBBBBBBBBBBBBBBBCCCCCCCCBBBBBBBBBCCD979EEF633?H33"
HCGRow(35) = "@@@AAAABBBBBBBBBBBBBBBBBBBCCCCCCCCCBBBBBBBBBCCD;:;EEF633?H33"
HCGRow(36) = "@@@AAAAABBBBBBBBBBBBBBBBBBCCCCCCCCCBBBBBBBBBCCD;:;EEF733@H33"
HCGRow(37) = "@@@AAAAABBBBBBBBBBBBBBBBBCCCCCCCCCCCBBBBBBBBCCD;:;EEF633?H33"
HCGRow(38) = "@@@AAAAABBBBBBBBBBBBBBBBBCCCCCCCCCCC?>>>BBBBCCD;:;EFF433?H43"
HCGRow(39) = "@@@AAAAABBBBBBBBBBBBBBBBCCCCCCCC=<@C?>>>BBBBCCD;:;EFF433?H43"
HCGRow(40) = "@@@AAAAABBBBBBBBBBBBBBBBCCCCCCCC;88:??>>BBBBCCD;:;EFF433>H43"
HCGRow(41) = "@@@AAAABBBBBBBBBBBBBBBBBCCCCCCCC;633;????BBBCCD;:;EFF333>H43"
HCGRow(42) = "@@AAAAABBBBBBBBBBBBBBBBBCCCCCCCCB6333????BBBCCD;9;EFF333>H43"
HCGRow(43) = "@@AAAAABBBBBBBBBBBBBBBBBCCCCCCCCD@3338???BBBCCD:89EFF333?H33"
HCGRow(44) = "@@AAAAABBBBBBBBBBBBBBBBBCCCCCCCCDD3335?@@CBBCCD989EFF533?G33"
HCGRow(45) = "@@AAAABBBBBBBBBBBBBBBBBCCCCCCCCCDD=334:@@CCCCCD989EFF433?G33"
HCGRow(46) = "@@AAABBBBBBBCCCCCCCCCCCCCCCCCCDDDDE9559;BCCCCCC:8:EFF433?G63"
HCGRow(47) = "@@AAABB@@CCCCCCCCCCCCCCCCCDDDDDDDDA@?999>CCCCCC:9:EFF433>G53"
HCGRow(48) = "@@AAABA44444DDEEDDDDCCCCDDEEEEEEEB66>=99:ACCCCC;:;EEF333>G53"
HCGRow(49) = "@@AABA744444444:>>==BDDD<<<<==;;;=55>@<99@CCCCCCDDDEF333>H53"
HCGRow(50) = "@@AABA44433333333333?EEB333333334944?@;::BDCCCCCCDDEE333>H63"
HCGRow(51) = "@@AAB@44433333333333;EEB333333334334@@98;DDCCCCCCCDEE333>H53"
HCGRow(52) = "@@AAB=44443333333333;EEB33333334<334@@88<DDCCCCCCCDEE533?H53"
HCGRow(53) = "@@AAB744444444443333<FF@433599>E7339@@88>DCCCCCCCCDEE633@H43"
HCGRow(54) = "@@AAB544444444444444:EF<::<CDEEE544@??99ACCCCCCCCCDEE533@I33"
HCGRow(55) = "@@AAB64444444444444:999::>EEDDDD545??>99CCCCBBBCCCDEE333@I33"
HCGRow(56) = "AAAAB@6654444444444:6678:BEDDDDD::;???;;CCCBBBBCCDDEE333?I33"
HCGRow(57) = "AAAAB@66@C?84444445?7779<FEDCCCCC?????@CCCBBBBBCCDDEE333:J43"
HCGRow(58) = "AAABB@66@CBBBB<5558FGGGGGFEDCCCCC?>>>>CCCCBBBBBBCCDEE333:C33"
HCGRow(59) = "AAABB@55?CBBBBBBCDEG{{{{{FECCCCCCA>>>>>CCBBBBBBBCCDEE433>>33"
HCGRow(60) = "AAABB@55?CBBBBBBCDE{{{{{{FDCCBBBBB>>>>>CBBBBBBBBBCDED433E633"
HCGRow(61) = "AAABBB;;ABBBBBBBCDE{{{{{{FDCCBBBB====>@BBBBBBBBBBCDEC88<E333"
HCGRow(62) = "ABBBBBCCCBBBBBBBCDE{{{{{GFDCCBBBB====>BBBBBBBBBBBCDEB<<F?333"
HCGRow(63) = "@ABBBBBBBBBBBBBBCDF{{{{{GFDDCCCBB====>BBBBBBBBBBCCDE==@I7333"
HCGRow(64) = "?@BBBBBBBBBBBBBBDE{{{{{GGFEDDCCCBBBB@BBBBBBBBBBCCCD<;;CH4333"
HCGRow(65) = "<?BCCBBBBBBBBBBCDEG{{{{GGFBABCDCCCBAAAABBBBBBBCCCDA;;;ID3333"
HCGRow(66) = "<>BBBBBBBBAABBBCE{HHHHGGG=4335<DDCCAAAAABBBBBCCCCD=;;?KA3333"
HCGRow(67) = ";=CBBBBBBAAABBCDE{{{{GGFD933339CDCCAAAAABBBBBCCCD>===HJ;3333"
HCGRow(68) = "8:CBBBBBAAAABBCEF{{{{{GFD933339CDCC@??ABBBBBCCCDB>==FJ?33333"
HCGRow(69) = "68CCCBBBBAAABCDE{{{{{FFFE<3333>CBB@==?ABBBBCCCCDA==CH@333336"
HCGRow(70) = "68EDCBBBBBBBBCDE{{{{{EEED<3333?CBA===AABBBBCCCCDB@@GE3333333"
HCGRow(71) = "45BEDCBBBBBCCCE{{{{{GEEEDD@@AABBCB==>AAAABBCCCDDDEFGB3333333"
HCGRow(72) = "333@EDCBBBBCDEE{{{{{{EEDDDDDDCBAA==AAAAAABCCCDDDDFFF<3333333"
HCGRow(73) = "3336AEDCCCCDE{{{{{{{{{EDDDDDBBBAA==AAAAABBBCCCCDFFFF93333333"
HCGRow(74) = "33334EEDDDDEE{{{{{{{{{FDBBBCAAAA?>>AABBBBBBCCCCDDFFF93333333"
HCGRow(75) = "333336CEDDDEF{{{{{{{{{FDBAAAAA@?<<@AABBBBBCCCCCDDEFG;3333333"
HCGRow(76) = "3333339CDBBEF{{{{{{{{{{DCA@@@@@?<<@AABBBBCCCCCCDDEGJ=3333333"
HCGRow(77) = "3333335?DAACF{{{{{{{{{DBBB@@@@@==?AABBCCCCCAABCDDEGJ=3333333"
HCGRow(78) = "3333335?DAAADF{{{{{{{{DBA@@@@@?<<@@AABBBCCB@@ACDDEGJ<3333333"
HCGRow(79) = "333333:DEB@@AEEF{{{{{{DCA@??@@?<<@@AABBBCC@??ACDDEGI:3333333"
HCGRow(80) = "333335AEDC@??CDDEF{{{ECBB@??@@=<?BBBBBBBBC???BCDDEFI93333333"
HCGRow(81) = "333336BDCCA?>?CDDEF{{ECA@@A@@@<<?@@AABBBBB???CCCDEFH93333433"
HCGRow(82) = "333338CDCBB?>>ABCDE{EDDA@@@@@@<<?@@AABBBB???ACCCDDFH<3333333"
HCGRow(83) = "33338?DCBBB?>>>BBCDEECBBA@@@@?<<AABBBBBBB???BCCCCDEG>4333333"
HCGRow(84) = "9:66BDCBBBBA>>>@BCDDDCBA@@@@@><<@@AAAABBA??@CCCCCDEGG:333333"
HCGRow(85) = "@??DDCBBBBBB?>>>BBCCBBBA@@@@@?<<@@AAAABB@??BCCCCCCEIID733333"
HCGRow(86) = "DAADCBBBBBBBB>>>@BBCBAAA@@@@@<<?AAABBBBB???CCCCCCCDHG<:33333"
HCGRow(87) = "CCCCBBBBBBBBB@>>?BBBBA@@@@A@@<<?@@@AABBA??ADCCCCCCDFF844<>43"
HCGRow(88) = "BBBBBBBBBBBBCB???ABAAA@@@@@@A==@@@@AABB@@@CDDCCCCCDFE844AK43"
HCGRow(89) = "AABBBBBBBBCCCCA???BAAAAA@@@@@<<@@AAABBB@@AEDDDDCCDDFD533AJ43"
HCGRow(90) = "AAAAAABBBCA??CC???AAAAA@@AA@@<<@@@AABBA@@CB@@DDDDDEFD533@I43"
HCGRow(91) = "AAAAAABBCC5339DB???BBAA@@@@AA>>@@@AABBA@@E633<EDDDEFD433@G43"
HCGRow(92) = "@@@AAABBCC3334CD???@AAAA@@@A?==AAAABBAAACA333:FEEEEFD333@G53"
HCGRow(93) = "@@@AA?>?CC3333>EB???AAAAAAAA?==AAAABBAAAF=333:FEAAEFC333@G73"
HCGRow(94) = "@@@AA?>?DD4333:FD@??@AAAAAAA?>?AAAABAAACG9333:GFAAEFC333AG73"
HCGRow(95) = "@@AAA?>?DE53335FEB???BBAAAAA>=?ABBBB@@AFC4333=GFAAEFC336DG53"
HCGRow(96) = "AAAAA@??DF53333AED???@BBBBBB>=?ABBB@@@CG93333>HFAAEFD336DF33"
HCGRow(97) = "AAAABA??DG53333<FDB???BBBBBB>>ABBBB@@@FF33333>HFBBFFD435EF33"
HCGRow(98) = "AAABB?<<EG533336EED???ABBBBB>>ABBB??@CGA33333>HE??FFC334FG43"
HCGRow(99) = "AAABB<88EG533333@FDA???BBBBB>>ABBA??@EG<33333@HB::EGC333GG43"
HCGRow(100) = "AAABB<88EG5333339FDC???BBBBB>>BBB???BFB433333@HB::EGC333GG63"
HCGRow(101) = "AAABB=88CF5333334AED@>>@BBBB??BBB???DF:333333AG?::FGC333GG53"
HCGRow(102) = "@@AAB>77>E<333333<EDB>>>BBBBBBBB@??ADC4333339DF978FGC333HF33"
HCGRow(103) = "@@AAB?66:DE=333337DDC?>>ABBBBBBB>>?CDA333338DFA878FGC334HF33"
HCGRow(104) = "@@AAB@77:CDA=93337DCC@>>@BBBBBB@>>@CDA3337AAFFA88:FFC334HF33"
HCGRow(105) = "@@AAAB?>>CCCDE<88<CCCB>>?BBBBBB?>>ACCD<;<CFEEEDAADEFB334HF43"
HCGRow(106) = "@@@AABA>>ABCCCDDDCCCCB>>>BBBBBA>>>BCCDDDDEDDDD@@AEEEB334GG73"
HCGRow(107) = "@@@AABB>>>BBBCCCCCBBBB?>>ABBBB@>>?BCCCCCCDDDDB@@ADEEC333GG73"
HCGRow(108) = "@@@AAAB?==>BBBBBBBBBBB@>>@BBBB?>>ABBCCCCCCCCC??@CDDEC333GG43"
HCGRow(109) = "@@AAAAAA===?BBBBBBBBBBA>>>BBBB>>>BBBBBBCCCCC???@CDDEC333HG43"
HCGRow(110) = "@@AAAAAA@===@BBBBBAAAAA>>>BBBA>>?BBBBBBBCCC@???CCDDEB334HG33"
HCGRow(111) = "@AAAAAAAA?===AAAAAAAAAA>>>ABB@>>@BBBBBBBCC@???CCCDDEA334GG33"
HCGRow(112) = "AAAAAAAAAA>===AAAAAAAAA?>>@BB?>>ABBBBBBBB@???BCCCCDEA333GG33"
HCGRow(113) = "AAAAAAAAAAA====AAAAAAAA@>>@BB>>>BBBBBBBBA???ACCCCCDEA333GG33"
HCGRow(114) = "AAAAAAAAAAAA====AAAAAAAA==>BA>>>BBBBBBB@>>?ACCCCCDDDA555GG33"
HCGRow(115) = "AAAAAAAAAAAAA====AAAAAAA==>AA>>@BBBBBBA>>>@CCCCCCCDDEEFFGF33"
HCGRow(116) = "AAAAAAAAAAAABA===AAAAAAA>==A@==@BBBBBB?>>@BCCCCCCCCDDDEFGF33"
HCGRow(117) = "AAAAAAAAAAAABBA==AAAAAAA>==A@==@BBBBBB?>?BBBCCCCCCCCDDDEGF33"
HCGRow(118) = "BBBAAAAAAAAAABBAAAAAAAAA?==A@==ABBBBBBBBBBBBBCCCCCCCCDDEGF33"
HCGRow(119) = ">@BAAAAAAAAAAABBBAAAAAAA@>>AA>>AAAABBBBBBBBBBBCCCCCCCDDEGE33"
HCGRow(120) = "8:BBAAAAAAAAAAAABAAAAAAA@==A>>>AAAABBBBBBBBBBBBCCCCCCDDEGE33"
HCGRow(121) = "34BBBBAAAAAAAAAAAAAAAAAAA==@>>>AAAABBBBBBBBBBBBCCCCCCDDEGF33"
HCGRow(122) = "33=BBBAAAAAAAAAAAAAAAAAAA==?>>?AAAABBBBBBBBBBBBBCCCCCDDEFE33"
HCGRow(123) = "338CBBAAAAAAAAAAAAAAAAAAA>>?>>?AAAAAABBBBBBBBBBBCCCCCDDEFE33"
HCGRow(124) = "338CBBAAAAAAAAAAAAAAAAAAA>>>>>?AAAAAABBBBBBBBBBBCCCCCDDEFE33"
HCGRow(125) = "339DBBAAAAAAAAAAAAAAAAAAA>=>==@AAAAAABBBBBBBBBBBCCCCCDDEFE33"
HCGRow(126) = "33:DCBAAAAAAAAAAAAAAAAAAA>=>==@AAAAAABBBBBBBBBBBCCCCCCDEFE43"
HCGRow(127) = "33:DCBAAAAAAAAAAAAAAAAAAA@@@@@AAAAAAAABBBBBBBBBBBBBCCCDEFE43"
HCGRow(128) = "33:DCBAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABBBBBBBBBBCCCDEFD43"
HCGRow(129) = "338DCBAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABBBBBBBBBBCCDEFD33"
HCGRow(130) = "337ECBAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABBBBBBBBBBCCDEFD33"
HCGRow(131) = "337ECBAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAABBBBBBBBBBCCDEFD33"
HCGRow(132) = "338DCBAAAAAAAAA@@AAAAAAAAAA@@AAAAAAAAAAAAABBBBBBBBBBCCCDFD43"
HCGRow(133) = "339DCBAA@@@@A@@@@@@AAAAA@@@@@@@AAAAAAAAAAAABBBBBBBBBBCCDFD33"
HCGRow(134) = "339DBAA@@@@@@@@@@@@@@@@@@@@@@@@AAAAAAAAAAAAABBBBBBBBBBCDED33"
HCGRow(135) = "339DBAA@@@@@@@@@@@@@@@@@@@@@@@@AAAAAAAAAAAAABBBBBBBBBBCDED33"

' The ball's shadow under glass: the kit's shadow (BSUpdate) lies on the playfield. Here the playfield is clear, and
' a ball's shadow falls through it onto the relief below: it sits on the model, spreads and pales with the depth.
Dim HCGSize : HCGSize = -1
Function HCG_Depth(x, y)
	Dim i, j
	i = Int(x / HCG_STEP + 0.5) : j = Int(y / HCG_STEP + 0.5)
	If i < 0 Then i = 0
	If i > HCG_COLS - 1 Then i = HCG_COLS - 1
	If j < 0 Then j = 0
	If j > UBound(HCGRow) Then j = UBound(HCGRow)
	HCG_Depth = Asc(Mid(HCGRow(j), i + 1, 1)) - 48
End Function
Sub HCG_Shadow(sh, x, y, bz)
	Dim d, k
	If HCGSize < 0 Then HCGSize = sh.Size_X
	If bz < -30 Then        ' (M22) a ball in the crevasse: its shadow lies under it on the crevasse's floor
		sh.Z = bz - 23.8
		sh.Size_X = HCGSize : sh.Size_Y = HCGSize
		sh.Opacity = 100
		Exit Sub
	End If
	d = HCG_Depth(x, y)
	k = 1 + d / 110
	sh.Z = 1.2 - d
	sh.Size_X = HCGSize * k : sh.Size_Y = HCGSize * k
	sh.Opacity = 100
End Sub

Const HCG_LAMP_TEST = 0       ' 1: the model's inserts held lit, for a capture (never in a table that is played)
Sub HCG_LampTest
	LCamp1.State = 1
	LCrevasse.State = 1
	LBase.State = 1
	LRope1.State = 1
	LRope2.State = 1
	LRope3.State = 1
	LRope4.State = 1
	LBelayL.State = 1
	LBelayR.State = 1
	LWindow.State = 1
	LRadio.State = 1
	LIce1.State = 1
	LIce2.State = 1
	LIce3.State = 1
	LRescue.State = 1
End Sub
