'How Pendulum is made: a step-by-step, animated tour of pendulum.bas
'-----------------------------------------------------------------------------------------------------
'First the 2D game is built piece by piece, then the very same world is drawn in 3D.
'
'This file needs nothing else. It runs in QB64-PE and in the browser, with QBJS (https://qbjs.org).
'
'The math of the pendulum owes a lot to STxAxTIC, who revamped the physics of the game in 2017.
'
'The code on the right side of the window comes from pendulum.bas. The lines that the lessons show are
'copied at the end of this file, in SUB defineGameLines. After changing the game, use -excerpts to
'write that SUB again, and paste it here.
'
'Options (QB64-PE only):
'    -step 12          start at step 12
'    -tour 8           go to the next step by itself every 8 seconds
'    -check file.txt   write to a file whatever doesn't fit or can't be found in the game's code, and quit
'    -excerpts path/pendulum.bas file.txt    write to a file a new SUB defineGameLines, and quit
'
OPTION _EXPLICIT

CONST TRUE = -1, FALSE = 0 'uppercase because QBJS can't redefine JavaScript's own true and false

'Window: the stage where everything moves, with the text below it and the code at the right
CONST winW = 1440, winH = 800
CONST stageW = 860, stageH = 540, stageTop = 44
CONST textTop = stageTop + stageH, footTop = 752
CONST codeLeft = stageW, codeW = winW - stageW

TYPE newVector
    x AS SINGLE
    y AS SINGLE
    z AS SINGLE
END TYPE

'Lessons ---------------------------------------------------------------------------------------------
TYPE stepType
    chapter AS LONG
    visual AS LONG
    phase AS LONG
    firstCode AS LONG
    lastCode AS LONG
END TYPE
DIM SHARED lesson(1 TO 120) AS stepType, totalSteps AS LONG
DIM SHARED lessonTitle(1 TO 120) AS STRING, lessonText(1 TO 120) AS STRING, lessonMarks(1 TO 120) AS STRING
DIM SHARED chapterTitle(1 TO 40) AS STRING, chapterStart(1 TO 40) AS LONG, totalChapters AS LONG
DIM SHARED codeText(1 TO 3000) AS STRING, codeKind(1 TO 3000) AS _BYTE, totalCode AS LONG
CONST CODEHEAD = 1, CODEGAME = 2, CODEIDEA = 3
REDIM SHARED gameLine(1 TO 1000) AS STRING, gameLineNumber(1 TO 1000) AS LONG, gameLineUsed(1 TO 1000) AS _BYTE
DIM SHARED totalGameLines AS LONG, nextGameLine AS LONG, problems AS STRING
DIM SHARED current AS LONG, phaseT AS LONG, visualT AS LONG, activeMarks AS STRING
DIM SHARED inComment AS _BYTE 'the row of code being drawn goes on with a comment; see codeRow
DIM SHARED panelDirty AS _BYTE, showContents AS _BYTE, keywords AS STRING

'What each step shows
CONST VGAME = 1, VLOOP = 2, VFALL = 3, VPEND = 4, VTHROW = 5, VWORLD = 6, VHIT = 7, VCAM = 8, VRING = 9, VFIRE = 10
CONST VSLAB = 12, VPERSP = 13, VTOVIEW = 14, VTRI = 15, VCOLUMN = 16, VROW = 17, VDEPTH = 18, VFOG = 19
CONST VSPRITE = 20, VRINGS3D = 21, VLAYERS = 22, VMORPH = 23, VPLAY = 24

'Input -----------------------------------------------------------------------------------------------
DIM SHARED mx AS SINGLE, my AS SINGLE, mouseDown AS _BYTE, mouseClick AS _BYTE 'in window coordinates
DIM SHARED holding AS _BYTE, k AS LONG, hoverButton AS LONG
DIM SHARED orbitOn AS _BYTE, orbiting AS _BYTE, orbitYaw AS SINGLE, orbitPitch AS SINGLE, orbitX AS SINGLE, orbitY AS SINGLE
DIM SHARED sliderGrab AS LONG, sliderTop AS SINGLE, nextSliderTop AS SINGLE, sliderTouched(1 TO 20) AS _BYTE
DIM SHARED hint AS STRING, lastHint AS STRING

'Looks -----------------------------------------------------------------------------------------------
DIM SHARED stage AS LONG, flatLayer AS LONG, inset AS LONG, solidTexture AS LONG
DIM SHARED codeFont AS LONG, textFont AS LONG, titleFont AS LONG, labelFont AS LONG
CONST cBack = &HFF14121E~&, cPanel = &HFF1B1928~&, cLine = &HFF37334D~&, cText = &HFFECEAF6~&, cDim = &HFFA29EBC~&
CONST cOrange = &HFFFFAA3C~&, cBlue = &HFF6EB4FF~&, cGreen = &HFF69D85E~&, cPink = &HFFFF6E8C~&, cYellow = &HFFFFE678~&, cWhite = &HFFFFFFFF~&

'The game, as in pendulum.bas (some constants are variables here, to play with them) -----------------
DIM SHARED level AS LONG, previousZone AS LONG, skyBlend AS SINGLE
DIM SHARED ball.radius, ball.x, ball.y, ball.x.velocity, ball.y.velocity
DIM SHARED ball.origin.x, ball.origin.y, ball.angle, ball.arm, ball.spin
DIM SHARED ballHit AS _BYTE, glowRadius AS LONG, combo AS LONG
DIM SHARED stretchLevel AS LONG, stretchingString AS newVector
DIM SHARED cameraOffset.x AS SINGLE, cameraOffset.y AS SINGLE
DIM SHARED popupText AS STRING, popupT AS LONG, deadT AS LONG
DIM SHARED score AS SINGLE, ringPoints AS LONG, runStart AS SINGLE, farthest AS SINGLE
DIM SHARED gravity AS SINGLE, cruiseSpeed AS SINGLE
DIM SHARED emitX AS SINGLE, emitY AS SINGLE
CONST climbForce = .1, climbMaxSpeed = 11, idleAngle = .4, throwAngle = .56
CONST maxCombo = 5
CONST blockSize = 100, zoneColumns = 150
REDIM SHARED ceilY(1 TO 500) AS SINGLE, floorY(1 TO 500) AS SINGLE, colZone(1 TO 500) AS LONG, midY(1 TO 500) AS SINGLE
DIM SHARED totalColumns AS LONG, midLine AS SINGLE, worldGap AS SINGLE
CONST ringRadius = 90, centerRadius = 34, tallRing = 50
CONST STATICRING = 1, HANGINGRING = 2, TALLRINGS = 3
TYPE ringType
    x AS SINGLE
    y AS SINGLE
    anchorX AS SINGLE
    anchorY AS SINGLE
    arm AS SINGLE
    angle AS SINGLE
    phase AS SINGLE
    center AS SINGLE
    kind AS INTEGER
    hit AS _BYTE
END TYPE
REDIM SHARED ring(1 TO 100) AS ringType
DIM SHARED totalRings AS LONG, ringClock AS LONG
CONST EDGE = 2, SKY = 3, DISTANT = 4, totalPalettes = 6
DIM SHARED pal(1 TO totalPalettes, 0 TO 4) AS _UNSIGNED LONG
DIM SHARED state AS _BYTE
CONST HALTED = 0, FALLING = 1, SWINGING = 2, STRETCHING = 3, IDLE = 4

CONST FIRE = 1, SMOKE = 2, SPARK = 3, BUSTEDCELL = 4
TYPE newItem
    pos AS newVector
    acc AS newVector
    vel AS newVector
    w AS SINGLE
    kind AS INTEGER
    red AS _UNSIGNED _BYTE
    green AS _UNSIGNED _BYTE
    blue AS _UNSIGNED _BYTE
    generation AS INTEGER
    maxGeneration AS INTEGER
END TYPE
CONST maxParticles = 4000
DIM SHARED particle(1 TO maxParticles) AS newItem
DIM SHARED liveParticle(1 TO maxParticles) AS LONG, freeParticle(1 TO maxParticles) AS LONG
DIM SHARED totalLive AS LONG, totalFree AS LONG

'2D view: this point of the world is drawn at this point of the image, at this scale
DIM SHARED camX AS SINGLE, camY AS SINGLE, ancX AS SINGLE, ancY AS SINGLE, zoom2D AS SINGLE
CONST gameZoom = .5345 'what .62 is in the game, for the size of the stage

'3D view
DIM SHARED cam3D.x AS SINGLE, cam3D.y AS SINGLE, cam3D.z AS SINGLE, cam3D.depth AS SINGLE
DIM SHARED cam3D.sin AS SINGLE, cam3D.cos AS SINGLE, cam3D.pitchSin AS SINGLE, cam3D.pitchCos AS SINGLE
DIM SHARED gameYaw AS SINGLE, gamePitch AS SINGLE, gameDistance AS SINGLE
DIM SHARED eye AS newVector, flat AS newVector 'results of toView and project
DIM SHARED projX AS SINGLE, projY AS SINGLE, projFocus AS SINGLE
DIM SHARED blockTexture AS LONG, skyTexture AS LONG, spriteTexture AS LONG, blockSheet AS LONG, spriteSheet AS LONG
CONST focus = 500 'distance from the eye to the stage, in pixels
CONST pillarFront = 50, pillarBack = -50, distantBack = -2700
CONST spriteSize = 64, spriteCount = 36
CONST WHITELINE = 18, GREENLINE = 19, STRINGLINE = 20, FLAME = 21, flameSteps = 12
CONST HOTSPARK = 33, WARMSPARK = 34, COLDSPARK = 35
CONST DEPTHLOCK = 0, DEPTHON = 1, DEPTHCLEAR = 2, DEPTHOFF = 3
DIM SHARED fogScale AS SINGLE, quadGrow AS SINGLE, columnParts AS LONG, growPart AS LONG, segmentLimit AS LONG
DIM SHARED corner(1 TO 4) AS newVector 'of the part of a column being added
CONST LSKY = 1, LBLOCKS = 2, LGATES = 4, LFARRINGS = 8, LSTRING = 16, LSMOKE = 32, LFLAMES = 64, LSPARKS = 128, LBALL = 256, LNEARRINGS = 512, LALL = 1023

'Automatic player, and small things the animations share ----------------------------------------------
DIM SHARED userPlaying AS LONG, pilotThrow AS SINGLE, pilotRelease AS SINGLE, pilotT AS LONG, planning AS _BYTE
DIM SHARED demo.x AS SINGLE, demo.y AS SINGLE, demo.vx AS SINGLE, demo.vy AS SINGLE, demo.t AS LONG, demo.n AS LONG
DIM SHARED trail(1 TO 400) AS newVector, totalTrail AS LONG
DIM SHARED cellDepth(0 TO 19, 0 TO 12) AS SINGLE, cellOwner(0 TO 19, 0 TO 12) AS LONG

DIM i AS LONG, j AS LONG, r AS LONG, g AS LONG, b AS LONG, tourSeconds AS SINGLE, a$, startAt AS LONG
DIM checkFile$, gameFile$, excerptsFile$

RESTORE palettes
FOR i = 1 TO totalPalettes
    FOR j = 0 TO 4
        READ r, g, b
        pal(i, j) = _RGB32(r, g, b)
    NEXT
NEXT
palettes:
DATA 10,50,110,18,20,95,45,105,215,78,122,186,40,60,130
DATA 6,66,66,4,44,48,25,165,140,78,152,138,22,88,100
DATA 105,38,92,76,20,80,220,72,128,186,128,162,130,80,135
DATA 155,68,20,130,44,4,255,145,15,214,150,78,150,90,50
DATA 150,60,66,110,16,54,250,98,76,208,104,88,120,55,60
DATA 66,82,40,42,60,30,190,215,70,196,200,130,100,116,66

'the same random numbers as in the game, for the same world
DIM SHARED rndTable(1 TO 10000) AS SINGLE, rndIndex AS LONG, perlin(4096) AS SINGLE
RANDOMIZE 37
FOR i = 1 TO 10000
    rndTable(i) = noise(i, 0, 0)
NEXT
RANDOMIZE TIMER

SCREEN _NEWIMAGE(winW, winH, 32)
_TITLE "How Pendulum is made"
stage = _NEWIMAGE(stageW, stageH, 32)
flatLayer = _NEWIMAGE(stageW, stageH, 32)
inset = _NEWIMAGE(400, 260, 32)
solidTexture = _NEWIMAGE(1, 1, 32)
$IF WEB THEN
    reset3D
$ELSE
    _DONTBLEND solidTexture
    _DISPLAYORDER _HARDWARE , _SOFTWARE
$END IF
loadFonts
_PRINTMODE _KEEPBACKGROUND
_PRINTMODE _KEEPBACKGROUND , stage
_PRINTMODE _KEEPBACKGROUND , flatLayer
_PRINTMODE _KEEPBACKGROUND , inset

ball.radius = 14
gravity = .15: cruiseSpeed = 8.2
gameYaw = -.55: gamePitch = .15: gameDistance = 900
keywords = "|AS|ELSE|ELSEIF|END|IF|THEN|FOR|TO|NEXT|STEP|DO|LOOP|UNTIL|WHILE|WEND|SUB|FUNCTION|SELECT|CASE|IS|TYPE|CONST|DIM|SHARED|STATIC|LINE|SIN|COS|TAN|ABS|INT|RND|SGN|AND|OR|NOT|MOD|EXIT|BF|SINGLE|LONG|INTEGER|READ|DATA|CLS|TIMER|PSET|REDIM|RESTORE|_BYTE|_LIMIT|_DISPLAY|_MAPTRIANGLE|_SMOOTH|_DEPTHBUFFER|_RGB32|_RGBA32|_RED32|_GREEN32|_BLUE32|_ALPHA32|_ATAN2|_WIDTH|_HEIGHT|_PI|_DEST|_KEYDOWN|_KEYHIT|_MOUSEBUTTON|_MOUSEINPUT|_NEWIMAGE|_COPYIMAGE|_SETALPHA|_PUTIMAGE|_BLEND|_DONTBLEND|_SNDPLAYCOPY|_HYPOT|_UNSIGNED|_CLEAR|"

startAt = 1
$IF WEB THEN
    'no command line in a browser
$ELSE
    FOR i = 1 TO _COMMANDCOUNT
        a$ = COMMAND$(i + 1)
        SELECT CASE LCASE$(COMMAND$(i))
            CASE "-step": startAt = VAL(a$)
            CASE "-tour": tourSeconds = VAL(a$)
            CASE "-check": checkFile$ = a$
            CASE "-excerpts": gameFile$ = a$: excerptsFile$ = COMMAND$(i + 2)
        END SELECT
    NEXT
$END IF

IF LEN(gameFile$) THEN loadGameFile gameFile$ ELSE defineGameLines
defineSteps
IF LEN(excerptsFile$) THEN writeExcerpts excerptsFile$: SYSTEM
IF LEN(checkFile$) THEN checkLessons checkFile$: SYSTEM
makeSprites
makeBlockTextures

IF startAt < 1 THEN startAt = 1
IF startAt > totalSteps THEN startAt = totalSteps
goToStep startAt

DO
    readInput
    IF tourSeconds > 0 AND phaseT > tourSeconds * 60 THEN
        IF current < totalSteps THEN goToStep current + 1 ELSE goToStep 1
    END IF
    hint = ""
    orbitOn = FALSE
    nextSliderTop = stageH

    _DEST stage
    LINE (0, 0)-(stageW, stageH), cBack, BF
    IF showContents THEN drawContents ELSE drawVisual lesson(current).visual, lesson(current).phase
    IF orbitOn AND LEN(hint) = 0 THEN hint = "Drag the picture to look around"
    sliderTop = nextSliderTop
    IF hint <> lastHint THEN lastHint = hint: panelDirty = TRUE

    _DEST 0
    IF panelDirty THEN drawPanels
    showStage

    phaseT = phaseT + 1
    visualT = visualT + 1
    _DISPLAY
    nextFrame
LOOP

'The lessons -----------------------------------------------------------------------------------------

SUB defineSteps
    'Part 1
    chapter "What we are building"
    newStep "This is Pendulum", VGAME, 1
    say "Hold a button and the ball throws a string to the ceiling and swings. Let go and it flies. That is the whole game, in about 2000 lines of BASIC with no engine behind it."
    say "Here it plays by itself, but you can take over at any time. At the right are the numbers that give it its feel: change them and it becomes a different game."
    game "", "'Swing and flight", "CONST throwAngle"
    idea "'Hold:     swing"
    idea "'Let go:   fly"

    newStep "One game, two pictures", VGAME, 2
    say "The game happens in a flat world, with only x and y. The 2D view draws it as it is. The 3D view draws the very same numbers through a camera."
    say "So we first build the flat game (part 1), and then learn to look at it in 3D (part 2). None of the rules will change on the way."
    game "SUB drawScene", "IF view3D THEN", "END IF"
    game "SUB drawFlat", "SUB drawFlat", "END SUB"
    mark "drawBlocks": mark "drawBall2D": mark "drawParticles2D"

    chapter "The main loop"
    newStep "Move a little, draw, repeat", VLOOP, 1
    say "Nothing really moves on a screen. The game moves everything by a tiny step, draws the whole picture again, and does it 60 times a second. Each round is a frame."
    say "Watch one round in slow motion, then faster, until your eyes see movement. The part being run lights up in the code."
    idea "DO"
    idea "    readInput"
    idea ""
    idea "    IF holding THEN"
    idea "        IF state = FALLING THEN throwString"
    idea "    ELSE"
    idea "        IF state = SWINGING THEN state = FALLING"
    idea "    END IF"
    idea ""
    idea "    doPhysics"
    idea "    updateWorld"
    idea "    checkBlocks"
    idea "    IF ballHit THEN killBall"
    idea "    updateRings"
    idea "    doCamera"
    idea "    emitFire"
    idea "    doParticles"
    idea ""
    idea "    drawScene"
    idea "    _DISPLAY    'show it"
    idea "    _LIMIT 60   'wait for the next frame"
    idea "LOOP"

    chapter "Falling"
    newStep "Speed: how far it goes in each step", VFALL, 1
    say "The ball has a position and a velocity. In every step the velocity is added to the position, separately for x and for y."
    say "The blue arrow is the x speed, the pink one the y speed, and together they make the yellow one. With nothing else going on, the ball goes in a straight line, and the dots are evenly spaced."
    idea "ball.x = ball.x + ball.x.velocity"
    idea "ball.y = ball.y + ball.y.velocity"
    mark "ball.x = ball.x": mark "ball.y = ball.y"

    newStep "Gravity: the speed changes too", VFALL, 2
    say "Gravity adds a bit to the y speed in every step (y grows downwards on a screen). That single line bends the straight path into a curve."
    say "Look at the pink steps: each is a little longer than the one before. The blue ones are always the same, since gravity doesn't pull sideways."
    idea "ball.y.velocity = ball.y.velocity + gravity"
    idea ""
    idea "ball.x = ball.x + ball.x.velocity"
    idea "ball.y = ball.y + ball.y.velocity"
    mark "+ gravity"

    newStep "A gentle pull to the usual pace", VFALL, 3
    say "A real ball would keep its x speed forever. Here it always closes 1% of the distance to cruiseSpeed, so a slow ball recovers and a fast one calms down."
    say "You will see this trick everywhere in the game: value = value + (target - value) * a bit. It never jumps, it just gets there."
    game "SUB doPhysics", "ball.y.velocity = ball.y.velocity + gravity", "ball.y = ball.y + ball.y.velocity"
    mark "cruiseSpeed"

    chapter "The pendulum"
    newStep "An angle and a length give a place", VPEND, 1
    say "While it hangs, the ball can't be just anywhere: it is always one string length away from the point it hangs from. So the game keeps an angle, and works out x and y from it."
    say "SIN gives the part of the string that goes sideways (blue), COS the part that goes down (pink)."
    game "SUB doPhysics", "ball.x = ball.origin.x", "ball.y = ball.origin.y"
    mark "SIN(ball.angle)": mark "COS(ball.angle)"
    idea "'straight down:  angle = 0"
    idea "'   SIN(0) = 0    nothing sideways"
    idea "'   COS(0) = 1    the whole length down"

    newStep "Gravity turns it", VPEND, 2
    say "The string holds the ball, so only the part of gravity that points along the arc (pink) can move it. That part is SIN(angle): nothing at the bottom, more and more to the sides."
    say "It changes the spin, which is the speed of the angle, and the spin changes the angle. Just like falling, but going around. A real pendulum, with a nod to STxAxTIC, who brought the real math to this game."
    game "SUB doPhysics", "'A real pendulum", "ball.spin = ball.spin - gravity"
    game "SUB doPhysics", "ball.angle = ball.angle + ball.spin", "ball.angle = ball.angle"
    mark "ball.spin = ball.spin - gravity": mark "ball.angle = ball.angle + ball.spin"

    newStep "Cheating a little, so that it's fun", VPEND, 3
    say "A perfect pendulum only gives back the height it got, and the ball would soon crawl. So there is some help on the way down (blue), and a push on the way up (green)."
    say "But hanging on for too long costs speed (pink), so letting go at the right time matters. Speeds are divided by the length to become spin."
    game "SUB doPhysics", "'Some help on the way down", "IF ball.angle > .6"
    mark "cruiseSpeed": mark "climbForce": mark "* .95"

    newStep "Letting go", VPEND, 4
    say "A ball that swings always moves at a right angle to its string. That is its velocity: the spin times the length, split into x and y with COS and SIN again."
    say "The game keeps it up to date during the swing. So when the string is gone there is nothing to do: the ball is just falling again, with the speed it already had."
    game "SUB doPhysics", "ball.x.velocity = ball.arm", "ball.y.velocity = -ball.arm"
    game "FOR stepNumber", "waitForRelease = false", "IF state = SWINGING"
    mark "ball.x.velocity = ball.arm": mark "ball.y.velocity = -ball.arm": mark "state = FALLING"

    chapter "Throwing the string"
    newStep "Searching for the ceiling", VTHROW, 1
    say "Where does the string stick? Take small steps along a diagonal line, 5 pixels ahead each time, and after each one ask if the ceiling has been reached."
    say "TAN turns the angle into how much to go up for each step ahead. It is simple, it works with a ceiling of any shape, and computers don't mind repeating themselves."
    game "SUB throwString", "x = ball.x", "ball.origin.y"
    mark "x = x + 5": mark "TAN(throwAngle)": mark "LOOP UNTIL"

    newStep "From flying to swinging", VTHROW, 2
    say "The string takes 5 steps to get there: lerp gives the point that is a part of the way between two others. Then the ball stops being a falling thing and becomes a pendulum."
    say "Its length and its angle come from where it is. The part of its speed that goes around the string becomes the spin; the part that pulls on the string is lost."
    game "SUB doPhysics", "stretchLevel = stretchLevel + 20", "ball.spin = (ball.x.velocity"
    game "FUNCTION lerp!", "lerp! =", "lerp! ="
    mark "ball.arm = dist": mark "_ATAN2": mark "ball.spin = ("

    chapter "The world"
    newStep "A line that wanders", VWORLD, 1
    say "The world is a row of columns, 100 pixels wide each. It starts as a line through the middle, where the ball should fit."
    say "The slope changes a bit at random from one column to the next, and keeps most of what it was (95%), so the line makes smooth hills instead of noise. It can't climb too steeply: the ball has to be able to follow."
    game "SUB addZone", "slope = slope * .95", "midLine = midLine + slope"
    mark "slope = slope * .95": mark "midLine = midLine + slope"

    newStep "Open a gap", VWORLD, 2
    say "Half of the gap goes up from the line and half goes down. Those are the ceiling and the floor, and between them there is always enough room to fly."
    say "Every zone makes the gap a little smaller, down to a limit. That is all it takes to make the game harder as it goes."
    game "SUB addZone", "gap = 660", "IF gap < 560"
    idea "ceilY(c)  = midLine - gap / 2"
    idea "floorY(c) = midLine + gap / 2"
    mark "- gap / 2": mark "+ gap / 2": mark "gap = 660"

    newStep "Make it rough", VWORLD, 3
    say "Now each ceiling and each floor moves up or down on its own, by a random amount. The hills stay, but the edges look like a row of blocks."
    say "getRND reads from a list of random numbers that never changes, so zone 5 is different from zone 4, but it's the same zone 5 every time you play."
    game "SUB addZone", "setRand", "setRand"
    game "SUB addZone", "ceilY(c) = midLine", "colZone(c) = zone"
    mark "ceilY(c) =": mark "floorY(c) ="

    newStep "Two lists of numbers", VWORLD, 4
    say "This is the entire world: for each column, how low its ceiling is and how high its floor is. No image, no map."
    say "Drawing it takes one rectangle from the top of the screen to the ceiling, one from the floor to the bottom, and two thin ones for the lit edges. Odd and even columns get different colors. Remember these two lists: the 3D view uses them too."
    game "SUB drawBlocks", "x1 = sx(", "LINE (x1, y2)-(x2, y2 + 7)"
    mark "ceilY(column)": mark "floorY(column)"

    chapter "Crashing"
    newStep "Which column am I in?", VHIT, 1
    say "There may be hundreds of columns, but the ball doesn't have to look at them all. They are all 100 wide, so a division says which one it is in."
    say "INT throws the decimals away, and the + 1 is there because the list starts at 1. Good data makes for easy questions."
    game "FUNCTION columnAt&", "FUNCTION columnAt&", "END FUNCTION"
    mark "INT(x / blockSize)"

    newStep "Too high or too low?", VHIT, 2
    say "The ball is round, but a square around it is good enough. The columns from its left side to its right side are one or two. If its top is above their ceiling or its bottom is below their floor, that's a crash."
    say "The square is a bit smaller than the ball (85%). Players forgive a game that lets them get away with it, not one that cheats them."
    game "SUB checkBlocks", "SUB checkBlocks", "END SUB"
    mark "ball.radius * .85": mark "FOR c = columnAt": mark "ballHit = true"

    chapter "The 2D camera"
    newStep "The world goes by", VCAM, 1
    say "The ball travels for thousands of pixels, and the screen is only 1000 wide. So the screen shows a piece of the world: the yellow frame, that follows the ball."
    say "The ball is kept a third into the screen, to leave more room for what is coming. The offset lets the camera stay still while the ball waits for you, and then catch up smoothly."
    game "SUB doCamera", "SUB doCamera", "END SUB"
    mark "camera = _WIDTH / 3": mark "target = _HEIGHT / 2"

    newStep "From the world to the screen", VCAM, 2
    say "Everything is drawn through two short functions. Take a point of the world, move it along with the camera, and zoom out around the ball."
    say "This is the important idea of the whole program: the world has its own numbers, and a view is just a way to turn them into places on the screen. For 3D we will simply write another one."
    game "FUNCTION sx&", "FUNCTION sx&", "END FUNCTION"
    game "FUNCTION sy&", "FUNCTION sy&", "END FUNCTION"
    mark "sx& =": mark "sy& ="

    chapter "Rings"
    newStep "A circle, squashed", VRING, 1
    say "COS and SIN of an angle that goes all the way around make a circle. Multiply one of them by less than 1 and it gets narrow, as if the ring was turning away from you."
    say "The game uses 0.4. So the flat game already had a bit of fake 3D in it: your eyes take a narrow ring for a round one seen from the side."
    game "SUB drawRing2D", "FOR a = 0 TO", "CircleFill"
    mark "ringRadius * COS(a)": mark "ringRadius * .4 * SIN(a)"

    newStep "Hanging from a string", VRING, 2
    say "Some rings swing. This time it isn't physics: the angle just follows SIN of a clock, which goes back and forth between -1 and 1 forever."
    say "To tilt the ring, its points are measured along the string (u) and across it (w), and then those two directions are turned by the angle. Turning things with SIN and COS is also how the 3D camera will work."
    game "SUB updateRings", "ring(i).angle = .32", "ring(i).y = ring(i).anchorY"
    game "SUB drawRing2D", "tiltX =", "tiltY ="
    game "SUB drawRing2D", "CircleFill sx(ring(i).x + u * tiltX", "CircleFill"
    mark ".32 * SIN": mark "u * tiltX"

    newStep "Through the middle", VRING, 3
    say "The moment the ball gets past the ring, only one thing matters: how far from its center is it? Very near is the green center, not so far is the ring, and more than that is a miss."
    say "Each center in a row is worth one point more, up to 5. Touching just the ring gives 1 point and the streak is over."
    game "SUB updateRings", "IF ring(i).hit = 0 AND ball.x", "ringPoints = ringPoints + combo + 1"
    game "SUB updateRings", "burst ring(i).x, ring(i).y + ring(i).center", "ringPoints = ringPoints + 1"
    game "SUB updateRings", "ring(i).hit = 3", "combo = 0"

    chapter "Fire"
    newStep "The life of a particle", VFIRE, 1
    say "Fire is made of particles, and each one is a tiny falling ball: it has a position, a velocity and an acceleration. Flames accelerate upwards, because hot air rises."
    say "Air slows them down (8% per step), with a random nudge for turbulence. Each one also has an age and dies when its time comes."
    game "SUB doParticles", "particle(i).generation = particle(i).generation + 1", "particle(i).pos.x = particle(i).pos.x"
    game "SUB doParticles", "CASE FIRE", "particle(i).vel.y"
    mark "particle(i).vel.y + particle(i).acc.y": mark "pos.y + particle(i).vel.y": mark "* .92"

    newStep "Many of them, all the time", VFIRE, 2
    say "In each step the ball leaves at least 14 new flames. If they were all born where the ball is, a fast ball would leave a dotted line."
    say "So they are spread along the way it moved since the last step: f goes from 0 (here) to 1 (where it was before). They also inherit some of its speed. Now it's a tail."
    game "SUB emitFire", "total = 14", "particle(n).vel.y = particle(n).vel.y"
    mark "f = (i - RND) / total": mark "ball.x - dx * f"

    newStep "From white to red", VFIRE, 3
    say "The age of a flame picks its color: almost white when it is born, then yellow, orange, and a dark red that fades away. lerp again, this time between colors."
    say "They are see-through, so they add up where there are many, and the older ones are drawn first. That is why the fire looks hot around the ball."
    game "FUNCTION flameColor~&", "DIM f AS SINGLE", "END IF"

    newStep "Recycling", VFIRE, 4
    say "Hundreds of flames are born and die every second. Looking through all the slots of the array for a free one, or drawing the dead ones, would be a waste."
    say "So there are two lists: which slots are in use (warm colors) and which can be used again (blue). A new flame takes the last free one, and the array only grows if there are none."
    game "FUNCTION addParticle", "IF totalFree > 0 THEN", "newParticle = totalLive + 1"
    game "SUB doParticles", "'close the gaps", "totalLive = kept"
    mark "newParticle = freeParticle(totalFree)": mark "freeParticle(totalFree) = i"

    chapter "The 2D game, complete"
    newStep "Everything together", VGAME, 3
    say "A ball that falls or swings, two lists of numbers for the world, a camera that follows, rings to aim for, and fire. It is a complete game: play it!"
    say "And look at how it is drawn: first the background, then the blocks with the rings, the ball, and the fire. Whatever comes later covers what was there. Keep that in mind, because 3D is about to break it."
    game "SUB drawFlat", "SUB drawFlat", "END SUB"
    game "SUB updateWorld", "SUB updateWorld", "zone = colZone"
    game "SUB updateWorld", "IF columnAt(ball.x) + 80", "score = ringPoints"

    'Part 2
    chapter "A third number"
    newStep "The flat world, again", VSLAB, 1
    say "This looks like the 2D game, but it isn't: it is already the 3D view, with the camera right in front of a flat world."
    say "To leave the flat world, each point needs a third number: x goes right, y goes down, and z comes out of the screen, towards you. The ball, the rings and the blocks all have z = 0 for now. The physics never finds out."
    game "", "TYPE newVector", "END TYPE"
    mark "z AS SINGLE"

    newStep "Walk to the side", VSLAB, 2
    say "Now the camera moves to the side, and the truth comes out: the world is cut out of paper. It has a place in space, but no thickness."
    say "Notice what we already have, though. The far blocks already look smaller than the near ones. The next chapter shows how that works. Drag the picture to look around."
    idea "'the same corners as the 2D rectangles,"
    idea "'now with a z"
    idea "x1, ceilY(c), 0"
    idea "x2, ceilY(c), 0"

    newStep "Give it some depth", VSLAB, 3
    say "Each block gets a front at z = 50 and a back at z = -50. That's it: 100 wide, 100 deep. The ball still flies at z = 0, right through the middle."
    say "All the z values are multiplied by cam3D.depth, which goes from 0 to 1. It exists just so that the game can fold itself flat, as you see here. We will use it in chapter 23."
    game "", "CONST pillarFront", "CONST pillarFront"
    game "SUB toView", "dz = z * cam3D.depth", "dz = z"
    mark "pillarFront = 50": mark "z * cam3D.depth"

    chapter "Perspective"
    newStep "The screen is a window", VPERSP, 1
    say "Imagine that the screen is a window between your eye and the world. A line from your eye to each end of the orange post goes through the glass at some point. Draw the post between those points and it looks right."
    say "The small triangle at the window and the big one at the post have the same shape, so a division gives the size."
    idea "'the camera looks towards negative z,"
    idea "'so -eye.z is the distance"
    idea "screenX = centerX + eye.x * focus / -eye.z"
    idea "screenY = centerY - eye.y * focus / -eye.z"
    mark "screenX =": mark "screenY ="
    idea ""
    idea "'focus: from the eye to the window"

    newStep "Divide by the distance", VPERSP, 2
    say "Here are seven posts of the same height. Twice as far, half the size; three times as far, a third. This division is what makes a picture look 3D: everything else is about finding out the distance."
    say "In the game you won't see the division, as the graphics card does it: _MAPTRIANGLE takes x, y, z and does the rest. The yellow outlines of these lessons do it by hand, with the formula from the last step."
    game "SUB tri3D", "_MAPTRIANGLE", "_MAPTRIANGLE"
    idea "distance   size (focus 100, height 220)"
    idea "     105    210"
    idea "     210    105"
    idea "     315     70"
    idea "     420     52"

    chapter "A camera that turns"
    newStep "The problem", VTOVIEW, 1
    say "The division only works if the eye is at 0, 0, 0 and looks straight ahead. But our camera stands to the side of the world, far from it, turned to see what is coming."
    say "The solution is a bit funny. There is no camera to move: we move the whole world instead, until the camera is at 0, 0, 0 looking straight ahead. That is what toView does, in three moves."
    game "SUB toView", "SUB toView", "END SUB"

    newStep "First move: bring the camera to zero", VTOVIEW, 2
    say "Subtract the position of the camera from every point. Now the numbers say how far each point is from the camera, and not from the start of the world: follow the ones of the ball."
    say "It's just what sx and sy did in 2D. Note that dy is the other way around: on a screen y grows downwards, but in 3D up is positive."
    game "SUB toView", "SUB toView", "END SUB"
    mark "dx = x - cam3D.x": mark "dy = cam3D.y - y": mark "dz = z * cam3D.depth"

    newStep "Second move: turn", VTOVIEW, 3
    say "The camera is turned by about 32 degrees (yaw), so the world turns the other way around it. As with the hanging ring, each new direction takes a bit of the old ones: COS of one plus SIN of the other."
    say "Now eye.x says how far to the right of the camera a point is, and away how far ahead (negative means ahead). The green lines point straight up the map: that is where it looks."
    game "SUB toView", "SUB toView", "END SUB"
    mark "eye.x =": mark "away = dx"

    newStep "Third move: tilt", VTOVIEW, 4
    say "The camera is also a bit above the ball, looking down by some 9 degrees (pitch). It's the same kind of turn, now between the height and the distance."
    say "After it, the green arrow is level, and we have what the division needs: eye.x and eye.y, to the side and up, and eye.z, the distance. The small picture is just that, done for the edges of the blocks."
    game "SUB toView", "SUB toView", "END SUB"
    mark "eye.y =": mark "eye.z ="
    game "", "CONST cam3D.yaw", "CONST cam3D.ballX"

    chapter "Triangles"
    newStep "The only shape there is", VTRI, 1
    say "A graphics card can draw one thing: triangles. Three points are always flat, no matter where you put them, so filling the space between them is easy. Everything you see in 3D games is made of these."
    say "The numbers here are the x, y and z of each corner as seen by the camera. Watch z change as it turns."
    idea "_MAPTRIANGLE (u, v)-(u, v)-(u, v), image _"
    idea "    TO(x1, y1, z1)-(x2, y2, z2)-(x3, y3, z3)"
    mark "TO(x1, y1, z1)"

    newStep "Two of them make a rectangle", VTRI, 2
    say "Blocks have four corners, so quad3D takes four points and draws two triangles that share an edge: 1-2-3 and 1-3-4."
    say "It first runs each corner through toView. If any of them is behind the camera, or almost touching it, the rectangle is skipped, because dividing by a distance of zero or less makes no sense."
    game "SUB quad3D", "toView x1, y1, z1", "IF az > -5"
    game "SUB quad3D", "tri3D u, va, u, vb", "tri3D u, va, u, vc"
    mark "tri3D u, va, u, vb": mark "tri3D u, va, u, vc"

    newStep "Paint them with an image", VTRI, 3
    say "Each corner also gets a point (u, v) of an image, the texture. The card stretches the image so that those points land on the corners."
    say "In this game the textures aren't pictures of bricks, but strips of color that fade away. All four corners use the same u, so the strip fills the width, and v says how far down the strip each corner goes."
    game "SUB quad3D", "va = fogRow", "tri3D u, va, u, vc"
    mark "fogRow(surface": mark "blockTexture"

    chapter "Building a column"
    newStep "Start with the front", VCOLUMN, 1
    say "This is a column of the 2D game: between x1 and x2, with its ceiling at top. The front goes from there up, 1500 pixels, enough to leave the screen."
    say "Follow the numbers on the corners and find them in the highlighted line: 1 and 2 are the lower corners, 3 and 4 the upper ones. All of them have the z of pillarFront."
    game "SUB column3D", "x1 = (c - 1)", "quad3D side, bottom + 40"

    newStep "Then go inwards", VCOLUMN, 2
    say "The lit edge starts at the same corners 1 and 2, but 3 and 4 keep the y and change the z: from pillarFront to pillarBack. It is the bottom of the block, seen from below."
    say "In 2D this was a thin line drawn along the edge. Now it's a real surface, and gets thicker or thinner by itself as the camera moves."
    game "SUB column3D", "x1 = (c - 1)", "quad3D side, bottom + 40"

    newStep "And the side", VCOLUMN, 3
    say "Now x stays the same for all four corners. The side shows where the next column has a higher ceiling; elsewhere, the neighbor hides it."
    say "There is only one side and not two, because you can't see both at once. No back and no lid either: the camera never goes where they could be seen. The cheapest triangle is the one you don't draw."
    game "SUB column3D", "x1 = (c - 1)", "quad3D side, bottom + 40"

    newStep "The same for the floor", VCOLUMN, 4
    say "The floor is the ceiling upside down: front, lit edge and side, now starting at bottom and going down."
    say "So a column is made of the same two numbers as in 2D, ceilY and floorY. Everything else is a constant. That is why the 3D view needs no extra data at all."
    game "SUB column3D", "x1 = (c - 1)", "quad3D side, bottom + 40"

    newStep "A floor that goes on and on", VCOLUMN, 5
    say "With only the blocks, the world would look like a bridge in the middle of nowhere. So each column has a long floor behind it, 40 pixels lower, that goes back to z = -2700."
    say "And since each column has its own height, there is a step between one floor and the next one. That makes 8 rectangles in all."
    game "SUB column3D", "x1 = (c - 1)", "quad3D side, bottom + 40"

    chapter "A row of columns"
    newStep "One, two, sixty-three", VROW, 1
    say "Now repeat it. The game draws 63 columns around the ball in every frame, 16 behind and 46 ahead, and forgets about the rest of the world."
    say "About a thousand triangles, 60 times a second. For a graphics card that is close to nothing: modern games draw millions."
    game "SUB draw3D", "first = INT(ball.x", "NEXT"
    mark "FOR c = first - 16": mark "column3D c"

    newStep "Which side do we see?", VROW, 2
    say "Remember that each column has only one side? Here is how it chooses. If the column is to the right of the camera we see its left side, and if it is to the left, its right side."
    say "Stand in a corridor and look at the doors: you never see both sides of the same door frame. Drag to turn the camera and see the colors change."
    game "SUB column3D", "IF x1 > cam3D.x", "IF x1 > cam3D.x"
    mark "side = x1"

    chapter "Who is in front?"
    newStep "The later one wins, and that's wrong", VDEPTH, 1
    say "In 2D, what is drawn later covers what was there. In 3D that goes wrong: here the columns are drawn from left to right, so the far ones end up on top of the near ones."
    say "We could sort everything from far to near. But sorting takes time, and two things that go through each other have no right order at all."
    game "SUB draw3D", "FOR c = first - 16", "NEXT"
    mark "column3D c"

    newStep "Each pixel remembers its distance", VDEPTH, 2
    say "The depth buffer solves it, one pixel at a time. Besides the color, each pixel keeps how far away it is. A new triangle only gets the pixels where it is nearer than what is already there."
    say "Watch two triangles that go through each other. The second one is drawn later, but it loses wherever the first one is nearer. No sorting."
    idea "IF newDepth < depth(x, y) THEN"
    idea "    depth(x, y) = newDepth"
    idea "    PSET (x, y), newColor"
    idea "END IF"
    idea ""
    idea "'the card does it for every pixel"
    mark "newDepth < depth"

    newStep "Let the card do it", VDEPTH, 3
    say "These are the same columns in the same order, but with _DEPTHBUFFER ON. The order doesn't matter anymore."
    say "The buffer has to be cleared for every frame, or the last picture would hide the new one. And it has a LOCK mode: compare, but don't write. That one is for things you can see through, like fire, as we will see."
    game "SUB depth3D", "SELECT CASE mode", "END SELECT"
    game "SUB draw3D", "'The depth buffer can't", "depth3D DEPTHCLEAR"
    mark "_DEPTHBUFFER ON": mark "depth3D DEPTHCLEAR"

    chapter "Color and fog"
    newStep "Something is missing", VFOG, 1
    say "All the shapes are right, and yet it looks odd. The distant blocks are as strong as the near ones, and the world just stops where the columns end."
    say "The different surfaces do help: the sides are darker and the edges are bright, always the same, with no light to calculate. Next we add the air between you and the things."
    game "SUB makeBlockTextures", "SELECT CASE surface", "END SELECT"

    newStep "The fog is in the texture", VFOG, 2
    say "This image is made when the game starts. For each zone there are two columns, odd and even, with five strips: one for each kind of surface. Each strip goes from its own color to the color of the sky."
    say "Distance picks the row. Something near uses the top of its strip, and something far uses the bottom, where it is almost sky. Drag the slider."
    game "FUNCTION fogRow!", "FUNCTION fogRow!", "END FUNCTION"
    game "SUB makeBlockTextures", "FOR v = 0 TO 31", "f = v / 31"
    mark "(-vz - 1500) / 4500": mark "surface * 32"

    newStep "Air", VFOG, 3
    say "Up to 1500 away nothing changes, and then the color goes little by little into the sky. The end of the world is still there, but it has almost exactly the color of what is behind it."
    say "It's an old trick: it gives a sense of distance, hides where the drawing stops, and costs nothing, because the colors were ready from the start."
    game "FUNCTION fogRow!", "f = (-vz", "IF f < 0"
    game "SUB drawSky3D", "SUB drawSky3D", "END SUB"
    mark "(-vz - 1500)": mark "skyTexture"

    chapter "Sprites"
    newStep "Little pictures", VSPRITE, 1
    say "A round ball made of triangles would need hundreds of them. Instead, the ball, the glow, the flames and the smoke are small pictures with see-through edges, called sprites."
    say "They are drawn with BASIC when the game starts, dot by dot: opaque up to a distance from the center, and fading from there. The lines are the cross-section of a glowing tube."
    game "SUB makeSprites", "makeSprite 0,", "NEXT"
    game "SUB makeSprites", "makeLine WHITELINE", "makeLine STRINGLINE"
    game "SUB makeSprites", "FOR i = 0 TO flameSteps", "makeLine i"

    newStep "Always facing you", VSPRITE, 2
    say "A picture on a card gives itself away as soon as the camera turns (left). A sprite never does (right), since it is always turned to the camera. A ball looks the same from everywhere, so nobody notices."
    say "It's surprisingly easy: pass only the center through toView, and add the radius afterwards, when right is already right and up is up."
    game "SUB sprite3D", "toView x, y, z", "tri3D u1, 1, u2, v2"
    mark "toView x, y, z": mark "vx - r, vy + r"

    newStep "Fire with volume", VSPRITE, 3
    say "The flames are the same particles as in 2D. They always had a z, but the 2D view didn't look at it: they start somewhere inside the ball, and drift towards you or away from you."
    say "Turn the picture around and the tail is as thick as it is tall. The hottest flames are drawn last, so it glows from the inside."
    game "FUNCTION addParticle", "CASE FIRE", "particle(newParticle).vel.z"
    game "SUB draw3D", "'flames are drawn from cold", "IF c \ 4 = pass"
    mark "pos.z = (RND": mark "vel.z = (RND": mark "FLAME + c"

    chapter "Rings you can fly through"
    newStep "A line with thickness", VRINGS3D, 1
    say "3D has no lines, only triangles. So a line is a thin rectangle that always faces the camera. Both ends go through toView, and then each one gets two corners, half the thickness to each side."
    say "To each side means at a right angle: swap x and y, and change one sign. Dividing by the length l makes the arrow 1 long, so it can be made as long as we want."
    game "SUB line3D", "l = dist(ax", "tri3D u, 1, u, 62, u, 1"
    mark "nx = -(by - ay)": mark "ny = (bx - ax)"

    newStep "Forty lines make a circle", VRINGS3D, 2
    say "Now the ring is really round. Its circle goes up and down (y, with COS) and in and out of the screen (z, with SIN), so it faces the way the ball flies."
    say "Do you remember the 0.4 of the flat ring? It isn't needed: the camera makes the ring look narrow, by just as much as it should."
    game "SUB circle3D", "FOR n = 0 TO segments", "NEXT"
    mark "radius * COS": mark "radius * SIN": mark "line3D x1, y1, z1"

    newStep "Behind the ball, in front of the ball", VRINGS3D, 3
    say "Fire, glow and lines have soft, see-through edges. They can't write to the depth buffer: their empty corners would cut holes in whatever is behind them. So among them order matters again."
    say "The ring is split in two halves. First the far one (green here), then the ball, then the near one. And the ball goes through it."
    game "SUB draw3D", "drawRings3D false", "drawRings3D false"
    game "SUB draw3D", "IF showBall THEN sprite3D ball.x, ball.y, 0, ball.radius * 1.25", "drawRings3D true"
    game "SUB circle3D", "isNear = FALSE", "IF n > 0 AND isNear"

    chapter "One frame, layer by layer"
    newStep "The whole picture", VLAYERS, 1
    say "This is the order of a 3D frame. First the sky, with the depth buffer locked, so that nothing can ever be behind it. Then the blocks, with the buffer on. Then it is locked again for everything that glows: blocks can hide it, but it can't hide anything."
    say "The text comes last, on a layer of its own."
    game "SUB draw3D", "drawSky3D previousZone", "'glowing things are hidden"
    idea "depth3D DEPTHLOCK"
    idea "line3D ...    'the gates between zones"
    idea "drawRings3D false"
    idea "line3D ...    'the string"
    idea "sprite3D ...  'smoke"
    idea "sprite3D ...  'glow, then flames"
    idea "line3D ...    'sparks"
    idea "sprite3D ...  'the ball"
    idea "drawRings3D true"
    idea "showHUD       'text"

    chapter "Folding it back to 2D"
    newStep "The V key", VMORPH, 1
    say "When you press V the picture doesn't jump. Four things go back to zero together: the depth of the world, both turns of the camera, and its offset. The distance is lerped too."
    say "In the end the camera is right in front of a flat world, at the distance where 1 pixel of it is as big as in the 2D view. We are back at the paper world of chapter 12."
    game "SUB draw3D", "cam3D.depth = viewBlend", "cam3D.pitchCos ="
    mark "cam3D.depth = viewBlend": mark "ballZ = lerp": mark "cam3D.yaw * cam3D.depth": mark "cam3D.pitch * cam3D.depth"

    newStep "The switch nobody sees", VMORPH, 2
    say "At that point the two views put everything in the same place. The pink lines are where the 2D view draws its edges: look at the blocks landing on them."
    say "So for the last 5% of the way the 2D picture fades in over the 3D one. Two different programs draw the same world, and you can't tell where one ends and the other begins."
    game "SUB drawScene", "CLS , _RGBA32", "END IF"
    mark "opacity = 1 - cam3D.depth": mark "showFlatLayer opacity"

    chapter "Now it's yours"
    newStep "Play with the numbers", VPLAY, 1
    say "That was all of it: a ball, two lists, a camera, triangles, and an order to draw them. Now change things. What if gravity was low? What if the camera was much farther away?"
    say "Then try it in pendulum.bas. All the numbers of the sliders are at the top of the file. Some ideas: new colors in the palettes, a ring that goes up and down, a wall that opens and closes."
    game "", "CONST gravity", "CONST cruiseSpeed"
    game "", "CONST cam3D.yaw", "CONST cam3D.ballX"
    game "", "palettes:", "DATA 66"
    idea "'the game is at"
    idea "'github.com/FellippeHeitor/Pendulum"
END SUB

'Lessons ---------------------------------------------------------------------------------------------

SUB srcAt (n AS LONG)
    'the next lines of code start at this line of pendulum.bas
    nextGameLine = n
END SUB

SUB src (text$)
    'a line of pendulum.bas
    totalGameLines = totalGameLines + 1
    IF totalGameLines > UBOUND(gameLine) THEN
        REDIM _PRESERVE gameLine(1 TO totalGameLines + 999) AS STRING
        REDIM _PRESERVE gameLineNumber(1 TO totalGameLines + 999) AS LONG
        REDIM _PRESERVE gameLineUsed(1 TO totalGameLines + 999) AS _BYTE
    END IF
    gameLine(totalGameLines) = text$
    gameLineNumber(totalGameLines) = nextGameLine
    nextGameLine = nextGameLine + 1
END SUB

SUB loadGameFile (file$)
    'the whole game, to choose the excerpts again
    DIM l$
    IF NOT _FILEEXISTS(file$) THEN problems = "Not found: " + file$ + CHR$(10): EXIT SUB
    srcAt 1
    OPEN file$ FOR INPUT AS #1
    DO UNTIL EOF(1)
        LINE INPUT #1, l$
        src l$
    LOOP
    CLOSE #1
END SUB

SUB writeExcerpts (file$)
    'the lines of the game that the lessons use, as a SUB to be pasted in this file
    DIM i AS LONG, j AS LONG, l$, q$, wasUsed AS _BYTE
    q$ = CHR$(34)
    OPEN file$ FOR OUTPUT AS #1
    PRINT #1, problems;
    PRINT #1, "SUB defineGameLines"
    PRINT #1, "    'The lines of pendulum.bas that the lessons show. Written by the option -excerpts."
    FOR i = 1 TO totalGameLines
        IF gameLineUsed(i) THEN
            IF NOT wasUsed THEN PRINT #1, "    srcAt" + STR$(gameLineNumber(i))
            l$ = gameLine(i)
            j = INSTR(l$, q$)
            DO WHILE j > 0
                l$ = LEFT$(l$, j - 1) + q$ + " + CHR$(34) + " + q$ + MID$(l$, j + 1)
                j = INSTR(j + 16, l$, q$)
            LOOP
            PRINT #1, "    src " + q$ + l$ + q$
        END IF
        wasUsed = gameLineUsed(i)
    NEXT
    PRINT #1, "END SUB"
    CLOSE #1
END SUB

SUB chapter (title$)
    totalChapters = totalChapters + 1
    chapterTitle(totalChapters) = title$
    chapterStart(totalChapters) = totalSteps + 1
END SUB

SUB newStep (title$, visual AS LONG, phase AS LONG)
    totalSteps = totalSteps + 1
    lessonTitle(totalSteps) = title$
    lesson(totalSteps).chapter = totalChapters
    lesson(totalSteps).visual = visual
    lesson(totalSteps).phase = phase
    lesson(totalSteps).firstCode = totalCode + 1
    lesson(totalSteps).lastCode = totalCode
END SUB

SUB say (text$)
    IF LEN(lessonText(totalSteps)) THEN lessonText(totalSteps) = lessonText(totalSteps) + " "
    lessonText(totalSteps) = lessonText(totalSteps) + text$
END SUB

SUB mark (text$)
    'every line of code with this text in it gets highlighted
    lessonMarks(totalSteps) = lessonMarks(totalSteps) + text$ + CHR$(10)
END SUB

SUB addCode (text$, kind AS _BYTE)
    totalCode = totalCode + 1
    codeText(totalCode) = text$
    codeKind(totalCode) = kind
    lesson(totalSteps).lastCode = totalCode
END SUB

SUB idea (text$)
    'a line of code written for the lesson
    DIM isNew AS _BYTE
    IF lesson(totalSteps).lastCode < lesson(totalSteps).firstCode THEN
        isNew = TRUE
    ELSEIF codeKind(totalCode) <> CODEIDEA THEN
        isNew = TRUE
    END IF
    IF isNew THEN addCode "The idea", CODEHEAD
    addCode text$, CODEIDEA
END SUB

SUB game (after$, from$, until$)
    'Lines of pendulum.bas: from the one that starts with from$, somewhere after the one that starts
    'with after$, to the one that starts with until$
    DIM i AS LONG, j AS LONG, first AS LONG, last AS LONG, indent AS LONG, n AS LONG
    first = 1
    IF LEN(after$) THEN
        first = findLine(after$, 1)
        IF first THEN gameLineUsed(first) = TRUE
    END IF
    IF first THEN first = findLine(from$, first)
    IF first THEN
        IF LEN(until$) THEN last = findLine(until$, first) ELSE last = first
    END IF
    IF last = 0 THEN
        addCode "(changed in pendulum.bas: " + from$ + ")", CODEHEAD
        problems = problems + "Step" + STR$(totalSteps) + ": not found: " + after$ + " / " + from$ + " / " + until$ + CHR$(10)
        EXIT SUB
    END IF
    addCode "pendulum.bas, line " + num$(gameLineNumber(first), 0), CODEHEAD
    indent = 999
    FOR i = first TO last
        n = LEN(gameLine(i)) - LEN(LTRIM$(gameLine(i)))
        IF LEN(LTRIM$(gameLine(i))) > 0 AND n < indent THEN indent = n
    NEXT
    FOR j = first TO last
        addCode MID$(gameLine(j), indent + 1), CODEGAME
        gameLineUsed(j) = TRUE
    NEXT
END SUB

FUNCTION findLine& (text$, first AS LONG)
    DIM i AS LONG
    FOR i = first TO totalGameLines
        IF LEFT$(LTRIM$(gameLine(i)), LEN(text$)) = text$ THEN findLine& = i: EXIT FUNCTION
    NEXT
END FUNCTION

SUB checkLessons (file$)
    DIM i AS LONG, j AS LONG, n AS LONG, m$, p AS LONG, q AS LONG, found AS _BYTE
    FOR i = 1 TO totalSteps
        n = drawText(0, 0, stageW - 48, lessonText(i), FALSE)
        IF n > 5 THEN problems = problems + "Step" + STR$(i) + ": text has" + STR$(n) + " lines" + CHR$(10)
        n = drawCode(i, FALSE)
        IF n > footTop - 8 THEN problems = problems + "Step" + STR$(i) + ": code ends at y =" + STR$(n) + CHR$(10)
        m$ = lessonMarks(i): p = 1
        DO
            q = INSTR(p, m$, CHR$(10))
            IF q = 0 THEN EXIT DO
            found = FALSE
            FOR j = lesson(i).firstCode TO lesson(i).lastCode
                IF INSTR(codeText(j), MID$(m$, p, q - p)) > 0 THEN found = TRUE
            NEXT
            IF NOT found THEN problems = problems + "Step" + STR$(i) + ": nothing to highlight for " + MID$(m$, p, q - p) + CHR$(10)
            p = q + 1
        LOOP
    NEXT
    OPEN file$ FOR OUTPUT AS #1
    PRINT #1, problems;
    PRINT #1, "Checked"; totalSteps; "steps in"; totalChapters; "chapters"
    CLOSE #1
END SUB

SUB goToStep (n AS LONG)
    DIM oldVisual AS LONG, i AS LONG
    IF current > 0 THEN oldVisual = lesson(current).visual
    current = n
    phaseT = 0
    showContents = FALSE
    IF lesson(n).visual <> oldVisual THEN
        visualT = 0
        orbitYaw = 0: orbitPitch = 0
    END IF
    FOR i = 1 TO UBOUND(sliderTouched): sliderTouched(i) = FALSE: NEXT
    sliderGrab = 0
    fogScale = 1: quadGrow = 1: columnParts = 255: growPart = 0: segmentLimit = 40
    gravity = .15: cruiseSpeed = 8.2
    gameYaw = -.55: gamePitch = .15: gameDistance = 900
    projX = stageW / 2: projY = stageH / 2: projFocus = focus
    cam3D.depth = 1
    demo.t = 0: demo.n = 0: totalTrail = 0
    combo = 0: glowRadius = 3
    totalLive = 0: totalFree = 0
    userPlaying = 0
    activeMarks = lessonMarks(n)
    panelDirty = TRUE
END SUB

SUB setMarks (text$)
    'for code that lights up along with the animation
    IF activeMarks <> text$ + CHR$(10) THEN activeMarks = text$ + CHR$(10): panelDirty = TRUE
END SUB

'Input -----------------------------------------------------------------------------------------------

SUB readInput
    DIM wasDown AS _BYTE, i AS LONG, onStage AS _BYTE, b AS LONG
    wasDown = mouseDown
    WHILE _MOUSEINPUT: WEND
    mx = _MOUSEX: my = _MOUSEY
    mouseDown = _MOUSEBUTTON(1)
    mouseClick = mouseDown AND NOT wasDown
    IF NOT mouseDown THEN sliderGrab = 0: orbiting = FALSE
    onStage = mx < stageW AND my >= stageTop AND my < stageTop + stageH

    b = 0
    IF my > footTop AND my < winH THEN
        IF mx > 24 AND mx < 164 THEN b = 1
        IF mx > 176 AND mx < 316 THEN b = 2
        IF mx > 328 AND mx < 468 THEN b = 3
    END IF
    IF b <> hoverButton THEN hoverButton = b: panelDirty = TRUE

    k = _KEYHIT
    SELECT CASE k
        CASE 27
            $IF WEB THEN
                showContents = FALSE 'nowhere to quit to in a browser
            $ELSE
                IF showContents THEN showContents = FALSE ELSE SYSTEM
            $END IF
        CASE 19712, 20736: IF current < totalSteps THEN goToStep current + 1
        CASE 19200, 18688: IF current > 1 THEN goToStep current - 1
        CASE ASC("c"), ASC("C"), 9: showContents = NOT showContents
    END SELECT

    IF mouseClick THEN
        SELECT CASE b
            CASE 1: IF current > 1 THEN goToStep current - 1
            CASE 2: IF current < totalSteps THEN goToStep current + 1
            CASE 3: showContents = NOT showContents
        END SELECT
        IF showContents AND onStage THEN
            i = contentsAt(mx, my - stageTop)
            IF i > 0 THEN goToStep chapterStart(i): mouseClick = FALSE 'or it would reach what the new step has there
        ELSEIF onStage AND my - stageTop < sliderTop THEN
            orbiting = TRUE
            orbitX = mx: orbitY = my
        END IF
    END IF
    'orbiting only says that the button went down on the picture; pictures that don't turn use it to swing
    holding = NOT showContents AND (_KEYDOWN(13) OR _KEYDOWN(32) OR orbiting)
END SUB

SUB useOrbit (minPitch AS SINGLE, maxPitch AS SINGLE, basePitch AS SINGLE)
    'lets the mouse turn the camera
    orbitOn = TRUE
    IF orbiting THEN
        orbitYaw = orbitYaw + (mx - orbitX) * .005
        orbitPitch = orbitPitch + (my - orbitY) * .004
        orbitX = mx: orbitY = my
    END IF
    IF orbitYaw > .9 THEN orbitYaw = .9
    IF orbitYaw < -.7 THEN orbitYaw = -.7
    IF orbitPitch + basePitch > maxPitch THEN orbitPitch = maxPitch - basePitch
    IF orbitPitch + basePitch < minPitch THEN orbitPitch = minPitch - basePitch
END SUB

FUNCTION slider! (id AS LONG, x AS SINGLE, y AS SINGLE, w AS SINGLE, label$, lowest AS SINGLE, highest AS SINGLE, value AS SINGLE)
    'Draws a slider and gives back its value, changed if the mouse is dragging it
    DIM v AS SINGLE, f AS SINGLE, msy AS SINGLE
    v = value
    msy = my - stageTop
    IF y - 24 < nextSliderTop THEN nextSliderTop = y - 24
    IF mouseClick AND mx > x - 12 AND mx < x + w + 12 AND msy > y - 12 AND msy < y + 14 THEN sliderGrab = id: sliderTouched(id) = TRUE
    IF sliderGrab = id THEN
        f = (mx - x) / w
        IF f < 0 THEN f = 0
        IF f > 1 THEN f = 1
        v = lowest + (highest - lowest) * f
    END IF
    f = (v - lowest) / (highest - lowest)
    IF f < 0 THEN f = 0
    IF f > 1 THEN f = 1
    LINE (x - 14, y - 26)-(x + w + 14, y + 14), &HD0141220~&, BF
    LINE (x, y - 2)-(x + w, y + 2), cLine, BF
    LINE (x, y - 2)-(x + w * f, y + 2), cOrange, BF
    CircleFill x + w * f, y, 7, cOrange
    txt x, y - 24, label$, cText
    slider! = v
END FUNCTION

'Panels ----------------------------------------------------------------------------------------------

SUB loadFonts
    DIM mono$, sans$, bold$, f$, i AS LONG
$IF WEB THEN
    'whatever the browser has, in sizes that match QB64's, which include the space between lines
    codeFont = _LOADFONT("Menlo, Consolas, 'DejaVu Sans Mono', monospace", 13)
    textFont = _LOADFONT("Arial, 'Liberation Sans', sans-serif", 17.4)
    labelFont = _LOADFONT("Arial, 'Liberation Sans', sans-serif", 14.8)
    titleFont = _LOADFONT("Arial, 'Liberation Sans', sans-serif", "bold 23.5px")
$ELSE
    RESTORE fontFiles
    FOR i = 1 TO 12
        READ f$
        IF _FILEEXISTS(f$) THEN
            IF (i - 1) MOD 3 = 0 AND LEN(mono$) = 0 THEN mono$ = f$
            IF (i - 1) MOD 3 = 1 AND LEN(sans$) = 0 THEN sans$ = f$
            IF (i - 1) MOD 3 = 2 AND LEN(bold$) = 0 THEN bold$ = f$
        END IF
    NEXT
    IF LEN(mono$) THEN codeFont = _LOADFONT(mono$, 15, "MONOSPACE")
    IF LEN(sans$) THEN textFont = _LOADFONT(sans$, 20): labelFont = _LOADFONT(sans$, 17)
    IF LEN(bold$) THEN titleFont = _LOADFONT(bold$, 27)
    IF codeFont <= 0 THEN codeFont = 16
    IF textFont <= 0 THEN textFont = 16
    IF labelFont <= 0 THEN labelFont = 16
    IF titleFont <= 0 THEN titleFont = 16
$END IF
    EXIT SUB
    fontFiles:
    DATA "/System/Library/Fonts/Menlo.ttc","/System/Library/Fonts/Supplemental/Arial.ttf","/System/Library/Fonts/Supplemental/Arial Bold.ttf"
    DATA "C:\Windows\Fonts\consola.ttf","C:\Windows\Fonts\arial.ttf","C:\Windows\Fonts\arialbd.ttf"
    DATA "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf","/usr/share/fonts/truetype/dejavu/DejaVuSans.ttf","/usr/share/fonts/truetype/dejavu/DejaVuSans-Bold.ttf"
    DATA "/usr/share/fonts/TTF/DejaVuSansMono.ttf","/usr/share/fonts/TTF/DejaVuSans.ttf","/usr/share/fonts/TTF/DejaVuSans-Bold.ttf"
END SUB

SUB drawPanels
    DIM n AS LONG, s$
    panelDirty = FALSE
    'all but the stage
    LINE (0, 0)-(winW, stageTop - 1), cPanel, BF
    LINE (0, textTop)-(stageW - 1, winH), cPanel, BF
    LINE (codeLeft, stageTop)-(winW, winH), &HFF110F19~&, BF
    LINE (codeLeft, stageTop)-(codeLeft, winH), cLine

    LINE (0, stageTop - 3)-(winW, stageTop - 1), cLine, BF
    LINE (0, stageTop - 3)-(winW * current / totalSteps, stageTop - 1), cOrange, BF
    _FONT labelFont
    n = lesson(current).chapter
    IF n < chapterOf3D THEN s$ = "Part 1: the 2D game" ELSE s$ = "Part 2: the same world in 3D"
    COLOR cDim: _PRINTSTRING (24, 12), s$
    s$ = num$(n, 0) + ".  " + chapterTitle(n)
    COLOR cText: _PRINTSTRING (stageW / 2 - _PRINTWIDTH(s$) / 2, 12), s$
    s$ = "Step " + num$(current, 0) + " of " + num$(totalSteps, 0)
    COLOR cDim: _PRINTSTRING (winW - 24 - _PRINTWIDTH(s$), 12), s$

    _FONT titleFont
    COLOR cOrange: _PRINTSTRING (24, textTop + 10), lessonTitle(current)
    n = drawText(24, textTop + 44, stageW - 48, lessonText(current), TRUE)

    button 1, 24, "<  Back", current > 1
    button 2, 176, "Next  >", current < totalSteps
    button 3, 328, "C  Contents", TRUE
    _FONT labelFont
    COLOR cGreen: _PRINTSTRING (stageW - 24 - _PRINTWIDTH(hint), footTop + 14), hint
    n = drawCode(current, TRUE)
END SUB

FUNCTION chapterOf3D&
    chapterOf3D& = 12
END FUNCTION

SUB button (id AS LONG, x AS LONG, text$, enabled AS _BYTE)
    DIM c AS _UNSIGNED LONG
    c = cLine
    IF hoverButton = id AND enabled THEN c = &HFF5A5480~&
    IF id = 2 AND enabled THEN
        c = &HFFB86A10~&
        IF hoverButton = id THEN c = &HFFD98520~&
    END IF
    LINE (x, footTop + 6)-STEP(140, 32), c, BF
    _FONT labelFont
    IF enabled THEN COLOR cWhite ELSE COLOR &HFF6A6684~&
    _PRINTSTRING (x + 70 - _PRINTWIDTH(text$) / 2, footTop + 14), text$
END SUB

FUNCTION drawText& (x AS LONG, y AS LONG, w AS LONG, text$, visible AS _BYTE)
    'Word-wrapped text. Returns how many lines it takes.
    DIM p AS LONG, q AS LONG, word$, row$, lines AS LONG
    _FONT textFont
    COLOR cText
    p = 1
    DO WHILE p <= LEN(text$)
        q = INSTR(p, text$, " ")
        IF q = 0 THEN q = LEN(text$) + 1
        word$ = MID$(text$, p, q - p)
        IF LEN(row$) > 0 AND _PRINTWIDTH(row$ + " " + word$) > w THEN
            IF visible THEN _PRINTSTRING (x, y + lines * 24), row$
            lines = lines + 1
            row$ = word$
        ELSEIF LEN(row$) THEN
            row$ = row$ + " " + word$
        ELSE
            row$ = word$
        END IF
        p = q + 1
    LOOP
    IF visible THEN _PRINTSTRING (x, y + lines * 24), row$
    drawText& = lines + 1
END FUNCTION

FUNCTION drawCode& (n AS LONG, visible AS _BYTE)
    'Code of a step, long lines wrapped. Returns where it ends.
    DIM i AS LONG, y AS LONG, rest$, piece$, columns AS LONG, indent AS LONG, p AS LONG, lit AS _BYTE
    _FONT codeFont
    columns = (codeW - 40) \ _PRINTWIDTH("W")
    y = stageTop + 10
    FOR i = lesson(n).firstCode TO lesson(n).lastCode
        IF codeKind(i) = CODEHEAD THEN
            IF i > lesson(n).firstCode THEN y = y + 12
            IF visible THEN
                COLOR cDim: _PRINTSTRING (codeLeft + 20, y), codeText(i)
                LINE (codeLeft + 30 + _PRINTWIDTH(codeText(i)), y + 8)-(winW - 20, y + 8), cLine
            END IF
            y = y + 24
        ELSE
            rest$ = codeText(i)
            indent = LEN(rest$) - LEN(LTRIM$(rest$)) + 4
            lit = visible AND isMarked(codeText(i))
            inComment = FALSE
            DO
                piece$ = rest$
                IF LEN(rest$) > columns THEN
                    p = columns
                    DO WHILE p > indent + 10 AND MID$(rest$, p, 1) <> " ": p = p - 1: LOOP
                    IF p <= indent + 10 THEN p = columns
                    piece$ = LEFT$(rest$, p)
                    rest$ = SPACE$(indent) + LTRIM$(MID$(rest$, p + 1))
                ELSE
                    rest$ = ""
                END IF
                IF lit THEN
                    LINE (codeLeft + 1, y - 1)-(winW, y + 16), &HFF3B2E14~&, BF
                    LINE (codeLeft + 1, y - 1)-(codeLeft + 5, y + 16), cOrange, BF
                END IF
                IF visible THEN codeRow codeLeft + 20, y, piece$
                y = y + 18
            LOOP WHILE LEN(rest$)
        END IF
    NEXT
    drawCode& = y
END FUNCTION

FUNCTION isMarked%% (text$)
    DIM p AS LONG, q AS LONG
    p = 1
    DO
        q = INSTR(p, activeMarks, CHR$(10))
        IF q = 0 THEN EXIT FUNCTION
        IF q > p THEN
            IF INSTR(text$, MID$(activeMarks, p, q - p)) > 0 THEN isMarked%% = TRUE: EXIT FUNCTION
        END IF
        p = q + 1
    LOOP
END FUNCTION

SUB codeRow (x AS LONG, y AS LONG, text$)
    'One row of code, colored. Sets inComment if it ends in one, for the next row of a wrapped line.
    DIM i AS LONG, j AS LONG, ch$, w AS LONG, c AS _UNSIGNED LONG, word$
    w = _PRINTWIDTH("W")
    i = 1
    DO WHILE i <= LEN(text$)
        ch$ = MID$(text$, i, 1)
        j = i + 1
        IF ch$ = " " THEN
            'nothing to draw
        ELSEIF inComment OR ch$ = "'" THEN
            inComment = TRUE
            c = &HFF8CB08A~&
            j = LEN(text$) + 1
        ELSEIF ch$ = CHR$(34) THEN
            c = &HFFF0B48C~&
            j = INSTR(i + 1, text$, CHR$(34)) + 1
            IF j = 1 THEN j = LEN(text$) + 1
        ELSEIF isWord(ch$) THEN
            DO WHILE j <= LEN(text$)
                IF NOT isWord(MID$(text$, j, 1)) THEN EXIT DO
                j = j + 1
            LOOP
            word$ = MID$(text$, i, j - i)
            c = cText
            IF INSTR("0123456789.", ch$) THEN c = &HFFC8A0FF~&
            IF INSTR(keywords, "|" + word$ + "|") THEN c = cBlue
        ELSE
            c = cDim
        END IF
        IF ch$ <> " " THEN COLOR c: _PRINTSTRING (x + (i - 1) * w, y), MID$(text$, i, j - i)
        i = j
    LOOP
END SUB

FUNCTION isWord%% (ch$)
    SELECT CASE ch$
        CASE "A" TO "Z", "a" TO "z", "0" TO "9", "_", ".": isWord%% = TRUE
    END SELECT
END FUNCTION

FUNCTION contentsAt& (x AS SINGLE, y AS SINGLE)
    'the chapter at this place of the contents page
    DIM i AS LONG
    IF y < 90 THEN EXIT FUNCTION
    i = INT((y - 90) / 34)
    IF x < stageW / 2 THEN
        IF i < chapterOf3D - 1 THEN contentsAt& = i + 1
    ELSE
        i = i + chapterOf3D
        IF i <= totalChapters THEN contentsAt& = i
    END IF
END FUNCTION

SUB drawContents
    DIM i AS LONG, x AS LONG, y AS LONG, over AS LONG, c AS _UNSIGNED LONG
    hint = "Click a chapter"
    over = contentsAt(mx, my - stageTop)
    IF mx >= stageW THEN over = 0
    big 40, 34, "The 2D game", cOrange
    big stageW / 2 + 20, 34, "The same world in 3D", cOrange
    FOR i = 1 TO totalChapters
        IF i < chapterOf3D THEN x = 40: y = 90 + (i - 1) * 34 ELSE x = stageW / 2 + 20: y = 90 + (i - chapterOf3D) * 34
        IF i = over THEN LINE (x - 14, y)-STEP(stageW / 2 - 50, 31), cLine, BF
        c = cText
        IF i = lesson(current).chapter THEN c = cOrange
        txt x, y + 8, num$(i, 0) + ".  " + chapterTitle(i), c
    NEXT
END SUB

'Drawing on the stage --------------------------------------------------------------------------------

FUNCTION num$ (v AS SINGLE, decimals AS LONG)
    DIM s$, n AS _INTEGER64, scale AS LONG
    scale = 10 ^ decimals
    n = _ROUND(ABS(v) * scale)
    s$ = LTRIM$(STR$(n \ scale))
    IF decimals > 0 THEN s$ = s$ + "." + RIGHT$("0000" + LTRIM$(STR$(n MOD scale)), decimals)
    IF v < 0 AND n > 0 THEN s$ = "-" + s$
    num$ = s$
END FUNCTION

SUB txt (x AS SINGLE, y AS SINGLE, text$, c AS _UNSIGNED LONG)
    _FONT labelFont
    COLOR c
    _PRINTSTRING (x, y), text$
END SUB

SUB big (x AS SINGLE, y AS SINGLE, text$, c AS _UNSIGNED LONG)
    _FONT titleFont
    COLOR c
    _PRINTSTRING (x, y), text$
END SUB

SUB tag (x AS SINGLE, y AS SINGLE, text$, c AS _UNSIGNED LONG)
    'text over a dark plate, centered at x, y
    DIM w AS LONG
    _FONT labelFont
    w = _PRINTWIDTH(text$)
    LINE (x - w / 2 - 7, y - 12)-(x + w / 2 + 7, y + 12), &HE0141220~&, BF
    COLOR c
    _PRINTSTRING (x - w / 2, y - 9), text$
END SUB

SUB tri2D (x1 AS SINGLE, y1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, x3 AS SINGLE, y3 AS SINGLE, c AS _UNSIGNED LONG)
$IF WEB THEN
$IF JAVASCRIPT THEN
    var g = QB.getImage(QB.func__Dest()).getContext("2d");
    g.fillStyle = QB.colorToRGB(c).rgba();
    g.beginPath(); g.moveTo(x1, y1); g.lineTo(x2, y2); g.lineTo(x3, y3); g.fill();
$END IF
$ELSE
    DIM d AS LONG
    d = _DEST
    _DEST solidTexture
    PSET (0, 0), c
    _DEST d
    _MAPTRIANGLE (0, 0)-(0, 0)-(0, 0), solidTexture TO(x1, y1)-(x2, y2)-(x3, y3)
$END IF
END SUB

SUB thick (x1 AS SINGLE, y1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, w AS SINGLE, c AS _UNSIGNED LONG)
$IF WEB THEN
$IF JAVASCRIPT THEN
    // in one piece, or the smooth edges of two triangles would leave a line between them
    var g = QB.getImage(QB.func__Dest()).getContext("2d");
    g.strokeStyle = QB.colorToRGB(c).rgba(); g.lineWidth = w;
    g.beginPath(); g.moveTo(x1, y1); g.lineTo(x2, y2); g.stroke();
$END IF
$ELSE
    DIM l AS SINGLE, nx AS SINGLE, ny AS SINGLE
    l = dist(x1, y1, x2, y2)
    IF l < .5 THEN EXIT SUB
    nx = -(y2 - y1) / l * w / 2
    ny = (x2 - x1) / l * w / 2
    tri2D x1 - nx, y1 - ny, x1 + nx, y1 + ny, x2 + nx, y2 + ny, c
    tri2D x1 - nx, y1 - ny, x2 + nx, y2 + ny, x2 - nx, y2 - ny, c
$END IF
END SUB

SUB arrow (x1 AS SINGLE, y1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, c AS _UNSIGNED LONG)
    DIM l AS SINGLE, ux AS SINGLE, uy AS SINGLE
    l = dist(x1, y1, x2, y2)
    IF l < 3 THEN EXIT SUB
    ux = (x2 - x1) / l: uy = (y2 - y1) / l
    thick x1, y1, x2 - ux * 8, y2 - uy * 8, 3, c
    tri2D x2, y2, x2 - ux * 13 - uy * 6, y2 - uy * 13 + ux * 6, x2 - ux * 13 + uy * 6, y2 - uy * 13 - ux * 6, c
END SUB

SUB dashed (x1 AS SINGLE, y1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, c AS _UNSIGNED LONG)
    DIM l AS SINGLE, i AS SINGLE
    l = dist(x1, y1, x2, y2)
    IF l < 1 THEN EXIT SUB
    FOR i = 0 TO l STEP 10
        LINE (x1 + (x2 - x1) * i / l, y1 + (y2 - y1) * i / l)-(x1 + (x2 - x1) * (i + 5) / l, y1 + (y2 - y1) * (i + 5) / l), c
    NEXT
END SUB

FUNCTION ease! (t AS SINGLE, first AS SINGLE, last AS SINGLE)
    'goes smoothly from 0 to 1 while t goes from first to last
    DIM f AS SINGLE
    f = (t - first) / (last - first)
    IF f < 0 THEN f = 0
    IF f > 1 THEN f = 1
    ease! = f * f * (3 - 2 * f)
END FUNCTION

SUB addTrail (x AS SINGLE, y AS SINGLE, z AS SINGLE)
    DIM i AS LONG
    IF totalTrail = UBOUND(trail) THEN
        FOR i = 2 TO totalTrail: trail(i - 1) = trail(i): NEXT
    ELSE
        totalTrail = totalTrail + 1
    END IF
    trail(totalTrail).x = x: trail(totalTrail).y = y: trail(totalTrail).z = z
END SUB

SUB demoBall (x AS SINGLE, y AS SINGLE, r AS SINGLE)
    DIM i AS LONG
    FOR i = 5 TO 1 STEP -1
        CircleFill x, y, r + i * 2, &H22FFD25A~&
    NEXT
    CircleFill x, y, r, &HFFFFFAE1~&
END SUB

'What moves on the stage -----------------------------------------------------------------------------

SUB drawVisual (visual AS LONG, phase AS LONG)
    SELECT CASE visual
        CASE VGAME: showGame phase
        CASE VLOOP: showLoop
        CASE VFALL: showFall phase
        CASE VPEND: showPendulum phase
        CASE VTHROW: showThrow phase
        CASE VWORLD: showColumns phase
        CASE VHIT: showHit phase
        CASE VCAM: showCamera phase
        CASE VRING: showRing phase
        CASE VFIRE: showFire phase
        CASE VSLAB: showSlab phase
        CASE VPERSP: showPerspective phase
        CASE VTOVIEW: showToView phase
        CASE VTRI: showTriangles phase
        CASE VCOLUMN: showColumn phase
        CASE VROW: showRow phase
        CASE VDEPTH: showDepth phase
        CASE VFOG: showFog phase
        CASE VSPRITE: showSprites phase
        CASE VRINGS3D: showRings3D phase
        CASE VLAYERS: showLayers
        CASE VMORPH: showMorph phase
        CASE VPLAY: showPlayground
    END SELECT
END SUB

SUB showGame (phase AS LONG)
    '1: 3D, 2: from one view to the other, 3: 2D
    STATIC blend AS SINGLE
    DIM target AS SINGLE
    IF phaseT = 0 THEN
        startWorld 1
        blend = 1
        IF phase = 3 THEN blend = 0
    END IF
    gameStep
    target = 1
    IF phase = 3 OR (phase = 2 AND (phaseT \ 240) MOD 2 = 1) THEN target = 0
    IF blend < target THEN blend = blend + .02
    IF blend > target THEN blend = blend - .02
    IF ABS(blend - target) < .015 THEN blend = target
    drawBothViews blend
    drawPopup
    IF phase = 2 THEN
        IF target = 1 THEN tag stageW - 70, 30, "3D view", cYellow ELSE tag stageW - 70, 30, "2D view", cYellow
    END IF
    hint = "Hold SPACE or click to play"
END SUB

SUB drawBothViews (blend AS SINGLE)
    'like drawScene in the game
    DIM opacity AS SINGLE
    IF blend = 0 THEN
        gameView
        drawFlat
    ELSE
        gameCamera blend
        begin3D
        drawWorld3D LALL
        opacity = 1 - cam3D.depth / .05
        IF opacity > 0 THEN
            _DEST flatLayer
            gameView
            drawFlat
            _DEST stage
            showFlatLayer opacity
        END IF
    END IF
END SUB

SUB showLoop
    'the main loop, first in slow motion and then faster and faster
    STATIC part AS LONG, partT AS LONG, frames AS LONG
    DIM i AS LONG, n AS LONG, y AS LONG, c AS _UNSIGNED LONG, delay AS LONG, caption$, what$
    IF phaseT = 0 THEN startWorld 1: part = 0: partT = 0: frames = 0

    delay = 48
    IF frames >= 1 THEN delay = 16
    IF frames >= 3 THEN delay = 4
    IF frames >= 7 THEN delay = 0
    IF frames > 900 THEN frames = 0
    partT = partT + 1
    IF delay = 0 THEN
        gameStep: frames = frames + 1: part = (frames \ 4) MOD 7
    ELSEIF partT >= delay THEN
        partT = 0: part = part + 1
        IF part = 7 THEN part = 0: gameStep: frames = frames + 1
    END IF

    RESTORE loopParts
    FOR i = 0 TO 6
        READ caption$, what$
        y = 40 + i * 64
        c = cLine
        IF i = part AND delay > 0 THEN c = &HFFB86A10~&
        IF delay = 0 THEN c = &HFF6B4820~&
        LINE (30, y)-STEP(330, 48), c, BF
        txt 44, y + 6, caption$, cWhite
        txt 44, y + 26, what$, &HFFCFCBE4~&
        IF i < 6 THEN arrow 195, y + 48, 195, y + 64, cDim
    NEXT
    'and back to the top
    thick 30, 448, 14, 448, 3, cDim
    thick 14, 448, 14, 64, 3, cDim
    arrow 14, 64, 30, 64, cDim
    loopParts:
    DATA "readInput","is the button down?"
    DATA "throwString","or let go of it"
    DATA "doPhysics","move the ball one step"
    DATA "updateWorld, checkBlocks","new zones, score, crashes"
    DATA "updateRings, doCamera","move the rest"
    DATA "emitFire, doParticles","keep the fire burning"
    DATA "drawScene, _DISPLAY","show the finished picture"

    _DEST inset
    fixedView ball.x + 150, ball.y - 30, .32
    drawFlat
    _DEST stage
    _PUTIMAGE (420, 90), inset, stage
    LINE (419, 89)-(820, 350), cDim, B
    doCamera
    txt 420, 366, "Frame " + num$(frames, 0), cText
    IF delay = 0 THEN
        txt 420, 392, "Full speed: 60 rounds per second", cGreen
    ELSE
        txt 420, 392, "Slow motion: one round is one frame", cDim
    END IF
    IF delay > 0 THEN
        SELECT CASE part
            CASE 0: setMarks "readInput"
            CASE 1: setMarks "holding" + CHR$(10) + "state = FALLING"
            CASE 2: setMarks "doPhysics"
            CASE 3: setMarks "updateWorld" + CHR$(10) + "checkBlocks" + CHR$(10) + "ballHit"
            CASE 4: setMarks "updateRings" + CHR$(10) + "doCamera"
            CASE 5: setMarks "emitFire" + CHR$(10) + "doParticles"
            CASE 6: setMarks "drawScene" + CHR$(10) + "_DISPLAY" + CHR$(10) + "_LIMIT"
        END SELECT
    ELSE
        setMarks ""
    END IF
END SUB

SUB showFall (phase AS LONG)
    '1: speed, 2: gravity, 3: pull towards the cruise speed
    DIM i AS LONG
    IF phaseT = 0 OR demo.x > stageW + 30 OR demo.y > stageH + 30 THEN
        demo.x = 50: demo.y = 90: demo.vx = 3: demo.vy = 0: demo.t = 0
        IF phase = 1 THEN demo.vy = 1.2
        IF phase = 2 THEN demo.vy = -2: demo.y = 200: gravity = .05
        IF phase = 3 THEN demo.vx = 1: demo.vy = -3.6: demo.y = 330: gravity = .04
        totalTrail = 0
    END IF
    FOR i = 0 TO stageW STEP 50
        LINE (i, 0)-(i, stageH), &HFF1E1B2C~&
        LINE (0, i)-(stageW, i), &HFF1E1B2C~&
    NEXT
    IF demo.t MOD 14 = 0 THEN addTrail demo.x, demo.y, 0
    IF phase >= 2 THEN demo.vy = demo.vy + gravity
    IF phase = 3 THEN demo.vx = demo.vx + (cruiseSpeed - demo.vx) * .01
    demo.x = demo.x + demo.vx
    demo.y = demo.y + demo.vy
    demo.t = demo.t + 1

    FOR i = 1 TO totalTrail
        CircleFill trail(i).x, trail(i).y, 5, &HFF6A5A40~&
        IF i > 1 THEN
            IF phase = 1 THEN
                LINE (trail(i - 1).x, trail(i - 1).y)-(trail(i).x, trail(i).y), &HFF6A5A40~&
            ELSE
                'the steps get longer downwards, and that is all gravity does
                LINE (trail(i - 1).x, trail(i - 1).y)-(trail(i).x, trail(i - 1).y), &HFF3E5C80~&
                LINE (trail(i).x, trail(i - 1).y)-(trail(i).x, trail(i).y), &HFF9A4460~&
            END IF
        END IF
    NEXT
    arrow demo.x, demo.y, demo.x + demo.vx * 14, demo.y, cBlue
    arrow demo.x, demo.y, demo.x, demo.y + demo.vy * 14, cPink
    arrow demo.x, demo.y, demo.x + demo.vx * 14, demo.y + demo.vy * 14, cYellow
    demoBall demo.x, demo.y, 12

    LINE (stageW - 330, 16)-(stageW - 16, 72), &HE0141220~&, BF
    txt stageW - 316, 24, "ball.x.velocity = " + num$(demo.vx, 2), cBlue
    txt stageW - 316, 46, "ball.y.velocity = " + num$(demo.vy, 2), cPink
    IF phase = 3 THEN
        LINE (stageW - 316, 86)-STEP(280, 12), cLine, BF
        LINE (stageW - 316, 86)-STEP(280 * demo.vx / cruiseSpeed, 12), cBlue, BF
        txt stageW - 316, 104, "on its way to cruiseSpeed, " + num$(cruiseSpeed, 1), cDim
    END IF
    hint = "Slowed down to see each step"
END SUB

SUB showPendulum (phase AS LONG)
    '1: angle and length give the position, 2: gravity changes the spin, 3: some help, 4: letting go
    STATIC flying AS _BYTE
    DIM ox AS SINGLE, oy AS SINGLE, v AS SINGLE, i AS LONG, a AS SINGLE, s AS SINGLE, g AS SINGLE, c AS _UNSIGNED LONG
    ox = 430: oy = 70
    IF phase = 4 THEN ox = 330
    IF phaseT = 0 THEN
        ball.arm = 340: ball.angle = -.8: ball.spin = 0: flying = FALSE: totalTrail = 0
        IF phase = 3 THEN ball.angle = -.55
    END IF

    IF phase = 1 THEN
        ball.arm = slider(1, 40, 500, 200, "ball.arm = " + num$(ball.arm, 0), 120, 400, ball.arm)
        ball.angle = .8 * SIN(phaseT * .02)
        IF sliderTouched(2) THEN ball.angle = demo.x
        demo.x = slider(2, 300, 500, 200, "ball.angle = " + num$(ball.angle, 2), -1.2, 1.2, ball.angle)
        IF sliderTouched(2) THEN ball.angle = demo.x
    ELSEIF NOT flying THEN
        ball.spin = ball.spin - gravity / ball.arm * SIN(ball.angle)
        IF phase >= 3 THEN
            v = ball.spin * ball.arm
            IF ball.angle < 0 AND v > 0 AND v < cruiseSpeed * 1.1 THEN ball.spin = ball.spin + (cruiseSpeed * 1.1 - v) * .04 / ball.arm
            IF ball.angle >= 0 AND ball.angle < .6 AND v > 0 AND v < climbMaxSpeed THEN ball.spin = ball.spin + climbForce / ball.arm
            IF ball.angle > .6 AND v > 0 THEN ball.spin = ball.spin * .95
        END IF
        ball.angle = ball.angle + ball.spin
    END IF

    IF NOT flying THEN
        ball.x = ox + ball.arm * SIN(ball.angle)
        ball.y = oy + ball.arm * COS(ball.angle)
        ball.x.velocity = ball.arm * COS(ball.angle) * ball.spin
        ball.y.velocity = -ball.arm * SIN(ball.angle) * ball.spin
        IF phase = 4 AND ball.angle > .5 AND ball.spin > 0 AND NOT holding THEN flying = TRUE: demo.x = ball.angle
    ELSE
        ball.y.velocity = ball.y.velocity + gravity
        ball.x = ball.x + ball.x.velocity
        ball.y = ball.y + ball.y.velocity
        IF phaseT MOD 5 = 0 THEN addTrail ball.x, ball.y, 0
        IF ball.y > stageH + 200 OR ball.x > stageW + 300 THEN flying = FALSE: ball.angle = -.8: ball.spin = 0: totalTrail = 0
    END IF

    LINE (0, 0)-(stageW, oy), &HFF2A3C66~&, BF
    LINE (0, oy - 4)-(stageW, oy), &HFF2D69D7~&, BF

    IF phase = 3 THEN
        'where each kind of help acts
        FOR i = -60 TO 60
            a = i / 70
            c = cBlue
            IF a >= 0 THEN c = cGreen
            IF a > .6 THEN c = cPink
            CircleFill ox + 372 * SIN(a), oy + 372 * COS(a), 3, c
        NEXT
        tag 190, 340, "towards the usual pace", cBlue
        tag 575, 485, "a push upwards", cGreen
        tag 750, 385, "too long: brakes", cPink
    ELSE
        FOR i = -60 TO 60
            a = i / 60
            CircleFill ox + ball.arm * SIN(a), oy + ball.arm * COS(a), 1, cLine
        NEXT
    END IF

    IF flying THEN
        FOR i = 1 TO totalTrail: CircleFill trail(i).x, trail(i).y, 4, &HFF6A5A40~&: NEXT
        dashed ox, oy, ox + ball.arm * SIN(demo.x), oy + ball.arm * COS(demo.x), cDim
    ELSE
        dashed ox, oy, ox, oy + ball.arm, cDim
        thick ox, oy, ball.x, ball.y, 4, &HFFFFF0C8~&
        CircleFill ox, oy, 6, cOrange
    END IF

    IF phase = 1 THEN
        thick ox, oy, ox, ball.y, 3, cPink
        thick ox, ball.y, ball.x, ball.y, 3, cBlue
        FOR i = 0 TO 20
            a = ball.angle * i / 20
            CircleFill ox + 60 * SIN(a), oy + 60 * COS(a), 2, cYellow
        NEXT
        tag ox + 90 * SIN(ball.angle / 2), oy + 92, "angle", cYellow
        tag (ox + ball.x) / 2, ball.y + 24, "arm * SIN(angle) = " + num$(ball.arm * SIN(ball.angle), 0), cBlue
        IF ball.angle > 0 THEN s = -112 ELSE s = 112
        tag ox + s, (oy + ball.y) / 2 + 30, "arm * COS(angle) = " + num$(ball.arm * COS(ball.angle), 0), cPink
        hint = "Drag the sliders"
    END IF
    IF phase = 2 THEN
        'gravity split in two: along the string, which holds it, and along the arc, which turns the ball
        g = 120
        s = -g * SIN(ball.angle)
        arrow ball.x, ball.y, ball.x, ball.y + g, cDim
        tag ball.x, ball.y + g + 14, "gravity", cDim
        arrow ball.x, ball.y, ball.x + s * COS(ball.angle), ball.y - s * SIN(ball.angle), cPink
        IF ABS(s) > 25 THEN tag ball.x + s * COS(ball.angle) * 1.2, ball.y - s * SIN(ball.angle) - 22, "the part that turns it", cPink
        txt 24, 90, "ball.angle = " + num$(ball.angle, 2), cYellow
        txt 24, 114, "ball.spin = " + num$(ball.spin, 4), cPink
    END IF
    IF phase >= 3 THEN
        arrow ball.x, ball.y, ball.x + ball.x.velocity * 11, ball.y + ball.y.velocity * 11, cYellow
        txt 24, 90, "speed = " + num$(dist(0, 0, ball.x.velocity, ball.y.velocity), 1), cYellow
    END IF
    IF phase = 4 THEN
        IF flying THEN tag 640, 110, "no string: just gravity from here", cGreen
        hint = "Hold SPACE or click to hang on for longer"
    END IF
    demoBall ball.x, ball.y, 14
END SUB

SUB showThrow (phase AS LONG)
    '1: looking for the ceiling, 2: the string arrives and the ball starts to swing
    DIM x AS SINGLE, y AS SINGLE, n AS LONG, i AS LONG, total AS LONG, f AS SINGLE, a AS SINGLE, along AS SINGLE, around AS SINGLE, vx AS SINGLE, vy AS SINGLE
    IF phaseT = 0 THEN
        startWorld 1
        demo.x = 330: demo.y = 70
        demo.t = 0
    END IF
    fixedView 560, -90, .8
    drawBlocks
    'the same steps as in throwString
    x = demo.x: total = 0
    DO
        x = x + 5: total = total + 1
        y = demo.y - (x - demo.x) / TAN(throwAngle)
    LOOP UNTIL y <= ceilY(columnAt(x)) OR x > demo.x + 2000
    ball.origin.x = x: ball.origin.y = ceilY(columnAt(x))

    IF phase = 1 THEN
        n = demo.t \ 3
        IF n > total THEN n = total
        FOR i = 1 TO n
            x = demo.x + i * 5
            y = demo.y - (x - demo.x) / TAN(throwAngle)
            CircleFill sx(x), sy(y), 3, cYellow
        NEXT
        IF n > 0 THEN
            i = columnAt(x)
            LINE (sx((i - 1) * blockSize), sy(ceilY(i)) - 4)-(sx(i * blockSize), sy(ceilY(i))), cPink, BF
            tag sx(x) + 118, sy(y), "x = " + num$(x, 0) + "   y = " + num$(y, 0), cYellow
            tag sx((i - .5) * blockSize), sy(ceilY(i)) - 24, "ceiling at " + num$(ceilY(i), 0), cPink
        END IF
        IF n = total THEN
            CircleFill sx(ball.origin.x), sy(ball.origin.y), 9, cOrange
            tag sx(ball.origin.x) + 140, sy(ball.origin.y) + 60, "y <= ceiling: ball.origin found", cGreen
        END IF
        IF demo.t > total * 3 + 130 THEN demo.t = 0
        demoBall sx(demo.x), sy(demo.y), 13
    ELSE
        ball.arm = dist(demo.x, demo.y, ball.origin.x, ball.origin.y)
        a = _ATAN2(demo.x - ball.origin.x, demo.y - ball.origin.y)
        vx = 8.2: vy = 3
        around = vx * COS(a) - vy * SIN(a)
        IF demo.t < 130 THEN
            f = INT(demo.t / 24) * .2
            IF f > 1 THEN f = 1
            thick sx(demo.x), sy(demo.y), sx(lerp(demo.x, ball.origin.x, f)), sy(lerp(demo.y, ball.origin.y, f)), 4, &HFFFFF0C8~&
            tag 640, 300, "stretchLevel = " + num$(f * 100, 0), cYellow
            ball.x = demo.x: ball.y = demo.y
        ELSEIF demo.t < 330 THEN
            'the speed, split along and around the string
            thick sx(demo.x), sy(demo.y), sx(ball.origin.x), sy(ball.origin.y), 4, &HFFFFF0C8~&
            along = vx * SIN(a) + vy * COS(a)
            arrow sx(demo.x), sy(demo.y), sx(demo.x) + vx * 17, sy(demo.y) + vy * 17, cYellow
            tag sx(demo.x) + vx * 17 + 74, sy(demo.y) + vy * 17 + 6, "the speed it had", cYellow
            IF demo.t > 170 THEN
                arrow sx(demo.x), sy(demo.y), sx(demo.x) + around * COS(a) * 17, sy(demo.y) - around * SIN(a) * 17, cGreen
                tag sx(demo.x) + 130, sy(demo.y) + 116, "around the string: kept as spin", cGreen
                arrow sx(demo.x), sy(demo.y), sx(demo.x) + along * SIN(a) * 17, sy(demo.y) + along * COS(a) * 17, cPink
                tag sx(demo.x) - 40, sy(demo.y) - 76, "along the string: lost", cPink
            END IF
            ball.angle = a: ball.spin = around / ball.arm
            ball.x = demo.x: ball.y = demo.y
        ELSE
            state = SWINGING
            doPhysics
            thick sx(ball.x), sy(ball.y), sx(ball.origin.x), sy(ball.origin.y), 4, &HFFFFF0C8~&
            IF demo.t > 560 THEN demo.t = 0
        END IF
        demoBall sx(ball.x), sy(ball.y), 13
    END IF
    demo.t = demo.t + 1
END SUB

SUB showColumns (phase AS LONG)
    '1: the middle line, 2: the gap, 3: uneven, 4: the finished blocks and their arrays
    DIM c AS LONG, n AS LONG, x1 AS LONG, x2 AS LONG, i AS LONG, f AS SINGLE, y1 AS SINGLE, y2 AS SINGLE, y AS LONG
    DIM tall AS SINGLE, m AS SINGLE, previous AS SINGLE, start AS LONG
    CONST hills = 23 'the lesson shows the 25 columns after this one, where zone 208 goes up and down
    CONST stretched = 6
    IF visualT = 0 OR totalColumns = 0 THEN startWorld 208
    fixedView hills * blockSize + 1240, (midY(hills + 3) + midY(hills + 22)) / 2, .36
    IF phase = 4 THEN
        drawBlocks
        i = INT((mx - ancX) / zoom2D / blockSize + camX / blockSize) + 1
        IF mx < 1 OR mx >= stageW OR my < stageTop OR my > textTop THEN i = hills + 3 + (phaseT \ 40) MOD 20
        IF i < 1 THEN i = 1
        LINE (sx((i - 1) * blockSize), sy(ceilY(i)))-(sx(i * blockSize) - 1, sy(floorY(i))), &H50FFFFFF~&, BF
        y = sy(ceilY(i)): arrow sx((i - .5) * blockSize), y + 40, sx((i - .5) * blockSize), y, cPink
        y = sy(floorY(i)): arrow sx((i - .5) * blockSize), y - 40, sx((i - .5) * blockSize), y, cBlue
        LINE (stageW - 250, 14)-(stageW - 14, 96), &HE0141220~&, BF
        txt stageW - 236, 22, "c = " + num$(i, 0), cYellow
        txt stageW - 236, 46, "ceilY(" + num$(i, 0) + ") = " + num$(ceilY(i), 0), cPink
        txt stageW - 236, 70, "floorY(" + num$(i, 0) + ") = " + num$(floorY(i), 0), cBlue
        hint = "Point at a column"
        EXIT SUB
    END IF
    FOR i = 0 TO stageW STEP 36
        LINE (i, 0)-(i, stageH), &HFF1E1B2C~&
    NEXT
    n = hills + phaseT \ 8
    IF phase > 1 THEN n = hills + 40
    'the hills are gentle, so at first the line is drawn taller than it is
    tall = 1
    IF phase = 1 THEN tall = stretched
    IF phase = 2 THEN tall = lerp(stretched, 1, ease(phaseT, 10, 60)): start = 60
    FOR c = hills + 1 TO hills + 25
        m = camY + (midY(c) - camY) * tall
        previous = camY + (midY(c - 1) - camY) * tall
        x1 = sx((c - 1) * blockSize): x2 = sx(c * blockSize)
        IF c <= n THEN
            LINE (x1, sy(m) - 1)-(x2, sy(m) + 1), cYellow, BF
            IF c > hills + 1 THEN LINE (x1, sy(previous))-(x1, sy(m)), &HFF8A7C40~&
        END IF
        IF phase = 1 AND c = n THEN
            CircleFill x2, sy(m), 6, cYellow
            IF c > hills + 1 THEN tag x2, sy(m) - 40, "slope = " + num$(midY(c) - midY(c - 1), 1), cText
        END IF
        IF phase >= 2 THEN
            f = ease(phaseT, start + (c - hills) * 3, start + (c - hills) * 3 + 30)
            y1 = m - worldGap / 2: y2 = m + worldGap / 2
            IF phase = 2 THEN
                y1 = lerp(m, y1, f): y2 = lerp(m, y2, f)
            ELSE
                y1 = lerp(y1, ceilY(c), f): y2 = lerp(y2, floorY(c), f)
            END IF
            LINE (x1, sy(y1) - 2)-(x2 - 2, sy(y1) + 1), cPink, BF
            LINE (x1, sy(y2) - 2)-(x2 - 2, sy(y2) + 1), cBlue, BF
            IF phase = 3 THEN
                LINE (x1, sy(y1))-(x1, 0), &HFF5C3448~&
                LINE (x1, sy(y2))-(x1, stageH), &HFF30486A~&
            END IF
        END IF
    NEXT
    IF phase = 1 THEN
        tag stageW / 2, 40, "Drawn " + num$(stretched, 0) + " times as tall, to see the hills better", cDim
        IF phaseT > 330 THEN phaseT = 0
    END IF
    IF phase = 2 AND phaseT > start + 60 THEN
        arrow 430, sy(midY(hills + 13)), 430, sy(midY(hills + 13) - worldGap / 2) + 4, cText
        arrow 430, sy(midY(hills + 13)), 430, sy(midY(hills + 13) + worldGap / 2) - 4, cText
        tag 500, sy(midY(hills + 13)) + 34, "gap = " + num$(worldGap, 0), cText
    END IF
END SUB

SUB showHit (phase AS LONG)
    '1: which column, 2: is anything past its edges
    DIM c AS LONG, i AS LONG, r AS SINGLE, x1 AS LONG, x2 AS LONG, onStage AS _BYTE, col AS _UNSIGNED LONG
    IF visualT = 0 OR totalColumns = 0 THEN startWorld 4: totalRings = 0
    fixedView 1450, midY(15), .82
    onStage = mx > 0 AND mx < stageW AND my > stageTop AND my < textTop
    IF onStage THEN
        ball.x = (mx - ancX) / zoom2D + camX
        ball.y = (my - stageTop - ancY) / zoom2D + camY
    ELSE
        ball.x = 1450 + 400 * SIN(phaseT * .013)
        ball.y = camY + 255 * SIN(phaseT * .021)
    END IF
    drawBlocks
    r = ball.radius * .85
    IF phase = 1 THEN
        FOR i = 10 TO 20
            x1 = sx((i - 1) * blockSize)
            LINE (x1, 0)-(x1, stageH), &H60FFFFFF~&
            txt x1 + 4, stageH - 24, num$((i - 1) * blockSize, 0), cWhite
        NEXT
        c = columnAt(ball.x)
        LINE (sx((c - 1) * blockSize), 0)-(sx(c * blockSize), stageH), &H40FFE678~&, BF
        LINE (stageW - 380, 14)-(stageW - 14, 78), &HE0141220~&, BF
        txt stageW - 366, 24, "ball.x = " + num$(ball.x, 0), cYellow
        txt stageW - 366, 50, "INT(" + num$(ball.x, 0) + " / 100) + 1 = column " + num$(c, 0), cText
    ELSE
        checkBlocks
        FOR c = columnAt(ball.x - r) TO columnAt(ball.x + r)
            x1 = sx((c - 1) * blockSize): x2 = sx(c * blockSize) - 1
            col = cGreen: IF ball.y - r < ceilY(c) THEN col = cPink
            LINE (x1, sy(ceilY(c)) - 5)-(x2, sy(ceilY(c))), col, BF
            col = cGreen: IF ball.y + r > floorY(c) THEN col = cPink
            LINE (x1, sy(floorY(c)))-(x2, sy(floorY(c)) + 5), col, BF
        NEXT
        LINE (stageW - 330, 14)-(stageW - 14, 78), &HE0141220~&, BF
        c = columnAt(ball.x)
        txt stageW - 316, 24, "from the ceiling: " + num$(ball.y - r - ceilY(c), 0), cText
        txt stageW - 316, 50, "from the floor: " + num$(floorY(c) - ball.y - r, 0), cText
    END IF
    demoBall sx(ball.x), sy(ball.y), 12
    IF phase = 2 THEN
        col = cGreen: IF ballHit THEN col = cPink
        LINE (sx(ball.x - r) - 1, sy(ball.y - r) - 1)-(sx(ball.x + r) + 1, sy(ball.y + r) + 1), col, B
        IF ballHit THEN tag sx(ball.x), sy(ball.y) + 40, "ballHit = TRUE", cPink
    END IF
    hint = "Move the ball with the mouse"
END SUB

SUB showCamera (phase AS LONG)
    '1: the world and what the screen shows of it, 2: from world to screen, by the numbers
    DIM x AS SINGLE, y AS SINGLE, w AS SINGLE, h AS SINGLE, bx AS SINGLE, by AS SINGLE, px AS SINGLE, py AS SINGLE, i AS LONG, n AS LONG
    IF visualT = 0 THEN startWorld 1
    gameStep
    bx = camX: by = camY
    'the whole world, from far away; the frame is what fits in the screen
    w = 400 / .4: h = 260 / .4
    camX = bx + 700: camY = by: ancX = stageW / 2: ancY = 105: zoom2D = .2
    drawFlat
    LINE (0, 212)-(stageW, stageH), cBack, BF
    LINE (sx(bx - w / 3), sy(by - h / 2))-(sx(bx + w * 2 / 3), sy(by + h / 2)), cYellow, B
    LINE (sx(bx - w / 3) - 1, sy(by - h / 2) - 1)-(sx(bx + w * 2 / 3) + 1, sy(by + h / 2) + 1), cYellow, B
    tag 96, 24, "the world", cWhite

    FOR i = totalRings TO 1 STEP -1
        IF ring(i).x > bx - 250 THEN n = i
    NEXT
    px = ring(n).x: py = ring(n).y
    IF phase = 2 THEN CircleFill sx(px), sy(py), 5, cPink

    _DEST inset
    camX = bx: camY = by: ancX = 400 / 3: ancY = 130: zoom2D = .4
    drawFlat
    x = sx(px): y = sy(py)
    IF phase = 2 THEN
        LINE (0, y)-(x, y), cPink
        LINE (x, 0)-(x, y), cPink
        CircleFill x, y, 5, cPink
    END IF
    _DEST stage
    _PUTIMAGE (30, 250), inset, stage
    LINE (28, 248)-(431, 511), cYellow, B
    LINE (29, 249)-(430, 510), cYellow, B
    tag 88, 268, "the screen", cYellow

    IF phase = 1 THEN
        txt 460, 260, "The ball in the world:", cDim
        txt 460, 284, "x = " + num$(ball.x, 0) + "     y = " + num$(ball.y, 0), cText
        txt 460, 330, "The ball on the screen:", cDim
        txt 460, 354, "x = " + num$(sx(ball.x), 0) + "     y = " + num$(sy(ball.y), 0), cYellow
        txt 460, 400, "The world goes by, the ball stays put.", cGreen
    ELSE
        txt 460, 256, "Center of the ring, in the world:  " + num$(px, 0), cPink
        txt 460, 292, "1. how far from the ball?", cDim
        txt 460, 314, num$(px, 0) + " - " + num$(bx, 0) + " = " + num$(px - bx, 0), cText
        txt 460, 350, "2. zoom out (the game uses 0.62)", cDim
        txt 460, 372, num$(px - bx, 0) + " * 0.4 = " + num$((px - bx) * .4, 0), cText
        txt 460, 408, "3. the ball is a third into the screen", cDim
        txt 460, 430, num$((px - bx) * .4, 0) + " + 133 = " + num$((px - bx) * .4 + 133, 0), cPink
        txt 460, 466, "The same goes for y, from the middle.", cDim
    END IF
    camX = bx: camY = by
END SUB

SUB showRing (phase AS LONG)
    '1: a squashed circle, 2: hanging, 3: points
    DIM squash AS SINGLE, a AS SINGLE, u AS SINGLE, w AS SINGLE
    IF phaseT = 0 THEN
        startWorld 1
        totalRings = 1
        ring(1).kind = STATICRING: ring(1).hit = 0: ring(1).angle = 0: ring(1).center = 0
        ring(1).x = 1000: ring(1).y = 0: ring(1).anchorX = 1000: ring(1).anchorY = -250: ring(1).arm = 250: ring(1).phase = 0
        demo.n = 0
    END IF
    fixedView 1000, 0, 2
    IF phase = 1 THEN
        squash = .5 + .5 * COS(phaseT * .012)
        IF sliderTouched(1) THEN squash = demo.x
        demo.x = slider(1, 40, 490, 240, "squash = " + num$(squash, 2), 0, 1, squash)
        squash = demo.x
        drawRing2D 1, squash
        a = phaseT * .03
        u = ringRadius * COS(a): w = ringRadius * squash * SIN(a)
        dashed sx(1000), sy(0), sx(1000), sy(u), cPink
        dashed sx(1000), sy(u), sx(1000 + w), sy(u), cBlue
        CircleFill sx(1000 + w), sy(u), 8, cYellow
        tag 170, sy(u), "y = 90 * COS(a) = " + num$(u, 0), cPink
        tag 690, sy(u), "x = 90 * " + num$(squash, 1) + " * SIN(a) = " + num$(w, 0), cBlue
        IF ABS(squash - .4) < .02 THEN tag stageW / 2, 40, "0.4: seen slightly from the side", cGreen
        hint = "Drag the slider"
    ELSEIF phase = 2 THEN
        ring(1).kind = HANGINGRING
        fixedView 1000, -40, 1.35
        ringClock = phaseT
        ball.x = 0
        updateRings
        LINE (0, 0)-(stageW, sy(-250)), &HFF2A3C66~&, BF
        LINE (0, sy(-250) - 4)-(stageW, sy(-250)), &HFF2D69D7~&, BF
        dashed sx(1000), sy(-250), sx(1000), sy(130), cDim
        drawRing2D 1, .4
        arrow sx(ring(1).x), sy(ring(1).y), sx(ring(1).x + 60 * SIN(ring(1).angle)), sy(ring(1).y + 60 * COS(ring(1).angle)), cPink
        arrow sx(ring(1).x), sy(ring(1).y), sx(ring(1).x + 60 * COS(ring(1).angle)), sy(ring(1).y - 60 * SIN(ring(1).angle)), cBlue
        txt 30, 110, "angle = " + num$(ring(1).angle, 2), cYellow
        tag 700, sy(ring(1).y) - 40, "u goes along the string", cPink
        tag 700, sy(ring(1).y), "w goes across it", cBlue
    ELSE
        'the ball comes at three different heights
        fixedView 1000, 0, 1.6
        IF demo.t = 0 THEN
            ring(1).hit = 0: combo = 0
            ball.x = 700: ball.x.velocity = 5: ball.y.velocity = 0
            SELECT CASE demo.n MOD 3
                CASE 0: ball.y = 12
                CASE 1: ball.y = 66
                CASE 2: ball.y = 130
            END SELECT
            emitX = ball.x: emitY = ball.y
            state = FALLING
        END IF
        demo.t = demo.t + 1
        ball.x = ball.x + 3.4
        updateRings
        emitFire
        doParticles
        IF ball.x > 1290 THEN demo.t = 0: demo.n = demo.n + 1
        LINE (sx(720), sy(-41))-(sx(1000), sy(41)), &H3069D85E~&, BF
        LINE (sx(720), sy(-97))-(sx(1000), sy(-41)), &H28FFFFFF~&, BF
        LINE (sx(720), sy(41))-(sx(1000), sy(97)), &H28FFFFFF~&, BF
        tag 90, sy(0), "d < 41: center", cGreen
        tag 90, sy(-69), "d < 97: ring", cWhite
        drawRing2D 1, .4
        drawParticles2D
        thick sx(1000), sy(0), sx(1000), sy(ball.y), 3, cPink
        demoBall sx(ball.x), sy(ball.y), 14
        tag 700, 60, "d = " + num$(ABS(ball.y), 0), cPink
        SELECT CASE ring(1).hit
            CASE 0: setMarks "ball.x >= ring(i).x"
            CASE 1: big 590, 110, "WOW +2", cYellow: setMarks "ring(i).hit = 1" + CHR$(10) + "combo = combo + 1" + CHR$(10) + "burst ring(i).x, ring(i).y + ring(i).center"
            CASE 2: big 590, 110, "+1", cWhite: setMarks "ring(i).hit = 2" + CHR$(10) + "ringPoints + 1"
            CASE 3: big 590, 110, "missed", cDim: setMarks "ring(i).hit = 3"
        END SELECT
    END IF
END SUB

SUB showFire (phase AS LONG)
    '1: one particle, 2: a lot of them, 3: colors, 4: where they are kept
    DIM i AS LONG, n AS LONG, x AS LONG, y AS LONG, c AS _UNSIGNED LONG, a AS SINGLE, f AS SINGLE
    IF phaseT = 0 THEN
        totalLive = 0: totalFree = 0
        ball.x = 0: ball.y = 0: emitX = 0: emitY = 0: deadT = 0
        demo.t = 0
    END IF
    IF phase = 1 THEN
        fixedView 0, -25, 5
        IF totalLive = 0 AND phaseT MOD 60 = 0 THEN
            n = addParticle(0, 0, FIRE)
            particle(n).maxGeneration = 26: particle(n).w = 11
            particle(n).vel.x = 1.6: particle(n).vel.y = .9
            totalTrail = 0
        END IF
        IF phaseT MOD 9 = 0 AND totalLive > 0 THEN
            i = liveParticle(1)
            IF particle(i).kind = FIRE THEN addTrail particle(i).pos.x, particle(i).pos.y, 0
            doParticles
            IF totalLive > 0 THEN
                IF particle(liveParticle(1)).kind = SMOKE THEN totalLive = 0: totalFree = 0
            END IF
        END IF
        FOR i = 2 TO totalTrail
            LINE (sx(trail(i - 1).x), sy(trail(i - 1).y))-(sx(trail(i).x), sy(trail(i).y)), cLine
            CircleFill sx(trail(i).x), sy(trail(i).y), 4, cLine
        NEXT
        drawParticles2D
        IF totalLive > 0 THEN
            i = liveParticle(1)
            x = sx(particle(i).pos.x): y = sy(particle(i).pos.y)
            arrow x, y, x + particle(i).vel.x * 36, y + particle(i).vel.y * 36, cYellow
            arrow x, y, x, y + particle(i).acc.y * 200, cPink
            txt 30, 30, "pos = " + num$(particle(i).pos.x, 1) + ", " + num$(particle(i).pos.y, 1), cText
            txt 30, 54, "vel = " + num$(particle(i).vel.x, 2) + ", " + num$(particle(i).vel.y, 2), cYellow
            txt 30, 78, "acc.y = " + num$(particle(i).acc.y, 1) + "  (hot air rises)", cPink
            txt 30, 112, "generation " + num$(particle(i).generation, 0) + " of " + num$(particle(i).maxGeneration, 0), cText
            LINE (30, 138)-STEP(200, 10), cLine, BF
            LINE (30, 138)-STEP(200 * particle(i).generation / particle(i).maxGeneration, 10), cOrange, BF
        END IF
        hint = "Slowed down"
        EXIT SUB
    END IF

    'the ball goes around, leaving fire behind
    a = phaseT * .05
    ball.x = 150 * COS(a): ball.y = 90 * SIN(a * 2)
    IF phaseT = 0 THEN emitX = ball.x: emitY = ball.y
    emitFire
    doParticles
    IF phase = 2 THEN
        fixedView 0, 0, 1.7
        drawParticles2D
        demoBall sx(ball.x), sy(ball.y), 18
        txt 30, 30, num$(totalLive, 0) + " particles alive", cText
    ELSEIF phase = 3 THEN
        fixedView 0, 60, 1.3
        drawParticles2D
        demoBall sx(ball.x), sy(ball.y), 15
        FOR i = 0 TO flameSteps - 1
            c = flameColor(i)
            LINE (70 + i * 60, 424)-STEP(56, 56), &HFF000000~&, BF
            LINE (70 + i * 60, 424)-STEP(56, 56), c, BF
            txt 92 + i * 60, 486, num$(i, 0), cDim
        NEXT
        tag 98, 404, "just born", cText
        tag 758, 404, "burning out", cText
        i = (phaseT \ 12) MOD flameSteps
        LINE (68 + i * 60, 422)-STEP(60, 60), cWhite, B
        f = i / (flameSteps - 1)
        IF f < .2 THEN
            setMarks "f < .2"
        ELSEIF f < .5 THEN
            setMarks "f < .5"
        ELSE
            setMarks "lerp(255, 175"
        END IF
    ELSE
        fixedView 0, 0, .8
        ancX = 170: ancY = 270
        drawParticles2D
        demoBall sx(ball.x), sy(ball.y), 11
        FOR i = 1 TO 899
            x = 350 + ((i - 1) MOD 31) * 16: y = 50 + ((i - 1) \ 31) * 16
            c = &HFF1E1B2C~&
            LINE (x, y)-STEP(13, 13), c, BF
        NEXT
        FOR n = 1 TO totalFree
            i = freeParticle(n)
            IF i < 900 THEN x = 350 + ((i - 1) MOD 31) * 16: y = 50 + ((i - 1) \ 31) * 16: LINE (x, y)-STEP(13, 13), &HFF3B4F70~&, BF
        NEXT
        FOR n = 1 TO totalLive
            i = liveParticle(n)
            IF i < 900 THEN
                x = 350 + ((i - 1) MOD 31) * 16: y = 50 + ((i - 1) \ 31) * 16
                c = &HFF77708C~&
                IF particle(i).kind = FIRE THEN c = flameColor(flameStep(i))
                IF particle(i).kind = SPARK THEN c = cYellow
                LINE (x, y)-STEP(13, 13), c, BF
            END IF
        NEXT
        txt 350, 24, "particle()", cText
        txt 460, 24, "totalLive = " + num$(totalLive, 0), cOrange
        txt 620, 24, "totalFree = " + num$(totalFree, 0), cBlue
    END IF
END SUB

'And in 3D -------------------------------------------------------------------------------------------

SUB showSlab (phase AS LONG)
    '1: the flat world, 2: seen from the side, 3: with some depth
    DIM a AS SINGLE, depth AS SINGLE, c AS LONG, x AS SINGLE, y AS SINGLE
    IF visualT = 0 THEN
        startWorld 1
        ball.x = 1050: ball.y = 20
        ball.origin.x = 1190: ball.origin.y = ceilY(columnAt(1190)): state = SWINGING
        cameraOffset.x = 0: cameraOffset.y = 0: doCamera
    END IF
    x = 1150: y = 0
    emitX = ball.x - 8: emitY = ball.y - 1
    emitFire: doParticles
    a = 1
    IF phase = 1 THEN a = 0
    IF phase = 2 THEN a = ease(phaseT, 20, 120): useOrbit -.05, .7, .2
    depth = 0
    IF phase = 3 THEN depth = ease(phaseT, 20, 130): useOrbit -.05, .7, .2
    cam3D.depth = depth
    lookAt x, y, 0, (-.62 + orbitYaw) * a, (.2 + orbitPitch) * a, 1050, 0
    begin3D
    IF phase = 1 THEN drawSky3D level, 7 ELSE darkSky3D
    IF depth = 0 THEN columnParts = 1 + 8 ELSE columnParts = 63
    FOR c = 7 TO 18
        column3D c
    NEXT
    depth3D DEPTHLOCK
    drawRings3D FALSE
    line3D ball.x, ball.y, 0, ball.origin.x, ball.origin.y, 0, 9, STRINGLINE
    drawFire3D LFLAMES + LSMOKE
    sprite3D ball.x, ball.y, 0, ball.radius * 1.25, 0
    drawRings3D TRUE
    depth3D DEPTHON
    pointer3D 780, 170, 0, 960, 170, 0, cPink, "x"
    pointer3D 780, 170, 0, 780, 300, 0, cBlue, "y"
    IF phase >= 2 THEN pointer3D 780, 170, 0, 780, 170, 190 * a, cGreen, ""
    IF phase = 2 THEN tag 430, 510, "Every z is 0: a world cut out of paper", cYellow
    IF phase = 3 THEN
        tag 430, 510, "z goes from " + num$(-50 * depth, 0) + " to " + num$(50 * depth, 0), cYellow
        project 780, 170, 190: tag flat.x - 14, flat.y + 14, "z", cGreen
    END IF
END SUB

SUB showPerspective (phase AS LONG)
    '1: one post and the window we see it through, 2: a row of equal posts
    DIM ex AS SINGLE, ey AS SINGLE, wx AS SINGLE, dd AS SINGLE, h AS SINGLE, s AS SINGLE, i AS LONG, c AS _UNSIGNED LONG, px AS SINGLE
    ex = 60: ey = 350: wx = 160 'the eye, and a window 100 pixels ahead of it
    LINE (0, ey + 110)-(stageW, ey + 110), cLine
    LINE (wx, ey - 100)-(wx, ey + 100), cBlue
    tag wx, ey + 128, "the screen", cBlue
    CircleFill ex, ey, 13, cWhite: CircleFill ex + 5, ey, 6, cBack
    txt ex - 26, ey + 22, "the eye", cDim
    'what is seen through it
    LINE (stageW - 210, 20)-(stageW - 20, 210), &HFF0C0B14~&, BF
    LINE (stageW - 210, 20)-(stageW - 20, 210), cBlue, B
    h = 220
    IF phase = 1 THEN
        dd = 400 + 260 * COS(phaseT * .018)
        IF sliderTouched(1) THEN dd = demo.x
        demo.x = slider(1, 330, 500, 300, "distance = " + num$(dd, 0), 130, 740, dd)
        dd = demo.x
        s = h * 100 / dd
        tri2D ex, ey, ex + dd, ey - h / 2, ex + dd, ey + h / 2, &H28FFE678~&
        LINE (ex, ey)-(ex + dd, ey - h / 2), cYellow
        LINE (ex, ey)-(ex + dd, ey + h / 2), cYellow
        LINE (ex + dd - 7, ey - h / 2)-(ex + dd + 7, ey + h / 2), cOrange, BF
        LINE (wx - 3, ey - s / 2)-(wx + 3, ey + s / 2), cGreen, BF
        LINE (stageW - 125, 115 - s / 2)-(stageW - 105, 115 + s / 2), cOrange, BF
        txt 30, 30, "size on the screen = size * focus / distance", cText
        txt 30, 58, "220 * 100 / " + num$(dd, 0) + " = " + num$(s, 0), cGreen
        hint = "Drag the slider"
    ELSE
        FOR i = 7 TO 1 STEP -1
            dd = i * 105
            s = h * 100 / dd
            c = cOrange: IF i MOD 2 = 0 THEN c = cPink
            IF i = 1 + (phaseT \ 40) MOD 7 THEN
                c = cGreen
                LINE (ex, ey)-(ex + dd, ey - h / 2), cYellow
                LINE (ex, ey)-(ex + dd, ey + h / 2), cYellow
                LINE (wx - 3, ey - s / 2)-(wx + 3, ey + s / 2), cGreen, BF
                txt 30, 30, "distance " + num$(dd, 0) + ":   220 * 100 / " + num$(dd, 0) + " = " + num$(s, 0) + " pixels", cGreen
            END IF
            LINE (ex + dd - 5, ey - h / 2)-(ex + dd + 5, ey + h / 2), c, BF
            px = 160 * 100 / dd 'they stand a bit to the left of the eye
            LINE (stageW - 40 - px, 115 - s / 2 * .8)-(stageW - 38 - px + 16 / i, 115 + s / 2 * .8), c, BF
        NEXT
        txt 30, 58, "Twice as far, half the size. That is the whole trick.", cText
    END IF
    tag stageW - 115, 224, "what the eye sees", cBlue
END SUB

SUB mapPoint (x AS SINGLE, z AS SINGLE, moved AS SINGLE, turned AS SINGLE)
    'a point of the world, seen from above, on its way to being seen from the camera
    DIM dx AS SINGLE, dz AS SINGLE, a AS SINGLE
    a = gameYaw * turned
    dx = x - cam3D.x: dz = z - cam3D.z
    flat.x = dx * COS(a) - dz * SIN(a)
    flat.y = dx * SIN(a) + dz * COS(a)
    'while nothing has moved yet, the map is centered on the world instead of the camera
    flat.x = lerp(300, 220, moved) + flat.x * .3
    flat.y = lerp(400, 480, moved) + flat.y * .3
END SUB

SUB showToView (phase AS LONG)
    '1: camera and world, 2: camera to the origin, 3: turn (yaw), 4: tilt (pitch)
    DIM moved AS SINGLE, turned AS SINGLE, tilted AS SINGLE, c AS LONG, x1 AS SINGLE, y1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, i AS LONG, col AS _UNSIGNED LONG
    DIM a AS SINGLE, away AS SINGLE, h AS SINGLE, top AS SINGLE, s AS SINGLE, py(1 TO 4) AS SINGLE, px(1 TO 4) AS SINGLE, zz AS SINGLE, dy AS SINGLE
    IF visualT = 0 OR totalColumns = 0 THEN
        startWorld 1
        ball.x = 1050: ball.y = 20: state = FALLING
        cameraOffset.x = 0: cameraOffset.y = 0: doCamera
    END IF
    cam3D.depth = 1
    lookAt ball.x, ball.y, 0, gameYaw, gamePitch, 900, -270

    IF phase < 4 THEN
        IF phase >= 2 THEN moved = 1
        IF phase = 2 THEN moved = ease(phaseT, 40, 130)
        IF phase = 3 THEN turned = ease(phaseT, 40, 160)
        col = &HFF242134~&
        FOR i = -10 TO 10
            LINE (220 + i * 60, 0)-(220 + i * 60, stageH), col
            LINE (0, 480 + i * 60)-(stageW, 480 + i * 60), col
        NEXT
        FOR c = 5 TO 24
            x1 = (c - 1) * blockSize: x2 = x1 + blockSize
            mapPoint x1, 50, moved, turned: px(1) = flat.x: py(1) = flat.y
            mapPoint x2, 50, moved, turned: px(2) = flat.x: py(2) = flat.y
            mapPoint x2, -50, moved, turned: px(3) = flat.x: py(3) = flat.y
            mapPoint x1, -50, moved, turned: px(4) = flat.x: py(4) = flat.y
            col = pal(1, c AND 1)
            col = shade(col, 1.6)
            tri2D px(1), py(1), px(2), py(2), px(3), py(3), col
            tri2D px(1), py(1), px(3), py(3), px(4), py(4), col
            LINE (px(1), py(1))-(px(2), py(2)), &HFF2D69D7~&
        NEXT
        mapPoint ball.x, 0, moved, turned
        demoBall flat.x, flat.y, 6
        x1 = ball.x - cam3D.x * moved: y1 = -cam3D.z * moved
        s = gameYaw * turned
        tag flat.x + 30, flat.y - 30, "ball at x = " + num$(x1 * COS(s) - y1 * SIN(s), 0) + ", z = " + num$(x1 * SIN(s) + y1 * COS(s), 0), cYellow
        IF moved < 1 THEN
            mapPoint 0, 0, moved, 0
            CircleFill flat.x, flat.y, 6, cOrange
            tag flat.x + 6, flat.y + 24, "0, 0", cOrange
        END IF
        'the camera and what it sees: 90 degrees or so
        FOR i = -1 TO 1 STEP 2
            away = -1500: s = i * away * stageW / 2 / focus
            mapPoint cam3D.x + s * COS(gameYaw) + away * SIN(gameYaw), cam3D.z - s * SIN(gameYaw) + away * COS(gameYaw), moved, turned
            x2 = flat.x: y2 = flat.y
            mapPoint cam3D.x, cam3D.z, moved, turned
            dashed flat.x, flat.y, x2, y2, cGreen
        NEXT
        CircleFill flat.x, flat.y, 9, cGreen
        IF phase = 1 THEN tag flat.x, flat.y + 26, "camera at x = " + num$(cam3D.x, 0) + ", z = " + num$(cam3D.z, 0), cGreen
        IF phase = 2 THEN tag flat.x, flat.y + 26, "camera at " + num$(cam3D.x * (1 - moved), 0) + ", " + num$(cam3D.z * (1 - moved), 0), cGreen
        IF phase = 3 THEN tag flat.x, flat.y + 26, "turned " + num$(gameYaw * turned * 57.2958, 0) + " degrees", cGreen
        txt 20, 16, "Seen from above", cDim
        arrow 24, 60, 74, 60, cPink: txt 80, 51, "x", cPink
        arrow 24, 60, 24, 104, cBlue: txt 20, 108, "z", cBlue
    ELSE
        'from the side, once turned: distance goes to the right, height up
        tilted = ease(phaseT, 40, 150)
        a = gamePitch * tilted
        LINE (60, 300)-(stageW, 300), cLine
        FOR c = 7 TO 20
            FOR i = 0 TO 1
                x1 = (c - 1 + i) * blockSize
                away = (x1 - cam3D.x) * SIN(gameYaw) + (50 - cam3D.z) * COS(gameYaw)
                FOR h = 0 TO 1
                    IF h = 0 THEN top = ceilY(c) ELSE top = floorY(c)
                    dy = cam3D.y - top
                    zz = dy * SIN(a) + away * COS(a)
                    px(1 + h * 2 + i) = 60 - zz * .36
                    py(1 + h * 2 + i) = 300 - (dy * COS(a) - away * SIN(a)) * .36
                NEXT
            NEXT
            thick px(1), py(1), px(2), py(2), 4, cPink
            thick px(3), py(3), px(4), py(4), 4, cBlue
        NEXT
        away = (ball.x - cam3D.x) * SIN(gameYaw) - cam3D.z * COS(gameYaw)
        dy = cam3D.y - ball.y
        demoBall 60 - (dy * SIN(a) + away * COS(a)) * .36, 300 - (dy * COS(a) - away * SIN(a)) * .36, 7
        'the way it looks: down a bit, until everything has been tilted
        dy = -700 * SIN(gamePitch): away = -700 * COS(gamePitch)
        arrow 60, 300, 60 - (dy * SIN(a) + away * COS(a)) * .36, 300 - (dy * COS(a) - away * SIN(a)) * .36, cGreen
        CircleFill 60, 300, 9, cGreen
        txt 20, 16, "Seen from the side", cDim
        txt 20, 40, "tilted " + num$(a * 57.2958, 1) + " degrees", cGreen
        tag 330, 510, "In the end the camera looks straight ahead", cYellow
    END IF

    'what the camera sees, drawn with nothing but lines
    _DEST inset
    LINE (0, 0)-(400, 260), &HFF0C0B14~&, BF
    projX = 140: projY = 88: projFocus = 163
    FOR c = 6 TO 40
        x1 = (c - 1) * blockSize: x2 = x1 + blockSize
        FOR h = 0 TO 1
            IF h = 0 THEN top = ceilY(c): y1 = ceilY(c + 1): col = cPink ELSE top = floorY(c): y1 = floorY(c + 1): col = cBlue
            wire x1, top, 50, x2, top, 50, 1, col
            wire x1, top, -50, x2, top, -50, 1, col
            wire x1, top, 50, x1, top, -50, 1, col
            wire x2, top, 50, x2, top, -50, 1, col
            wire x2, top, 50, x2, y1, 50, 1, col
        NEXT
    NEXT
    project ball.x, ball.y, 0
    CircleFill flat.x, flat.y, 4, &HFFFFFAE1~&
    projX = stageW / 2: projY = stageH / 2: projFocus = focus
    _DEST stage
    _PUTIMAGE (stageW - 296, 14)-(stageW - 16, 190), inset, stage, (0, 0)-(280, 176)
    LINE (stageW - 297, 13)-(stageW - 15, 191), cGreen, B
    tag stageW - 156, 208, "what the camera sees", cGreen
END SUB

SUB darkSky3D
    'a plain backdrop for the lessons
    depth3D DEPTHLOCK
    tri3D 5.5, 40, 5.5, 40, 5.5, 40, blockTexture, -9000, 5500, -9000, 9000, 5500, -9000, 9000, -5500, -9000
    tri3D 5.5, 40, 5.5, 40, 5.5, 40, blockTexture, -9000, 5500, -9000, 9000, -5500, -9000, -9000, -5500, -9000
    depth3D DEPTHON
END SUB

SUB showTriangles (phase AS LONG)
    '1: one, 2: two make a rectangle, 3: with a piece of an image on them
    DIM i AS LONG, a AS SINGLE, x(1 TO 4) AS SINGLE, y(1 TO 4) AS SINGLE, z(1 TO 4) AS SINGLE, v1 AS SINGLE, v2 AS SINGLE
    DIM shift AS SINGLE, px(1 TO 4) AS SINGLE, py(1 TO 4) AS SINGLE, cx AS SINGLE, s AS SINGLE, v AS LONG
    begin3D
    darkSky3D
    a = .75 * SIN(phaseT * .015)
    IF phase = 3 THEN cx = 170
    v1 = 33: v2 = 33
    IF phase = 3 THEN v2 = 61
    IF phase = 2 THEN shift = 40 * (1 - ease(phaseT, 70, 150))
    FOR i = 1 TO 4
        x(i) = 150: IF i = 1 OR i = 4 THEN x(i) = -150
        y(i) = 150: IF i > 2 THEN y(i) = -150
        z(i) = -620 - x(i) * SIN(a)
        x(i) = cx + x(i) * COS(a)
        px(i) = stageW / 2 + x(i) / -z(i) * focus
        py(i) = stageH / 2 - y(i) / -z(i) * focus
    NEXT
    '29.5 and 25.5 are the two front colors of the orange zone
    tri3D 25.5, v1 - 32, 25.5, v1 - 32, 25.5, v2 - 32, blockTexture, x(1) + shift, y(1) + shift, z(1), x(2) + shift, y(2) + shift, z(2), x(3) + shift, y(3) + shift, z(3)
    s = 29.5: IF phase = 3 THEN s = 25.5
    IF phase > 1 THEN tri3D s, v1 - 32, s, v2 - 32, s, v2 - 32, blockTexture, x(1) - shift, y(1) - shift, z(1), x(3) - shift, y(3) - shift, z(3), x(4) - shift, y(4) - shift, z(4)

    IF phase < 3 THEN
        FOR i = 1 TO 4
            IF phase = 1 AND i = 4 THEN EXIT FOR
            IF shift < 1 THEN
                CircleFill px(i), py(i), 5, cYellow
                s = 26: IF i > 2 THEN s = -26
                tag px(i), py(i) - s, num$(i, 0) + ":  " + num$(x(i), 0) + ", " + num$(y(i), 0) + ", " + num$(z(i), 0), cYellow
            END IF
        NEXT
        IF phase = 2 AND shift < 1 THEN dashed px(1), py(1), px(3), py(3), cWhite
        IF phase = 2 THEN tag stageW / 2, 40, "1-2-3 and 1-3-4 share an edge", cText
    ELSE
        'the strip of the texture in use, enlarged
        FOR v = 0 TO 31
            LINE (90, 80 + v * 11)-STEP(110, 10), sheetColor(25, v), BF
        NEXT
        LINE (89, 79)-(201, 80 + 352), cWhite, B
        tag 145, 54, "blockTexture", cWhite
        FOR i = 1 TO 4
            s = 80: IF i > 2 THEN s = 80 + 340
            dashed 146, s, px(i), py(i), cYellow
            CircleFill px(i), py(i), 5, cYellow
        NEXT
        tag 260, 90, "v = 1", cYellow
        tag 260, 412, "v = 29", cYellow
    END IF
END SUB

FUNCTION sheetColor~& (x AS LONG, y AS LONG)
    'a color of the sheet of block textures
    DIM s AS LONG
    s = _SOURCE
    _SOURCE blockSheet
    sheetColor~& = POINT(x, y)
    _SOURCE s
END FUNCTION

SUB showColumn (phase AS LONG)
    'one column, part by part
    DIM c AS LONG, i AS LONG, caption$, a AS SINGLE, t AS LONG, y AS SINGLE, distance AS SINGLE, tilt AS SINGLE
    IF visualT = 0 OR totalColumns = 0 THEN startWorld 1: totalRings = 0
    c = 12
    t = phaseT
    a = -.62 + .1 * SIN(visualT * .01)
    useOrbit -.25, .25, 0
    SELECT CASE phase
        CASE 1: columnParts = 1: growPart = 1
        CASE 2: columnParts = 3: growPart = 2
        CASE 3: columnParts = 7: growPart = 3
        CASE 4
            i = t \ 110
            IF i > 2 THEN i = 2
            t = t - i * 110
            growPart = 4 + i
            columnParts = 2 ^ growPart - 1
        CASE 5
            i = t \ 110
            IF i > 1 THEN i = 1
            t = t - i * 110
            growPart = 7 + i
            columnParts = 2 ^ growPart - 1
    END SELECT
    quadGrow = ease(t, 25, 85)
    'near the part being added, moving there little by little
    SELECT CASE growPart
        CASE 1 TO 3: y = ceilY(c) - 60: distance = 420: tilt = -.45
        CASE 4 TO 6: y = floorY(c) + 60: distance = 420: tilt = .3
        CASE ELSE: y = floorY(c) - 60: distance = 900: tilt = .3
    END SELECT
    IF visualT = 0 THEN camY = y: demo.vx = distance: demo.vy = tilt
    camY = camY + (y - camY) * .06
    demo.vx = demo.vx + (distance - demo.vx) * .06
    demo.vy = demo.vy + (tilt - demo.vy) * .06
    lookAt 1150, camY, 0, a + orbitYaw, demo.vy + orbitPitch, demo.vx, 0
    begin3D
    darkSky3D
    fogScale = .4
    column3D c

    'the part being added, outlined
    FOR i = 1 TO 4
        wire corner(i).x, corner(i).y, corner(i).z, corner(i MOD 4 + 1).x, corner(i MOD 4 + 1).y, corner(i MOD 4 + 1).z, 3, cYellow
    NEXT
    FOR i = 1 TO 4
        project corner(i).x, corner(i).y, corner(i).z
        IF flat.y > 8 AND flat.y < stageH - 8 AND flat.x > 8 AND flat.x < stageW - 8 THEN
            CircleFill flat.x, flat.y, 11, cYellow
            txt flat.x - 5, flat.y - 9, num$(i, 0), cBack
        END IF
    NEXT
    RESTORE partNames
    FOR i = 1 TO growPart: READ caption$: NEXT
    tag stageW / 2, 40, num$(growPart, 0) + " of 8: " + caption$, cWhite
    SELECT CASE growPart
        CASE 1: setMarks "quad3D x1, top, pillarFront, x2, top, pillarFront, x2, top - 1500"
        CASE 2: setMarks "x2, top, pillarBack, x1, top, pillarBack"
        CASE 3: setMarks "quad3D side, top" + CHR$(10) + "side = x1"
        CASE 4: setMarks "quad3D x1, bottom, pillarFront, x2, bottom, pillarFront, x2, bottom + 1500"
        CASE 5: setMarks "x2, bottom, pillarBack, x1, bottom, pillarBack"
        CASE 6: setMarks "quad3D side, bottom, pillarFront"
        CASE 7: setMarks "quad3D x1, bottom + 40"
        CASE 8: setMarks "quad3D side, bottom + 40"
    END SELECT
    partNames:
    DATA "front of the ceiling","its lit edge","its side","front of the floor","its lit edge","its side","the floor behind, into the distance","the step down to the next one"
END SUB

SUB showRow (phase AS LONG)
    '1: more and more columns, 2: which side can be seen
    DIM n AS LONG, c AS LONG, x AS SINGLE, first AS LONG, col AS _UNSIGNED LONG
    IF visualT = 0 OR totalColumns = 0 THEN
        startWorld 1: totalRings = 0
        ball.x = 1950: cameraOffset.x = 0: cameraOffset.y = 0
        ball.y = (ceilY(20) + floorY(20)) / 2
        state = FALLING: doCamera
    END IF
    first = 20
    n = 63
    IF phase = 1 THEN n = 1 + (phaseT - 40) \ 5
    IF n < 1 THEN n = 1
    IF n > 63 THEN n = 63
    useOrbit 0, .4, gamePitch
    cam3D.depth = 1
    lookAt camX, camY, 0, gameYaw + orbitYaw * .5, gamePitch + orbitPitch, gameDistance, -270
    begin3D
    drawSky3D 1, 7
    FOR c = first TO first + n - 1
        IF c - first < 47 THEN column3D c ELSE column3D first - (c - first - 46)
    NEXT
    IF phase = 1 THEN
        LINE (20, 16)-(300, 66), &HE0141220~&, BF
        txt 34, 20, num$(n, 0) + " columns", cYellow
        txt 34, 42, num$(n * 8, 0) + " rectangles, " + num$(n * 16, 0) + " triangles", cText
    ELSE
        FOR c = first - 5 TO first + 14
            x = (c - 1) * blockSize
            col = cGreen
            IF x <= cam3D.x THEN x = x + blockSize: col = cPink
            wire x, floorY(c), 50, x, floorY(c), -50, 3, col
            wire x, floorY(c), 50, x, floorY(c) + 60, 50, 3, col
            wire x, floorY(c), -50, x, floorY(c) + 60, -50, 3, col
        NEXT
        tag 660, 40, "left sides, for columns to the right of the camera", cGreen
        tag 660, 70, "right sides, for columns to its left", cPink
    END IF
END SUB

FUNCTION depthOf! (owner AS LONG, x AS LONG, y AS LONG)
    'two tilted triangles that go through each other
    IF owner = 1 THEN depthOf! = 2 + x * .32 ELSE depthOf! = 8.4 - x * .3 + y * .06
END FUNCTION

FUNCTION inTriangle%% (owner AS LONG, x AS LONG, y AS LONG)
    IF owner = 1 THEN
        inTriangle%% = x >= 1 AND x - 1 <= (12 - y) * 1.5 AND y >= 1
    ELSE
        inTriangle%% = x <= 18 AND 18 - x <= y * 1.55 AND y <= 11
    END IF
END FUNCTION

SUB showDepth (phase AS LONG)
    '1: without a depth buffer, 2: how it works, 3: with it
    STATIC cell AS LONG, owner AS LONG, lastText AS STRING, lastColor AS _UNSIGNED LONG
    DIM c AS LONG, x AS LONG, y AS LONG, n AS LONG, z AS SINGLE, col AS _UNSIGNED LONG, first AS LONG, cx AS LONG, cy AS LONG
    IF phase <> 2 THEN
        IF phaseT = 0 THEN
            startWorld 1: totalRings = 0
            ball.x = 1950: ball.y = (ceilY(20) + floorY(20)) / 2
            cameraOffset.x = 0: cameraOffset.y = 0: state = FALLING: doCamera
        END IF
        useOrbit 0, .4, gamePitch
        cam3D.depth = 1
        lookAt camX, camY, 0, gameYaw + orbitYaw * .5, gamePitch + orbitPitch, gameDistance, -270
        begin3D
        drawSky3D 1, 7
        IF phase = 1 THEN depth3D DEPTHOFF
        first = 20
        n = (phaseT - 20) \ 3
        IF n > 55 THEN n = 55
        IF phase = 3 THEN n = 55
        FOR c = first - 8 TO first - 8 + n
            column3D c
        NEXT
        depth3D DEPTHON
        IF phase = 1 THEN
            IF phaseT > 330 THEN phaseT = 0
            tag stageW / 2, 40, "Every column covers the one before, even from far behind", cPink
        ELSE
            tag stageW / 2, 40, "Same columns, same order, with the depth buffer on", cGreen
        END IF
        EXIT SUB
    END IF

    IF phaseT = 0 THEN
        cell = 0: owner = 1: lastText = "": lastColor = cText
        FOR x = 0 TO 19: FOR y = 0 TO 12: cellDepth(x, y) = 10: cellOwner(x, y) = 0: NEXT: NEXT
    END IF
    IF owner < 3 THEN
        'on to the next cell inside this triangle
        IF owner = 1 OR phaseT MOD 5 = 0 THEN
            DO
                x = cell MOD 20: y = cell \ 20
                cell = cell + 1
                IF inTriangle(owner, x, y) THEN
                    z = depthOf(owner, x, y)
                    IF z < cellDepth(x, y) THEN
                        lastText = num$(z, 1) + " is nearer than " + num$(cellDepth(x, y), 1) + ": draw it": lastColor = cGreen
                        IF cellDepth(x, y) = 10 THEN lastText = num$(z, 1) + ", and nothing here yet: draw it"
                        cellDepth(x, y) = z
                        cellOwner(x, y) = owner
                    ELSE
                        lastText = num$(z, 1) + " is farther than " + num$(cellDepth(x, y), 1) + ": skip it": lastColor = cPink
                    END IF
                    EXIT DO
                END IF
            LOOP UNTIL cell >= 260
            IF cell >= 260 THEN cell = 0: owner = owner + 1
        END IF
    ELSE
        lastText = "Done: each one shows where it is nearer": lastColor = cYellow
        cell = cell + 1
        IF cell > 400 THEN phaseT = -1 'goToStep sets it to 0; the main loop adds 1
    END IF
    _FONT 8
    FOR y = 0 TO 12
        FOR x = 0 TO 19
            cx = 30 + x * 40: cy = 60 + y * 33
            col = &HFF211E30~&
            IF cellOwner(x, y) = 1 THEN col = _RGB32(255 - cellDepth(x, y) * 14, 165 - cellDepth(x, y) * 10, 50)
            IF cellOwner(x, y) = 2 THEN col = _RGB32(60, 170 - cellDepth(x, y) * 9, 255 - cellDepth(x, y) * 12)
            LINE (cx, cy)-STEP(37, 30), col, BF
            IF cellOwner(x, y) > 0 THEN COLOR cWhite: _PRINTSTRING (cx + 7, cy + 11), num$(cellDepth(x, y), 1)
        NEXT
    NEXT
    IF owner < 3 AND cell > 0 THEN
        x = (cell - 1) MOD 20: y = (cell - 1) \ 20
        LINE (30 + x * 40 - 2, 60 + y * 33 - 2)-STEP(41, 34), lastColor, B
        LINE (30 + x * 40 - 1, 60 + y * 33 - 1)-STEP(39, 32), lastColor, B
    END IF
    txt 30, 24, "Each pixel remembers how far away its color is", cText
    txt 460, 24, lastText, lastColor
    IF owner = 1 THEN txt 30, 502, "First triangle", cOrange
    IF owner = 2 THEN txt 30, 502, "Second triangle, going through the first one", cBlue
END SUB

SUB showFog (phase AS LONG)
    '1: plain colors, 2: the texture, 3: fog
    DIM c AS LONG, x AS LONG, y AS LONG, f AS SINGLE, row AS SINGLE, i AS LONG
    IF visualT = 0 OR totalColumns = 0 THEN
        startWorld 1
        ball.x = 1950: ball.y = (ceilY(20) + floorY(20)) / 2
        cameraOffset.x = 0: cameraOffset.y = 0: state = FALLING: doCamera
        previousZone = 1
    END IF
    IF phase = 2 THEN
        f = .5 - .5 * COS(phaseT * .015)
        IF sliderTouched(1) THEN f = demo.x
        'zone 1 of the sheet, and the rest smaller
        FOR y = 0 TO 159
            FOR x = 0 TO 1
                LINE (60 + x * 75, 50 + y * 2.5)-STEP(74, 2.5), sheetColor(x * 4, y), BF
            NEXT
        NEXT
        _PUTIMAGE (560, 50)-(800, 450), blockSheet, stage
        LINE (559, 49)-(560 + 40, 451), cYellow, B
        txt 560, 24, "all six zones", cDim
        txt 60, 24, "zone 1: odd and even columns", cDim
        RESTORE surfaceNames
        DIM caption$
        FOR i = 0 TO 4
            READ caption$
            txt 330, 80 + i * 80, num$(i, 0) + ": " + caption$, cText
            row = i * 32 + 1 + f * 29
            LINE (56, 50 + row * 2.5 - 2)-(214, 50 + row * 2.5 + 2), cYellow, B
            arrow 322, 88 + i * 80, 222, 50 + row * 2.5, cLine
        NEXT
        surfaceNames:
        DATA "floor fronts","ceiling fronts","lit edges","sides","distant floor"
        demo.x = slider(1, 330, 505, 240, "distance = " + num$(1500 + f * 4500, 0), 0, 1, f)
        hint = "Drag the slider"
        EXIT SUB
    END IF
    fogScale = 0
    IF phase = 3 THEN fogScale = ease(phaseT, 60, 200)
    useOrbit 0, .4, gamePitch
    cam3D.depth = 1
    lookAt camX, camY, 0, gameYaw + orbitYaw * .5, gamePitch + orbitPitch, gameDistance, -270
    begin3D
    IF phase = 3 THEN
        fogScale = slider(1, 40, 500, 220, "fog", 0, 1, fogScale)
        IF sliderTouched(1) THEN
            IF sliderGrab = 1 THEN demo.y = fogScale
            fogScale = demo.y
        END IF
    END IF
    drawWorld3D LSKY + LBLOCKS + LFARRINGS + LNEARRINGS
END SUB

SUB showSprites (phase AS LONG)
    '1: the sheet, 2: always facing the camera, 3: fire
    DIM i AS LONG, x AS LONG, y AS LONG, a AS SINGLE, u1 AS SINGLE, p(1 TO 4) AS newVector, b AS LONG
    IF phase = 1 THEN
        FOR i = 0 TO spriteCount - 1
            x = 46 + (i MOD 9) * 86: y = 60 + (i \ 9) * 112
            LINE (x, y)-STEP(79, 79), &HFF4A5C86~&, BF
            _PUTIMAGE (x, y)-STEP(79, 79), spriteSheet, stage, (i * spriteSize, 0)-STEP(spriteSize - 1, spriteSize - 1)
            txt x, y + 82, num$(i, 0), cDim
        NEXT
        txt 46, 24, "spriteTexture: 36 little pictures side by side, transparent around the edges", cText
        i = (phaseT \ 70) MOD 6
        SELECT CASE i
            CASE 0: x = 0: b = 0: setMarks "'ball"
            CASE 1: x = 1: b = 1: setMarks "'glow"
            CASE 2: x = 6: b = 13: setMarks "fading smoke"
            CASE 3: x = 18: b = 20: setMarks "makeLine WHITELINE" + CHR$(10) + "makeLine GREENLINE" + CHR$(10) + "makeLine STRINGLINE"
            CASE 4: x = 21: b = 32: setMarks "makeSprite FLAME"
            CASE 5: x = 33: b = 35: setMarks "sparkColor(i)"
        END SELECT
        FOR i = x TO b
            LINE (45 + (i MOD 9) * 86, 59 + (i \ 9) * 112)-STEP(81, 81), cYellow, B
            LINE (44 + (i MOD 9) * 86, 58 + (i \ 9) * 112)-STEP(83, 83), cYellow, B
        NEXT
        EXIT SUB
    END IF
    useOrbit -.4, .7, .1
    cam3D.depth = 1
    IF phase = 2 THEN
        a = 1.15 * SIN(phaseT * .016)
        lookAt 0, 0, 0, a + orbitYaw, .1 + orbitPitch, 620, 0
        begin3D
        darkSky3D
        depth3D DEPTHLOCK
        FOR i = -4 TO 4
            line3D i * 60, 170, -240, i * 60, 170, 240, 2, STRINGLINE
            line3D -240, 170, i * 60, 240, 170, i * 60, 2, STRINGLINE
        NEXT
        'a card that stays put...
        FOR i = 1 TO 4
            p(i).x = -130 + 80: IF i = 1 OR i = 4 THEN p(i).x = -130 - 80
            p(i).y = -80: IF i > 2 THEN p(i).y = 80
            toView p(i).x, p(i).y, 0
            p(i).x = eye.x: p(i).y = eye.y: p(i).z = eye.z
        NEXT
        u1 = 1
        tri3D u1, 1, u1 + 61, 1, u1 + 61, 62, spriteTexture, p(1).x, p(1).y, p(1).z, p(2).x, p(2).y, p(2).z, p(3).x, p(3).y, p(3).z
        tri3D u1, 1, u1 + 61, 62, u1, 62, spriteTexture, p(1).x, p(1).y, p(1).z, p(3).x, p(3).y, p(3).z, p(4).x, p(4).y, p(4).z
        '...and a sprite
        sprite3D 130, 0, 0, 80, 0
        depth3D DEPTHON
        wire -210, -80, 0, -50, -80, 0, 1, cPink
        wire -50, -80, 0, -50, 80, 0, 1, cPink
        wire -50, 80, 0, -210, 80, 0, 1, cPink
        wire -210, 80, 0, -210, -80, 0, 1, cPink
        project -130, 0, 0: tag flat.x, flat.y - 110, "fixed card", cPink
        project 130, 0, 0: tag flat.x, flat.y - 110, "sprite", cGreen
        LINE (flat.x - 80 / -flat.z * focus, flat.y - 80 / -flat.z * focus)-(flat.x + 80 / -flat.z * focus, flat.y + 80 / -flat.z * focus), cGreen, B
    ELSE
        IF phaseT = 0 THEN deadT = 0: totalLive = 0: totalFree = 0
        a = phaseT * .05
        ball.x = 190 * COS(a): ball.y = 80 * SIN(a * 2)
        IF phaseT = 0 THEN emitX = ball.x: emitY = ball.y
        emitFire
        doParticles
        lookAt 0, 0, 0, .8 * SIN(phaseT * .008) + orbitYaw, .1 + orbitPitch, 560, 0
        begin3D
        darkSky3D
        depth3D DEPTHLOCK
        FOR i = -4 TO 4
            line3D i * 60, 170, -240, i * 60, 170, 240, 2, STRINGLINE
            line3D -240, 170, i * 60, 240, 170, i * 60, 2, STRINGLINE
        NEXT
        drawFire3D LSMOKE + LFLAMES + LSPARKS
        sprite3D ball.x, ball.y, 0, ball.radius * 1.25, 0
        depth3D DEPTHON
        txt 30, 24, num$(totalLive, 0) + " sprites", cText
    END IF
END SUB

SUB showRings3D (phase AS LONG)
    '1: a line with thickness, 2: 40 of them, 3: near and far halves
    DIM ax AS SINGLE, ay AS SINGLE, bx AS SINGLE, by AS SINGLE, l AS SINGLE, nx AS SINGLE, ny AS SINGLE, w AS SINGLE, a AS SINGLE, i AS LONG, z AS SINGLE, u AS SINGLE
    IF phaseT = 0 THEN
        startWorld 1
        totalRings = 1
        ring(1).kind = STATICRING: ring(1).hit = 0: ring(1).angle = 0: ring(1).center = 0
        ring(1).x = 0: ring(1).y = 0: ring(1).anchorX = 0
        state = FALLING: cameraOffset.x = 0: cameraOffset.y = 0
    END IF
    camX = 0: camY = 0
    cam3D.depth = 1
    useOrbit -.3, .7, .15
    IF phase = 1 THEN
        lookAt 0, 0, 0, .8 * SIN(phaseT * .012) + orbitYaw, .15 + orbitPitch, 600, 0
        begin3D
        darkSky3D
        depth3D DEPTHLOCK
        w = 90
        line3D -190, 70, 80, 190, -80, -80, w, STRINGLINE
        depth3D DEPTHON
        project -190, 70, 80: ax = flat.x: ay = flat.y: z = -flat.z
        CircleFill ax, ay, 6, cYellow: tag ax - 60, ay + 24, "x1, y1, z1", cYellow
        nx = w / 2 / z * focus
        project 190, -80, -80: bx = flat.x: by = flat.y
        CircleFill bx, by, 6, cYellow: tag bx + 60, by - 24, "x2, y2, z2", cYellow
        l = dist(ax, ay, bx, by)
        ny = -(bx - ax) / l * nx
        nx = (by - ay) / l * nx
        arrow ax, ay, ax + nx, ay + ny, cPink
        arrow ax, ay, ax - nx, ay - ny, cPink
        tag ax + nx, ay + ny - 20, "half the thickness", cPink
        ny = ny * z / -flat.z: nx = nx * z / -flat.z
        arrow bx, by, bx + nx, by + ny, cPink
        arrow bx, by, bx - nx, by - ny, cPink
        LINE (ax - 0, ay)-(bx, by), cBack
    ELSEIF phase = 2 THEN
        lookAt 0, 0, 0, -.6 + orbitYaw, .15 + orbitPitch, 420, 0
        segmentLimit = 1 + (phaseT \ 8) MOD 70
        IF segmentLimit > 40 THEN segmentLimit = 40
        begin3D
        darkSky3D
        depth3D DEPTHLOCK
        circle3D 1, ringRadius, 0, 0, 14, WHITELINE, FALSE
        circle3D 1, ringRadius, 0, 0, 14, WHITELINE, TRUE
        depth3D DEPTHON
        FOR i = 0 TO segmentLimit
            a = (i + .5) * _PI(2) / 40
            project 0, ringRadius * COS(a), ringRadius * SIN(a)
            CircleFill flat.x, flat.y, 3, cYellow
        NEXT
        u = ringRadius * COS(a): z = ringRadius * SIN(a)
        wire 0, 0, 0, 0, u, 0, 3, cPink
        wire 0, u, 0, 0, u, z, 3, cBlue
        tag 160, 60, "piece " + num$(segmentLimit, 0) + " of 40", cText
        tag 160, 90, "y = 90 * COS(a) = " + num$(u, 0), cPink
        tag 160, 120, "z = 90 * SIN(a) = " + num$(z, 0), cBlue
    ELSE
        ball.x = -520 + (phaseT * 4) MOD 1040: ball.y = 0
        IF ball.x < -516 THEN totalLive = 0: totalFree = 0: emitX = ball.x: emitY = ball.y
        emitFire
        doParticles
        lookAt 0, 0, 0, -.75 + orbitYaw, .12 + orbitPitch, 430, 0
        begin3D
        darkSky3D
        depth3D DEPTHLOCK
        circle3D 1, ringRadius, 0, 0, 14, GREENLINE, FALSE
        drawFire3D LSMOKE + LFLAMES + LSPARKS
        sprite3D ball.x, ball.y, 0, ball.radius * 1.25, 0
        circle3D 1, ringRadius, 0, 0, 14, WHITELINE, TRUE
        depth3D DEPTHON
        tag 130, 40, "1. the far half", cGreen
        tag 130, 70, "2. the ball", cOrange
        tag 130, 100, "3. the near half", cWhite
        u = phaseT MOD 60
        SELECT CASE (phaseT \ 60) MOD 3
            CASE 0: setMarks "drawRings3D false"
            CASE 1: setMarks "sprite3D ball.x"
            CASE 2: setMarks "drawRings3D true"
        END SELECT
    END IF
END SUB

SUB showLayers
    'the picture, layer upon layer
    DIM i AS LONG, n AS LONG, layers AS LONG, caption$, m$, bits AS LONG, c AS _UNSIGNED LONG, last$
    IF phaseT = 0 THEN startWorld 1: demo.n = 0
    gameStep
    demo.n = demo.n + 1
    n = demo.n \ 80
    IF n > 14 THEN demo.n = 0: n = 0
    IF n > 9 THEN n = 9
    LINE (0, 0)-(1, 1), cBack
    gameCamera 1
    RESTORE layerNames
    layers = 0
    FOR i = 0 TO n
        READ caption$, bits, m$
        layers = layers + bits
    NEXT
    last$ = m$
    begin3D
    darkSky3D
    drawWorld3D layers
    IF n = 9 THEN drawPopup
    LINE (14, 14)-(214, 288), &HD0141220~&, BF
    RESTORE layerNames
    FOR i = 0 TO 9
        READ caption$, bits, m$
        c = &HFF605C78~&
        IF i < n THEN c = cText
        IF i = n THEN c = cYellow
        txt 28, 22 + i * 26, num$(i + 1, 0) + ". " + caption$, c
    NEXT
    setMarks last$
    layerNames:
    DATA "sky",1,"drawSky3D"
    DATA "blocks",2,"column3D c"
    DATA "zone gates",4,"the gates"
    DATA "far half of the rings",8,"drawRings3D false"
    DATA "string",16,"'the string"
    DATA "smoke",32,"'smoke"
    DATA "glow and flames",64,"'glow, then"
    DATA "sparks",128,"'sparks"
    DATA "ball and near halves",768,"drawRings3D true"
    DATA "text",0,"showHUD"
END SUB

SUB showMorph (phase AS LONG)
    '1: from 3D to 2D and back, 2: both drawings on top of each other
    DIM blend AS SINGLE, c AS LONG, x1 AS SINGLE, x2 AS SINGLE
    IF phaseT = 0 THEN startWorld 1: demo.x = 1
    gameStep
    IF phase = 1 THEN
        blend = .5 + .75 * COS(phaseT * .01)
    ELSE
        blend = .13 + .13 * COS(phaseT * .02)
    END IF
    IF blend > 1 THEN blend = 1
    IF blend < 0 THEN blend = 0
    IF sliderTouched(1) THEN blend = demo.x
    IF phase = 1 THEN
        'in 3D all the way, to see that it really ends up flat
        gameCamera blend
        begin3D
        drawWorld3D LALL
    ELSE
        drawBothViews blend
        'the edges as the 2D view has them
        gameView
        FOR c = columnAt(camX) - 7 TO columnAt(camX) + 12
            IF c > 0 THEN
                x1 = sx((c - 1) * blockSize): x2 = sx(c * blockSize)
                LINE (x1, sy(ceilY(c)))-(x2, sy(ceilY(c))), cPink
                LINE (x1, sy(floorY(c)))-(x2, sy(floorY(c))), cPink
            END IF
        NEXT
        tag 660, 30, "pink: where the 2D view draws the edges", cPink
        IF cam3D.depth < .05 AND blend > 0 THEN tag 660, 60, "the 2D view is fading in", cGreen
        IF blend = 0 THEN tag 660, 60, "2D view", cGreen
    END IF
    cam3D.depth = blend * blend * (3 - 2 * blend)
    LINE (14, 12)-(290, 116), &HD0141220~&, BF
    txt 28, 20, "cam3D.depth = " + num$(cam3D.depth, 2), cYellow
    txt 28, 44, "yaw = " + num$(gameYaw * cam3D.depth * 57.2958, 0) + " degrees", cText
    txt 28, 68, "pitch = " + num$(gamePitch * cam3D.depth * 57.2958, 0) + " degrees", cText
    txt 28, 92, "a block goes " + num$(100 * cam3D.depth, 0) + " deep", cText
    demo.x = slider(1, 40, 506, 260, "viewBlend = " + num$(blend, 2), 0, 1, blend)
    hint = "Drag the slider"
END SUB

SUB showPlayground
    'the whole game, with its numbers at hand
    STATIC view3D AS _BYTE, blend AS SINGLE
    IF phaseT = 0 THEN startWorld 1: view3D = TRUE: blend = 1
    IF k = ASC("v") OR k = ASC("V") THEN view3D = NOT view3D
    gameStep
    IF view3D THEN blend = blend + .02 ELSE blend = blend - .02
    IF blend > 1 THEN blend = 1
    IF blend < 0 THEN blend = 0
    drawBothViews blend
    drawPopup
    gravity = slider(1, 30, 456, 180, "gravity = " + num$(gravity, 2), .05, .3, gravity)
    cruiseSpeed = slider(2, 30, 510, 180, "cruiseSpeed = " + num$(cruiseSpeed, 1), 4, 13, cruiseSpeed)
    gameYaw = slider(3, 300, 456, 180, "cam3D.yaw = " + num$(gameYaw, 2), -.9, .3, gameYaw)
    gamePitch = slider(4, 300, 510, 180, "cam3D.pitch = " + num$(gamePitch, 2), -.1, .5, gamePitch)
    gameDistance = slider(5, 570, 510, 180, "cam3D.ballZ = " + num$(-gameDistance, 0), 500, 1800, gameDistance)
    hint = "Hold SPACE or click to swing. V: view"
END SUB

'The game --------------------------------------------------------------------------------------------
'The same routines as in pendulum.bas, with a few extra switches for the lessons to take them apart

SUB startWorld (zone AS LONG)
    totalLive = 0: totalFree = 0
    totalColumns = 0: totalRings = 0
    midLine = 0
    addZone zone
    level = zone: previousZone = zone: skyBlend = 1
    ball.origin.x = 250
    ball.origin.y = ceilY(columnAt(ball.origin.x))
    ball.arm = -40 - ball.origin.y
    ball.angle = -idleAngle
    ball.spin = 0
    ball.x = ball.origin.x + ball.arm * SIN(ball.angle)
    ball.y = ball.origin.y + ball.arm * COS(ball.angle)
    ball.x.velocity = 0: ball.y.velocity = 0
    emitX = ball.x: emitY = ball.y
    runStart = ball.x: farthest = ball.x
    ringPoints = 0: score = 0
    combo = 0: glowRadius = 3
    ballHit = FALSE
    popupT = 0: deadT = 0
    state = IDLE
    pilotThrow = 0: pilotRelease = .45: pilotT = 0
    doCamera
END SUB

SUB gameStep
    'One step of the whole game, played by the computer until somebody presses something
    DIM hold AS _BYTE
    IF holding THEN userPlaying = 300
    IF userPlaying > 0 THEN
        userPlaying = userPlaying - 1
        hold = holding
    ELSE
        IF pilotT MOD 6 = 0 AND deadT = 0 AND state <> IDLE AND state <> HALTED THEN pilotPlan
        pilotT = pilotT + 1
        hold = pilotHolds(pilotThrow, pilotRelease)
        IF state = IDLE THEN hold = pilotT > 100 AND ball.spin > 0
    END IF

    IF deadT > 0 THEN
        deadT = deadT - 1
        hold = FALSE
        IF deadT = 0 THEN emitX = ball.x: emitY = ball.y
    ELSE
        moveBall hold
        IF state <> IDLE AND state <> HALTED THEN
            updateWorld
            checkBlocks
            IF ballHit THEN killBall
        END IF
    END IF
    updateRings
    doCamera
    IF deadT = 0 THEN emitFire
    IF state = STRETCHING THEN leave stretchingString.x, stretchingString.y, FIRE
    IF state = SWINGING OR state = IDLE THEN leave ball.origin.x, ball.origin.y, FIRE
    doParticles
    IF popupT > 0 THEN popupT = popupT - 1
END SUB

SUB moveBall (hold AS _BYTE)
    IF hold THEN
        IF state = IDLE OR state = HALTED OR state = FALLING THEN throwString
    ELSE
        IF state = SWINGING OR state = STRETCHING THEN state = FALLING
    END IF
    IF state <> HALTED THEN doPhysics
END SUB

FUNCTION pilotHolds%% (throwAt AS SINGLE, releaseAt AS SINGLE)
    'the computer's rules: throw the string when low and falling, let go once high enough
    DIM c AS LONG
    SELECT CASE state
        CASE STRETCHING: pilotHolds%% = TRUE
        CASE SWINGING: pilotHolds%% = ball.angle < releaseAt AND NOT (ball.spin <= 0 AND ball.angle > 0)
        CASE HALTED: pilotHolds%% = pilotT MOD 60 = 59
        CASE ELSE
            c = columnAt(ball.x + 200)
            pilotHolds%% = ball.y > (ceilY(c) + floorY(c)) / 2 + throwAt AND ball.y.velocity > -1
    END SELECT
END FUNCTION

SUB pilotPlan
    'Tries different timings in a copy of the future and keeps the one that goes best
    DIM s(1 TO 14) AS SINGLE, oldState AS LONG, oldStretch AS LONG, a AS LONG, r AS LONG, n AS LONG, i AS LONG, nextRing AS LONG
    DIM throwAt AS SINGLE, releaseAt AS SINGLE, points AS SINGLE, best AS SINGLE, bestThrow AS SINGLE, bestRelease AS SINGLE, missedBy AS SINGLE
    s(1) = ball.x: s(2) = ball.y: s(3) = ball.x.velocity: s(4) = ball.y.velocity
    s(5) = ball.origin.x: s(6) = ball.origin.y: s(7) = ball.angle: s(8) = ball.arm: s(9) = ball.spin
    s(10) = stretchingString.x: s(11) = stretchingString.y
    oldState = state: oldStretch = stretchLevel
    planning = TRUE
    FOR i = totalRings TO 1 STEP -1
        IF ring(i).x > ball.x THEN nextRing = i
    NEXT
    best = -1
    FOR a = 0 TO 5
        FOR r = 0 TO 4
            throwAt = pilotThrow: releaseAt = pilotRelease 'start with what is being done already
            IF a > 0 THEN throwAt = -190 + a * 70
            IF r > 0 THEN releaseAt = .12 + r * .13
            points = 0
            FOR n = 1 TO 190
                moveBall pilotHolds(throwAt, releaseAt)
                checkBlocks
                IF ballHit THEN EXIT FOR
                points = points + 1
                IF nextRing > 0 THEN
                    IF ball.x >= ring(nextRing).x AND ball.x - ball.x.velocity < ring(nextRing).x THEN
                        missedBy = ABS(ball.y - ring(nextRing).y)
                        IF missedBy < 30 THEN
                            points = points + 60
                        ELSEIF missedBy < 85 THEN
                            points = points + 25
                        END IF
                    END IF
                END IF
            NEXT
            IF NOT ballHit THEN points = points + 400
            IF points > best + .5 THEN best = points: bestThrow = throwAt: bestRelease = releaseAt
            ball.x = s(1): ball.y = s(2): ball.x.velocity = s(3): ball.y.velocity = s(4)
            ball.origin.x = s(5): ball.origin.y = s(6): ball.angle = s(7): ball.arm = s(8): ball.spin = s(9)
            stretchingString.x = s(10): stretchingString.y = s(11)
            state = oldState: stretchLevel = oldStretch
        NEXT
    NEXT
    ballHit = FALSE
    planning = FALSE
    pilotThrow = bestThrow: pilotRelease = bestRelease
END SUB

SUB killBall
    burst ball.x, ball.y, 40, 255, 200, 90, 5
    state = HALTED
    combo = 0: glowRadius = 3
    deadT = 50
    pilotT = 0
    respawnBall
    ball.x.velocity = 0: ball.y.velocity = 0
END SUB

SUB newPopup (text$, points$)
    popupText = LTRIM$(text$ + " " + points$)
    popupT = 54
END SUB

SUB setRand (seed AS LONG)
    rndIndex = seed
    IF seed > UBOUND(rndTable) OR seed < 1 THEN rndIndex = 1
END SUB

FUNCTION getRND
    rndIndex = rndIndex + 1
    IF rndIndex > UBOUND(rndTable) THEN rndIndex = 1
    getRND = rndTable(rndIndex)
END FUNCTION

SUB leave (x AS SINGLE, y AS SINGLE, kind AS INTEGER)
    DIM n AS LONG
    n = addParticle(x, y, kind)
END SUB

SUB doCamera
    DIM target AS SINGLE
    IF state = IDLE THEN
        cameraOffset.x = ball.origin.x - ball.x
        cameraOffset.y = ball.origin.y + ball.arm - ball.y
    ELSE
        cameraOffset.x = cameraOffset.x * .95
        cameraOffset.y = cameraOffset.y * .95
    END IF
    target = ball.y + cameraOffset.y
    camX = ball.x + cameraOffset.x
    IF state = HALTED THEN camY = camY + (target - camY) * .1 ELSE camY = target
END SUB

'2D view ---------------------------------------------------------------------------------------------

SUB gameView
    'the ball at a third of the stage, like in the game
    ancX = stageW / 3: ancY = stageH / 2: zoom2D = gameZoom
END SUB

SUB fixedView (x AS SINGLE, y AS SINGLE, zoom AS SINGLE)
    camX = x: camY = y: zoom2D = zoom
    ancX = _WIDTH / 2: ancY = _HEIGHT / 2
END SUB

FUNCTION sx& (x AS SINGLE)
    sx& = (x - camX) * zoom2D + ancX
END FUNCTION

FUNCTION sy& (y AS SINGLE)
    sy& = (y - camY) * zoom2D + ancY
END FUNCTION

SUB drawFlat
    drawBlocks
    drawBall2D
    drawParticles2D
END SUB

SUB drawBlocks
    DIM c AS LONG, column AS LONG, zone AS LONG, lastZone AS LONG
    DIM x1 AS LONG, x2 AS LONG, y1 AS LONG, y2 AS LONG, i AS LONG
    DIM front AS _UNSIGNED LONG, edges AS _UNSIGNED LONG

    FOR i = 0 TO 25
        LINE (0, i * 22)-STEP(_WIDTH, 22), shade(pal(paletteOf(level), SKY), 1.05 - i * .012), BF
    NEXT
    FOR c = INT((camX - ancX / zoom2D) / blockSize) TO INT((camX + (_WIDTH - ancX) / zoom2D) / blockSize) + 1
        column = c
        IF column < 1 THEN column = 1
        IF column > totalColumns THEN column = totalColumns
        zone = paletteOf(colZone(column))
        front = pal(zone, c AND 1)
        edges = pal(zone, EDGE)
        x1 = sx((c - 1) * blockSize): x2 = sx(c * blockSize) - 1
        y1 = sy(ceilY(column)): y2 = sy(floorY(column))
        LINE (x1, 0)-(x2, y1), shade(front, .8), BF
        LINE (x1, y1 - 5)-(x2, y1), edges, BF
        LINE (x1, y2)-(x2, _HEIGHT), front, BF
        LINE (x1, y2)-(x2, y2 + 5), edges, BF
        IF lastZone > 0 AND zone <> lastZone THEN LINE (x1 - 3, y1)-(x1 + 3, y2), cWhite, BF
        lastZone = zone
    NEXT
    FOR i = 1 TO totalRings
        IF sx(ring(i).x) > -300 AND sx(ring(i).x) < _WIDTH + 300 THEN drawRing2D i, .4
    NEXT
END SUB

SUB drawRing2D (i AS LONG, squash AS SINGLE)
    DIM a AS SINGLE, u AS SINGLE, w AS SINGLE, tiltX AS SINGLE, tiltY AS SINGLE, s AS SINGLE, r AS SINGLE
    IF ring(i).hit = 2 THEN EXIT SUB
    tiltX = SIN(ring(i).angle)
    tiltY = COS(ring(i).angle)
    r = 1.5: s = .06
    IF zoom2D > .8 THEN r = 3: s = .025
    IF ring(i).kind = HANGINGRING THEN LINE (sx(ring(i).anchorX), sy(ring(i).anchorY))-(sx(ring(i).x - ringRadius * tiltX), sy(ring(i).y - ringRadius * tiltY)), cWhite
    FOR a = 0 TO _PI(2) STEP s
        u = ringRadius * COS(a)
        IF ring(i).kind = TALLRINGS THEN u = u + SGN(u) * tallRing
        w = ringRadius * squash * SIN(a)
        CircleFill sx(ring(i).x + u * tiltX + w * tiltY), sy(ring(i).y + u * tiltY - w * tiltX), r, cWhite
        IF ring(i).hit <> 1 THEN
            u = centerRadius * COS(a) + ring(i).center
            w = centerRadius * squash * SIN(a)
            CircleFill sx(ring(i).x + u * tiltX + w * tiltY), sy(ring(i).y + u * tiltY - w * tiltX), r, cGreen
        END IF
    NEXT
END SUB

SUB drawBall2D
    DIM p AS LONG
    IF deadT > 0 THEN EXIT SUB
    IF state = STRETCHING THEN thick sx(ball.x), sy(ball.y), sx(stretchingString.x), sy(stretchingString.y), 3, &HFFFFF0C8~&
    IF state = SWINGING OR state = IDLE THEN thick sx(ball.x), sy(ball.y), sx(ball.origin.x), sy(ball.origin.y), 3, &HFFFFF0C8~&
    FOR p = glowRadius TO 1 STEP -1
        CircleFill sx(ball.x), sy(ball.y), ball.radius * zoom2D + p, _RGBA32(238, 216, 94, 25)
    NEXT
    CircleFill sx(ball.x), sy(ball.y), ball.radius * zoom2D + 1, _RGB32(255, 250, 225)
END SUB

'3D view ---------------------------------------------------------------------------------------------

SUB begin3D
    'Opens a hole in the stage, so the 3D scene underneath shows through. See draw3D in pendulum.bas
    'about the invisible triangle.
$IF WEB THEN
$IF JAVASCRIPT THEN
    QB.getImage(stage).getContext("2d").clearRect(0, 0, stageW, stageH);
    if (window.tutorial3D) { window.tutorial3D.used = true; }
$END IF
$ELSE
    _DONTBLEND
    LINE (0, 0)-(stageW, stageH), _RGBA32(0, 0, 0, 0), BF
    _BLEND
$END IF
    depth3D DEPTHON
    tri3D 1, 1, 1, 1, 1, 1, skyTexture, 0, 0, -9000, 0, 0, -9000, 0, 0, -9000
    depth3D DEPTHCLEAR
    depth3D DEPTHON
END SUB

SUB depth3D (mode AS LONG)
$IF WEB THEN
$IF JAVASCRIPT THEN
    var g = window.tutorial3D;
    if (g) {
        var gl = g.gl; g.flush();
        if (mode == 2) { gl.depthMask(true); gl.clear(gl.DEPTH_BUFFER_BIT); }
        else {
            if (mode == 3) gl.disable(gl.DEPTH_TEST); else gl.enable(gl.DEPTH_TEST);
            gl.depthMask(mode == 1); gl.uniform1f(g.cut, mode == 1 ? .001 : 0);
        }
    }
$END IF
$ELSE
    DIM prevDest AS LONG
    prevDest = _DEST
    _DEST 0
    SELECT CASE mode
        CASE DEPTHLOCK: _DEPTHBUFFER LOCK
        CASE DEPTHON: _DEPTHBUFFER ON
        CASE DEPTHCLEAR: _DEPTHBUFFER _CLEAR
        CASE DEPTHOFF: _DEPTHBUFFER OFF
    END SELECT
    _DEST prevDest
$END IF
END SUB

SUB tri3D (u1 AS SINGLE, v1 AS SINGLE, u2 AS SINGLE, v2 AS SINGLE, u3 AS SINGLE, v3 AS SINGLE, tex AS LONG, x1 AS SINGLE, y1 AS SINGLE, z1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, z2 AS SINGLE, x3 AS SINGLE, y3 AS SINGLE, z3 AS SINGLE)
$IF WEB THEN
$IF JAVASCRIPT THEN
    var g = window.tutorial3D;
    if (!g) {
        g = window.tutorial3D = { data: new Float32Array(5 * 60000), n: 0, tex: 0, used: true, mode: 1, texs: {}, canvas: document.createElement("canvas") };
        g.canvas.width = stageW; g.canvas.height = stageH;
        var gl = g.gl = g.canvas.getContext("webgl", { alpha: false, antialias: true, preserveDrawingBuffer: true });
        var sh = function(t, s) { var o = gl.createShader(t); gl.shaderSource(o, s); gl.compileShader(o); gl.attachShader(g.prog, o); };
        g.prog = gl.createProgram();
        // "focus" is the distance from the eye to the stage, in pixels
        sh(gl.VERTEX_SHADER, "attribute vec3 p; attribute vec2 t; varying vec2 v; void main() { v = t; gl_Position = vec4(p.x * " + (focus * 2 / stageW).toFixed(6) + ", p.y * " + (focus * 2 / stageH).toFixed(6) + ", -p.z * 1.0002 - 2.0002, -p.z); }");
        sh(gl.FRAGMENT_SHADER, "precision mediump float; varying vec2 v; uniform sampler2D s; uniform float cut; void main() { vec4 c = texture2D(s, v); if (c.a < cut) discard; gl_FragColor = c; }");
        gl.linkProgram(g.prog); gl.useProgram(g.prog);
        if (!gl.getProgramParameter(g.prog, gl.LINK_STATUS)) throw new Error(gl.getProgramInfoLog(g.prog));
        gl.bindBuffer(gl.ARRAY_BUFFER, gl.createBuffer());
        gl.enableVertexAttribArray(0); gl.enableVertexAttribArray(1);
        var p = gl.getAttribLocation(g.prog, "p"), t = gl.getAttribLocation(g.prog, "t");
        gl.vertexAttribPointer(p, 3, gl.FLOAT, false, 20, 0); gl.vertexAttribPointer(t, 2, gl.FLOAT, false, 20, 12);
        gl.enable(gl.BLEND); gl.blendFunc(gl.SRC_ALPHA, gl.ONE_MINUS_SRC_ALPHA);
        gl.enable(gl.DEPTH_TEST); gl.depthFunc(gl.LEQUAL);
        g.cut = gl.getUniformLocation(g.prog, "cut"); gl.uniform1f(g.cut, .001);
        g.flush = function() {
            if (g.n) { gl.bufferData(gl.ARRAY_BUFFER, g.data.subarray(0, g.n), gl.STREAM_DRAW); gl.drawArrays(gl.TRIANGLES, 0, g.n / 5); g.n = 0; }
        };
    }
    if (g.tex != tex || g.n > 290000) {
        g.flush();
        var gl = g.gl, o = g.texs[tex];
        if (!o) {
            var c = QB.getImage(tex);
            o = g.texs[tex] = { t: gl.createTexture(), w: c.width, h: c.height };
            gl.bindTexture(gl.TEXTURE_2D, o.t);
            gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA, gl.RGBA, gl.UNSIGNED_BYTE, c);
            gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE); gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE);
            gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, gl.LINEAR);
        }
        gl.bindTexture(gl.TEXTURE_2D, o.t);
        g.tex = tex; g.w = o.w; g.h = o.h;
    }
    g.data.set([x1, y1, z1, u1 / g.w, v1 / g.h, x2, y2, z2, u2 / g.w, v2 / g.h, x3, y3, z3, u3 / g.w, v3 / g.h], g.n);
    g.n += 15;
$END IF
$ELSE
    'QB64 looks at the 3D world through the center of the window. To look through the center of the stage
    'instead, everything moves sideways in proportion to its distance.
    STATIC s AS SINGLE, mx3 AS SINGLE, my3 AS SINGLE
    DIM prevDest AS LONG
    IF s = 0 THEN
        s = TAN(_PI / 4 * winH / winW) / (winH / 2)
        mx3 = (winW - stageW) / 2 * s
        my3 = (winH / 2 - stageTop - stageH / 2) * s
        s = s * focus
    END IF
    prevDest = _DEST
    _DEST 0
    _MAPTRIANGLE (u1, v1)-(u2, v2)-(u3, v3), tex TO(x1 * s + z1 * mx3, y1 * s - z1 * my3, z1)-(x2 * s + z2 * mx3, y2 * s - z2 * my3, z2)-(x3 * s + z3 * mx3, y3 * s - z3 * my3, z3), , _SMOOTH
    _DEST prevDest
$END IF
END SUB

SUB reset3D
    'In the browser, forgets what a previous run may have left behind
$IF WEB THEN
$IF JAVASCRIPT THEN
    window.tutorial3D = null;
$END IF
$END IF
END SUB

SUB showStage
    'Puts the stage on the window, with the 3D scene underneath
$IF WEB THEN
$IF JAVASCRIPT THEN
    var g = window.tutorial3D, c = QB.getImage(0).getContext("2d");
    if (g && g.used) { g.flush(); g.used = false; c.drawImage(g.canvas, 0, stageTop); }
    c.drawImage(QB.getImage(stage), 0, stageTop);
$END IF
$ELSE
    'replaces what was there, transparency included, so the 3D scene underneath shows through
    _DONTBLEND 0: _DONTBLEND stage
    _PUTIMAGE (0, stageTop), stage, 0
    _BLEND 0: _BLEND stage
$END IF
END SUB

SUB showFlatLayer (opacity AS SINGLE)
    'Puts the 2D view over the 3D one
$IF WEB THEN
$IF JAVASCRIPT THEN
    var c = QB.getImage(stage).getContext("2d");
    c.save();
    c.globalAlpha = opacity;
    c.drawImage(QB.getImage(flatLayer), 0, 0);
    c.restore();
$END IF
$ELSE
    _SETALPHA opacity * 255, , flatLayer
    _DONTBLEND stage: _DONTBLEND flatLayer
    _PUTIMAGE (0, 0), flatLayer, stage
    _BLEND stage: _BLEND flatLayer
$END IF
END SUB

SUB nextFrame
    'Waits for the time to draw again
$IF WEB THEN
$IF JAVASCRIPT THEN
    // Browser timers drift against the screen, so follow its refresh instead, whatever its rate.
    var c = window.tutorialClock = window.tutorialClock || { last: 0, owed: 0, rested: 0 };
    if (performance.now() - c.rested > 400) {
        // QBJS pauses by itself, possibly halfway through a drawing, after 1 second without _LIMIT
        await QB.sub__Limit(1000);
        c.rested = performance.now();
    }
    do {
        var now = await new Promise(function(done) { requestAnimationFrame(done); });
        if (QB.halted()) return;
        c.owed += (now - c.last) * 60 / 1000;
        c.last = now;
    } while (c.owed < .6);
    c.owed = Math.min(c.owed - 1, .4); // when too slow, don't try to catch up
$END IF
$ELSE
    _LIMIT 60
$END IF
END SUB

SUB lookAt (x AS SINGLE, y AS SINGLE, z AS SINGLE, yaw AS SINGLE, pitch AS SINGLE, distance AS SINGLE, sideways AS SINGLE)
    'Places the camera so that this point is straight ahead at this distance, or a bit sideways.
    'It is the opposite of what toView does.
    DIM away AS SINGLE
    cam3D.sin = SIN(yaw): cam3D.cos = COS(yaw)
    cam3D.pitchSin = SIN(pitch): cam3D.pitchCos = COS(pitch)
    away = -distance * cam3D.pitchCos
    cam3D.x = x - (sideways * cam3D.cos + away * cam3D.sin)
    cam3D.y = y - distance * cam3D.pitchSin
    cam3D.z = z * cam3D.depth + sideways * cam3D.sin - away * cam3D.cos
END SUB

SUB gameCamera (blend AS SINGLE)
    'The camera of the game, from 0 (same as the 2D view) to 1. See draw3D in pendulum.bas.
    cam3D.depth = blend * blend * (3 - 2 * blend)
    lookAt camX, camY, 0, gameYaw * cam3D.depth, gamePitch * cam3D.depth, lerp(focus / gameZoom, gameDistance, cam3D.depth), lerp(-stageW / 6 / gameZoom, -270, cam3D.depth)
END SUB

SUB project (x AS SINGLE, y AS SINGLE, z AS SINGLE)
    'Where on the stage a point of the world is seen; the result goes in flat
    toView x, y, z
    flat.z = eye.z
    IF eye.z > -5 THEN flat.x = -9999: flat.y = -9999: EXIT SUB
    flat.x = projX + eye.x / -eye.z * projFocus
    flat.y = projY - eye.y / -eye.z * projFocus
END SUB

SUB wire (x1 AS SINGLE, y1 AS SINGLE, z1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, z2 AS SINGLE, w AS SINGLE, c AS _UNSIGNED LONG)
    'a line between two points of the world, drawn on the stage
    DIM px AS SINGLE, py AS SINGLE, pz AS SINGLE
    project x1, y1, z1: px = flat.x: py = flat.y: pz = flat.z
    project x2, y2, z2
    IF pz > -5 OR flat.z > -5 THEN EXIT SUB
    IF w <= 1 THEN LINE (px, py)-(flat.x, flat.y), c ELSE thick px, py, flat.x, flat.y, w, c
END SUB

SUB pointer3D (x1 AS SINGLE, y1 AS SINGLE, z1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, z2 AS SINGLE, c AS _UNSIGNED LONG, text$)
    'an arrow in the world, with a label at its tip
    DIM px AS SINGLE, py AS SINGLE
    project x1, y1, z1: px = flat.x: py = flat.y
    project x2, y2, z2
    arrow px, py, flat.x, flat.y, c
    IF LEN(text$) THEN tag flat.x + SGN(flat.x - px) * 18, flat.y + SGN(flat.y - py) * 16, text$, c
END SUB

SUB part3D (n AS LONG, x1 AS SINGLE, y1 AS SINGLE, z1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, z2 AS SINGLE, x3 AS SINGLE, y3 AS SINGLE, z3 AS SINGLE, x4 AS SINGLE, y4 AS SINGLE, z4 AS SINGLE, u AS SINGLE, surface AS LONG, extra AS SINGLE)
    'One of the 8 parts of a column, if wanted. One of them can be still growing from its first edge.
    DIM g AS SINGLE
    IF (columnParts AND 2 ^ (n - 1)) = 0 THEN EXIT SUB
    IF n <> growPart THEN quad3D x1, y1, z1, x2, y2, z2, x3, y3, z3, x4, y4, z4, u, surface, extra: EXIT SUB
    g = quadGrow
    corner(1).x = x1: corner(1).y = y1: corner(1).z = z1
    corner(2).x = x2: corner(2).y = y2: corner(2).z = z2
    corner(3).x = lerp(x2, x3, g): corner(3).y = lerp(y2, y3, g): corner(3).z = lerp(z2, z3, g)
    corner(4).x = lerp(x1, x4, g): corner(4).y = lerp(y1, y4, g): corner(4).z = lerp(z1, z4, g)
    quad3D x1, y1, z1, x2, y2, z2, corner(3).x, corner(3).y, corner(3).z, corner(4).x, corner(4).y, corner(4).z, u, surface, extra * g
END SUB

SUB column3D (c AS LONG)
    DIM column AS LONG, x1 AS SINGLE, x2 AS SINGLE, side AS SINGLE, u AS SINGLE, top AS SINGLE, bottom AS SINGLE
    column = c
    IF column < 1 THEN column = 1
    IF column > totalColumns THEN column = totalColumns
    x1 = (c - 1) * blockSize
    x2 = x1 + blockSize
    IF x1 > cam3D.x THEN side = x1 ELSE side = x2
    u = (paletteOf(colZone(column)) - 1) * 8 + (c AND 1) * 4 + 1.5
    top = ceilY(column)
    bottom = floorY(column)

    part3D 1, x1, top, pillarFront, x2, top, pillarFront, x2, top - 1500, pillarFront, x1, top - 1500, pillarFront, u, 1, 0
    part3D 2, x1, top, pillarFront, x2, top, pillarFront, x2, top, pillarBack, x1, top, pillarBack, u, 2, 0
    part3D 3, side, top, pillarFront, side, top, pillarBack, side, top - 400, pillarBack, side, top - 400, pillarFront, u, 3, 0

    part3D 4, x1, bottom, pillarFront, x2, bottom, pillarFront, x2, bottom + 1500, pillarFront, x1, bottom + 1500, pillarFront, u, 0, .6
    part3D 5, x1, bottom, pillarFront, x2, bottom, pillarFront, x2, bottom, pillarBack, x1, bottom, pillarBack, u, 2, 0
    part3D 6, side, bottom, pillarFront, side, bottom, pillarBack, side, bottom + 400, pillarBack, side, bottom + 400, pillarFront, u, 3, 0

    part3D 7, x1, bottom + 40, pillarBack, x2, bottom + 40, pillarBack, x2, bottom + 40, distantBack, x1, bottom + 40, distantBack, u, 4, 0
    part3D 8, side, bottom + 40, pillarBack, side, bottom + 240, pillarBack, side, bottom + 240, distantBack, side, bottom + 40, distantBack, u, 4, .1
END SUB

SUB circle3D (i AS LONG, radius AS SINGLE, stretch AS SINGLE, offset AS SINGLE, thickness AS SINGLE, index AS LONG, nearSide AS _BYTE)
    DIM n AS LONG, u AS SINGLE, z AS SINGLE, x1 AS SINGLE, y1 AS SINGLE, z1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE
    DIM isNear AS _BYTE, w AS SINGLE
    CONST segments = 40
    FOR n = 0 TO segmentLimit
        u = radius * COS((n + .5) * _PI(2) / segments)
        z = radius * SIN((n + .5) * _PI(2) / segments)
        u = u + SGN(u) * stretch + offset
        w = z * .4 * (1 - cam3D.depth)
        x2 = ring(i).x + u * SIN(ring(i).angle) + w * COS(ring(i).angle)
        y2 = ring(i).y + u * COS(ring(i).angle) - w * SIN(ring(i).angle)
        isNear = FALSE
        IF z + z1 > 0 THEN isNear = TRUE
        IF n > 0 AND isNear = nearSide THEN line3D x1, y1, z1, x2, y2, z, thickness, index
        x1 = x2: y1 = y2: z1 = z
    NEXT
END SUB

SUB drawRings3D (nearSide AS _BYTE)
    DIM i AS LONG, stretch AS SINGLE
    FOR i = 1 TO totalRings
        IF ring(i).anchorX > camX - 1000 AND ring(i).anchorX < camX + 4000 THEN
            stretch = 0
            IF ring(i).kind = TALLRINGS THEN stretch = tallRing
            IF ring(i).kind = HANGINGRING AND ring(i).hit <> 2 AND NOT nearSide THEN
                line3D ring(i).anchorX, ring(i).anchorY, 0, ring(i).x - ringRadius * SIN(ring(i).angle), ring(i).y - ringRadius * COS(ring(i).angle), 0, 5, WHITELINE
            END IF
            IF ring(i).hit <> 2 THEN circle3D i, ringRadius, stretch, 0, 26, WHITELINE, nearSide
            IF ring(i).hit = 0 OR ring(i).hit = 3 THEN circle3D i, centerRadius, 0, ring(i).center, 18 + combo * 4, GREENLINE, nearSide
        END IF
    NEXT
END SUB

SUB drawSky3D (zone AS LONG, opacity AS LONG)
    DIM u AS SINGLE
    u = (paletteOf(zone) - 1) * 32 + opacity * 4 + 1.5
    depth3D DEPTHLOCK
    tri3D u, 1, u, 1, u, 62, skyTexture, -9000, 5500, -9000, 9000, 5500, -9000, 9000, -5500, -9000
    tri3D u, 1, u, 62, u, 62, skyTexture, -9000, 5500, -9000, 9000, -5500, -9000, -9000, -5500, -9000
    depth3D DEPTHON
END SUB

SUB drawFire3D (layers AS LONG)
    DIM n AS LONG, i AS LONG, s AS SINGLE, c AS LONG, pass AS LONG, x AS SINGLE
    IF layers AND LSMOKE THEN
        FOR n = 1 TO totalLive
            i = liveParticle(n)
            IF particle(i).kind = SMOKE THEN
                s = INT(map(particle(i).generation, 0, particle(i).maxGeneration, 3, 7))
                IF s > 7 THEN s = 7
                sprite3D particle(i).pos.x, particle(i).pos.y, particle(i).pos.z, particleSize(i), 6 + s
            END IF
        NEXT
    END IF
    IF layers AND LFLAMES THEN
        IF deadT = 0 THEN sprite3D ball.x, ball.y, 0, ball.radius * 2.4 + glowRadius * 1.5, 1
        FOR pass = 2 TO 0 STEP -1
            FOR n = 1 TO totalLive
                i = liveParticle(n)
                IF particle(i).kind = FIRE THEN
                    c = flameStep(i)
                    IF c \ 4 = pass THEN sprite3D particle(i).pos.x, particle(i).pos.y, particle(i).pos.z, particleSize(i), FLAME + c
                END IF
            NEXT
        NEXT
    END IF
    IF layers AND LSPARKS THEN
        FOR n = 1 TO totalLive
            i = liveParticle(n)
            SELECT CASE particle(i).kind
                CASE SPARK
                    x = particle(i).pos.x - particle(i).vel.x * 2
                    s = particle(i).pos.y - particle(i).vel.y * 2
                    line3D particle(i).pos.x, particle(i).pos.y, particle(i).pos.z, x, s, particle(i).pos.z - particle(i).vel.z * 2, particleSize(i) * 2.5, sparkSprite(i)
                CASE BUSTEDCELL
                    IF particle(i).red < 200 THEN c = 15 ELSE c = 14
                    sprite3D particle(i).pos.x, particle(i).pos.y, particle(i).pos.z, particleSize(i), c
            END SELECT
        NEXT
    END IF
END SUB

SUB drawWorld3D (layers AS LONG)
    'draw3D of the game, with every layer optional
    DIM i AS LONG, c AS LONG, first AS LONG, x AS SINGLE, s AS SINGLE, showBall AS _BYTE
    IF layers AND LSKY THEN
        drawSky3D previousZone, 7
        drawSky3D level, INT(skyBlend * 7)
    END IF
    first = INT(camX / blockSize) + 1
    IF layers AND LBLOCKS THEN
        FOR c = first - 16 TO first + 46
            column3D c
        NEXT
    END IF
    depth3D DEPTHLOCK
    IF layers AND LGATES THEN
        FOR c = first - 10 TO first + 46
            IF c > 1 AND c <= totalColumns THEN
                IF colZone(c) <> colZone(c - 1) THEN
                    x = (c - 1) * blockSize
                    line3D x, ceilY(c - 1) - 60, pillarFront, x, floorY(c - 1) + 60, pillarFront, 26, WHITELINE
                    line3D x, ceilY(c - 1) - 60, pillarBack, x, floorY(c - 1) + 60, pillarBack, 26, WHITELINE
                    FOR i = 1 TO 24
                        s = (i * 47 + ringClock * (1 + i MOD 3)) MOD 640
                        sprite3D x, ceilY(c - 1) + s, SIN(i * 9) * pillarFront, 6, 14
                    NEXT
                END IF
            END IF
        NEXT
    END IF
    IF layers AND LFARRINGS THEN drawRings3D FALSE
    showBall = deadT = 0
    IF showBall AND (layers AND LSTRING) <> 0 THEN
        IF state = STRETCHING THEN line3D ball.x, ball.y, 0, stretchingString.x, stretchingString.y, 0, 9, STRINGLINE
        IF state = SWINGING OR state = IDLE THEN line3D ball.x, ball.y, 0, ball.origin.x, ball.origin.y, 0, 9, STRINGLINE
    END IF
    drawFire3D layers
    IF showBall AND (layers AND LBALL) <> 0 THEN sprite3D ball.x, ball.y, 0, ball.radius * 1.25, 0
    IF layers AND LNEARRINGS THEN drawRings3D TRUE
    depth3D DEPTHON
END SUB

SUB drawPopup
    DIM s$
    s$ = num$(score, 1)
    IF state = IDLE THEN s$ = ""
    big stageW / 2 - 24, 20, s$, cWhite
    IF popupT > 0 THEN big stageW / 3 + 40, stageH / 2 - 90 - (54 - popupT), popupText, cYellow
END SUB

SUB doPhysics
    DIM v AS SINGLE
    IF state = SWINGING OR state = IDLE THEN
        'A real pendulum: the string has a fixed length and only gravity changes the speed,
        'so the ball never climbs higher than its speed allows and then swings back.
        ball.spin = ball.spin - gravity / ball.arm * SIN(ball.angle)

        'Some help on the way down, to get back to the usual pace...
        v = ball.spin * ball.arm
        IF state = IDLE THEN v = 0 'no help needed, just swing back and forth
        IF ball.angle < 0 AND v > 0 AND v < cruiseSpeed * 1.1 THEN ball.spin = ball.spin + (cruiseSpeed * 1.1 - v) * .04 / ball.arm

        '...and a push on the way up, so the ball is released with some strength
        IF ball.angle >= 0 AND ball.angle < .6 AND v > 0 AND v < climbMaxSpeed THEN ball.spin = ball.spin + climbForce / ball.arm

        'Holding on for too long wastes the climb: the ball slows down and swings back
        IF ball.angle > .6 AND v > 0 THEN ball.spin = ball.spin * .95

        ball.angle = ball.angle + ball.spin
        ball.x = ball.origin.x + ball.arm * SIN(ball.angle)
        ball.y = ball.origin.y + ball.arm * COS(ball.angle)
        ball.x.velocity = ball.arm * COS(ball.angle) * ball.spin
        ball.y.velocity = -ball.arm * SIN(ball.angle) * ball.spin
    ELSE
        ball.y.velocity = ball.y.velocity + gravity
        ball.x.velocity = ball.x.velocity + (cruiseSpeed - ball.x.velocity) * .01
        ball.x = ball.x + ball.x.velocity
        ball.y = ball.y + ball.y.velocity
    END IF

    IF state = STRETCHING THEN
        stretchLevel = stretchLevel + 20
        stretchingString.x = lerp(ball.x, ball.origin.x, stretchLevel / 100)
        stretchingString.y = lerp(ball.y, ball.origin.y, stretchLevel / 100)
        IF stretchLevel >= 100 THEN
            state = SWINGING
            ball.arm = dist(ball.x, ball.y, ball.origin.x, ball.origin.y)
            ball.angle = _ATAN2(ball.x - ball.origin.x, ball.y - ball.origin.y)
            'only the part of the speed that goes around the tether point remains
            ball.spin = (ball.x.velocity * COS(ball.angle) - ball.y.velocity * SIN(ball.angle)) / ball.arm
        END IF
    END IF
END SUB

SUB throwString
    'The string flies diagonally ahead until it finds the ceiling
    DIM x AS SINGLE, y AS SINGLE
    IF state = HALTED OR state = IDLE THEN ball.x.velocity = cruiseSpeed: ball.y.velocity = 0
    IF state = IDLE THEN runStart = ball.x: farthest = ball.x
    x = ball.x
    DO
        x = x + 5
        y = ball.y - (x - ball.x) / TAN(throwAngle)
    LOOP UNTIL y <= ceilY(columnAt(x)) OR x > ball.x + 2000
    ball.origin.x = x
    ball.origin.y = ceilY(columnAt(x))
    stretchLevel = 0
    state = STRETCHING
END SUB

SUB updateWorld
    DIM zone AS LONG
    IF ball.x > farthest THEN farthest = ball.x
    zone = colZone(columnAt(ball.x))
    IF zone > level THEN
        'through the gate: new colors, and on we go
        previousZone = level
        skyBlend = 0
        level = zone
        ringPoints = ringPoints + 10
        newPopup "", "+10"
        burst ball.x, ball.y, 60, 255, 235, 190, 7
    END IF
    IF skyBlend < 1 THEN skyBlend = skyBlend + .025
    IF columnAt(ball.x) + 80 > totalColumns THEN addZone colZone(totalColumns) + 1
    score = ringPoints + INT((farthest - runStart) / 60) / 10
END SUB

SUB burst (x AS SINGLE, y AS SINGLE, amount AS LONG, r AS _UNSIGNED _BYTE, g AS _UNSIGNED _BYTE, b AS _UNSIGNED _BYTE, speed AS SINGLE)
    DIM i AS LONG, n AS LONG, a AS SINGLE, v AS SINGLE
    FOR i = 1 TO amount
        n = addParticle(x, y, BUSTEDCELL)
        a = RND * _PI(2)
        v = RND * speed
        particle(n).vel.x = COS(a) * v + ball.x.velocity * .7
        particle(n).vel.y = SIN(a) * v
        particle(n).vel.z = (RND - .5) * speed
        particle(n).red = r
        particle(n).green = g
        particle(n).blue = b
        particle(n).maxGeneration = 30 + RND * 25
    NEXT
END SUB

FUNCTION dist! (x1!, y1!, x2!, y2!)
    dist! = _HYPOT((x2! - x1!), (y2! - y1!))
END FUNCTION

FUNCTION map! (value!, minRange!, maxRange!, newMinRange!, newMaxRange!)
    map! = ((value! - minRange!) / (maxRange! - minRange!)) * (newMaxRange! - newMinRange!) + newMinRange!
END FUNCTION

SUB CircleFill (CX AS LONG, CY AS LONG, R AS LONG, C AS _UNSIGNED LONG)
    'This sub from here: http://www.qb64.net/forum/index.php?topic=1848.msg17254#msg17254
$IF WEB THEN
$IF JAVASCRIPT THEN
    var g = QB.getImage(QB.func__Dest()).getContext("2d");
    g.fillStyle = QB.colorToRGB(C).rgba();
    g.beginPath(); g.arc(CX + .5, CY + .5, Math.abs(R) + .5, 0, 2 * Math.PI); g.fill();
$END IF
$ELSE
    DIM Radius AS LONG
    DIM RadiusError AS LONG
    DIM X AS LONG
    DIM Y AS LONG

    Radius = ABS(R)
    RadiusError = -Radius
    X = Radius
    Y = 0

    IF Radius = 0 THEN PSET (CX, CY), C: EXIT SUB

    ' Draw the middle span here so we don't draw it twice in the main loop,
    ' which would be a problem with blending turned on.
    LINE (CX - X, CY)-(CX + X, CY), C, BF

    WHILE X > Y

        RadiusError = RadiusError + Y * 2 + 1

        IF RadiusError >= 0 THEN

            IF X <> Y + 1 THEN
                LINE (CX - Y, CY - X)-(CX + Y, CY - X), C, BF
                LINE (CX - Y, CY + X)-(CX + Y, CY + X), C, BF
            END IF

            X = X - 1
            RadiusError = RadiusError - X * 2

        END IF

        Y = Y + 1

        LINE (CX - X, CY - Y)-(CX + X, CY - Y), C, BF
        LINE (CX - X, CY + Y)-(CX + X, CY + Y), C, BF

    WEND
$END IF
END SUB

SUB addZone (zone AS LONG)
    'Appends one zone to the end of the world. The first three follow the original hand-made levels,
    'flattened because the ball now has to earn its height; the others are random, but always the same.
    DIM i AS LONG, c AS LONG, nextRing AS LONG, d AS SINGLE, previous AS SINGLE, steep AS SINGLE
    DIM slope AS SINGLE, gap AS SINGLE, uneven AS SINGLE, chance AS SINGLE

    setRand zone * 37
    gap = 660 - zone * 12
    IF gap < 560 THEN gap = 560
    worldGap = gap
    nextRing = 9

    SELECT CASE zone
        CASE 1: RESTORE level1: steep = .3
        CASE 2: RESTORE level2: steep = .3
        CASE 3: RESTORE level3: steep = .3
    END SELECT
    IF zone <= 3 THEN READ d, d, previous

    IF totalColumns + zoneColumns > UBOUND(ceilY) THEN
        REDIM _PRESERVE ceilY(1 TO totalColumns + zoneColumns * 4) AS SINGLE
        REDIM _PRESERVE floorY(1 TO totalColumns + zoneColumns * 4) AS SINGLE
        REDIM _PRESERVE colZone(1 TO totalColumns + zoneColumns * 4) AS LONG
        REDIM _PRESERVE midY(1 TO totalColumns + zoneColumns * 4) AS SINGLE
    END IF

    FOR i = 1 TO zoneColumns
        IF zone <= 3 THEN
            READ d
            slope = (d - previous) * steep
            previous = d
        ELSE
            slope = slope * .95 + (getRND - .47) * 14
        END IF
        IF slope < -12 THEN slope = -12 'up
        IF slope > 26 THEN slope = 26 'down

        totalColumns = totalColumns + 1
        c = totalColumns
        uneven = 150
        IF c <= 8 THEN slope = 0: uneven = 40 'an easy start
        midLine = midLine + slope
        ceilY(c) = midLine - gap / 2 + (getRND - .47) * uneven
        floorY(c) = midLine + gap / 2 + (getRND - .47) * uneven
        colZone(c) = zone
        midY(c) = midLine

        IF i = nextRing AND i < zoneColumns - 4 THEN
            nextRing = i + 11 + INT(getRND * 6)
            totalRings = totalRings + 1
            IF totalRings > UBOUND(ring) THEN REDIM _PRESERVE ring(1 TO totalRings + 99) AS ringType
            ring(totalRings).anchorX = (c - .5) * blockSize
            ring(totalRings).anchorY = ceilY(c)
            ring(totalRings).x = ring(totalRings).anchorX
            ring(totalRings).y = midLine + (getRND - .47) * 240
            ring(totalRings).arm = ring(totalRings).y - ceilY(c)
            ring(totalRings).phase = getRND * 9
            ring(totalRings).angle = 0
            ring(totalRings).center = 0
            ring(totalRings).hit = 0
            ring(totalRings).kind = STATICRING
            chance = getRND
            IF zone >= 2 AND chance > .47 THEN ring(totalRings).kind = HANGINGRING
            IF zone >= 3 AND chance < .33 THEN ring(totalRings).kind = TALLRINGS
        END IF
    NEXT
    EXIT SUB

    level1:
    DATA 1,151,740,740,740,820,820,820,820,820,820,820,820,820
    DATA 810,810,800,790,790,790,790,790,810,820,910,930,970
    DATA 980,1040,1040,1040,1040,1040,1110,1120,1120,1120,1120
    DATA 1120,1120,1120,1100,1100,1080,1080,1070,1060,1060,1040
    DATA 1040,1040,1020,1020,1010,1010,990,990,980,970,960,960
    DATA 960,940,930,920,920,920,920,920,900,890,850,850,850
    DATA 800,800,790,800,820,850,920,1020,1060,1070,1110,1160
    DATA 1200,1260,1330,1330,1370,1380,1380,1500,1530,1550,1570
    DATA 1580,1600,1600,1610,1610,1610,1600,1590,1590,1590,1590
    DATA 1580,1570,1560,1560,1550,1540,1540,1510,1500,1480,1480
    DATA 1470,1470,1470,1470,1480,1510,1530,1530,1530,1530,1600
    DATA 1610,1610,1610,1610,1590,1560,1550,1550,1520,1520,1500
    DATA 1500,1480,1470,1470,1460,1460,1460,1460,1510,1510,1510
    DATA 1510

    level2:
    DATA 1,151,288.7068,369.4666,326.5932,343.8348,334.274,337.1155
    DATA 405.0195,416.3582,461.7679,479.3741,450.5628,523.1738,546.491
    DATA 464.9045,492.1196,525.2876,430.9337,424.5563,388.2738,395.8929
    DATA 404.7736,358.8666,434.7971,405.3706,354.8761,440.56,434.6482
    DATA 453.789,457.7938,517.0486,575.4738,515.9041,622.267,612.9321
    DATA 589.6077,573.6591,604.2234,629.9976,614.0717,551.1848,556.7783
    DATA 564.7195,450.5744,432.2998,440.2343,498.2602,485.5125,475.5098
    DATA 412.0817,428.9691,399.97,486.5081,569.4984,564.8834,537.2183
    DATA 473.1758,521.8494,616.2277,555.2164,618.0811,620.6875,557.9141
    DATA 494.1108,480.9797,499.753,484.5423,481.2356,516.3153,529.9735
    DATA 492.8992,478.6121,488.2185,526.9644,524.4595,497.9493,493.0078
    DATA 611.0283,545.3854,620.6437,641.689,614.6556,576.5265,607.7795
    DATA 579.9554,627.5239,468.4198,515.1279,443.188,503.9984,436.29
    DATA 478.1479,453.955,485.6319,507.5492,524.4862,487.0125,558.6647
    DATA 579.2969,591.4767,546.8036,599.0244,645.8203,698.6407,612.4592
    DATA 637.3264,641.0941,687.6874,650.2979,561.3732,596.2802,600.0132
    DATA 536.3252,486.1552,454.7284,484.2022,466.2347,453.8502,526.9757
    DATA 538.5257,540.4072,536.3232,480.7468,548.4427,526.4111,612.6272
    DATA 600.9537,674.0999,654.0022,641.5022,692.196,700.331,600.1239
    DATA 656.3761,551.261,549.1577,553.907,557.8641,447.1231,549.7889
    DATA 494.1699,508.7688,470.9445,518.621,469.4185,386.5806,471.0748
    DATA 414.2382,452.846,390.9772,448.0512,414.9118

    level3:
    DATA 2,151,720,760,760,740,680,620,590,570,570,590,680,730
    DATA 750,780,790,790,780,770,730,700,690,690,680,670,660
    DATA 660,660,660,680,710,760,790,830,880,930,1000,1060,1150
    DATA 1210,1280,1350,1430,1490,1550,1600,1640,1700,1740,1810
    DATA 1850,1960,2040,2140,2210,2270,2340,2410,2490,2550,2620
    DATA 2670,2720,2770,2840,2930,3010,3050,3120,3170,3210,3290
    DATA 3390,3390,3440,3460,3480,3490,3520,3540,3580,3600,3620
    DATA 3620,3630,3630,3620,3600,3580,3560,3540,3500,3480,3440
    DATA 3430,3430,3450,3490,3520,3550,3610,3630,3650,3660,3650
    DATA 3640,3620,3600,3570,3560,3560,3560,3560,3560,3550,3550
    DATA 3550,3530,3520,3520,3530,3530,3580,3620,3630,3690,3740
    DATA 3790,3840,3890,3940,4000,4080,4120,4160,4190,4210,4220
    DATA 4230,4240,4240,4240,4250,4250,4250,4250,4250,4240,4230
    DATA 4230,4230,4230
END SUB

SUB updateRings
    DIM i AS LONG, d AS SINGLE, reach AS SINGLE, words$
    ringClock = ringClock + 1
    FOR i = 1 TO totalRings
        IF ring(i).anchorX > ball.x - 1500 AND ring(i).anchorX < ball.x + 5000 THEN
            SELECT CASE ring(i).kind
                CASE HANGINGRING
                    ring(i).angle = .32 * SIN(ringClock * .04 + ring(i).phase)
                    ring(i).x = ring(i).anchorX + ring(i).arm * SIN(ring(i).angle)
                    ring(i).y = ring(i).anchorY + ring(i).arm * COS(ring(i).angle)
                CASE TALLRINGS
                    ring(i).center = tallRing * SIN(ringClock * .05 + ring(i).phase)
            END SELECT

            IF ring(i).hit = 0 AND ball.x >= ring(i).x AND state <> HALTED THEN
                d = ABS(ball.y - ring(i).y)
                reach = ringRadius + ball.radius / 2
                IF ring(i).kind = TALLRINGS THEN reach = reach + tallRing
                IF ABS(ball.y - ring(i).y - ring(i).center) < centerRadius + ball.radius / 2 THEN
                    ring(i).hit = 1
                    IF combo < maxCombo - 1 THEN combo = combo + 1
                    ringPoints = ringPoints + combo + 1
                    SELECT CASE combo
                        CASE 1: words$ = "WOW"
                        CASE 2: words$ = "COOL"
                        CASE 3: words$ = "AWESOME"
                        CASE ELSE: words$ = "MIND-BLOWING"
                    END SELECT
                    newPopup words$, "+" + num$(combo + 1, 0)
                    'only the center breaks, the outer ring stays
                    burst ring(i).x, ring(i).y + ring(i).center, 50, 105, 216, 94, 6
                ELSEIF d < reach THEN
                    ring(i).hit = 2
                    combo = 0
                    ringPoints = ringPoints + 1
                    newPopup "", "+1"
                    burst ring(i).x, ring(i).y, 25, 255, 255, 255, 5
                ELSE
                    ring(i).hit = 3
                    combo = 0
                END IF
                glowRadius = 3 + combo * 4
            END IF
        END IF
    NEXT
END SUB

FUNCTION paletteOf& (zone AS LONG)
    paletteOf& = (zone - 1) MOD totalPalettes + 1
END FUNCTION

FUNCTION shade~& (c AS _UNSIGNED LONG, f AS SINGLE)
    shade~& = _RGB32(_RED32(c) * f, _GREEN32(c) * f, _BLUE32(c) * f)
END FUNCTION

FUNCTION addParticle (x AS SINGLE, y AS SINGLE, kind AS INTEGER)
    DIM newParticle AS LONG, newSize AS LONG
    DIM a AS SINGLE

    IF totalLive >= maxParticles THEN addParticle = liveParticle(1): EXIT FUNCTION
    IF totalFree > 0 THEN
        newParticle = freeParticle(totalFree)
        totalFree = totalFree - 1
    ELSE
        'with no free slots, the ones in use are exactly the first totalLive
        newParticle = totalLive + 1
    END IF
    totalLive = totalLive + 1
    liveParticle(totalLive) = newParticle

    particle(newParticle).pos.x = x
    particle(newParticle).vel.x = 0
    particle(newParticle).acc.x = 0
    particle(newParticle).pos.y = y
    particle(newParticle).vel.y = 0
    particle(newParticle).acc.y = 0
    particle(newParticle).pos.z = 0
    particle(newParticle).vel.z = 0
    particle(newParticle).kind = kind
    particle(newParticle).generation = 0

    a = RND * _PI(2)

    SELECT CASE kind
        CASE FIRE
            particle(newParticle).vel.y = SIN(a)
            particle(newParticle).vel.x = COS(a)
            particle(newParticle).pos.z = (RND - .5) * ball.radius
            particle(newParticle).vel.z = (RND - .5) * 2
            particle(newParticle).acc.y = -.2 'hot air rises
            particle(newParticle).w = 8
            particle(newParticle).maxGeneration = 8 + RND * 6
        CASE SPARK
            particle(newParticle).vel.y = SIN(a) * 3
            particle(newParticle).vel.x = COS(a) * 3
            particle(newParticle).vel.z = (RND - .5) * 6
            particle(newParticle).acc.y = .07
            particle(newParticle).w = 3 + RND * 2
            particle(newParticle).maxGeneration = 22 + RND * 28
    END SELECT

    addParticle = newParticle
END FUNCTION

SUB emitFire
    'The ball leaves flames all along the way it moved since the last frame, plus a few embers
    DIM i AS LONG, n AS LONG, total AS LONG, f AS SINGLE, a AS SINGLE, d AS SINGLE
    DIM dx AS SINGLE, dy AS SINGLE

    dx = ball.x - emitX
    dy = ball.y - emitY
    IF dist(0, 0, dx, dy) > 60 THEN dx = 0: dy = 0 'just respawned somewhere else
    emitX = ball.x
    emitY = ball.y

    'the hotter the streak, the bigger the fire
    total = 14 + combo * 2
    FOR i = 1 TO total
        f = (i - RND) / total
        a = RND * _PI(2)
        d = RND * ball.radius * .7
        n = addParticle(ball.x - dx * f + COS(a) * d, ball.y - dy * f + SIN(a) * d, FIRE)
        'flames are dragged along by the ball for a bit
        particle(n).vel.x = particle(n).vel.x * .8 + dx * .3
        particle(n).vel.y = particle(n).vel.y * .8 + dy * .3
        particle(n).w = 15 + RND * 9 + combo
        'most die young and a few go far, so the tail ends in ragged tongues
        particle(n).maxGeneration = 13 + RND * RND * 36 + combo * 2
    NEXT

    IF RND < .2 + dist(0, 0, dx, dy) * .04 + combo * .1 THEN
        n = addParticle(ball.x, ball.y, SPARK)
        particle(n).vel.x = particle(n).vel.x * .7 + dx * .45
        particle(n).vel.y = particle(n).vel.y * .7 + dy * .45 - 1
    END IF
END SUB

SUB doParticles
    DIM i AS LONG, n AS LONG, kept AS LONG, alive AS _BYTE

    FOR n = 1 TO totalLive
        i = liveParticle(n)
        alive = TRUE
        particle(i).generation = particle(i).generation + 1

        particle(i).vel.y = particle(i).vel.y + particle(i).acc.y
        particle(i).pos.y = particle(i).pos.y + particle(i).vel.y

        particle(i).vel.x = particle(i).vel.x + particle(i).acc.x
        particle(i).pos.x = particle(i).pos.x + particle(i).vel.x
        particle(i).pos.z = particle(i).pos.z + particle(i).vel.z

        IF particle(i).generation > particle(i).maxGeneration THEN
            IF particle(i).kind = FIRE AND RND < .06 THEN
                'some flames leave a wisp of smoke behind
                particle(i).kind = SMOKE
                particle(i).generation = 0
                particle(i).maxGeneration = 20 + RND * 15
                particle(i).acc.y = -.03
            ELSE
                alive = FALSE
            END IF
        END IF

        SELECT CASE particle(i).kind
            CASE FIRE
                'air drag and turbulence
                particle(i).vel.x = particle(i).vel.x * .92 + (RND - .5) * .5
                particle(i).vel.y = particle(i).vel.y * .92 + (RND - .5) * .5
                particle(i).vel.z = particle(i).vel.z * .92
            CASE SMOKE
                particle(i).vel.x = particle(i).vel.x * .95
                particle(i).vel.y = particle(i).vel.y * .97
                particle(i).vel.z = particle(i).vel.z * .95
            CASE SPARK
                particle(i).vel.x = particle(i).vel.x * .97 + (RND - .5) * .3
                particle(i).vel.y = particle(i).vel.y * .97
                particle(i).vel.z = particle(i).vel.z * .97
            CASE BUSTEDCELL
                particle(i).vel.x = particle(i).vel.x * .96
                particle(i).vel.y = particle(i).vel.y * .97 + .08
        END SELECT

        'close the gaps left by the ones that are gone
        IF alive THEN
            kept = kept + 1
            liveParticle(kept) = i
        ELSE
            totalFree = totalFree + 1
            freeParticle(totalFree) = i
        END IF
    NEXT
    totalLive = kept
END SUB

FUNCTION flameStep& (i AS LONG)
    'How much this particle has cooled down: 0 is the hottest
    DIM s AS LONG
    s = INT(particle(i).generation / (particle(i).maxGeneration + 1) * flameSteps)
    IF s > flameSteps - 1 THEN s = flameSteps - 1
    flameStep& = s
END FUNCTION

FUNCTION flameColor~& (s AS LONG)
    'White-hot, yellow, orange, red, then gone
    DIM f AS SINGLE
    f = s / (flameSteps - 1)
    IF f < .2 THEN
        flameColor~& = _RGBA32(255, lerp(246, 214, f / .2), lerp(205, 90, f / .2), 210)
    ELSEIF f < .5 THEN
        flameColor~& = _RGBA32(255, lerp(214, 125, (f - .2) / .3), lerp(90, 20, (f - .2) / .3), 200)
    ELSE
        flameColor~& = _RGBA32(lerp(255, 175, (f - .5) / .5), lerp(125, 20, (f - .5) / .5), lerp(20, 8, (f - .5) / .5), lerp(200, 45, (f - .5) / .5))
    END IF
END FUNCTION

FUNCTION particleSize! (i AS LONG)
    'Flames and embers shrink as they burn out; smoke spreads
    DIM f AS SINGLE
    f = particle(i).generation / (particle(i).maxGeneration + 1)
    SELECT CASE particle(i).kind
        CASE FIRE: particleSize! = particle(i).w * (1 - f * .7)
        CASE SMOKE: particleSize! = particle(i).w * (.45 + f * .5)
        CASE SPARK: particleSize! = particle(i).w * (1 - f * .6)
        CASE BUSTEDCELL: particleSize! = 14 * (1 - f) + 3
    END SELECT
END FUNCTION

FUNCTION sparkSprite& (i AS LONG)
    'Embers flicker as they cool
    SELECT CASE particle(i).generation / (particle(i).maxGeneration + 1) + ((particle(i).generation + i) MOD 5) * .05
        CASE IS < .35: sparkSprite& = HOTSPARK
        CASE IS < .75: sparkSprite& = WARMSPARK
        CASE ELSE: sparkSprite& = COLDSPARK
    END SELECT
END FUNCTION

FUNCTION sparkColor~& (index AS LONG)
    SELECT CASE index
        CASE HOTSPARK: sparkColor~& = _RGB32(255, 225, 130)
        CASE WARMSPARK: sparkColor~& = _RGB32(255, 150, 40)
        CASE ELSE: sparkColor~& = _RGB32(225, 60, 15)
    END SELECT
END FUNCTION

SUB drawParticles2D
    'Smoke first, then flames from cold to hot, then everything else
    DIM i AS LONG, n AS LONG, pass AS LONG, s AS LONG, x AS LONG, y AS LONG, r AS SINGLE, c AS _UNSIGNED LONG
    FOR pass = 0 TO 4
        FOR n = 1 TO totalLive
            i = liveParticle(n)
            x = sx(particle(i).pos.x)
            y = sy(particle(i).pos.y)
            r = particleSize(i) * zoom2D
            SELECT CASE particle(i).kind
                CASE SMOKE
                    IF pass = 0 THEN CircleFill x, y, r, _RGBA32(33, 17, 39, 60 * (1 - particle(i).generation / (particle(i).maxGeneration + 1)))
                CASE FIRE
                    s = flameStep(i)
                    IF pass = 3 - s \ 4 THEN
                        c = flameColor(s)
                        CircleFill x, y, r, _RGBA32(_RED32(c), _GREEN32(c), _BLUE32(c), _ALPHA32(c) * .25)
                        CircleFill x, y, r * .6, _RGBA32(_RED32(c), _GREEN32(c), _BLUE32(c), _ALPHA32(c) * .5)
                    END IF
                CASE SPARK
                    IF pass = 4 THEN
                        c = sparkColor(sparkSprite(i))
                        CircleFill x, y, r + 1, _RGBA32(_RED32(c), _GREEN32(c), _BLUE32(c), 70)
                        LINE (x, y)-(sx(particle(i).pos.x - particle(i).vel.x * 2), sy(particle(i).pos.y - particle(i).vel.y * 2)), c
                    END IF
                CASE BUSTEDCELL
                    IF pass = 4 THEN
                        CircleFill x, y, 4, _RGBA32(particle(i).red, particle(i).green, particle(i).blue, 60)
                        CircleFill x, y, 2, _RGB32(255, 255, 255)
                    END IF
            END SELECT
        NEXT
    NEXT
END SUB

FUNCTION noise! (x AS SINGLE, y AS SINGLE, z AS SINGLE)
    STATIC p5NoiseSetup AS _BYTE
    STATIC PERLIN_YWRAPB AS SINGLE, PERLIN_YWRAP AS SINGLE
    STATIC PERLIN_ZWRAPB AS SINGLE, PERLIN_ZWRAP AS SINGLE
    STATIC PERLIN_SIZE AS SINGLE, perlin_octaves AS SINGLE
    STATIC perlin_amp_falloff AS SINGLE

    IF NOT p5NoiseSetup THEN
        p5NoiseSetup = TRUE

        PERLIN_YWRAPB = 4
        PERLIN_YWRAP = INT(1 * (2 ^ PERLIN_YWRAPB))
        PERLIN_ZWRAPB = 8
        PERLIN_ZWRAP = INT(1 * (2 ^ PERLIN_ZWRAPB))
        PERLIN_SIZE = 4095

        perlin_octaves = 4
        perlin_amp_falloff = 0.5

        DIM i AS SINGLE
        FOR i = 0 TO PERLIN_SIZE + 1
            perlin(i) = RND
        NEXT
    END IF

    x = ABS(x)
    y = ABS(y)
    z = ABS(z)

    DIM xi AS SINGLE, yi AS SINGLE, zi AS SINGLE
    xi = INT(x)
    yi = INT(y)
    zi = INT(z)

    DIM xf AS SINGLE, yf AS SINGLE, zf AS SINGLE
    xf = x - xi
    yf = y - yi
    zf = z - zi

    DIM r AS SINGLE, ampl AS SINGLE, o AS SINGLE
    r = 0
    ampl = .5

    FOR o = 1 TO perlin_octaves
        DIM of AS SINGLE, rxf AS SINGLE
        DIM ryf AS SINGLE, n1 AS SINGLE, n2 AS SINGLE, n3 AS SINGLE
        of = xi + INT(yi * (2 ^ PERLIN_YWRAPB)) + INT(zi * (2 ^ PERLIN_ZWRAPB))

        rxf = 0.5 * (1.0 - COS(xf * _PI))
        ryf = 0.5 * (1.0 - COS(yf * _PI))

        n1 = perlin(of AND PERLIN_SIZE)
        n1 = n1 + rxf * (perlin((of + 1) AND PERLIN_SIZE) - n1)
        n2 = perlin((of + PERLIN_YWRAP) AND PERLIN_SIZE)
        n2 = n2 + rxf * (perlin((of + PERLIN_YWRAP + 1) AND PERLIN_SIZE) - n2)
        n1 = n1 + ryf * (n2 - n1)

        of = of + PERLIN_ZWRAP
        n2 = perlin(of AND PERLIN_SIZE)
        n2 = n2 + rxf * (perlin((of + 1) AND PERLIN_SIZE) - n2)
        n3 = perlin((of + PERLIN_YWRAP) AND PERLIN_SIZE)
        n3 = n3 + rxf * (perlin((of + PERLIN_YWRAP + 1) AND PERLIN_SIZE) - n3)
        n2 = n2 + ryf * (n3 - n2)

        n1 = n1 + (0.5 * (1.0 - COS(zf * _PI))) * (n2 - n1)

        r = r + n1 * ampl
        ampl = ampl * perlin_amp_falloff
        xi = INT(xi * (2 ^ 1))
        xf = xf * 2
        yi = INT(yi * (2 ^ 1))
        yf = yf * 2
        zi = INT(zi * (2 ^ 1))
        zf = zf * 2

        IF xf >= 1.0 THEN xi = xi + 1: xf = xf - 1
        IF yf >= 1.0 THEN yi = yi + 1: yf = yf - 1
        IF zf >= 1.0 THEN zi = zi + 1: zf = zf - 1
    NEXT
    noise! = r
END FUNCTION

FUNCTION lerp! (start!, stp!, amt!)
    lerp! = amt! * (stp! - start!) + start!
END FUNCTION

FUNCTION columnAt& (x AS SINGLE)
    DIM c AS LONG
    c = INT(x / blockSize) + 1
    IF c < 1 THEN c = 1
    IF c > totalColumns THEN c = totalColumns
    columnAt& = c
END FUNCTION

SUB checkBlocks
    'The ball touches a column if any part of it is past that column's ceiling or floor.
    'Slightly forgiving: near misses should feel like near misses.
    DIM c AS LONG, r AS SINGLE
    r = ball.radius * .85
    ballHit = FALSE
    FOR c = columnAt(ball.x - r) TO columnAt(ball.x + r)
        IF ball.y - r < ceilY(c) OR ball.y + r > floorY(c) THEN ballHit = TRUE
    NEXT
END SUB

SUB respawnBall
    'Back to the middle of a column, never ahead of where the ball died
    DIM c AS LONG
    c = columnAt(ball.x)
    IF c > 1 AND (c - .5) * blockSize > ball.x THEN c = c - 1
    ball.x = (c - .5) * blockSize
    ball.y = (ceilY(c) + floorY(c)) / 2
END SUB

SUB makeBlockTextures
    'For each palette, a 4-pixel-wide strip for odd and another for even columns.
    'Each of the 5 surfaces fades vertically into the color of the sky.
    DIM t AS LONG, prevDest AS LONG, z AS LONG, odd AS LONG, surface AS LONG, v AS LONG, f AS SINGLE
    DIM c AS _UNSIGNED LONG, haze AS _UNSIGNED LONG
    prevDest = _DEST

    t = _NEWIMAGE(totalPalettes * 8, 160, 32)
    _DEST t
    FOR z = 1 TO totalPalettes
        haze = pal(z, SKY)
        FOR odd = 0 TO 1
            FOR surface = 0 TO 4
                SELECT CASE surface
                    CASE 0: c = pal(z, odd) 'floor fronts
                    CASE 1: c = shade(pal(z, odd), .72) 'ceiling fronts
                    CASE 2: c = shade(pal(z, EDGE), 1 - odd * .12) 'tops
                    CASE 3: c = shade(pal(z, EDGE), .82) 'sides
                    CASE 4: c = shade(pal(z, DISTANT), 1 - odd * .18) 'distant floor
                END SELECT
                FOR v = 0 TO 31
                    f = v / 31
                    LINE ((z - 1) * 8 + odd * 4, surface * 32 + v)-STEP(3, 0), _RGB32(lerp(_RED32(c), _RED32(haze), f), lerp(_GREEN32(c), _GREEN32(haze), f), lerp(_BLUE32(c), _BLUE32(haze), f)), BF
                NEXT
            NEXT
        NEXT
    NEXT
    blockTexture = _COPYIMAGE(t, 33)
    blockSheet = t

    'the sky of each palette, in 8 levels of opacity to blend one into the next
    t = _NEWIMAGE(totalPalettes * 32, 64, 32)
    _DEST t
    $IF WEB THEN
    $ELSE
        _DONTBLEND
    $END IF
    FOR z = 1 TO totalPalettes
        FOR odd = 0 TO 7
            FOR v = 0 TO 63
                c = shade(pal(z, SKY), 1.06 - v / 63 * .12)
                LINE ((z - 1) * 32 + odd * 4, v)-STEP(3, 0), _RGBA32(_RED32(c), _GREEN32(c), _BLUE32(c), (odd + 1) * 32 - 1), BF
            NEXT
        NEXT
    NEXT
    skyTexture = _COPYIMAGE(t, 33)
    _DEST prevDest
    _FREEIMAGE t
END SUB

SUB makeSprites
    DIM t AS LONG, prevDest AS LONG, i AS LONG
    prevDest = _DEST
    t = _NEWIMAGE(spriteSize * spriteCount, spriteSize, 32)
    _DEST t
    $IF WEB THEN
    $ELSE
        _DONTBLEND
    $END IF
    makeSprite 0, _RGB32(255, 250, 225), .8, 0 'ball
    makeSprite 1, _RGB32(238, 200, 94), 0, 0 'glow
    FOR i = 0 TO 7
        makeSprite 6 + i, _RGBA32(33, 17, 39, 100 - i * 12), .5, 0 'fading smoke
    NEXT
    makeSprite 14, _RGB32(255, 230, 170), .3, .25 'glass
    makeSprite 15, _RGB32(90, 230, 100), .3, .2 'green glass
    makeLine WHITELINE, _RGB32(225, 240, 255)
    makeLine GREENLINE, _RGB32(90, 230, 110)
    makeLine STRINGLINE, _RGB32(255, 220, 140)
    FOR i = 0 TO flameSteps - 1
        makeSprite FLAME + i, flameColor(i), .15, 0
    NEXT
    FOR i = HOTSPARK TO COLDSPARK
        makeLine i, sparkColor(i)
    NEXT
    spriteTexture = _COPYIMAGE(t, 33)
    $IF WEB THEN
    $ELSE
        _BLEND t
    $END IF
    spriteSheet = t
    _DEST prevDest
END SUB

SUB makeLine (index AS LONG, c AS _UNSIGNED LONG)
    'Cross-section of a glowing line: white core, colored halo
    DIM y AS LONG, d AS SINGLE
    FOR y = 0 TO spriteSize - 1
        d = ABS(y + .5 - spriteSize / 2) / (spriteSize / 2 - 2)
        IF d < .28 THEN
            LINE (index * spriteSize, y)-STEP(spriteSize - 1, 0), _RGB32(lerp(_RED32(c), 255, .7), lerp(_GREEN32(c), 255, .7), lerp(_BLUE32(c), 255, .7)), BF
        ELSEIF d < 1 THEN
            LINE (index * spriteSize, y)-STEP(spriteSize - 1, 0), _RGBA32(_RED32(c), _GREEN32(c), _BLUE32(c), ((1 - d) / .72) ^ 2 * 170), BF
        END IF
    NEXT
END SUB

SUB makeSprite (index AS LONG, c AS _UNSIGNED LONG, solid AS SINGLE, core AS SINGLE)
    'A disc of color c, opaque up to radius "solid" then fading out, with an optional white core
    DIM x AS LONG, y AS LONG, d AS SINGLE, f AS SINGLE, half AS SINGLE
    half = spriteSize / 2
    FOR y = 0 TO spriteSize - 1
        FOR x = 0 TO spriteSize - 1
            d = dist(x + .5, y + .5, half, half) / (half - 2)
            f = 1
            IF d > solid THEN f = (1 - d) / (1 - solid)
            IF f < 0 THEN f = 0
            IF solid < .5 THEN f = f * f
            IF d < core THEN
                PSET (index * spriteSize + x, y), _RGB32(255, 250, 240)
            ELSE
                PSET (index * spriteSize + x, y), _RGBA32(_RED32(c), _GREEN32(c), _BLUE32(c), _ALPHA32(c) * f)
            END IF
        NEXT
    NEXT
END SUB

SUB toView (x AS SINGLE, y AS SINGLE, z AS SINGLE)
    'The result goes in the shared variable eye, as QBJS can't return values through parameters
    DIM dx AS SINGLE, dy AS SINGLE, dz AS SINGLE, away AS SINGLE
    dx = x - cam3D.x
    dy = cam3D.y - y
    dz = z * cam3D.depth - cam3D.z
    eye.x = dx * cam3D.cos - dz * cam3D.sin
    away = dx * cam3D.sin + dz * cam3D.cos
    eye.y = dy * cam3D.pitchCos - away * cam3D.pitchSin
    eye.z = dy * cam3D.pitchSin + away * cam3D.pitchCos
END SUB

FUNCTION fogRow! (surface AS LONG, z AS SINGLE, vz AS SINGLE, extra AS SINGLE)
    'Row of the texture where this surface has faded enough into the sky
    DIM f AS SINGLE
    f = (-vz - 1500) / 4500
    IF f < 0 THEN f = 0
    IF surface = 4 THEN f = f + .12 - (z - pillarBack) / 2400
    f = (f + extra) * fogScale
    IF f > 1 THEN f = 1
    fogRow! = surface * 32 + 1 + f * 29
END FUNCTION

SUB quad3D (x1 AS SINGLE, y1 AS SINGLE, z1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, z2 AS SINGLE, x3 AS SINGLE, y3 AS SINGLE, z3 AS SINGLE, x4 AS SINGLE, y4 AS SINGLE, z4 AS SINGLE, u AS SINGLE, surface AS LONG, extra AS SINGLE)
    '"extra" is added to the fog of the last two corners
    DIM ax AS SINGLE, ay AS SINGLE, az AS SINGLE, bx AS SINGLE, by AS SINGLE, bz AS SINGLE
    DIM cx AS SINGLE, cy AS SINGLE, cz AS SINGLE, dx AS SINGLE, dy AS SINGLE, dz AS SINGLE
    DIM va AS SINGLE, vb AS SINGLE, vc AS SINGLE, vd AS SINGLE
    toView x1, y1, z1: ax = eye.x: ay = eye.y: az = eye.z
    toView x2, y2, z2: bx = eye.x: by = eye.y: bz = eye.z
    toView x3, y3, z3: cx = eye.x: cy = eye.y: cz = eye.z
    toView x4, y4, z4: dx = eye.x: dy = eye.y: dz = eye.z
    IF az > -5 OR bz > -5 OR cz > -5 OR dz > -5 THEN EXIT SUB
    va = fogRow(surface, z1, az, 0)
    vb = fogRow(surface, z2, bz, 0)
    vc = fogRow(surface, z3, cz, extra * cam3D.depth)
    vd = fogRow(surface, z4, dz, extra * cam3D.depth)
    tri3D u, va, u, vb, u, vc, blockTexture, ax, ay, az, bx, by, bz, cx, cy, cz
    tri3D u, va, u, vc, u, vd, blockTexture, ax, ay, az, cx, cy, cz, dx, dy, dz
END SUB

SUB sprite3D (x AS SINGLE, y AS SINGLE, z AS SINGLE, r AS SINGLE, index AS LONG)
    DIM vx AS SINGLE, vy AS SINGLE, vz AS SINGLE, u1 AS SINGLE, u2 AS SINGLE, v2 AS SINGLE
    toView x, y, z: vx = eye.x: vy = eye.y: vz = eye.z
    IF vz > -5 OR ABS(vx) > -vz + r THEN EXIT SUB
    u1 = index * spriteSize + 1: u2 = u1 + spriteSize - 3: v2 = spriteSize - 2
    tri3D u1, 1, u2, 1, u2, v2, spriteTexture, vx - r, vy + r, vz, vx + r, vy + r, vz, vx + r, vy - r, vz
    tri3D u1, 1, u2, v2, u1, v2, spriteTexture, vx - r, vy + r, vz, vx + r, vy - r, vz, vx - r, vy - r, vz
END SUB

SUB line3D (x1 AS SINGLE, y1 AS SINGLE, z1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, z2 AS SINGLE, thickness AS SINGLE, index AS LONG)
    DIM ax AS SINGLE, ay AS SINGLE, az AS SINGLE, bx AS SINGLE, by AS SINGLE, bz AS SINGLE
    DIM nx AS SINGLE, ny AS SINGLE, l AS SINGLE, u AS SINGLE
    toView x1, y1, z1: ax = eye.x: ay = eye.y: az = eye.z
    toView x2, y2, z2: bx = eye.x: by = eye.y: bz = eye.z
    l = dist(ax, ay, bx, by)
    IF l < .1 OR az > -5 OR bz > -5 THEN EXIT SUB
    nx = -(by - ay) / l * thickness / 2
    ny = (bx - ax) / l * thickness / 2
    u = (index + .5) * spriteSize
    tri3D u, 1, u, 62, u, 62, spriteTexture, ax - nx, ay - ny, az, ax + nx, ay + ny, az, bx + nx, by + ny, bz
    tri3D u, 1, u, 62, u, 1, spriteTexture, ax - nx, ay - ny, az, bx + nx, by + ny, bz, bx - nx, by - ny, bz
END SUB

SUB defineGameLines
    'The lines of pendulum.bas that the lessons show. Written by the option -excerpts.
    srcAt 20
    src "TYPE newVector"
    src "    x AS SINGLE"
    src "    y AS SINGLE"
    src "    z AS SINGLE 'only used by the 3D view; physics is 2D"
    src "END TYPE"
    srcAt 64
    src "'Swing and flight, in pixels per frame. These set the whole feel of the game."
    src "CONST gravity = .15"
    src "CONST cruiseSpeed = 8.2 'the pace the ball always tends to go back to"
    src "CONST climbForce = .1 'extra push while swinging up, so climbs don't eat all the speed..."
    src "CONST climbMaxSpeed = 11 '...up to this speed"
    src "CONST idleAngle = .4 'how wide the ball swings before the game starts"
    src "CONST throwAngle = .56 'how far ahead the string is thrown, in radians from vertical"
    srcAt 101
    src "CONST cam3D.yaw = -.55, cam3D.pitch = .15"
    src "CONST cam3D.ballX = -270, cam3D.ballZ = -900"
    src "CONST pillarFront = 50, pillarBack = -50, distantBack = -2700"
    srcAt 232
    src "palettes:"
    src "DATA 10,50,110,18,20,95,45,105,215,78,122,186,40,60,130"
    src "DATA 6,66,66,4,44,48,25,165,140,78,152,138,22,88,100"
    src "DATA 105,38,92,76,20,80,220,72,128,186,128,162,130,80,135"
    src "DATA 155,68,20,130,44,4,255,145,15,214,150,78,150,90,50"
    src "DATA 150,60,66,110,16,54,250,98,76,208,104,88,120,55,60"
    src "DATA 66,82,40,42,60,30,190,215,70,196,200,130,100,116,66"
    srcAt 268
    src "    FOR stepNumber = 1 TO frameSteps"
    srcAt 272
    src "            waitForRelease = false"
    src "            IF state = SWINGING OR state = STRETCHING THEN state = FALLING"
    srcAt 422
    src "SUB doPhysics"
    srcAt 430
    src "        'A real pendulum: the string has a fixed length and only gravity changes the speed,"
    src "        'so the ball never climbs higher than its speed allows and then swings back."
    src "        ball.spin = ball.spin - gravity / ball.arm * SIN(ball.angle)"
    srcAt 434
    src "        'Some help on the way down, to get back to the usual pace..."
    src "        v = ball.spin * ball.arm"
    src "        IF state = IDLE THEN v = 0 'no help needed, just swing back and forth"
    src "        IF ball.angle < 0 AND v > 0 AND v < cruiseSpeed * 1.1 THEN ball.spin = ball.spin + (cruiseSpeed * 1.1 - v) * .04 / ball.arm"
    src ""
    src "        '...and a push on the way up, so the ball is released with some strength"
    src "        IF ball.angle >= 0 AND ball.angle < .6 AND v > 0 AND v < climbMaxSpeed THEN ball.spin = ball.spin + climbForce / ball.arm"
    src ""
    src "        'Holding on for too long wastes the climb: the ball slows down and swings back"
    src "        IF ball.angle > .6 AND v > 0 THEN ball.spin = ball.spin * .95"
    srcAt 445
    src "        ball.angle = ball.angle + ball.spin"
    src "        ball.x = ball.origin.x + ball.arm * SIN(ball.angle)"
    src "        ball.y = ball.origin.y + ball.arm * COS(ball.angle)"
    src "        ball.x.velocity = ball.arm * COS(ball.angle) * ball.spin"
    src "        ball.y.velocity = -ball.arm * SIN(ball.angle) * ball.spin"
    srcAt 451
    src "        ball.y.velocity = ball.y.velocity + gravity"
    src "        ball.x.velocity = ball.x.velocity + (cruiseSpeed - ball.x.velocity) * .01"
    src "        ball.x = ball.x + ball.x.velocity"
    src "        ball.y = ball.y + ball.y.velocity"
    srcAt 458
    src "        stretchLevel = stretchLevel + 20"
    src "        stretchingString.x = lerp(ball.x, ball.origin.x, stretchLevel / 100)"
    src "        stretchingString.y = lerp(ball.y, ball.origin.y, stretchLevel / 100)"
    src "        IF stretchLevel >= 100 THEN"
    src "            IF whooshSound > 0 THEN _SNDPLAYCOPY whooshSound"
    src "            state = SWINGING"
    src "            ball.arm = dist(ball.x, ball.y, ball.origin.x, ball.origin.y)"
    src "            ball.angle = _ATAN2(ball.x - ball.origin.x, ball.y - ball.origin.y)"
    src "            'only the part of the speed that goes around the tether point remains"
    src "            ball.spin = (ball.x.velocity * COS(ball.angle) - ball.y.velocity * SIN(ball.angle)) / ball.arm"
    srcAt 472
    src "SUB throwString"
    srcAt 477
    src "    x = ball.x"
    src "    DO"
    src "        x = x + 5"
    src "        y = ball.y - (x - ball.x) / TAN(throwAngle)"
    src "    LOOP UNTIL y <= ceilY(columnAt(x)) OR x > ball.x + 2000"
    src "    ball.origin.x = x"
    src "    ball.origin.y = ceilY(columnAt(x))"
    srcAt 504
    src "SUB updateWorld"
    src "    DIM zone AS LONG"
    src "    IF ball.x > farthest THEN farthest = ball.x"
    src "    zone = colZone(columnAt(ball.x))"
    srcAt 521
    src "    IF columnAt(ball.x) + 80 > totalColumns THEN addZone colZone(totalColumns) + 1"
    src "    score = ringPoints + INT((farthest - runStart) / 60) / 10"
    srcAt 541
    src "SUB doCamera"
    src "    DIM target AS SINGLE"
    src "    IF state = IDLE THEN"
    src "        'stand still while the ball swings..."
    src "        cameraOffset.x = ball.origin.x - ball.x"
    src "        cameraOffset.y = ball.origin.y + ball.arm - ball.y"
    src "    ELSE"
    src "        '...then catch up with it"
    src "        cameraOffset.x = cameraOffset.x * .95"
    src "        cameraOffset.y = cameraOffset.y * .95"
    src "    END IF"
    src "    camera = _WIDTH / 3 - ball.x - cameraOffset.x"
    src "    target = _HEIGHT / 2 - ball.y - cameraOffset.y"
    src "    IF state = HALTED THEN cameraY = cameraY + (target - cameraY) * .1 ELSE cameraY = target"
    src "END SUB"
    srcAt 609
    src "SUB addZone (zone AS LONG)"
    srcAt 615
    src "    setRand zone * 37"
    src "    gap = 660 - zone * 12"
    src "    IF gap < 560 THEN gap = 560"
    srcAt 639
    src "            slope = slope * .95 + (getRND - .47) * 14"
    src "        END IF"
    src "        IF slope < -12 THEN slope = -12 'up"
    src "        IF slope > 26 THEN slope = 26 'down"
    src ""
    src "        totalColumns = totalColumns + 1"
    src "        c = totalColumns"
    src "        uneven = 150"
    src "        IF c <= 8 THEN slope = 0: uneven = 40 'an easy start"
    src "        midLine = midLine + slope"
    src "        ceilY(c) = midLine - gap / 2 + (getRND - .47) * uneven"
    src "        floorY(c) = midLine + gap / 2 + (getRND - .47) * uneven"
    src "        colZone(c) = zone"
    srcAt 731
    src "SUB updateRings"
    srcAt 738
    src "                    ring(i).angle = .32 * SIN(ringClock * .04 + ring(i).phase)"
    src "                    ring(i).x = ring(i).anchorX + ring(i).arm * SIN(ring(i).angle)"
    src "                    ring(i).y = ring(i).anchorY + ring(i).arm * COS(ring(i).angle)"
    srcAt 745
    src "            IF ring(i).hit = 0 AND ball.x >= ring(i).x AND state <> HALTED THEN"
    src "                d = ABS(ball.y - ring(i).y)"
    src "                reach = ringRadius + ball.radius / 2"
    src "                IF ring(i).kind = TALLRINGS THEN reach = reach + tallRing"
    src "                IF ABS(ball.y - ring(i).y - ring(i).center) < centerRadius + ball.radius / 2 THEN"
    src "                    ring(i).hit = 1"
    src "                    IF combo < maxCombo - 1 THEN combo = combo + 1"
    src "                    ringPoints = ringPoints + combo + 1"
    srcAt 761
    src "                    burst ring(i).x, ring(i).y + ring(i).center, 50, 105, 216, 94, 6"
    src "                    IF glassSound > 0 THEN _SNDPLAYCOPY glassSound"
    src "                ELSEIF d < reach THEN"
    src "                    ring(i).hit = 2"
    src "                    combo = 0"
    src "                    ringPoints = ringPoints + 1"
    srcAt 771
    src "                    ring(i).hit = 3"
    src "                    combo = 0"
    srcAt 798
    src "FUNCTION sx& (x AS SINGLE)"
    src "    '2D view: world to screen, zoomed around the ball"
    src "    sx& = (x + camera - _WIDTH(gameScreen) / 3) * zoom2D + _WIDTH(gameScreen) / 3"
    src "END FUNCTION"
    srcAt 803
    src "FUNCTION sy& (y AS SINGLE)"
    src "    sy& = (y + cameraY - _HEIGHT(gameScreen) / 2) * zoom2D + _HEIGHT(gameScreen) / 2"
    src "END FUNCTION"
    srcAt 807
    src "SUB drawBlocks"
    srcAt 824
    src "        x1 = sx((c - 1) * blockSize): x2 = sx(c * blockSize) - 1"
    src "        y1 = sy(ceilY(column)): y2 = sy(floorY(column))"
    src "        LINE (x1, 0)-(x2, y1), shade(front, .8), BF"
    src "        LINE (x1, y1 - 5)-(x2, y1), edges, BF"
    src "        LINE (x1, y2)-(x2, _HEIGHT), front, BF"
    src "        LINE (x1, y2)-(x2, y2 + 7), edges, BF"
    srcAt 839
    src "SUB drawRing2D (i AS LONG)"
    srcAt 843
    src "    tiltX = SIN(ring(i).angle)"
    src "    tiltY = COS(ring(i).angle)"
    srcAt 846
    src "    FOR a = 0 TO _PI(2) STEP .06"
    src "        u = ringRadius * COS(a)"
    src "        IF ring(i).kind = TALLRINGS THEN u = u + SGN(u) * tallRing"
    src "        w = ringRadius * .4 * SIN(a)"
    src "        CircleFill sx(ring(i).x + u * tiltX + w * tiltY), sy(ring(i).y + u * tiltY - w * tiltX), 2, _RGB32(255, 255, 255)"
    srcAt 869
    src "FUNCTION addParticle (x AS SINGLE, y AS SINGLE, kind AS INTEGER, parent AS LONG)"
    srcAt 873
    src "    IF totalFree > 0 THEN"
    src "        newParticle = freeParticle(totalFree)"
    src "        totalFree = totalFree - 1"
    src "    ELSE"
    src "        'with no free slots, the ones in use are exactly the first totalLive"
    src "        newParticle = totalLive + 1"
    srcAt 904
    src "        CASE FIRE"
    src "            particle(newParticle).vel.y = SIN(a)"
    src "            particle(newParticle).vel.x = COS(a)"
    src "            particle(newParticle).pos.z = (RND - .5) * ball.radius"
    src "            particle(newParticle).vel.z = (RND - .5) * 2"
    srcAt 924
    src "SUB emitFire"
    srcAt 937
    src "    total = 14 + combo * 2"
    src "    FOR i = 1 TO total"
    src "        f = (i - RND) / total"
    src "        a = RND * _PI(2)"
    src "        d = RND * ball.radius * .7"
    src "        n = addParticle(ball.x - dx * f + COS(a) * d, ball.y - dy * f + SIN(a) * d, FIRE, 0)"
    src "        'flames are dragged along by the ball for a bit"
    src "        particle(n).vel.x = particle(n).vel.x * .8 + dx * .3"
    src "        particle(n).vel.y = particle(n).vel.y * .8 + dy * .3"
    srcAt 958
    src "SUB doParticles"
    srcAt 964
    src "        particle(i).generation = particle(i).generation + 1"
    src ""
    src "        particle(i).vel.y = particle(i).vel.y + particle(i).acc.y"
    src "        particle(i).pos.y = particle(i).pos.y + particle(i).vel.y"
    src ""
    src "        particle(i).vel.x = particle(i).vel.x + particle(i).acc.x"
    src "        particle(i).pos.x = particle(i).pos.x + particle(i).vel.x"
    srcAt 986
    src "            CASE FIRE"
    src "                'air drag and turbulence"
    src "                particle(i).vel.x = particle(i).vel.x * .92 + (RND - .5) * .5"
    src "                particle(i).vel.y = particle(i).vel.y * .92 + (RND - .5) * .5"
    srcAt 1004
    src "        'close the gaps left by the ones that are gone"
    src "        IF alive THEN"
    src "            kept = kept + 1"
    src "            liveParticle(kept) = i"
    src "        ELSE"
    src "            totalFree = totalFree + 1"
    src "            freeParticle(totalFree) = i"
    src "        END IF"
    src "    NEXT"
    src "    totalLive = kept"
    srcAt 1024
    src "FUNCTION flameColor~& (s AS LONG)"
    srcAt 1026
    src "    DIM f AS SINGLE"
    src "    f = s / (flameSteps - 1)"
    src "    IF f < .2 THEN"
    src "        flameColor~& = _RGBA32(255, lerp(246, 214, f / .2), lerp(205, 90, f / .2), 210)"
    src "    ELSEIF f < .5 THEN"
    src "        flameColor~& = _RGBA32(255, lerp(214, 125, (f - .2) / .3), lerp(90, 20, (f - .2) / .3), 200)"
    src "    ELSE"
    src "        flameColor~& = _RGBA32(lerp(255, 175, (f - .5) / .5), lerp(125, 20, (f - .5) / .5), lerp(20, 8, (f - .5) / .5), lerp(200, 45, (f - .5) / .5))"
    src "    END IF"
    srcAt 1231
    src "FUNCTION lerp! (start!, stp!, amt!)"
    src "    lerp! = amt! * (stp! - start!) + start!"
    srcAt 1522
    src "FUNCTION columnAt& (x AS SINGLE)"
    src "    DIM c AS LONG"
    src "    c = INT(x / blockSize) + 1"
    src "    IF c < 1 THEN c = 1"
    src "    IF c > totalColumns THEN c = totalColumns"
    src "    columnAt& = c"
    src "END FUNCTION"
    srcAt 1530
    src "SUB checkBlocks"
    src "    'The ball touches a column if any part of it is past that column's ceiling or floor."
    src "    'Slightly forgiving: near misses should feel like near misses."
    src "    DIM c AS LONG, r AS SINGLE"
    src "    r = ball.radius * .85"
    src "    ballHit = false"
    src "    FOR c = columnAt(ball.x - r) TO columnAt(ball.x + r)"
    src "        IF ball.y - r < ceilY(c) OR ball.y + r > floorY(c) THEN ballHit = true"
    src "    NEXT"
    src "END SUB"
    srcAt 1550
    src "SUB drawScene"
    srcAt 1553
    src "    IF view3D THEN"
    src "        viewBlend = viewBlend + frameSteps / viewSteps"
    src "        IF viewBlend > 1 THEN viewBlend = 1"
    src "    ELSE"
    src "        viewBlend = viewBlend - frameSteps / viewSteps"
    src "        IF viewBlend < 0 THEN viewBlend = 0"
    src "    END IF"
    srcAt 1565
    src "        CLS , _RGBA32(0, 0, 0, 0)"
    src "        draw3D"
    src "        'By the end of the way to 2D everything is in the same place in both views, so one can fade into the other"
    src "        opacity = 1 - cam3D.depth / flatFade"
    src "        IF opacity > 0 THEN"
    src "            _DEST flatLayer"
    src "            drawFlat"
    src "            _DEST gameScreen"
    src "            showFlatLayer opacity"
    src "        END IF"
    srcAt 1578
    src "SUB drawFlat"
    src "    drawBlocks"
    src "    drawBall2D"
    src "    drawParticles2D"
    src "END SUB"
    srcAt 1604
    src "SUB makeBlockTextures"
    srcAt 1617
    src "                SELECT CASE surface"
    src "                    CASE 0: c = pal(z, odd) 'floor fronts"
    src "                    CASE 1: c = shade(pal(z, odd), .72) 'ceiling fronts"
    src "                    CASE 2: c = shade(pal(z, EDGE), 1 - odd * .12) 'tops"
    src "                    CASE 3: c = shade(pal(z, EDGE), .82) 'sides"
    src "                    CASE 4: c = shade(pal(z, DISTANT), 1 - odd * .18) 'distant floor"
    src "                END SELECT"
    src "                FOR v = 0 TO 31"
    src "                    f = v / 31"
    srcAt 1652
    src "SUB makeSprites"
    srcAt 1658
    src "    makeSprite 0, _RGB32(255, 250, 225), .8, 0 'ball"
    src "    makeSprite 1, _RGB32(238, 200, 94), 0, 0 'glow"
    src "    FOR i = 0 TO 7"
    src "        makeSprite 6 + i, _RGBA32(33, 17, 39, 100 - i * 12), .5, 0 'fading smoke"
    src "    NEXT"
    srcAt 1665
    src "    makeLine WHITELINE, _RGB32(225, 240, 255)"
    src "    makeLine GREENLINE, _RGB32(90, 230, 110)"
    src "    makeLine STRINGLINE, _RGB32(255, 220, 140)"
    src "    FOR i = 0 TO flameSteps - 1"
    src "        makeSprite FLAME + i, flameColor(i), .15, 0"
    src "    NEXT"
    src "    FOR i = HOTSPARK TO COLDSPARK"
    src "        makeLine i, sparkColor(i)"
    srcAt 1712
    src "SUB toView (x AS SINGLE, y AS SINGLE, z AS SINGLE)"
    src "    'The result goes in the shared variable eye, as QBJS can't return values through parameters"
    src "    DIM dx AS SINGLE, dy AS SINGLE, dz AS SINGLE, away AS SINGLE"
    src "    dx = x - cam3D.x"
    src "    dy = cam3D.y - y"
    src "    dz = z * cam3D.depth - cam3D.z"
    src "    eye.x = dx * cam3D.cos - dz * cam3D.sin"
    src "    away = dx * cam3D.sin + dz * cam3D.cos"
    src "    eye.y = dy * cam3D.pitchCos - away * cam3D.pitchSin"
    src "    eye.z = dy * cam3D.pitchSin + away * cam3D.pitchCos"
    src "END SUB"
    srcAt 1724
    src "FUNCTION fogRow! (surface AS LONG, z AS SINGLE, vz AS SINGLE, extra AS SINGLE)"
    src "    'Row of the texture where this surface has faded enough into the sky"
    src "    DIM f AS SINGLE"
    src "    f = (-vz - 1500) / 4500"
    src "    IF f < 0 THEN f = 0"
    src "    IF surface = 4 THEN f = f + .12 - (z - pillarBack) / 2400"
    src "    f = f + extra"
    src "    IF f > 1 THEN f = 1"
    src "    fogRow! = surface * 32 + 1 + f * 29"
    src "END FUNCTION"
    srcAt 1735
    src "SUB quad3D (x1 AS SINGLE, y1 AS SINGLE, z1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, z2 AS SINGLE, x3 AS SINGLE, y3 AS SINGLE, z3 AS SINGLE, x4 AS SINGLE, y4 AS SINGLE, z4 AS SINGLE, u AS SINGLE, surface AS LONG, extra AS SINGLE)"
    srcAt 1740
    src "    toView x1, y1, z1: ax = eye.x: ay = eye.y: az = eye.z"
    src "    toView x2, y2, z2: bx = eye.x: by = eye.y: bz = eye.z"
    src "    toView x3, y3, z3: cx = eye.x: cy = eye.y: cz = eye.z"
    src "    toView x4, y4, z4: dx = eye.x: dy = eye.y: dz = eye.z"
    src "    IF az > -5 OR bz > -5 OR cz > -5 OR dz > -5 THEN EXIT SUB"
    src "    va = fogRow(surface, z1, az, 0)"
    src "    vb = fogRow(surface, z2, bz, 0)"
    src "    vc = fogRow(surface, z3, cz, extra * cam3D.depth)"
    src "    vd = fogRow(surface, z4, dz, extra * cam3D.depth)"
    src "    tri3D u, va, u, vb, u, vc, blockTexture, ax, ay, az, bx, by, bz, cx, cy, cz"
    src "    tri3D u, va, u, vc, u, vd, blockTexture, ax, ay, az, cx, cy, cz, dx, dy, dz"
    srcAt 1753
    src "SUB column3D (c AS LONG)"
    srcAt 1759
    src "    x1 = (c - 1) * blockSize"
    src "    x2 = x1 + blockSize"
    src "    IF x1 > cam3D.x THEN side = x1 ELSE side = x2 'only one of the sides can face the camera"
    src "    u = (paletteOf(colZone(column)) - 1) * 8 + (c AND 1) * 4 + 1.5"
    src "    top = ceilY(column)"
    src "    bottom = floorY(column)"
    src ""
    src "    quad3D x1, top, pillarFront, x2, top, pillarFront, x2, top - 1500, pillarFront, x1, top - 1500, pillarFront, u, 1, 0"
    src "    quad3D x1, top, pillarFront, x2, top, pillarFront, x2, top, pillarBack, x1, top, pillarBack, u, 2, 0"
    src "    quad3D side, top, pillarFront, side, top, pillarBack, side, top - 400, pillarBack, side, top - 400, pillarFront, u, 3, 0"
    src ""
    src "    quad3D x1, bottom, pillarFront, x2, bottom, pillarFront, x2, bottom + 1500, pillarFront, x1, bottom + 1500, pillarFront, u, 0, .6"
    src "    quad3D x1, bottom, pillarFront, x2, bottom, pillarFront, x2, bottom, pillarBack, x1, bottom, pillarBack, u, 2, 0"
    src "    quad3D side, bottom, pillarFront, side, bottom, pillarBack, side, bottom + 400, pillarBack, side, bottom + 400, pillarFront, u, 3, 0"
    src ""
    src "    'the floor goes on into the distance, a bit lower"
    src "    quad3D x1, bottom + 40, pillarBack, x2, bottom + 40, pillarBack, x2, bottom + 40, distantBack, x1, bottom + 40, distantBack, u, 4, 0"
    src "    quad3D side, bottom + 40, pillarBack, side, bottom + 240, pillarBack, side, bottom + 240, distantBack, side, bottom + 40, distantBack, u, 4, .1"
    srcAt 1779
    src "SUB sprite3D (x AS SINGLE, y AS SINGLE, z AS SINGLE, r AS SINGLE, index AS LONG)"
    srcAt 1781
    src "    toView x, y, z: vx = eye.x: vy = eye.y: vz = eye.z"
    src "    IF vz > -5 OR ABS(vx) > -vz + r THEN EXIT SUB"
    src "    u1 = index * spriteSize + 1: u2 = u1 + spriteSize - 3: v2 = spriteSize - 2"
    src "    tri3D u1, 1, u2, 1, u2, v2, spriteTexture, vx - r, vy + r, vz, vx + r, vy + r, vz, vx + r, vy - r, vz"
    src "    tri3D u1, 1, u2, v2, u1, v2, spriteTexture, vx - r, vy + r, vz, vx + r, vy - r, vz, vx - r, vy - r, vz"
    srcAt 1788
    src "SUB line3D (x1 AS SINGLE, y1 AS SINGLE, z1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, z2 AS SINGLE, thickness AS SINGLE, index AS LONG)"
    srcAt 1793
    src "    l = dist(ax, ay, bx, by)"
    src "    IF l < .1 OR az > -5 OR bz > -5 THEN EXIT SUB"
    src "    nx = -(by - ay) / l * thickness / 2"
    src "    ny = (bx - ax) / l * thickness / 2"
    src "    u = (index + .5) * spriteSize"
    src "    tri3D u, 1, u, 62, u, 62, spriteTexture, ax - nx, ay - ny, az, ax + nx, ay + ny, az, bx + nx, by + ny, bz"
    src "    tri3D u, 1, u, 62, u, 1, spriteTexture, ax - nx, ay - ny, az, bx + nx, by + ny, bz, bx - nx, by - ny, bz"
    srcAt 1802
    src "SUB circle3D (i AS LONG, radius AS SINGLE, stretch AS SINGLE, offset AS SINGLE, thickness AS SINGLE, index AS LONG, nearSide AS _BYTE)"
    srcAt 1808
    src "    FOR n = 0 TO segments"
    src "        u = radius * COS((n + .5) * _PI(2) / segments)"
    src "        z = radius * SIN((n + .5) * _PI(2) / segments)"
    src "        u = u + SGN(u) * stretch + offset"
    src "        w = z * .4 * (1 - cam3D.depth) 'in 2D, rings are seen slightly from the side"
    src "        x2 = ring(i).x + u * SIN(ring(i).angle) + w * COS(ring(i).angle)"
    src "        y2 = ring(i).y + u * COS(ring(i).angle) - w * SIN(ring(i).angle)"
    src "        isNear = FALSE"
    src "        IF z + z1 > 0 THEN isNear = TRUE"
    src "        IF n > 0 AND isNear = nearSide THEN line3D x1, y1, z1, x2, y2, z, thickness, index"
    src "        x1 = x2: y1 = y2: z1 = z"
    src "    NEXT"
    srcAt 1841
    src "SUB drawSky3D (zone AS LONG, opacity AS LONG)"
    src "    DIM u AS SINGLE"
    src "    u = (paletteOf(zone) - 1) * 32 + opacity * 4 + 1.5"
    src "    tri3D u, 1, u, 1, u, 62, skyTexture, -9000, 5500, -9000, 9000, 5500, -9000, 9000, -5500, -9000"
    src "    tri3D u, 1, u, 62, u, 62, skyTexture, -9000, 5500, -9000, 9000, -5500, -9000, -9000, -5500, -9000"
    src "END SUB"
    srcAt 1848
    src "SUB draw3D"
    srcAt 1854
    src "    cam3D.depth = viewBlend * viewBlend * (3 - 2 * viewBlend)"
    src "    ballX = lerp(-_WIDTH(gameScreen) / 6 / zoom2D, cam3D.ballX, cam3D.depth)"
    src "    'the field of view is 90 degrees, scaled by the proportions of the screen"
    src "    focus = _HEIGHT(gameScreen) / 2 / TAN(_PI / 4 * _HEIGHT(gameScreen) / _WIDTH(gameScreen))"
    src "    ballZ = lerp(-focus / zoom2D, cam3D.ballZ, cam3D.depth)"
    src "    cam3D.sin = SIN(cam3D.yaw * cam3D.depth)"
    src "    cam3D.cos = COS(cam3D.yaw * cam3D.depth)"
    src "    cam3D.pitchSin = SIN(cam3D.pitch * cam3D.depth)"
    src "    cam3D.pitchCos = COS(cam3D.pitch * cam3D.depth)"
    srcAt 1870
    src "    'The depth buffer can't be cleared while locked (as the previous frame left it), and"
    src "    'QB64-PE only switches modes when something is drawn, hence the invisible triangle."
    src "    depth3D DEPTHON"
    src "    tri3D 1, 1, 1, 1, 1, 1, skyTexture, 0, 0, -9000, 0, 0, -9000, 0, 0, -9000"
    src "    depth3D DEPTHCLEAR"
    srcAt 1876
    src "    drawSky3D previousZone, 7"
    src "    drawSky3D level, INT(skyBlend * 7)"
    src "    depth3D DEPTHON"
    src ""
    src "    first = INT(ball.x / blockSize) + 1"
    src "    FOR c = first - 16 TO first + 46"
    src "        column3D c"
    src "    NEXT"
    src ""
    src "    'glowing things are hidden by blocks but not by each other"
    srcAt 1903
    src "    drawRings3D false"
    srcAt 1921
    src "    'flames are drawn from cold to hot, so the trail glows from the inside"
    src "    FOR pass = 2 TO 0 STEP -1"
    src "        FOR n = 1 TO totalLive"
    src "            i = liveParticle(n)"
    src "            IF particle(i).kind = FIRE THEN"
    src "                c = flameStep(i)"
    src "                IF c \ 4 = pass THEN sprite3D particle(i).pos.x, particle(i).pos.y, particle(i).pos.z, particleSize(i), FLAME + c"
    srcAt 1946
    src "    IF showBall THEN sprite3D ball.x, ball.y, 0, ball.radius * 1.25, 0"
    src "    drawRings3D true"
    srcAt 1953
    src "SUB tri3D (u1 AS SINGLE, v1 AS SINGLE, u2 AS SINGLE, v2 AS SINGLE, u3 AS SINGLE, v3 AS SINGLE, tex AS LONG, x1 AS SINGLE, y1 AS SINGLE, z1 AS SINGLE, x2 AS SINGLE, y2 AS SINGLE, z2 AS SINGLE, x3 AS SINGLE, y3 AS SINGLE, z3 AS SINGLE)"
    srcAt 1998
    src "    _MAPTRIANGLE (u1, v1)-(u2, v2)-(u3, v3), tex TO(x1, y1, z1)-(x2, y2, z2)-(x3, y3, z3), , _SMOOTH"
    srcAt 2002
    src "SUB depth3D (mode AS LONG)"
    srcAt 2013
    src "    SELECT CASE mode"
    src "        CASE 0: _DEPTHBUFFER LOCK"
    src "        CASE 1: _DEPTHBUFFER ON"
    src "        CASE 2: _DEPTHBUFFER _CLEAR"
    src "    END SELECT"
END SUB
