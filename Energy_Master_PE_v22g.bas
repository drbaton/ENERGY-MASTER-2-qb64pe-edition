Option _Explicit
$EMBED:'music.mp3','GameMusic'
Dim Shared musicHandle As Long, musicVolume As Single
Dim Shared musicMuted As Integer
Const SW = 1280, SH = 720, MW = 960, TS = 40
Const VX = 24, VY = 12
Const DISP_X = 12, DISP_Y = 394, DISP_W = 100, DISP_H = 20, DISP_GAP = 12
Const DISP_BG_ALPHA = 128
Const DISP_BAR_ALPHA = 128
Dim Shared dispatchPct(0 To 2) As Integer
Const NX = VX * 3, NY = VY * 6
' Map difficulty presets (percent of available non-road, non-bus tiles)
' Level       Grass   Farm   Forest   City
' Easy          65     15       5      15
' Normal        50     30      10      10
' Hard          30     35      30       5
' Expert        15     30      35      20
Dim Shared P_GRASS As Integer, P_FARM As Integer, P_FOREST As Integer, P_CITY As Integer
Dim Shared assetMaxShade As Integer
Dim Shared difficulty As Integer
Dim Shared grassVariant(0 To NX - 1, 0 To NY - 1) As Integer
Dim Shared camX As Integer, camY As Integer
Dim Shared scrollDrag As Integer, scrollOffset As Long
Const TERRAIN_ROAD = 4
Dim Shared terrain(0 To NX - 1, 0 To NY - 1) As Integer
Dim Shared demand(0 To 24) As Single, generation(0 To 24) As Single
Dim Shared viewMode As Integer
Dim Shared mx As Long, my As Long, pressed As Integer
Dim Shared selectedX As Integer, selectedY As Integer
ReDim Shared links(0 To NX - 1, 0 To NY - 1, 0 To 3) As _Unsigned _Byte
Dim Shared startCoins As Long, lineCost As Long
Dim Shared coins As Double
Dim Shared gasFuelRate As Double, networkMaintenanceRate As Double
Dim Shared importPrice(0 To 23) As Integer, exportPrice(0 To 23) As Integer
Dim Shared solarCost As Long, windCost As Long, gasCost As Long
Dim Shared batteryCost As Long, factoryCost As Long
Dim Shared solarPower As Long, windPower As Long, gasPower As Long
Dim Shared batteryPower As Long, batteryCapacity As Long, factoryDemand As Long
Dim Shared bessChargeStart As Integer, bessChargeEnd As Integer
Dim Shared factoryStart As Integer, factoryEnd As Integer
Dim Shared bessDischargeStart As Integer, bessDischargeEnd As Integer
Dim Shared bessLoss As Double
Dim Shared osdFixedRate As Double, osdVariableRate As Double, factoryHourlyIncome As Double
Dim Shared osdDailyDue As Double, factoryDailyIncome As Double
Dim Shared hourlyDemand As Double, bessGeneration As Double
Dim Shared bessSOC(0 To NX - 1, 0 To NY - 1) As Double
Dim Shared installedGeneration As Long
Const GAME_HOURS = 720
Dim Shared histDemand(0 To GAME_HOURS - 1) As Double, histGeneration(0 To GAME_HOURS - 1) As Double
Dim Shared histBalance(0 To GAME_HOURS - 1) As Double, histCoins(0 To GAME_HOURS - 1) As Double
Dim Shared histIncome(0 To GAME_HOURS - 1) As Double, histCost(0 To GAME_HOURS - 1) As Double
Dim Shared histProfit(0 To GAME_HOURS - 1) As Double, histBessSOC(0 To GAME_HOURS - 1) As Double
Dim Shared histGreen(0 To GAME_HOURS - 1) As _Unsigned _Byte
Dim Shared simTick As Long, greenHours As Long, simRunning As Integer
Dim Shared balanceTolerance As Long, secondsPerHour As Double, lastClock As Double
Dim Shared totalGeneration As Double, pendingCost As Double, dailySolar As Double
Dim Shared systemLevel As Integer
Const FORECAST_HOURS = 24
Dim Shared forecastDemand(0 To FORECAST_HOURS - 1) As Double, forecastGen(0 To FORECAST_HOURS - 1) As Double
Dim Shared forecastPV(0 To FORECAST_HOURS - 1) As Double, forecastWind(0 To FORECAST_HOURS - 1) As Double
Dim Shared forecastIrradiance(0 To FORECAST_HOURS - 1) As Double, forecastWindSpeed(0 To FORECAST_HOURS - 1) As Double
Dim Shared forecastSOC(0 To NX - 1, 0 To NY - 1) As Double
Dim Shared forecastDirty As Integer
Dim clockNow As Double, elapsedClock As Double
Dim Shared farmCostMultiplier As Long
Dim Shared cityDemand(0 To 2) As Long
Dim Shared cityDemandVariation As Double
Dim Shared cityProfile(0 To 23) As Double
Dim cityProfileSum As Double
Dim Shared cityConnected(0 To NX - 1, 0 To NY - 1) As Integer
Dim Shared cityTotal As Long, cityOnline(0 To 2) As Long
Const BUS_AREA = 30, BUS_LENGTH = 3, BUS_WIDTH = 10
Dim Shared busX As Integer, busY As Integer
Dim Shared energized(0 To NX - 1, 0 To NY - 1) As Integer
Dim Shared lineMode As Integer, anchorX As Integer, anchorY As Integer
Dim Shared buildMode As Integer
Dim Shared messageTitle As String, messageBody As String
ReDim Shared building(0 To NX - 1, 0 To NY - 1) As _Unsigned _Byte
ReDim Shared animPhase(0 To NX - 1, 0 To NY - 1) As Single
Dim Shared objectCost(1 To 5) As Long
Dim helpOpen As Integer
Dim oldRight As Integer, rightNow As Integer
Dim oldPressed As Integer, oldSpace As Integer, spaceNow As Integer
Dim k As Long, h As Integer
Dim clickX As Integer, clickY As Integer
Dim Shared isoSurface As Long
Dim Shared ox As Double, oy As Double, zoom As Double, sx As Double, sy As Double
Dim Shared viewRot As Integer
Dim isoWheel As Long
Dim isoValid As Integer
Dim fpsFrames As Long, fpsValue As Long
Dim fpsStart As Double, fpsNow As Double, fpsElapsed As Double

startCoins = 1000: lineCost = 10
farmCostMultiplier = 2
solarCost = 200: windCost = 350: gasCost = 600
batteryCost = 500: factoryCost = 800
' Power in kW, energy in kWh; schedule hours, end exclusive.
solarPower = 5000: windPower = 6000: gasPower = 4000
' Fuel in coins/MWh; maintenance fraction per day.
gasFuelRate = 2: networkMaintenanceRate = .1
batteryPower = 2000: batteryCapacity = 8000: factoryDemand = 2000
bessChargeStart = 10: bessChargeEnd = 14
factoryStart = 6: factoryEnd = 22
bessDischargeStart = 18: bessDischargeEnd = 22
bessLoss = .1
' Fixed: coins per connected consumer tile per day; variable: coins per MWh.
osdFixedRate = 2: osdVariableRate = 1.5: factoryHourlyIncome = 10
cityDemand(0) = 500: cityDemand(1) = 1000: cityDemand(2) = 1500
cityDemandVariation = .05
' City hourly energy shares: normalized to sum = 1.
cityProfile(0) = 75: cityProfile(1) = 68: cityProfile(2) = 63: cityProfile(3) = 60
cityProfile(4) = 62: cityProfile(5) = 70: cityProfile(6) = 85: cityProfile(7) = 105
cityProfile(8) = 115: cityProfile(9) = 110: cityProfile(10) = 105: cityProfile(11) = 103
cityProfile(12) = 100: cityProfile(13) = 98: cityProfile(14) = 100: cityProfile(15) = 105
cityProfile(16) = 115: cityProfile(17) = 130: cityProfile(18) = 140: cityProfile(19) = 135
cityProfile(20) = 125: cityProfile(21) = 110: cityProfile(22) = 95: cityProfile(23) = 81
cityProfileSum = 0
For h = 0 To 23
    cityProfileSum = cityProfileSum + cityProfile(h)
Next h
For h = 0 To 23
    cityProfile(h) = cityProfile(h) / cityProfileSum
Next h
Screen _NewImage(SW, SH, 32)
_Title "Energy Master PE v2.1b - Clean Code Edition"
isoSurface = _NewImage(MW, VY * TS, 32)
Randomize Timer
secondsPerHour = 2
systemLevel = 1
balanceTolerance = 3000
Dim Shared menuImage(0 To 0) As Long
Restore MenuAssetData
assetMaxShade = 15
Call LoadIndexedAssets(menuImage())

musicVolume = .3
musicMuted = 0
musicHandle = _SndOpen(_Embedded$("GameMusic"), "memory")
If musicHandle > 0 Then
    _SndVol musicHandle, musicVolume
    _SndLoop musicHandle
End If

Do
    difficulty = StartMenu%
    If difficulty = 0 Then Exit Do
    ApplyDifficulty difficulty
    If systemLevel = 2 Then
        balanceTolerance = 1000: osdFixedRate = 1: osdVariableRate = .5: gasFuelRate = 3
    Else
        balanceTolerance = 3000: osdFixedRate = 2: osdVariableRate = 1.5: gasFuelRate = 2
    End If
    importPrice(0) = 1: exportPrice(0) = 0: importPrice(1) = 1: exportPrice(1) = 0: importPrice(2) = 1: exportPrice(2) = 0
    importPrice(3) = 1: exportPrice(3) = 0: importPrice(4) = 1: exportPrice(4) = 0: importPrice(5) = 1: exportPrice(5) = 1
    importPrice(6) = 2: exportPrice(6) = 1: importPrice(7) = 2: exportPrice(7) = 1: importPrice(8) = 2: exportPrice(8) = 2
    importPrice(9) = 2: exportPrice(9) = 1: importPrice(10) = 1: exportPrice(10) = 1: importPrice(11) = 1: exportPrice(11) = 0
    importPrice(12) = 1: exportPrice(12) = -1: importPrice(13) = 1: exportPrice(13) = -1: importPrice(14) = 1: exportPrice(14) = -1
    importPrice(15) = 1: exportPrice(15) = 0: importPrice(16) = 2: exportPrice(16) = 1: importPrice(17) = 2: exportPrice(17) = 2
    importPrice(18) = 3: exportPrice(18) = 2: importPrice(19) = 3: exportPrice(19) = 2: importPrice(20) = 3: exportPrice(20) = 2
    importPrice(21) = 2: exportPrice(21) = 1: importPrice(22) = 1: exportPrice(22) = 1: importPrice(23) = 1: exportPrice(23) = 0
    If systemLevel = 2 Then
        For h = 0 To 23
            importPrice(h) = 2 * importPrice(h): exportPrice(h) = 2 * exportPrice(h)
        Next h
    End If
    viewMode = 0: helpOpen = 0: scrollDrag = 0
    For h = 0 To 2: dispatchPct(h) = 100: Next h
    GenerateMap
    IsoReset
    coins = startCoins
    ResetDailyAccounts
    ClearBessStorage
    bessChargeStart = 10: bessChargeEnd = 14
    messageTitle = "READY": messageBody = "Start with building lines!"
    ReDim building(0 To NX - 1, 0 To NY - 1) As _Unsigned _Byte
    ReDim animPhase(0 To NX - 1, 0 To NY - 1) As Single
    buildMode = 0
    objectCost(1) = solarCost: objectCost(2) = windCost: objectCost(3) = gasCost
    objectCost(4) = batteryCost: objectCost(5) = factoryCost
    ReDim links(0 To NX - 1, 0 To NY - 1, 0 To 3) As _Unsigned _Byte
    UpdateCityDemand
    lineMode = 0: anchorX = -1: anchorY = -1
    simTick = 0: greenHours = 0: simRunning = -1
    secondsPerHour = 2
    totalGeneration = 0: pendingCost = 0: dailySolar = .75: forecastDirty = -1
    lastClock = Timer
    oldSpace = _KeyDown(32)
    oldPressed = _MouseButton(1)
    oldRight = _MouseButton(2)
    fpsStart = Timer: fpsFrames = 0: fpsValue = 0
    Do
        _Limit 60
        k = _KeyHit
        If k = 104 Or k = 72 Then helpOpen = -1: k = 0
        If helpOpen Then
            scrollDrag = 0
            Do While _MouseInput
            Loop
            mx = _MouseX: my = _MouseY: pressed = _MouseButton(1)
            If k = 27 Or (pressed And Not oldPressed And HelpOkay%(mx, my)) Then
                helpOpen = 0
            End If
            oldPressed = pressed
            oldRight = _MouseButton(2)
            oldSpace = _KeyDown(32)
            lastClock = Timer
            k = 0
        Else
        MusicControl k
        If simTick < GAME_HOURS Then DispatchKey k
        If k = 27 Then
            If lineMode Or buildMode Then
                buildMode = 0: lineMode = 0: anchorX = -1: anchorY = -1: k = 0
                messageTitle = "INFO": messageBody = "Build mode disabled"
            Else
                Exit Do
            End If
        End If
        If k = 9 Then viewMode = 2 - viewMode
        If k = 43 Or k = 61 Then
            If secondsPerHour > .125 Then secondsPerHour = secondsPerHour / 2
        End If
        If k = 45 Then
            If secondsPerHour < 16 Then secondsPerHour = secondsPerHour * 2
        End If
        spaceNow = _KeyDown(32)
        If spaceNow And Not oldSpace Then ToggleSimulation
        oldSpace = spaceNow
        If viewMode = 0 Then
            If k = 113 Or k = 81 Then IsoRotate -1
            If k = 101 Or k = 69 Then IsoRotate 1
            If _KeyDown(19200) Then ox = ox + 8
            If _KeyDown(19712) Then ox = ox - 8
            If _KeyDown(18432) Then oy = oy + 8
            If _KeyDown(20480) Then oy = oy - 8
        End If
        If k = 114 Or k = 82 Then Exit Do
        isoWheel = 0
        Do While _MouseInput
            isoWheel = isoWheel + _MouseWheel
        Loop
        mx = _MouseX: my = _MouseY
        pressed = _MouseButton(1)
        If viewMode = 0 And mx >= 0 And mx < MW And my >= 0 And my < VY * TS And Not DispatchArea%(mx, my) Then
            If isoWheel <> 0 Then IsoZoom isoWheel
        End If
        HandleScrollbars oldPressed
        IsoPick mx, my, clickX, clickY, isoValid
        rightNow = _MouseButton(2)
        If rightNow And Not oldRight Then
            If simTick < GAME_HOURS And viewMode = 0 And isoValid And mx >= 0 And mx < MW And my >= 0 And my < VY * TS Then
                If Not DispatchArea%(mx, my) Then
                    RemoveConnector clickX, clickY
                    anchorX = -1: anchorY = -1
                    forecastDirty = -1
                End If
            End If
        End If
        oldRight = rightNow
        If pressed And Not oldPressed And scrollDrag = 0 Then
            If simTick < GAME_HOURS And viewMode = 0 And mx >= 0 And mx < MW And my >= 0 And my < VY * TS Then
                If DispatchArea%(mx, my) Then
                    DispatchClick mx, my
                ElseIf lineMode And isoValid Then
                    AddConnector clickX, clickY
                ElseIf buildMode And isoValid Then
                    BuildObject clickX, clickY
                ElseIf isoValid Then
                    selectedX = clickX: selectedY = clickY
                End If
            End If
            If mx >= 980 And mx <= 1260 Then
                For h = 1 To 5
                    If my >= 290 + (h - 1) * 44 And my <= 326 + (h - 1) * 44 Then
                        If buildMode = h Then buildMode = 0 Else buildMode = h
                        lineMode = 0: anchorX = -1: anchorY = -1: viewMode = 0
                        messageTitle = "INFO": messageBody = "Select build location"
                        If buildMode = 0 Then messageBody = "Build mode disabled"
                    End If
                Next
            End If
            If mx >= 980 And mx <= 1260 And my >= 510 And my <= 546 Then
                buildMode = 0: lineMode = 1 - lineMode: anchorX = -1: anchorY = -1
                selectedX = -1: selectedY = -1
                If lineMode Then viewMode = 0
                messageTitle = "INFO": messageBody = "Select network node"
                If lineMode = 0 Then messageBody = "Build mode disabled"
            End If
            If my >= 551 And my <= 574 Then
                If mx >= 980 And mx <= 1115 Then
                    bessChargeStart = 10: bessChargeEnd = 14
                ElseIf mx >= 1120 And mx <= 1260 Then
                    bessChargeStart = 2: bessChargeEnd = 6
                End If
            End If
            If mx >= 980 And mx <= 1110 And my >= 580 And my <= 620 Then viewMode = 0
            If mx >= 1120 And mx <= 1260 And my >= 580 And my <= 620 Then viewMode = 2
            If mx >= 980 And mx <= 1260 And my >= 635 And my <= 675 Then Exit Do
        End If
        If pressed And Not oldPressed Then forecastDirty = -1
        oldPressed = pressed
        clockNow = Timer
        elapsedClock = clockNow - lastClock
        If elapsedClock < 0 Then elapsedClock = elapsedClock + 86400
        If simRunning <> 0 And viewMode = 0 Then
            If elapsedClock >= secondsPerHour Then
                StepSimulation
                forecastDirty = -1
                lastClock = clockNow
            End If
        Else
            lastClock = clockNow
        End If
        End If
        Color , _RGB32(20, 27, 32)
        Cls
        If viewMode = 0 Then

            IsoDraw
            DrawDispatch
        Else
            DrawReport
        End If
        DrawPanel
        If forecastDirty Then
            BuildForecast
            forecastDirty = 0
        End If
        If viewMode <> 2 Then DrawChart
        If viewMode = 0 Then DrawScrollbars
        DrawFooter
        If helpOpen Then DrawHelp
        fpsFrames = fpsFrames + 1
        fpsNow = Timer
        fpsElapsed = fpsNow - fpsStart
        If fpsElapsed < 0 Then fpsElapsed = fpsElapsed + 86400#
        If fpsElapsed >= 1 Then
            fpsValue = Int(fpsFrames / fpsElapsed + .5)
            fpsFrames = 0: fpsStart = fpsNow
        End If
        _Blend
        Color _RGB32(105, 215, 153)
        _PrintMode _KeepBackground
        _PrintString (SW - 88, SH - 22), "FPS: " + LTrim$(Str$(fpsValue))
        _PrintMode _FillBackground
        _Display
    Loop
    If k = 27 Then Exit Do
Loop
_FreeImage menuImage(0)
_FreeImage isoSurface
If musicHandle > 0 Then _SndClose musicHandle
System

' Menu asset data
'$Include:'assets_menu.bi'

Sub MusicControl (musicKey As Long)
    Select Case musicKey
        Case 109, 77
            musicMuted = Not musicMuted
        Case 91
            musicVolume = musicVolume - .05
            If musicVolume < 0 Then musicVolume = 0
        Case 93
            musicVolume = musicVolume + .05
            If musicVolume > 1 Then musicVolume = 1
        Case Else
            Exit Sub
    End Select
    If musicHandle > 0 Then
        If musicMuted Then
            _SndVol musicHandle, 0
        Else
            _SndVol musicHandle, musicVolume
        End If
    End If
End Sub

Sub GenerateMap
    Dim x As Integer, y As Integer
    Dim total As Long, cityCount As Long, forestCount As Long, farmCount As Long
    If P_GRASS + P_FARM + P_FOREST + P_CITY <> 100 Or P_GRASS < 0 Or P_FARM < 0 Or P_FOREST < 0 Or P_CITY < 0 Then
        Print "Invalid terrain percentages"
        _Display
        _Delay 3
        System
    End If
    selectedX = -1: selectedY = -1
    camX = 0: camY = 0
    total = NX * NY
    cityCount = Int(total * P_CITY / 100 + .5)
    forestCount = Int(total * P_FOREST / 100 + .5)
    farmCount = Int(total * (P_CITY + P_FOREST + P_FARM) / 100 + .5) - cityCount - forestCount
    For y = 0 To NY - 1
        For x = 0 To NX - 1
            terrain(x, y) = 0
            grassVariant(x, y) = Int(Rnd * 3)
        Next
    Next
    busX = NX \ 2
    busY = (NY - BUS_LENGTH) \ 2
    camX = busX - VX \ 2: camY = busY + 1 - VY \ 2
    If camX < 0 Then camX = 0
    If camY < 0 Then camY = 0
    If camX > NX - VX Then camX = NX - VX
    If camY > NY - VY Then camY = NY - VY
    GenerateRoads
    RemoveRoadMicroLoops
    PruneShortRoads
    total = 0
    For y = 0 To NY - 1
        For x = 0 To NX - 1
            If terrain(x, y) = 0 And Not IsBus%(x, y) Then total = total + 1
        Next
    Next
    cityCount = Int(total * P_CITY / 100 + .5)
    forestCount = Int(total * P_FOREST / 100 + .5)
    farmCount = Int(total * (P_CITY + P_FOREST + P_FARM) / 100 + .5) - cityCount - forestCount
    GrowTerrain 3, cityCount, 1, 24
    GrowTerrain 1, forestCount, 8, 20
    GrowTerrain 2, farmCount, 12, 30
End Sub

Sub RemoveRoadMicroLoops
    Dim rx As Integer, ry As Integer, rw As Integer, rh As Integer
    Dim rr As Integer, cc As Integer, completeRing As Integer, changed As Integer
    Dim cutX As Integer, cutY As Integer, bestDegree As Integer, candidateDegree As Integer
    ' Remove narrow rectangular cycles, never a bridge. Restart after each cut.
    Do
        changed = 0
        For ry = 0 To NY - 2
            For rx = 0 To NX - 2
                If terrain(rx, ry) = TERRAIN_ROAD Then
                    For rw = 1 To 10
                        For rh = 1 To 10
                            If (rw <= 2 Or rh <= 2) And rx + rw < NX And ry + rh < NY Then
                                completeRing = -1
                                For cc = rx To rx + rw
                                    If terrain(cc, ry) <> TERRAIN_ROAD Or terrain(cc, ry + rh) <> TERRAIN_ROAD Then completeRing = 0
                                Next
                                If completeRing Then
                                    For rr = ry To ry + rh
                                        If terrain(rx, rr) <> TERRAIN_ROAD Or terrain(rx + rw, rr) <> TERRAIN_ROAD Then completeRing = 0
                                    Next
                                End If
                                If completeRing Then
                                    ' Prefer a side with no external branches; its endpoints stay connected by the other three sides.
                                    If rw >= 2 Then
                                        For rr = ry To ry + rh Step rh
                                            completeRing = -1
                                            For cc = rx + 1 To rx + rw - 1
                                                If RoadTileDegree%(cc, rr) <> 2 Then completeRing = 0
                                            Next
                                            If completeRing Then
                                                For cc = rx + 1 To rx + rw - 1
                                                    terrain(cc, rr) = 0
                                                Next
                                                changed = -1: Exit For
                                            End If
                                        Next
                                    End If
                                    If Not changed And rh >= 2 Then
                                        For cc = rx To rx + rw Step rw
                                            completeRing = -1
                                            For rr = ry + 1 To ry + rh - 1
                                                If RoadTileDegree%(cc, rr) <> 2 Then completeRing = 0
                                            Next
                                            If completeRing Then
                                                For rr = ry + 1 To ry + rh - 1
                                                    terrain(cc, rr) = 0
                                                Next
                                                changed = -1: Exit For
                                            End If
                                        Next
                                    End If
                                    If Not changed Then
                                        For rr = ry To ry + rh
                                            For cc = rx To rx + rw
                                                If rr = ry Or rr = ry + rh Or cc = rx Or cc = rx + rw Then
                                                    If RoadTileDegree%(cc, rr) = 2 Then
                                                        terrain(cc, rr) = 0
                                                        changed = -1: Exit For
                                                    End If
                                                End If
                                            Next
                                            If changed Then Exit For
                                        Next
                                    End If
                                End If
                            End If
                            If changed Then Exit For
                        Next
                        If changed Then Exit For
                    Next
                End If
                If changed Then Exit For
            Next
            If changed Then Exit For
        Next
    Loop While changed
End Sub

Function RoadTileDegree% (rx As Integer, ry As Integer)
    Dim rd As Integer
    rd = 0
    If rx > 0 Then
        If terrain(rx - 1, ry) = TERRAIN_ROAD Then rd = rd + 1
    End If
    If rx < NX - 1 Then
        If terrain(rx + 1, ry) = TERRAIN_ROAD Then rd = rd + 1
    End If
    If ry > 0 Then
        If terrain(rx, ry - 1) = TERRAIN_ROAD Then rd = rd + 1
    End If
    If ry < NY - 1 Then
        If terrain(rx, ry + 1) = TERRAIN_ROAD Then rd = rd + 1
    End If
    RoadTileDegree% = rd
End Function

Sub PruneShortRoads
    Dim roadDegree(0 To NX - 1, 0 To NY - 1) As Integer
    Dim removeRoad(0 To NX - 1, 0 To NY - 1) As Integer
    Dim px As Integer, py As Integer, dd As Integer, ee As Integer
    Dim qx As Integer, qy As Integer, nextX As Integer, nextY As Integer
    Dim dxRoad(0 To 3) As Integer, dyRoad(0 To 3) As Integer
    dxRoad(0) = -1: dxRoad(1) = 1
    dyRoad(2) = -1: dyRoad(3) = 1
    ' Snapshot four-neighbour degrees before removing any tiles.
    For py = 0 To NY - 1
        For px = 0 To NX - 1
            If terrain(px, py) = TERRAIN_ROAD Then
                For dd = 0 To 3
                    qx = px + dxRoad(dd): qy = py + dyRoad(dd)
                    If qx >= 0 And qx < NX And qy >= 0 And qy < NY Then
                        If terrain(qx, qy) = TERRAIN_ROAD Then roadDegree(px, py) = roadDegree(px, py) + 1
                    End If
                Next
            End If
        Next
    Next
    For py = 0 To NY - 1
        For px = 0 To NX - 1
            If terrain(px, py) = TERRAIN_ROAD Then
                If roadDegree(px, py) = 0 Then removeRoad(px, py) = -1
                If roadDegree(px, py) = 1 Then
                    For dd = 0 To 3
                        qx = px + dxRoad(dd): qy = py + dyRoad(dd)
                        If qx >= 0 And qx < NX And qy >= 0 And qy < NY Then
                            If terrain(qx, qy) = TERRAIN_ROAD Then
                                If roadDegree(qx, qy) <> 2 Then
                                    removeRoad(px, py) = -1
                                Else
                                    ' Second tile must lead directly to a junction.
                                    For ee = 0 To 3
                                        nextX = qx + dxRoad(ee): nextY = qy + dyRoad(ee)
                                        If nextX >= 0 And nextX < NX And nextY >= 0 And nextY < NY Then
                                            If roadDegree(nextX, nextY) >= 3 Then
                                                removeRoad(px, py) = -1
                                                removeRoad(qx, qy) = -1
                                            End If
                                        End If
                                    Next
                                End If
                            End If
                        End If
                    Next
                End If
            End If
        Next
    Next
    For py = 0 To NY - 1
        For px = 0 To NX - 1
            If removeRoad(px, py) Then terrain(px, py) = 0
        Next
    Next
End Sub

Sub GenerateRoads
    Dim roadNodeX(0 To NX - 1, 0 To NY - 1) As Integer
    Dim roadNodeY(0 To NX - 1, 0 To NY - 1) As Integer
    Dim roadCols As Integer, roadRows As Integer
    Dim ix As Integer, iy As Integer, baseX As Integer, baseY As Integer
    Dim joinLeft As Integer, joinUp As Integer, busRoad As Integer
    ' Jittered junctions, with a connected backbone and optional loops.
    roadCols = 0
    For baseX = 4 To NX - 4 Step 10
        roadRows = 0
        For baseY = 4 To NY - 4 Step 10
            roadNodeX(roadCols, roadRows) = baseX + Int(Rnd * 7) - 3
            roadNodeY(roadCols, roadRows) = baseY + Int(Rnd * 7) - 3
            roadRows = roadRows + 1
        Next
        roadCols = roadCols + 1
    Next
    For iy = 0 To roadRows - 1
        For ix = 0 To roadCols - 1
            joinLeft = 0: joinUp = 0
            If ix > 0 And iy > 0 Then
                If Rnd < .5 Then
                    joinLeft = -1
                    If Rnd < .7 Then joinUp = -1
                Else
                    joinUp = -1
                    If Rnd < .7 Then joinLeft = -1
                End If
            ElseIf ix > 0 Then
                joinLeft = -1
            ElseIf iy > 0 Then
                joinUp = -1
            End If
            If joinLeft Then
                RoadConnect roadNodeX(ix - 1, iy), roadNodeY(ix - 1, iy), roadNodeX(ix, iy), roadNodeY(ix, iy), 0
            End If
            If joinUp Then
                RoadConnect roadNodeX(ix, iy - 1), roadNodeY(ix, iy - 1), roadNodeX(ix, iy), roadNodeY(ix, iy), 1
            End If
        Next
    Next
    ' If a road crosses the reserved bus, bypass it on a connected ring.
    busRoad = 0
    For iy = busY To busY + BUS_LENGTH - 1
        If terrain(busX, iy) = TERRAIN_ROAD Then busRoad = -1
    Next
    If busRoad Then
        RoadSegment busX - 1, busY - 1, busX + 1, busY - 1
        RoadSegment busX - 1, busY + BUS_LENGTH, busX + 1, busY + BUS_LENGTH
        RoadSegment busX - 1, busY - 1, busX - 1, busY + BUS_LENGTH
        RoadSegment busX + 1, busY - 1, busX + 1, busY + BUS_LENGTH
        For iy = busY To busY + BUS_LENGTH - 1
            terrain(busX, iy) = 0
        Next
    End If
End Sub

Sub RoadConnect (ax As Integer, ay As Integer, bx As Integer, endRoadY As Integer, roadAxis As Integer)
    Dim bend As Integer
    If roadAxis = 0 Then
        bend = ax + 1 + Int(Rnd * (bx - ax - 1))
        RoadSegment ax, ay, bend, ay
        RoadSegment bend, ay, bend, endRoadY
        RoadSegment bend, endRoadY, bx, endRoadY
    Else
        bend = ay + 1 + Int(Rnd * (endRoadY - ay - 1))
        RoadSegment ax, ay, ax, bend
        RoadSegment ax, bend, bx, bend
        RoadSegment bx, bend, bx, endRoadY
    End If
End Sub

Sub RoadSegment (ax As Integer, ay As Integer, bx As Integer, endRoadY As Integer)
    Dim roadStepX As Integer, roadStepY As Integer, roadPX As Integer, roadPY As Integer
    roadStepX = Sgn(bx - ax): roadStepY = Sgn(endRoadY - ay)
    roadPX = ax: roadPY = ay
    Do
        terrain(roadPX, roadPY) = TERRAIN_ROAD
        If roadPX = bx And roadPY = endRoadY Then Exit Do
        roadPX = roadPX + roadStepX: roadPY = roadPY + roadStepY
    Loop
End Sub

Function RoadAdjacent% (tx As Integer, ty As Integer)
    RoadAdjacent% = 0
    If tx > 0 Then
        If terrain(tx - 1, ty) = TERRAIN_ROAD Then RoadAdjacent% = -1
    End If
    If tx < NX - 1 Then
        If terrain(tx + 1, ty) = TERRAIN_ROAD Then RoadAdjacent% = -1
    End If
    If ty > 0 Then
        If terrain(tx, ty - 1) = TERRAIN_ROAD Then RoadAdjacent% = -1
    End If
    If ty < NY - 1 Then
        If terrain(tx, ty + 1) = TERRAIN_ROAD Then RoadAdjacent% = -1
    End If
End Function

Sub GrowTerrain (kind As Integer, target As Long, minSize As Integer, maxSize As Integer)
    Dim remaining As Long, freeCount As Long, pick As Long, idx As Long
    Dim x As Integer, y As Integer, sx As Integer, sy As Integer
    Dim clusterSize As Integer, used As Integer, i As Integer, d As Integer
    Dim cx(0 To NX * NY - 1) As Integer, cy(0 To NX * NY - 1) As Integer
    Dim fx(0 To NX * NY - 1) As Integer, fy(0 To NX * NY - 1) As Integer
    Dim frontier As Long
    Dim cityProfileText As String, profileIndex As Integer, swapIndex As Integer, swapValue As Integer
    cityProfileText = "111111121223223332333333"
    remaining = target
    Do While remaining > 0
        freeCount = 0
        For y = 0 To NY - 1
            For x = 0 To NX - 1
                If terrain(x, y) = 0 And Not IsBus%(x, y) Then
                    If kind <> 3 Or RoadAdjacent%(x, y) Then
                    fx(freeCount) = x: fy(freeCount) = y
                    freeCount = freeCount + 1
                    End If
                End If
            Next
        Next
        If freeCount = 0 Then Exit Sub
        pick = Int(Rnd * freeCount)
        sx = fx(pick): sy = fy(pick)
        clusterSize = minSize + Int(Rnd * (maxSize - minSize + 1))
        If clusterSize > remaining Then clusterSize = remaining
        terrain(sx, sy) = kind
        cx(0) = sx: cy(0) = sy
        used = 1: remaining = remaining - 1
        Do While used < clusterSize
            frontier = 0
            For i = 0 To used - 1
                For d = 0 To 3
                    x = cx(i): y = cy(i)
                    Select Case d
                        Case 0: x = x - 1
                        Case 1: x = x + 1
                        Case 2: y = y - 1
                        Case 3: y = y + 1
                    End Select
                    If x >= 0 And x < NX And y >= 0 And y < NY Then
                        If terrain(x, y) = 0 And Not IsBus%(x, y) Then
                            fx(frontier) = x: fy(frontier) = y
                            frontier = frontier + 1
                        End If
                    End If
                Next
            Next
            If frontier = 0 Then Exit Do
            idx = Int(Rnd * frontier)
            x = fx(idx): y = fy(idx)
            terrain(x, y) = kind
            cx(used) = x: cy(used) = y
            used = used + 1: remaining = remaining - 1
        Loop
        If kind = 3 Then
            For profileIndex = 0 To used - 1
                grassVariant(cx(profileIndex), cy(profileIndex)) = Val(Mid$(cityProfileText, profileIndex + 1, 1)) - 1
            Next
            For profileIndex = used - 1 To 1 Step -1
                swapIndex = Int(Rnd * (profileIndex + 1))
                swapValue = grassVariant(cx(profileIndex), cy(profileIndex))
                grassVariant(cx(profileIndex), cy(profileIndex)) = grassVariant(cx(swapIndex), cy(swapIndex))
                grassVariant(cx(swapIndex), cy(swapIndex)) = swapValue
            Next
        End If
    Loop
End Sub

Function DispatchArea% (px As Long, py As Long)
    DispatchArea% = (px >= DISP_X - 6 And px <= DISP_X + 2 * (DISP_W + DISP_GAP) + DISP_W + 5 And py >= DISP_Y - 42 And py <= DISP_Y + 59)
End Function

Sub SetDispatch (idx As Integer, level As Integer)
    If level < 0 Then level = 0
    If level > 100 Then level = 100
    If dispatchPct(idx) <> level Then
        dispatchPct(idx) = level
        forecastDirty = -1
    End If
End Sub

Sub DispatchKey (keyCode As Long)
    Select Case keyCode
        Case 65, 97: SetDispatch 0, dispatchPct(0) + 10
        Case 90, 122: SetDispatch 0, dispatchPct(0) - 10
        Case 83, 115: SetDispatch 1, dispatchPct(1) + 10
        Case 88, 120: SetDispatch 1, dispatchPct(1) - 10
        Case 68, 100: SetDispatch 2, dispatchPct(2) + 10
        Case 67, 99: SetDispatch 2, dispatchPct(2) - 10
    End Select
End Sub

Sub DispatchClick (px As Long, py As Long)
    Dim idx As Integer, bx As Long, level As Integer
    If py < DISP_Y Or py > DISP_Y + DISP_H - 1 Then Exit Sub
    For idx = 0 To 2
        bx = DISP_X + idx * (DISP_W + DISP_GAP)
        If px >= bx And px < bx + DISP_W Then
            level = Int((px - bx) / 10# + .5) * 10
            SetDispatch idx, level
            Exit Sub
        End If
    Next
End Sub



Sub DrawDispatch
    Dim idx As Integer, bx As Long, markerX As Long
    Dim barColor As _Unsigned Long
    Dim labelText As String
    _Blend
    Line (DISP_X - 6, DISP_Y - 42)-(DISP_X + 2 * (DISP_W + DISP_GAP) + DISP_W + 5, DISP_Y + 59), _RGBA32(0, 0, 0, DISP_BG_ALPHA), BF
    Color _RGB32(255, 255, 255)
    _PrintMode _KeepBackground
    labelText = "REDISPATCH - CLICK TO ADJUST"
    _PrintString (DISP_X + (3 * DISP_W + 2 * DISP_GAP - _PrintWidth(labelText)) \ 2, DISP_Y - 38), labelText
    _PrintMode _FillBackground
    For idx = 0 To 2
        bx = DISP_X + idx * (DISP_W + DISP_GAP)
        Select Case idx
            Case 0: barColor = _RGBA32(200, 200, 200, DISP_BAR_ALPHA)
            Case 1: barColor = _RGBA32(243, 196, 64, DISP_BAR_ALPHA)
            Case 2: barColor = _RGBA32(107, 194, 227, DISP_BAR_ALPHA)
        End Select
        markerX = bx + Int((DISP_W - 1) * dispatchPct(idx) / 100# + .5)
        If dispatchPct(idx) > 0 Then
            Line (bx, DISP_Y)-(markerX, DISP_Y + DISP_H - 1), barColor, BF
        End If
        Line (bx, DISP_Y)-(bx + DISP_W - 1, DISP_Y + DISP_H - 1), _RGB32(255, 255, 255), B
        Line (markerX - 1, DISP_Y - 2)-(markerX + 1, DISP_Y + DISP_H + 1), _RGB32(255, 255, 255), BF
        DrawDispatchIcon idx, bx + 50, DISP_Y + 40
        Color _RGB32(255, 255, 255)
        _PrintMode _KeepBackground
        labelText = LTrim$(Str$(dispatchPct(idx))) + "%"
        _PrintString (bx + (DISP_W - _PrintWidth(labelText)) \ 2, DISP_Y - 18), labelText
        _PrintMode _FillBackground
    Next
End Sub


Sub DrawDispatchIcon (idx As Integer, cx As Long, cy As Long)
    Dim ink As _Unsigned Long
    Select Case idx
        Case 0
            ink = _RGB32(200, 200, 200)
            Line (cx - 13, cy - 2)-(cx + 13, cy + 12), ink, B
            Line (cx - 9, cy - 13)-(cx - 4, cy - 2), ink, BF
            Line (cx + 2, cy + 3)-(cx + 9, cy + 8), ink, BF
        Case 1
            ink = _RGB32(243, 196, 64)
            Line (cx - 13, cy - 10)-(cx + 13, cy + 6), ink, B
            Line (cx, cy - 10)-(cx, cy + 6), ink
            Line (cx - 13, cy - 2)-(cx + 13, cy - 2), ink
            Line (cx, cy + 6)-(cx, cy + 12), ink
            Line (cx - 7, cy + 12)-(cx + 7, cy + 12), ink
        Case 2
            ink = _RGB32(107, 194, 227)
            Line (cx, cy - 3)-(cx, cy + 13), ink
            Line (cx, cy - 3)-(cx, cy - 15), ink
            Line (cx, cy - 3)-(cx - 11, cy + 4), ink
            Line (cx, cy - 3)-(cx + 11, cy + 4), ink
            Circle (cx, cy - 3), 2, ink
    End Select
End Sub

Sub DrawPanel
    Dim terrainName As String
    Line (960, 0)-(1279, 719), _RGB32(39, 49, 57), BF
    Color _RGB32(107, 194, 227), _RGB32(39, 49, 57)
    If messageTitle = "WARNING!" Then Color _RGB32(255, 180, 80), _RGB32(39, 49, 57)
    _PrintString (980, 20), messageTitle
    _PrintString (980, 44), messageBody
    Color _RGB32(230, 235, 239), _RGB32(39, 49, 57)
    Line (974, 64)-(1260, 86), _RGB32(255, 255, 255), B
    _PrintString (980, 68), "Day" + Str$(simTick \ 24 + 1) + " H" + Str$(simTick Mod 24) + " [SPACE]"
    _PrintString (980, 90), "Tol:" + Str$(balanceTolerance / 1000) + "MW dt:" + LTrim$(Str$(secondsPerHour)) + "s"
    If coins < 0 Then Color _RGB32(255, 130, 130), _RGB32(39, 49, 57)
    _PrintString (980, 120), "Budget:" + Str$(Int(Abs(coins) + .5) * Sgn(coins)) + " coins"
    Color _RGB32(230, 235, 239), _RGB32(39, 49, 57)
    _PrintString (980, 150), "Generation:" + Str$(CLng(totalGeneration)) + " kW"
    _PrintString (980, 180), "Demand:" + Str$(CLng(hourlyDemand)) + " kW"
    If Abs(totalGeneration - hourlyDemand) <= balanceTolerance Then
        Color _RGB32(105, 215, 153), _RGB32(39, 49, 57)
    Else
        Color _RGB32(255, 130, 130), _RGB32(39, 49, 57)
    End If
    _PrintString (980, 210), "Balance:" + Str$(CLng(totalGeneration - hourlyDemand)) + " kW"
    Color _RGB32(105, 215, 153), _RGB32(39, 49, 57)
    _PrintString (980, 234), "Green hours: " + GreenScore$
    Color _RGB32(230, 235, 239), _RGB32(39, 49, 57)
    _PrintString (980, 260), "CONSTRUCTION"
    ButtonBox 980, 290, 1260, 326, "Solar PV " + LTrim$(Str$(solarCost)) + "c / " + LTrim$(Str$(solarPower)) + "kW", buildMode = 1
    ButtonBox 980, 334, 1260, 370, "Wind farm " + LTrim$(Str$(windCost)) + "c / " + LTrim$(Str$(windPower)) + "kW", buildMode = 2
    ButtonBox 980, 378, 1260, 414, "Gas " + LTrim$(Str$(gasCost)) + "c / " + LTrim$(Str$(gasPower)) + "kW", buildMode = 3
    ButtonBox 980, 422, 1260, 458, "BESS " + LTrim$(Str$(batteryCost)) + "c / " + LTrim$(Str$(batteryPower)) + "kW" + "/" + LTrim$(Str$(batteryCapacity)) + "kWh", buildMode = 4
    ButtonBox 980, 466, 1260, 502, "Factory " + LTrim$(Str$(factoryCost)) + "c / " + LTrim$(Str$(factoryDemand)) + "kW", buildMode = 5
    Color _RGB32(230, 235, 239), _RGB32(39, 49, 57)
    ButtonBox 980, 510, 1260, 546, "POWER LINES -" + Str$(lineCost) + " coins", lineMode
    Color _RGB32(230, 235, 239), _RGB32(39, 49, 57)
    Line (980, 555)-(991, 566), _RGB32(230, 235, 239), B
    Line (1120, 555)-(1131, 566), _RGB32(230, 235, 239), B
    If bessChargeStart = 10 Then Line (982, 557)-(989, 564), _RGB32(105, 215, 153), BF
    If bessChargeStart = 2 Then Line (1122, 557)-(1129, 564), _RGB32(105, 215, 153), BF
    _PrintString (995, 553), "BESS 10am/6pm"
    _PrintString (1135, 553), "BESS 2am/6pm"
    ButtonBox 980, 580, 1110, 620, "MAP", viewMode = 0
    ButtonBox 1120, 580, 1260, 620, "REPORT", viewMode = 2
    ButtonBox 980, 635, 1260, 675, "NEW GAME [R]", 0
    Color _RGB32(200, 210, 218), _RGB32(39, 49, 57)

End Sub

Sub ButtonBox (x1 As Integer, y1 As Integer, x2 As Integer, y2 As Integer, s As String, active As Integer)
    Dim c As _Unsigned Long, hover As Integer
    ' Only sidebar buttons respond to the mouse; SCADA nodes are static.
    hover = (x1 >= MW And mx >= x1 And mx <= x2 And my >= y1 And my <= y2)
    c = _RGB32(62, 76, 86)
    If active Then c = _RGB32(48, 112, 86)
    If hover Then
        If active Then
            c = _RGB32(65, 145, 110)
        Else
            c = _RGB32(90, 108, 120)
        End If
        If pressed Then
            If active Then
                c = _RGB32(38, 90, 68)
            Else
                c = _RGB32(48, 60, 69)
            End If
        End If
    End If
    If y1 = 510 And x1 = 980 Then
        c = _RGB32(_Red32(c) * 1.1, _Green32(c) * 1.1, _Blue32(c) * 1.1)
    End If
    Line (x1, y1)-(x2, y2), c, BF
    If hover Then Line (x1, y1)-(x2, y2), _RGB32(175, 195, 205), B
    Color _RGB32(240, 245, 248), c
    _PrintString ((x1 + x2 - Len(s) * 8) \ 2, (y1 + y2 - 16) \ 2), s
End Sub

Sub DrawChart
    PlotHistory 0, 490, 959, 699, 1, 24
End Sub

Function GreenScore$
    Dim scoreText As String
    If simTick = 0 Then
        GreenScore$ = "--% (0/0)"
    Else
        scoreText = LTrim$(Str$(Int(1000# * greenHours / simTick + .5)))
        If Len(scoreText) = 1 Then scoreText = "0" + scoreText
        GreenScore$ = Left$(scoreText, Len(scoreText) - 1) + "." + Right$(scoreText, 1) + "% (" + LTrim$(Str$(greenHours)) + "/" + LTrim$(Str$(simTick)) + ")"
    End If
End Function

Sub DrawReport
    Dim i As Long, xx As Long, yy As Long, c As _Unsigned Long
    PlotDailyReport 0, 0, 479, 250, 1
    PlotDailyReport 480, 0, 959, 250, 2
    PlotDailyReport 0, 252, 479, 502, 3
    PlotDailyReport 480, 252, 959, 502, 4
    Color _RGB32(230, 235, 239), _RGB32(20, 27, 32)
    _PrintString (16, 510), "GREEN HOURS - " + GreenScore$ + " | days left to right, hours top to bottom"
    For i = 0 To GAME_HOURS - 1
        xx = 20 + (i \ 24) * 30: yy = 534 + (i Mod 24) * 6
        c = _RGB32(55, 65, 72)
        If i < simTick Then
            c = _RGB32(180, 65, 65)
            If histGreen(i) Then c = _RGB32(65, 175, 105)
        End If
        Line (xx, yy)-(xx + 26, yy + 4), c, BF
    Next
End Sub

Sub PlotDailyReport (x1 As Integer, y1 As Integer, x2 As Integer, y2 As Integer, kind As Integer)
    Dim daily(0 To GAME_HOURS \ 24 - 1, 1 To 2) As Double
    Dim i As Long, d As Long, j As Integer, seriesCount As Integer, dayCount As Long
    Dim lo As Double, hi As Double, v As Double, xx As Long, yy As Long, px As Long, py As Long, plotLeft As Long
    Dim c As _Unsigned Long, heading As String
    Select Case kind
        Case 1: heading = "Demand (white) / Gen (green) [GWh]": seriesCount = 2
        Case 2: heading = "Daily net balance [GWh]": seriesCount = 1
        Case 3: heading = "Daily closing budget [coins]": seriesCount = 1
        Case 4: heading = "Income (green) / Cost (red) [coins]": seriesCount = 2
    End Select
    dayCount = (simTick + 23) \ 24
    For i = 0 To simTick - 1
        d = i \ 24
        For j = 1 To seriesCount
            v = HistoryValue#(kind, j, i)
            If kind <= 2 Then v = v / 1000000#
            If kind = 3 Then daily(d, j) = v Else daily(d, j) = daily(d, j) + v
        Next
    Next
    lo = 0: hi = 0
    For j = 1 To seriesCount
        For d = 0 To dayCount - 1
            v = daily(d, j)
            If v < lo Then lo = v
            If v > hi Then hi = v
        Next
    Next
    If hi = lo Then
        If kind <= 2 Then hi = lo + .01 Else hi = lo + 1
    End If
    Line (x1, y1)-(x2, y2), _RGB32(27, 37, 44), BF
    Color _RGB32(220, 230, 235), _RGB32(27, 37, 44)
    _PrintString (x1 + 8, y1 + 8), heading
    If simTick Mod 24 <> 0 Then _PrintString (x1 + 8, y1 + 25), "Current day partial"
    plotLeft = x1 + 76
    If kind <= 2 Then
        _PrintString (x1 + 8, y1 + 46), LTrim$(Str$(Int(hi * 1000 + .5) / 1000#))
        If lo <> 0 Then _PrintString (x1 + 8, y2 - 24), LTrim$(Str$(Int(lo * 1000 + .5) / 1000#))
    Else
        _PrintString (x1 + 8, y1 + 46), LTrim$(Str$(CLng(hi)))
        If lo <> 0 Then _PrintString (x1 + 8, y2 - 24), LTrim$(Str$(CLng(lo)))
    End If
    yy = y2 - 24 - (0 - lo) / (hi - lo) * (y2 - y1 - 70)
    Line (plotLeft, yy)-(x2 - 10, yy), _RGB32(125, 140, 150)
    For d = 0 To GAME_HOURS \ 24 - 1
        If d = 0 Or (d + 1) Mod 5 = 0 Then
            xx = plotLeft + d * (x2 - 10 - plotLeft) / (GAME_HOURS \ 24 - 1)
            _PrintString (xx - 8, y2 - 18), LTrim$(Str$(d + 1))
        End If
    Next
    For j = 1 To seriesCount
        c = _RGB32(220, 230, 235)
        If kind = 1 And j = 2 Then c = _RGB32(105, 215, 153)
        If kind = 4 Then
            c = _RGB32(105, 215, 153)
            If j = 2 Then c = _RGB32(220, 100, 90)
        End If
        For d = 0 To dayCount - 1
            xx = plotLeft + d * (x2 - 10 - plotLeft) / (GAME_HOURS \ 24 - 1)
            yy = y2 - 24 - (daily(d, j) - lo) / (hi - lo) * (y2 - y1 - 70)
            If d > 0 Then Line (px, py)-(xx, yy), c
            Circle (xx, yy), 2, c
            px = xx: py = yy
        Next
    Next
End Sub

Sub PlotHistory (x1 As Integer, y1 As Integer, x2 As Integer, y2 As Integer, kind As Integer, windowHours As Long)
    Dim i As Long, first As Long, j As Integer, seriesCount As Integer
    Dim lo As Double, hi As Double, v As Double, xx As Long, yy As Long, px As Long, py As Long
    Dim c As _Unsigned Long, heading As String
    Dim futureCount As Long, axisHours As Long, lastPoint As Long, f As Long, plotLeft As Long
    Dim chartNightAlpha As Integer, shadeLeft As Long, shadeRight As Long
    Line (x1, y1)-(x2, y2), _RGB32(27, 37, 44), BF
    Color _RGB32(220, 230, 235), _RGB32(27, 37, 44)
    Select Case kind
        Case 1: heading = "Demand (white) / Gen (green) kW": seriesCount = 2
        Case 2: heading = "Balance kW / tolerance": seriesCount = 1
        Case 3: heading = "Budget coins": seriesCount = 1
        Case 4: heading = "Income (green) / Cost (red) coins": seriesCount = 2
    End Select
    If kind = 1 And windowHours = 24 Then
        _PrintString (x1 + 8, y1 + 8), "Demand (white) / "
        Color _RGB32(105, 215, 153), _RGB32(27, 37, 44)
        _PrintString (x1 + 8 + _PrintWidth("Demand (white) / "), y1 + 8), "Gen (green)"
        Color _RGB32(220, 230, 235), _RGB32(27, 37, 44)
        _PrintString (x1 + 8 + _PrintWidth("Demand (white) / Gen (green)"), y1 + 8), " kW"
    Else
        _PrintString (x1 + 8, y1 + 8), heading
    End If
    futureCount = 0
    If kind = 1 And windowHours = 24 Then
        futureCount = FORECAST_HOURS
        If simTick + futureCount > GAME_HOURS Then futureCount = GAME_HOURS - simTick
    End If
    first = simTick - windowHours: If first < 0 Then first = 0
    axisHours = windowHours + futureCount
    lastPoint = simTick + futureCount - 1
    plotLeft = x1 + 52
    If futureCount > 0 Then _PrintString (x2 - 200, y1 + 8), "Weather +" + LTrim$(Str$(FORECAST_HOURS)) + "h"
    If futureCount > 0 Then
        Color _RGB32(243, 196, 64), _RGB32(27, 37, 44)
        _PrintString (x2 - 340, y1 + 25), "Solar 0-1000 W/m2"
        Color _RGB32(107, 194, 227), _RGB32(27, 37, 44)
        _PrintString (x2 - 175, y1 + 25), "Wind 0-20 m/s"
        Color _RGB32(220, 230, 235), _RGB32(27, 37, 44)
    End If
    lo = 0: hi = 1
    If kind = 2 Then lo = -balanceTolerance: hi = balanceTolerance
    For j = 1 To seriesCount
        For i = first To simTick - 1
            v = HistoryValue#(kind, j, i)
            If v < lo Then lo = v
            If v > hi Then hi = v
        Next
        For f = 0 To futureCount - 1
            If j = 1 Then v = forecastDemand(f) Else v = forecastGen(f)
            If v > hi Then hi = v
        Next
    Next
    _PrintString (x1 + 8, y1 + 28), LTrim$(Str$(CLng(hi)))
    If windowHours = 24 Or lo <> 0 Then _PrintString (x1 + 8, y2 - 18), LTrim$(Str$(CLng(lo)))
    If kind = 2 Then
        yy = y2 - 24 - (balanceTolerance - lo) / (hi - lo) * (y2 - y1 - 70)
        py = y2 - 24 - (-balanceTolerance - lo) / (hi - lo) * (y2 - y1 - 70)
        Line (x1 + 10, yy)-(x2 - 10, py), _RGB32(35, 65, 48), BF
    End If
    If windowHours <> 24 Then
        yy = y2 - 24 - (0 - lo) / (hi - lo) * (y2 - y1 - 70)
        Line (plotLeft, yy)-(x2 - 10, yy), _RGB32(125, 140, 150)
    End If
    If kind = 1 And windowHours = 24 Then
        For i = first To first + axisHours - 2
            Select Case i Mod 24
                Case 0 To 4, 22 To 23: chartNightAlpha = 128
                Case 5, 21: chartNightAlpha = 64
                Case Else: chartNightAlpha = 0
            End Select
            If chartNightAlpha > 0 Then
                shadeLeft = plotLeft + (i - first) * (x2 - 10 - plotLeft) / (axisHours - 1)
                shadeRight = plotLeft + (i + 1 - first) * (x2 - 10 - plotLeft) / (axisHours - 1) - 1
                _Blend
                Line (shadeLeft, y1 + 46)-(shadeRight, y2 - 24), _RGBA32(0, 0, 0, chartNightAlpha), BF
            End If
        Next
    End If
    If windowHours = 24 Then
    For i = first To lastPoint
        If i Mod 4 = 0 Then
            xx = plotLeft + (i - first) * (x2 - 10 - plotLeft) / (axisHours - 1)
            If i Mod 24 = 0 Then
                Line (xx, y1 + 46)-(xx, y2 - 24), _RGB32(125, 140, 150)
            ElseIf windowHours = 24 Then
                Line (xx, y1 + 46)-(xx, y2 - 24), _RGB32(65, 80, 90), , &HCCCC
            End If
            If windowHours = 24 Then _PrintString (xx - 8, y2 - 18), Right$("0" + LTrim$(Str$(i Mod 24)), 2)
        End If
    Next
    End If
    For j = 1 To seriesCount
        c = _RGB32(220, 230, 235)
        If kind = 1 And j = 2 Then c = _RGB32(105, 215, 153)
        If kind = 4 Then
            c = _RGB32(105, 215, 153)
            If j = 2 Then c = _RGB32(220, 100, 90)
        End If
        For i = first To simTick - 1
            v = HistoryValue#(kind, j, i)
            xx = plotLeft + (i - first) * (x2 - 10 - plotLeft) / (axisHours - 1)
            yy = y2 - 24 - (v - lo) / (hi - lo) * (y2 - y1 - 70)
            If i > first Then Line (px, py)-(xx, yy), c Else PSet (xx, yy), c
            px = xx: py = yy
        Next
        For f = 0 To futureCount - 1
            i = simTick + f
            If j = 1 Then v = forecastDemand(f) Else v = forecastGen(f)
            xx = plotLeft + (i - first) * (x2 - 10 - plotLeft) / (axisHours - 1)
            yy = y2 - 24 - (v - lo) / (hi - lo) * (y2 - y1 - 70)
            If f > 0 Or simTick > first Then Line (px, py)-(xx, yy), c, , &HCCCC Else PSet (xx, yy), c
            px = xx: py = yy
        Next
    Next
    If futureCount > 0 Then
        For j = 1 To 2
            If j = 1 Then c = _RGB32(243, 196, 64) Else c = _RGB32(107, 194, 227)
            For f = 0 To futureCount - 1
                i = simTick + f
                If j = 1 Then v = forecastIrradiance(f) / 1000# Else v = forecastWindSpeed(f) / 20#
                xx = plotLeft + (i - first) * (x2 - 10 - plotLeft) / (axisHours - 1)
                yy = y2 - 24 - v * (y2 - y1 - 70)
                If f > 0 Then Line (px, py)-(xx, yy), c, , &HCCCC Else PSet (xx, yy), c
                px = xx: py = yy
            Next
        Next
    End If
    If kind = 1 And windowHours = 24 Then
        If simTick < GAME_HOURS Then
            xx = plotLeft + (simTick - first) * (x2 - 10 - plotLeft) / (axisHours - 1)
        Else
            xx = x2 - 10
        End If
        Line (xx - 1, y1 + 46)-(xx + 1, y2 - 24), _RGB32(255, 220, 0), BF
    End If
End Sub

Function HistoryValue# (kind As Integer, j As Integer, i As Long)
    Select Case kind
        Case 1
            If j = 1 Then HistoryValue# = histDemand(i) Else HistoryValue# = histGeneration(i)
        Case 2: HistoryValue# = histBalance(i)
        Case 3: HistoryValue# = histCoins(i)
        Case 4
            If j = 1 Then HistoryValue# = histIncome(i) Else HistoryValue# = histCost(i)
    End Select
End Function

Sub ToggleSimulation
    If simTick >= GAME_HOURS Then Exit Sub
    If viewMode = 2 Then viewMode = 0: simRunning = 0
    If simRunning Then
        simRunning = 0
        messageTitle = "INFO": messageBody = "Simulation paused"
    Else
        simRunning = -1
        messageTitle = "INFO": messageBody = "Simulation running"
    End If
    lastClock = Timer
End Sub

Sub IsoScrollGeometry (bx As Long, by As Long, bw As Long, bh As Long, minPX As Double, maxPX As Double, maxPY As Double)
    Dim rw As Long, rh As Long, spanX As Double, spanY As Double
    rw = NX: rh = NY
    If viewRot Mod 2 Then rw = NY: rh = NX
    minPX = -rh * 32 * zoom: maxPX = rw * 32 * zoom
    maxPY = (rw + rh) * 16 * zoom
    spanX = maxPX - minPX: spanY = maxPY
    bw = MW * MW / (spanX + MW)
    bh = (VY * TS) ^ 2 / (spanY + VY * TS)
    bx = (MW - bw) * (MW / 2 - ox - minPX) / spanX
    by = (VY * TS - bh) * (VY * TS / 2 - oy) / spanY
    If bx < 0 Then bx = 0
    If bx > MW - bw Then bx = MW - bw
    If by < 0 Then by = 0
    If by > VY * TS - bh Then by = VY * TS - bh
End Sub

Sub HandleScrollbars (wasPressed As Integer)
    Dim bx As Long, by As Long, bw As Long, bh As Long, scrollPos As Long
    Dim minPX As Double, maxPX As Double, maxPY As Double
    If viewMode <> 0 Or Not pressed Then
        scrollDrag = 0
        Exit Sub
    End If
    IsoScrollGeometry bx, by, bw, bh, minPX, maxPX, maxPY
    If Not wasPressed Then
        If mx >= 0 And mx < MW And my >= VY * TS And my < VY * TS + 10 Then
            scrollDrag = 1
            If mx >= bx And mx < bx + bw Then scrollOffset = mx - bx Else scrollOffset = bw \ 2
        ElseIf mx >= MW And mx < MW + 10 And my >= 0 And my < VY * TS Then
            scrollDrag = 2
            If my >= by And my < by + bh Then scrollOffset = my - by Else scrollOffset = bh \ 2
        End If
    End If
    Select Case scrollDrag
        Case 1
            scrollPos = mx - scrollOffset
            If scrollPos < 0 Then scrollPos = 0
            If scrollPos > MW - bw Then scrollPos = MW - bw
            ox = MW / 2 - minPX - scrollPos * (maxPX - minPX) / (MW - bw)
        Case 2
            scrollPos = my - scrollOffset
            If scrollPos < 0 Then scrollPos = 0
            If scrollPos > VY * TS - bh Then scrollPos = VY * TS - bh
            oy = VY * TS / 2 - scrollPos * maxPY / (VY * TS - bh)
    End Select
End Sub

Sub DrawScrollbars
    Dim bx As Long, by As Long, bw As Long, bh As Long
    Dim minPX As Double, maxPX As Double, maxPY As Double
    IsoScrollGeometry bx, by, bw, bh, minPX, maxPX, maxPY
    Line (0, 480)-(959, 489), _RGB32(42, 53, 61), BF
    Line (960, 0)-(969, 479), _RGB32(42, 53, 61), BF
    Line (bx, 481)-(bx + bw - 1, 488), _RGB32(143, 166, 178), BF
    Line (961, by)-(968, by + bh - 1), _RGB32(143, 166, 178), BF
End Sub

Sub DrawFooter
    Dim info As String
    Line (0, 700)-(1279, 719), _RGB32(17, 23, 28), BF
    Color _RGB32(205, 216, 224), _RGB32(17, 23, 28)
    info = "ARROWS: move | Q/E: rotate | LMB: build | RMB: bulldoze | SPACE: pause | +/-: speed | H: help | GAS a/z | PV s/x | FW d/c | music volume: []"
    _PrintString (8, 702), info
End Sub


Function IsBus% (x As Integer, y As Integer)
    IsBus% = (x = busX And y >= busY And y < busY + BUS_LENGTH)
End Function

Sub LinkDirection (d As Integer, dx As Integer, dy As Integer)
    Select Case d
        Case 0: dx = 1: dy = 0
        Case 1: dx = 1: dy = 1
        Case 2: dx = 0: dy = 1
        Case 3: dx = -1: dy = 1
    End Select
End Sub

Sub BuildEdge (x As Integer, y As Integer, d As Integer)
    Dim dx As Integer, dy As Integer, ax As Integer, ay As Integer
    Dim edgeCost As Long
    LinkDirection d, dx, dy
    ax = x + dx: ay = y + dy
    If x < 0 Or x >= NX Or y < 0 Or y >= NY Then Exit Sub
    If ax < 0 Or ax >= NX Or ay < 0 Or ay >= NY Then Exit Sub
    If terrain(x, y) = 1 Or terrain(ax, ay) = 1 Then Exit Sub
    If terrain(x, y) = 3 And terrain(ax, ay) = 3 Then Exit Sub
    edgeCost = lineCost
    If terrain(x, y) = 2 Or terrain(ax, ay) = 2 Then edgeCost = lineCost * farmCostMultiplier
    If links(x, y, d) = 0 Then
        links(x, y, d) = 1
        coins = coins - edgeCost
        pendingCost = pendingCost + edgeCost
    End If
End Sub

Sub AddConnector (x As Integer, y As Integer)
    Dim d As Integer, dx As Integer, dy As Integer
    Dim ax As Integer, ay As Integer
    If terrain(x, y) = 1 Then
        messageTitle = "WARNING!": messageBody = "Construction prohibited"
        Exit Sub
    End If
    If terrain(x, y) = 3 Then
        messageTitle = "WARNING!": messageBody = "City: auto connection"
        Exit Sub
    End If
    If energized(x, y) Then
        ' Select any powered network node as the new construction anchor.
        ' Do not build an edge between two existing powered nodes.
        anchorX = x: anchorY = y
    ElseIf anchorX < 0 Then
        messageTitle = "WARNING!": messageBody = "Start at powered network"
        Exit Sub
    Else
        If Not energized(anchorX, anchorY) Then
            anchorX = -1: anchorY = -1
            messageTitle = "WARNING!": messageBody = "Node not energized"
            Exit Sub
        End If
        If Abs(x - anchorX) > 1 Or Abs(y - anchorY) > 1 Then
            messageTitle = "WARNING!": messageBody = "Select adjacent tile"
            Exit Sub
        End If
        For d = 0 To 3
            LinkDirection d, dx, dy
            If x = anchorX + dx And y = anchorY + dy Then BuildEdge anchorX, anchorY, d
            If anchorX = x + dx And anchorY = y + dy Then BuildEdge x, y, d
        Next
    End If
    UpdateCityDemand
    If Not energized(x, y) Then
        messageTitle = "WARNING!": messageBody = "No grid connection"
        Exit Sub
    End If
    ' Automatically build an edge to each city sharing a side.
    If terrain(x, y) <> 3 Then
        For d = 0 To 2 Step 2
            LinkDirection d, dx, dy
            ax = x + dx: ay = y + dy
            If ax >= 0 And ax < NX And ay >= 0 And ay < NY Then
                If terrain(ax, ay) = 3 Then BuildEdge x, y, d
            End If
            ax = x - dx: ay = y - dy
            If ax >= 0 And ax < NX And ay >= 0 And ay < NY Then
                If terrain(ax, ay) = 3 Then BuildEdge ax, ay, d
            End If
        Next
    End If
    anchorX = x: anchorY = y
    UpdateCityDemand
    messageTitle = "INFO": messageBody = "Network node active"
End Sub

Sub RemoveConnector (x As Integer, y As Integer)
    Dim d As Integer, dx As Integer, dy As Integer, ax As Integer, ay As Integer
    If IsBus%(x, y) Then
        messageTitle = "WARNING!": messageBody = "Main bus protected"
        Exit Sub
    End If
    For d = 0 To 3
        links(x, y, d) = 0
        LinkDirection d, dx, dy
        ax = x - dx: ay = y - dy
        If ax >= 0 And ax < NX And ay >= 0 And ay < NY Then links(ax, ay, d) = 0
    Next
    UpdateCityDemand
End Sub

Sub UpdateCityDemand
    Dim x As Integer, y As Integer, d As Integer, dx As Integer, dy As Integer
    Dim ax As Integer, ay As Integer, v As Integer, side As Integer, validEdge As Integer
    Dim head As Long, tail As Long
    Dim qx(0 To NX * NY - 1) As Integer, qy(0 To NX * NY - 1) As Integer
    cityTotal = 0
    For v = 0 To 2: cityOnline(v) = 0: Next
    For y = 0 To NY - 1
        For x = 0 To NX - 1
            cityConnected(x, y) = 0: energized(x, y) = 0
        Next
    Next
    For y = busY To busY + BUS_LENGTH - 1
        energized(busX, y) = -1
        qx(tail) = busX: qy(tail) = y: tail = tail + 1
    Next
    Do While head < tail
        x = qx(head): y = qy(head): head = head + 1
        If terrain(x, y) = 3 Then
            cityConnected(x, y) = -1
            v = grassVariant(x, y)
            cityOnline(v) = cityOnline(v) + 1
            cityTotal = cityTotal + cityDemand(v)
        End If
        For d = 0 To 3
            LinkDirection d, dx, dy
            For side = -1 To 1 Step 2
                ax = x + side * dx: ay = y + side * dy
                If ax >= 0 And ax < NX And ay >= 0 And ay < NY Then
                    If energized(ax, ay) = 0 Then
                        validEdge = 0
                        If side = 1 Then
                            If links(x, y, d) Then validEdge = -1
                        Else
                            If links(ax, ay, d) Then validEdge = -1
                        End If
                        If terrain(x, y) = 3 And terrain(ax, ay) = 3 And (dx = 0 Or dy = 0) Then validEdge = -1
                        If validEdge Then
                            energized(ax, ay) = -1
                            qx(tail) = ax: qy(tail) = ay: tail = tail + 1
                        End If
                    End If
                End If
            Next
        Next
    Loop
    installedGeneration = 0
    For y = 0 To NY - 1
        For x = 0 To NX - 1
            If energized(x, y) Then
                Select Case building(x, y)
                    Case 1: installedGeneration = installedGeneration + solarPower
                    Case 2: installedGeneration = installedGeneration + windPower
                    Case 3: installedGeneration = installedGeneration + gasPower
                End Select
            End If
        Next
    Next
End Sub


' Asset loading procedures
'$Include:'assets_indexed_loader.bm'

'$Include:'start_menu.bm'


Sub BuildObject (x As Integer, y As Integer)
    Dim cost As Long
    Dim d As Integer, dx As Integer, dy As Integer, side As Integer
    Dim ax As Integer, ay As Integer, found As Integer
    Dim edgeX As Integer, edgeY As Integer, edgeD As Integer
    If buildMode < 1 Or buildMode > 5 Then Exit Sub
    If IsBus%(x, y) Then
        messageTitle = "WARNING!": messageBody = "Main bus protected"
        Exit Sub
    End If
    If terrain(x, y) <> 0 And terrain(x, y) <> 2 Then
        messageTitle = "WARNING!": messageBody = "Construction prohibited"
        Exit Sub
    End If
    If building(x, y) Then
        messageTitle = "WARNING!": messageBody = "Tile occupied"
        Exit Sub
    End If
    ' Find an energized adjacent network tile (same 8 directions as lines).
    found = 0
    For d = 0 To 3
        LinkDirection d, dx, dy
        For side = -1 To 1 Step 2
            ax = x + side * dx: ay = y + side * dy
            If ax >= 0 And ax < NX And ay >= 0 And ay < NY Then
                If energized(ax, ay) And terrain(ax, ay) <> 3 Then
                    If side = 1 Then
                        edgeX = x: edgeY = y
                    Else
                        edgeX = ax: edgeY = ay
                    End If
                    edgeD = d: found = -1
                    Exit For
                End If
            End If
        Next
        If found Then Exit For
    Next
    If Not found Then
        messageTitle = "WARNING!": messageBody = "Build next to live grid"
        Exit Sub
    End If
    ' Reuse an existing energized connection; otherwise build one.
    If Not energized(x, y) Then BuildEdge edgeX, edgeY, edgeD
    UpdateCityDemand
    If Not energized(x, y) Then
        messageTitle = "WARNING!": messageBody = "No grid connection"
        Exit Sub
    End If
    cost = objectCost(buildMode)
    If terrain(x, y) = 2 Then cost = cost * farmCostMultiplier
    coins = coins - cost
    pendingCost = pendingCost + cost
    building(x, y) = buildMode
    UpdateCityDemand
    animPhase(x, y) = Rnd
    messageTitle = "INFO": messageBody = "Building connected"
End Sub



' Called once at new game; never erase static arrays.
Sub ClearBessStorage
    Dim x As Integer, y As Integer
    For y = 0 To NY - 1
        For x = 0 To NX - 1
            bessSOC(x, y) = 0
        Next
    Next
End Sub

Sub ResetDailyAccounts
    osdDailyDue = 0: factoryDailyIncome = 0
    hourlyDemand = 0: bessGeneration = 0
End Sub

' Called exactly once per simulated hour by StepSimulation.
Sub SimulateHour (simHour As Integer)
    Dim x As Integer, y As Integer
    Dim chargeEnergy As Double, dischargeEnergy As Double
    Dim customerDemand As Double, consumerCount As Long
    Dim solarFactor As Double, windFactor As Double
    If simHour < 0 Or simHour > 23 Then Exit Sub
    hourlyDemand = 24# * cityTotal * cityProfile(simHour) * (1 + cityDemandVariation * (2 * Rnd - 1))
    customerDemand = hourlyDemand
    consumerCount = cityOnline(0) + cityOnline(1) + cityOnline(2)
    bessGeneration = 0: totalGeneration = 0
    If simHour = 0 Then dailySolar = .5 + .5 * Rnd
    solarFactor = 0
    If simHour >= 6 And simHour < 18 Then solarFactor = dailySolar * Sin((simHour + .5 - 6) * 3.14159265 / 12)
    solarFactor = solarFactor * (.85 + .15 * Sin(simTick * .53 + 2)) * (.9 + .2 * Rnd)
    If solarFactor > 1 Then solarFactor = 1
    windFactor = .5 + .25 * Sin(simTick * .31) + .15 * Sin(simTick * .73 + 1)
    windFactor = windFactor + .2 * (2 * Rnd - 1)
    If windFactor < 0 Then windFactor = 0
    If windFactor > 1 Then windFactor = 1
    For y = 0 To NY - 1
        For x = 0 To NX - 1
            If energized(x, y) Then
                Select Case building(x, y)
                    Case 1: totalGeneration = totalGeneration + solarPower * solarFactor * dispatchPct(1) / 100#
                    Case 2: totalGeneration = totalGeneration + windPower * windFactor * dispatchPct(2) / 100#
                    Case 3
                        totalGeneration = totalGeneration + gasPower * dispatchPct(0) / 100#
                        coins = coins - (gasPower / 1000#) * gasFuelRate * dispatchPct(0) / 100#
                        pendingCost = pendingCost + (gasPower / 1000#) * gasFuelRate * dispatchPct(0) / 100#
                    Case 4
                        If simHour >= bessChargeStart And simHour < bessChargeEnd Then
                            chargeEnergy = batteryPower
                            If chargeEnergy * (1 - bessLoss) > batteryCapacity - bessSOC(x, y) Then chargeEnergy = (batteryCapacity - bessSOC(x, y)) / (1 - bessLoss)
                            If chargeEnergy < 0 Then chargeEnergy = 0
                            bessSOC(x, y) = bessSOC(x, y) + chargeEnergy * (1 - bessLoss)
                            hourlyDemand = hourlyDemand + chargeEnergy
                        ElseIf simHour >= bessDischargeStart And simHour < bessDischargeEnd Then
                            dischargeEnergy = batteryPower
                            If dischargeEnergy > bessSOC(x, y) Then dischargeEnergy = bessSOC(x, y)
                            bessSOC(x, y) = bessSOC(x, y) - dischargeEnergy
                            bessGeneration = bessGeneration + dischargeEnergy
                        End If
                    Case 5
                        consumerCount = consumerCount + 1
                        If simHour >= factoryStart And simHour < factoryEnd Then
                            hourlyDemand = hourlyDemand + factoryDemand
                            customerDemand = customerDemand + factoryDemand
                            factoryDailyIncome = factoryDailyIncome + factoryHourlyIncome
                        End If
                End Select
            End If
        Next
    Next
    ' Prorate daily fixed fee by connected hours; BESS is internal storage.
    totalGeneration = totalGeneration + bessGeneration
    osdDailyDue = osdDailyDue + consumerCount * osdFixedRate / 24 + (customerDemand / 1000#) * osdVariableRate
End Sub

Function NetworkCapital#
    Dim x As Integer, y As Integer, d As Integer
    Dim dx As Integer, dy As Integer, ax As Integer, ay As Integer
    Dim capital As Double, edgePrice As Long
    For y = 0 To NY - 1
        For x = 0 To NX - 1
            For d = 0 To 3
                If links(x, y, d) Then
                    LinkDirection d, dx, dy
                    ax = x + dx: ay = y + dy
                    If ax >= 0 And ax < NX And ay >= 0 And ay < NY Then
                        edgePrice = lineCost
                        If terrain(x, y) = 2 Or terrain(ax, ay) = 2 Then edgePrice = edgePrice * farmCostMultiplier
                        capital = capital + edgePrice
                    End If
                End If
            Next
        Next
    Next
    NetworkCapital# = capital
End Function

Sub StepSimulation
    Dim hh As Integer, x As Integer, y As Integer
    Dim beforeDue As Double, incomeNow As Double, storageNow As Double
    Dim maintenanceNow As Double, marketBalance As Double, marketCash As Double, exportIncome As Double
    storageNow = 0
    If simTick >= GAME_HOURS Then Exit Sub
    hh = simTick Mod 24
    beforeDue = osdDailyDue + factoryDailyIncome
    SimulateHour hh
    ' Settle all hourly exchange, independently of Green Hours.
    marketBalance = (totalGeneration - hourlyDemand) / 1000#
    If marketBalance < 0 Then
        marketCash = marketBalance * importPrice(hh)
    Else
        marketCash = marketBalance * exportPrice(hh)
    End If
    coins = coins + marketCash
    exportIncome = 0
    If marketCash < 0 Then
        pendingCost = pendingCost - marketCash
    Else
        exportIncome = marketCash
    End If
    maintenanceNow = NetworkCapital# * networkMaintenanceRate / 24
    coins = coins - maintenanceNow
    pendingCost = pendingCost + maintenanceNow
    incomeNow = osdDailyDue + factoryDailyIncome - beforeDue + exportIncome
    If hh = 23 Then
        coins = coins + osdDailyDue + factoryDailyIncome
        osdDailyDue = 0: factoryDailyIncome = 0
    End If
    For y = 0 To NY - 1
        For x = 0 To NX - 1
            storageNow = storageNow + bessSOC(x, y)
        Next
    Next
    histDemand(simTick) = hourlyDemand
    histGeneration(simTick) = totalGeneration
    histBalance(simTick) = totalGeneration - hourlyDemand
    histCoins(simTick) = coins
    histIncome(simTick) = incomeNow
    histCost(simTick) = pendingCost
    histProfit(simTick) = incomeNow - pendingCost
    histBessSOC(simTick) = storageNow
    histGreen(simTick) = 0
    If Abs(histBalance(simTick)) <= balanceTolerance Then
        histGreen(simTick) = 1: greenHours = greenHours + 1
    End If
    pendingCost = 0
    simTick = simTick + 1
    If simTick = GAME_HOURS Then
        simRunning = 0: viewMode = 2
        messageTitle = "INFO": messageBody = "Simulation complete"
    End If
End Sub


' Read-only forecast: no RND, no accounting, no changes to real SOC.
Sub BuildForecast
    Dim x As Integer, y As Integer, hh As Integer, f As Integer
    Dim solarFactor As Double, solarAmp As Double, e As Double
    Dim windFactor As Double, weatherHour As Double, cloudFactor As Double
    For y = 0 To NY - 1
        For x = 0 To NX - 1
            forecastSOC(x, y) = bessSOC(x, y)
        Next
    Next
    For f = 0 To FORECAST_HOURS - 1
        hh = (simTick + f) Mod 24
        solarAmp = .75
        If simTick Mod 24 <> 0 And (simTick + f) \ 24 = simTick \ 24 Then solarAmp = dailySolar
        solarFactor = 0
        If hh >= 6 And hh < 18 Then solarFactor = solarAmp * Sin((hh + .5 - 6) * 3.14159265 / 12)
        ' Smooth synthetic weather, anchored to absolute simulation hour.
        weatherHour = simTick + f
        windFactor = .5 + .25 * Sin(weatherHour * .31) + .15 * Sin(weatherHour * .73 + 1)
        cloudFactor = .85 + .15 * Sin(weatherHour * .53 + 2)
        solarFactor = solarFactor * cloudFactor
        forecastIrradiance(f) = 1000# * solarFactor
        forecastWindSpeed(f) = 20# * windFactor
        forecastPV(f) = 0: forecastWind(f) = 0
        forecastDemand(f) = 24# * cityTotal * cityProfile(hh): forecastGen(f) = 0
        For y = 0 To NY - 1
            For x = 0 To NX - 1
                If energized(x, y) Then
                    Select Case building(x, y)
                        Case 1
                            forecastPV(f) = forecastPV(f) + solarPower * solarFactor * dispatchPct(1) / 100#
                            forecastGen(f) = forecastGen(f) + solarPower * solarFactor * dispatchPct(1) / 100#
                        Case 2
                            forecastWind(f) = forecastWind(f) + windPower * windFactor * dispatchPct(2) / 100#
                            forecastGen(f) = forecastGen(f) + windPower * windFactor * dispatchPct(2) / 100#
                        Case 3: forecastGen(f) = forecastGen(f) + gasPower * dispatchPct(0) / 100#
                        Case 4
                            If hh >= bessChargeStart And hh < bessChargeEnd Then
                                e = batteryPower
                                If e * (1 - bessLoss) > batteryCapacity - forecastSOC(x, y) Then e = (batteryCapacity - forecastSOC(x, y)) / (1 - bessLoss)
                                If e < 0 Then e = 0
                                forecastSOC(x, y) = forecastSOC(x, y) + e * (1 - bessLoss)
                                forecastDemand(f) = forecastDemand(f) + e
                            ElseIf hh >= bessDischargeStart And hh < bessDischargeEnd Then
                                e = batteryPower
                                If e > forecastSOC(x, y) Then e = forecastSOC(x, y)
                                forecastSOC(x, y) = forecastSOC(x, y) - e
                                forecastGen(f) = forecastGen(f) + e
                            End If
                        Case 5
                            If hh >= factoryStart And hh < factoryEnd Then forecastDemand(f) = forecastDemand(f) + factoryDemand
                    End Select
                End If
            Next
        Next
    Next
End Sub

'$Include:'help_screen.bm'

'$Include:'renderer_iso.bm'
