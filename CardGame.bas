$NoPrefix
Option Explicit
Option Base 1
Randomize Timer

'--------------------------------------------------------
'MAxaroth's VARIous Card game Konsole
'MAVARICK
'
'Begun Refactor for Version 1.0 on 260319
'--------------------------------------------------------

'Comment Text Character Storage Tray
'/*
'



'*/

'Set Game Resolution (Why are we grabbing the screen and then saying fuck it and using 480p anyway?)
Screen NewImage(DesktopWidth, DesktopHeight, 32)
Screen NewImage(640 / 2, 480 / 2, 32)
FullScreen


'set up global variables
Dim s, r
Dim s$, r$
Dim KeyOpt
Dim Shared DeckLeft
Dim Shared Chips
Dim Shared StarterChips
StarterChips = 100

'create chip file if it doesnt exist
If FileExists("Chips") = 0 Then
    Open "Chips" For Random As #1
    Put #1, 1, StarterChips
    Close #1
End If

'point of game reset
Resette:
Clear
Cls
Color RGB(255, 255, 255)
AutoDisplay
ReDim Shared GameDeck(54) As String
DeckLeft = 54

'load chips
Open "Chips" For Random As #1
Get #1, 1, Chips
Close #1

'Initialize Deck

'Create Suites
For s = 1 To 4
    Select Case s
        Case 1
            s$ = ""
        Case 2
            s$ = ""
        Case 3
            s$ = ""
        Case 4
            s$ = ""
    End Select

    'Create Ranks
    For r = 1 To 13
        Select Case r
            Case 1
                r$ = "A"
            Case 2 To 10
                r$ = Trim$(Str$(r))
            Case 11
                r$ = "J"
            Case 12
                r$ = "Q"
            Case 13
                r$ = "K"
        End Select

        'Assign Values to Array
        GameDeck(((s - 1) * 13) + r) = s$ + r$
    Next
Next
GameDeck(53) = "X"
GameDeck(54) = "X"

ChipPrint
Print "MAVARICK R_1.0"
Print "MAxaroth VARIous Card game Konsole"
Print "1.) Scoundrel"
Print "2.) HiLow"
Print "3.) Wish Solitaire"
Print "4.) Confluence (WIP)"

Do
    Limit 30
    KeyOpt = KeyHit
    If KeyOpt = -49 GoTo Scoundrel
    If KeyOpt = -50 GoTo hilow
    If KeyOpt = -51 GoTo wish
    If KeyOpt = -52 GoTo confluence
Loop

Scoundrel:
CardRemove 1
ShuffleDeck

'Define Necessary Variables
Dim Shared Health As Byte
Dim Shared FieldCard(4) As String
Dim Shared Weapon As String
Dim Shared LastFought As String
Dim Shared RunStatus As Byte
Dim Shared HealthStatus As Byte
Dim Shared WeaponToggle As Unsigned Bit
Dim Shared FieldRemaining
Dim Shared Damage
Dim i

'Set Default Values
Health = 20


KeyClear
Cls
'ÚÄÄÄ¿
'³   ³
'³   ³
'ÀÄÄÄÙ
Do
    Cls
    If FieldRemaining <= 1 Then ReplenishField
    ScoundrelDrawBoard
    ScoundrelAction
    Display
    If Health <= 0 GoTo Resette
    If DeckLeft = 0 And FieldRemaining = 0 And Health > 0 Then YouWin: GoTo Resette
    If KeyDown(27) GoTo Resette

    Limit 60
Loop

hilow:
Dim Shared Score
CardRemove 2
ShuffleDeck
Dim LastCard As String
Dim FieldCard As String
Dim ActionKey
Dim Choice

Do
    Cls
    ChipPrint

    'draw card
    If FieldCard = "" Then 'first draw
        FieldCard = DrawCard
    End If


    'draw board
    Print "HiLow (Ace Beats King)"
    Print
    Print "Score:" + Str$(Score)
    Print "ÚÄÄÄ¿ÚÄÄÄ¿ÚÄÄÄ¿"
    Print "³   ³³   ³³   ³"
    Print "³   ³³   ³³   ³"
    Print "ÀÄÄÄÙÀÄÄÄÙÀÄÄÄÙ"
    Print "Deck       Last"
    Print
    Print "1=Higher 2=Lower"

    'draw data
    Locate 5, 2: Print Trim$(Str$(DeckLeft))
    Locate 5, 7: Print ColorCard(FieldCard)
    Locate 5, 12: Print ColorCard(LastCard)

    ActionKey = KeyHit
    If ActionKey = -49 Then Choice = 1
    If ActionKey = -50 Then Choice = 2

    If ActionKey = 27 GoTo Resette


    If Choice = 1 Or Choice = 2 Then
        If CardValue(FieldCard) < CardValue(GameDeck(DeckLeft)) Then 'Hi Win
            If Choice = 1 Then
                Score = Score + 1
            Else
                Score = Score - 1
            End If
        End If
        If CardValue(FieldCard) > CardValue(GameDeck(DeckLeft)) Then 'low Win
            If Choice = 2 Then
                Score = Score + 1
            Else
                Score = Score - 1
            End If
        End If
        LastCard = FieldCard
        FieldCard = DrawCard
        Choice = 0
        Delay 0.25
    End If

    If DeckLeft = 0 Then
        Chips = Chips + Score
        SaveChips
        KeyClear
        Display
        If Score > 0 Then YouWin
        Delay 0.2
        GoTo Resette
    End If

    If KeyDown(112) Then Cls: DeckPrint: Display: KeyClear: Delay 2: Sleep
    Display
    Limit 60
Loop

wish:
CardRemove 3
ShuffleDeck
DeckPrint

Cls

Dim Shared WishFieldCard(8, 4) As String
Dim ii

Dim Sel1
Dim Sel2

Dim TopRow(8)

'distribute deck to field cards

For i = 1 To 8
    For ii = 1 To 4
        WishFieldCard(i, ii) = DrawCard
    Next
    TopRow(i) = 4
Next

Do
    Cls
    CENTERPRINT "Wish Solitaire"
    ChipPrint
    For i = 1 To 8
        For ii = 1 To 4
            If WishFieldCard(i, ii) <> "" Then

                Locate 1 + ii, ((i - 1) * 5) + 1
                Print "ÚÄÄÄ¿"
                Locate 1 + ii + 1, ((i - 1) * 5) + 1
                Print "³   ³"
                Locate 1 + ii + 2, ((i - 1) * 5) + 1
                Print "³   ³"
                Locate 1 + ii + 3, ((i - 1) * 5) + 1
                Print "ÀÄÄÄÙ"
                Locate 1 + ii + 1, ((i - 1) * 5) + 2
                Print ColorCard(WishFieldCard(i, ii))
                Color RGB(255, 255, 255)
            End If
        Next
    Next

    For i = 1 To 8
        If i = Sel1 Then Color RGB(127, 205, 205)
        Locate 9, 2 + ((i - 1) * 5)
        Print i
        Color RGB(255, 255, 255)
    Next
    If TopRow(1) + TopRow(2) + TopRow(3) + TopRow(4) + TopRow(5) + TopRow(6) + TopRow(7) + TopRow(8) = 0 Then Health = 32: KeyClear: Delay 0.2: YouWin: GoTo Resette


    ActionKey = KeyHit
    If ActionKey <> 0 And Sel1 = 0 Then
        If ActionKey < -48 And ActionKey > -57 Then
            Sel1 = Abs(ActionKey) - 48
            Delay 0.2
            ActionKey = 0
        End If
    End If

    If ActionKey <> 0 And Sel1 <> 0 Then
        If ActionKey < -48 And ActionKey > -57 Then
            Sel2 = Abs(ActionKey) - 48
            If TopRow(Sel1) > 0 And TopRow(Sel2) > 0 Then
                If KeyDown(32) Or CardValue(WishFieldCard(Sel1, TopRow(Sel1))) = CardValue(WishFieldCard(Sel2, TopRow(Sel2))) And Sel1 <> Sel2 Then
                    WishFieldCard(Sel1, TopRow(Sel1)) = ""
                    WishFieldCard(Sel2, TopRow(Sel2)) = ""
                    TopRow(Sel1) = TopRow(Sel1) - 1
                    TopRow(Sel2) = TopRow(Sel2) - 1
                    Sel1 = 0
                    Sel2 = 0
                    Delay 0.2
                End If
            End If
            If Sel1 <> 0 Then Sel1 = 0: Sel2 = 0
        End If
    End If

    If ActionKey = 27 GoTo Resette

    Display

    Limit 60
Loop

confluence:
CardRemove 4
ShuffleDeck
Dim AscLoopStatus
Dim DscLoopStatus
Dim AscPile(27) As String
Dim AscPileCount
Dim DscPile(27) As String
Dim DscPileCount
Dim TabPile(2, 52) As String
Dim TabPileCount(2)
Dim WastePile(52) As String
Dim WastePileCount
Dim ReserveCell(2) As String
Dim FirstChoice
Dim SecondChoice
Dim Tabbable
Dim WasteReset

'place jokers on target piles
AscPile(1) = "X"
DscPile(1) = "X"
AscPileCount = 1
DscPileCount = 1


Do
    Cls
    'print cards
    ChipPrint
    Print "Confluence (Unfinished)"
    Print "Res. Cells  Asc  Dsc "
    Print "ÚÄÄÄ¿ÚÄÄÄ¿ ÚÄÄÄ¿ÚÄÄÄ¿"
    Print "³   ³³   ³ ³   ³³   ³"
    Print "³   ³³   ³ ³   ³³   ³"
    Print "ÀÄÄÄÙÀÄÄÄÙ ÀÄÄÄÙÀÄÄÄÙ"
    Print "  1    2     3    4"
    Print "  5    6     7    8"
    Print "ÚÄÄÄ¿ÚÄÄÄ¿ ÚÄÄÄ¿ÚÄÄÄ¿"
    Print "³   ³³   ³ ³   ³³   ³"
    Print "³   ³³   ³ ³   ³³   ³"
    Print "ÀÄÄÄÙÀÄÄÄÙ ÀÄÄÄÙÀÄÄÄÙ"
    Print "Deck Waste Tableu Slots"

    'display if target piles have looped or completed
    If AscLoopStatus = 1 Then Locate 3, 16: Print ""
    If DscLoopStatus = 1 Then Locate 3, 21: Print ""
    If AscLoopStatus = 2 Then Locate 3, 16: Print ""
    If DscLoopStatus = 2 Then Locate 3, 21: Print ""
    If WasteReset = 0 Then Locate 12, 11: Print Chr$(30) 'idk why this wont display, dont wanna debug it rn
    'display selection
    Select Case FirstChoice
        Case 1 To 4
            Locate 7, 2 + (5 * (FirstChoice - 1)): Color RGB(33, 249, 244): Print FirstChoice
        Case 5 To 8
            Locate 8, 2 + (5 * (FirstChoice - 5)): Color RGB(33, 249, 244): Print FirstChoice

    End Select

    'deck display
    Locate 10, 2: Print ColorCard(GameDeck(DeckLeft))
    Color RGB(255, 255, 255)
    Locate 11, 2: Print Trim$(Str$(DeckLeft))

    'Waste
    If WastePileCount > 0 Then
        Locate 10, 7: Print ColorCard(WastePile(WastePileCount))
        Color RGB(255, 255, 255)
        Locate 11, 7: Print Trim$(Str$(WastePileCount))
    End If

    'target display
    Locate 4, 13: Print ColorCard(AscPile(AscPileCount))
    Locate 4, 13 + 5: Print ColorCard(DscPile(DscPileCount))
    Color RGB(255, 255, 255)
    Locate 5, 13: Print AscPileCount
    Locate 5, 13 + 5: Print DscPileCount

    'Reserve Display
    Locate 4, 2: Print ColorCard(ReserveCell(1))
    Locate 4, 2 + 5: Print ColorCard(ReserveCell(2))
    Color RGB(255, 255, 255)

    'tableu display
    If TabPileCount(1) > 0 Then
        Locate 10, 13: Print ColorCard(TabPile(1, TabPileCount(1)))
        Color RGB(255, 255, 255)
        Locate 11, 13: Print TabPileCount(1)
    End If

    If TabPileCount(2) > 0 Then
        Locate 10, 13 + 5: Print ColorCard(TabPile(2, TabPileCount(2)))
        Color RGB(255, 255, 255)
        Locate 11, 13 + 5: Print TabPileCount(2)
    End If

    'Action

    ActionKey = KeyHit
    If ActionKey < -48 And ActionKey > -57 Then
        If FirstChoice = 0 Then
            FirstChoice = Abs(ActionKey) - 48
            ActionKey = 0
        End If

        If FirstChoice <> 0 Then
            If ActionKey <> 0 Then
                SecondChoice = Abs(ActionKey) - 48
            End If
        End If
    End If

    If SecondChoice <> 0 Then
        Select Case FirstChoice
            Case 1, 2
                Select Case SecondChoice
                    Case 3
                    Case 4
                    Case 7, 8
                End Select
            Case 5
                Select Case SecondChoice
                    Case 1, 2
                        If ReserveCell(SecondChoice) = "" Then
                            ReserveCell(SecondChoice) = DrawCard
                        End If
                    Case 3
                    Case 4

                    Case 6
                        WastePileCount = WastePileCount + 1
                        WastePile(WastePileCount) = DrawCard
                    Case 7, 8

                        If TabPileCount(SecondChoice - 6) <> 0 Then
                            If CardValue(GameDeck(DeckLeft)) = CardValue(TabPile(SecondChoice - 6, TabPileCount(SecondChoice - 6))) + 1 Or CardValue(GameDeck(DeckLeft)) = CardValue(TabPile(SecondChoice - 6, TabPileCount(SecondChoice - 6))) - 1 Then Tabbable = 1
                            If CardValue(TabPile(SecondChoice - 6, TabPileCount(SecondChoice - 6))) = 14 And CardValue(GameDeck(DeckLeft)) = 2 Then Tabbable = 1
                            If CardValue(TabPile(SecondChoice - 6, TabPileCount(SecondChoice - 6))) = 2 And CardValue(GameDeck(DeckLeft)) = 14 Then Tabbable = 1
                        Else
                            Tabbable = 1
                        End If
                        If Tabbable = 1 Then
                            TabPileCount(SecondChoice - 6) = TabPileCount(SecondChoice - 6) + 1
                            TabPile(SecondChoice - 6, TabPileCount(SecondChoice - 6)) = DrawCard
                        End If
                End Select
            Case 6
                If WastePileCount > 0 Then
                    Select Case SecondChoice
                        Case 1, 2
                            If ReserveCell(SecondChoice) = "" Then
                                ReserveCell(SecondChoice) = WastePile(WastePileCount)
                                WastePile(WastePileCount) = ""
                                WastePileCount = WastePileCount - 1
                            End If
                        Case 3
                        Case 4


                        Case 7, 8
                            If TabPileCount(SecondChoice - 6) <> 0 Then
                                If CardValue(WastePile(WastePileCount)) = CardValue(TabPile(SecondChoice - 6, TabPileCount(SecondChoice - 6))) + 1 Or CardValue(WastePile(WastePileCount)) = CardValue(TabPile(SecondChoice - 6, TabPileCount(SecondChoice - 6))) - 1 Then Tabbable = 1
                                If CardValue(TabPile(SecondChoice - 6, TabPileCount(SecondChoice - 6))) = 14 And CardValue(WastePile(WastePileCount)) = 2 Then Tabbable = 1
                                If CardValue(TabPile(SecondChoice - 6, TabPileCount(SecondChoice - 6))) = 2 And CardValue(WastePile(WastePileCount)) = 14 Then Tabbable = 1
                            Else
                                Tabbable = 1
                            End If
                            If Tabbable = 1 Then
                                TabPileCount(SecondChoice - 6) = TabPileCount(SecondChoice - 6) + 1
                                TabPile(SecondChoice - 6, TabPileCount(SecondChoice - 6)) = WastePile(WastePileCount)
                                WastePile(WastePileCount) = ""
                                WastePileCount = WastePileCount - 1
                            End If

                    End Select
                End If
            Case 7, 8
                If TabPileCount(SecondChoice - 6) > 0 Then
                    Select Case SecondChoice
                        Case 1, 2
                        Case 3
                        Case 4
                        Case 7, 8

                    End Select
                End If
        End Select
        Tabbable = 0
        FirstChoice = 0
        SecondChoice = 0
    End If



    If KeyDown(112) Then Cls: DeckPrint: Display: KeyClear: Delay 0.2: Sleep
    Display
    Limit 60
Loop






Function DrawCard$
    DrawCard$ = GameDeck(DeckLeft)
    DeckLeft = DeckLeft - 1
    ResizeDeck
End Function

Function ColorCard$ (Card$)
    If InStr(Card$, "") <> 0 Or InStr(Card$, "") <> 0 Then Color _RGB(255, 0, 0) Else Color _RGB(89, 89, 89)
    ColorCard$ = Trim$(Card$)
End Function

'
Sub CardRemove (Game)
    Dim i, ii

    For i = 1 To 54
        'exit when done
        If GameDeck(i) = "" Then ResizeDeck: Exit Sub

        'Pull out
        Select Case Game
            Case 1
                If GameDeck(i) = "A" Then GameDeck(i) = ""
                If GameDeck(i) = "A" Then GameDeck(i) = ""
                If GameDeck(i) = "J" Then GameDeck(i) = ""
                If GameDeck(i) = "J" Then GameDeck(i) = ""
                If GameDeck(i) = "Q" Then GameDeck(i) = ""
                If GameDeck(i) = "Q" Then GameDeck(i) = ""
                If GameDeck(i) = "K" Then GameDeck(i) = ""
                If GameDeck(i) = "K" Then GameDeck(i) = ""
                If GameDeck(i) = "X" Then GameDeck(i) = ""
                If GameDeck(i) = "X" Then GameDeck(i) = ""

            Case 2
                If GameDeck(i) = "X" Then GameDeck(i) = ""
                If GameDeck(i) = "X" Then GameDeck(i) = ""

            Case 3
                If GameDeck(i) = "2" Then GameDeck(i) = ""
                If GameDeck(i) = "2" Then GameDeck(i) = ""
                If GameDeck(i) = "2" Then GameDeck(i) = ""
                If GameDeck(i) = "2" Then GameDeck(i) = ""
                If GameDeck(i) = "3" Then GameDeck(i) = ""
                If GameDeck(i) = "3" Then GameDeck(i) = ""
                If GameDeck(i) = "3" Then GameDeck(i) = ""
                If GameDeck(i) = "3" Then GameDeck(i) = ""
                If GameDeck(i) = "4" Then GameDeck(i) = ""
                If GameDeck(i) = "4" Then GameDeck(i) = ""
                If GameDeck(i) = "4" Then GameDeck(i) = ""
                If GameDeck(i) = "4" Then GameDeck(i) = ""
                If GameDeck(i) = "5" Then GameDeck(i) = ""
                If GameDeck(i) = "5" Then GameDeck(i) = ""
                If GameDeck(i) = "5" Then GameDeck(i) = ""
                If GameDeck(i) = "5" Then GameDeck(i) = ""
                If GameDeck(i) = "6" Then GameDeck(i) = ""
                If GameDeck(i) = "6" Then GameDeck(i) = ""
                If GameDeck(i) = "6" Then GameDeck(i) = ""
                If GameDeck(i) = "6" Then GameDeck(i) = ""
                If GameDeck(i) = "X" Then GameDeck(i) = ""
                If GameDeck(i) = "X" Then GameDeck(i) = ""
            Case 4
                If GameDeck(i) = "X" Then GameDeck(i) = ""
                If GameDeck(i) = "X" Then GameDeck(i) = ""


        End Select
        'Shift over

        If GameDeck(i) = "" Then
            For ii = i To DeckLeft - 1
                GameDeck(ii) = GameDeck(ii + 1)
            Next
            i = i - 1
            DeckLeft = DeckLeft - 1
        End If

    Next
    ResizeDeck
End Sub


Sub YouWin
    Chips = Chips + Health 'this gets ran even on games that dont use this, in any other condition health should = 0 thus nullifying this
    SaveChips
    Health = 0
    Do
        ' Locate Ceil(Rnd * 25), Ceil(Rnd * 35)
        Color RGB(Int(Rnd * 256), Int(Rnd * 256), Int(Rnd * 256))
        '  Print ""
        PrintString (Ceil(Rnd * 640 / 2), Ceil(Rnd * 480 / 2)), ""
        Display
        Limit 15
        If InKey$ <> "" Then Exit Sub
    Loop
End Sub

Sub RunFromRoom
    Dim i
    DeckLeft = DeckLeft + 4
    ResizeDeck
    For i = DeckLeft To 5 Step -1
        GameDeck(i) = GameDeck(i - 4)
    Next
    For i = 1 To 4
        GameDeck(i) = FieldCard(i)
        FieldCard(i) = ""
    Next
End Sub

Sub SaveChips
    Open "Chips" For Random As #1
    Put #1, 1, Chips
    Close #1

End Sub

Sub ScoundrelAction
    Dim ActionKey As String
    ActionKey = ""
    If KeyDown(104) Then WeaponToggle = WeaponToggle + 1: Delay 0.5: KeyClear
    If KeyDown(114) And FieldRemaining = 4 And RunStatus = 0 Then RunFromRoom: ReplenishField: Delay 0.5: KeyClear: RunStatus = 1
    If KeyDown(112) Then Cls: DeckPrint: Display: KeyClear: Delay 2: Sleep
    If KeyDown(111) Then Health = Health + 1: Delay 0.1
    If KeyDown(49) Then ActionKey = "1"
    If KeyDown(50) Then ActionKey = "2"
    If KeyDown(51) Then ActionKey = "3"
    If KeyDown(52) Then ActionKey = "4"




    'test for numerical hit
    If Val(ActionKey) > 0 And Val(ActionKey) < 5 Then
        If InStr(FieldCard(Val(ActionKey)), "") <> 0 Then
            Weapon = FieldCard(Val(ActionKey))
            LastFought = ""
            FieldCard(Val(ActionKey)) = ""
            FieldRemaining = FieldRemaining - 1
        End If
        If InStr(FieldCard(Val(ActionKey)), "") <> 0 Then
            'Health = Health + Val(Right$(FieldCard(Val(ActionKey)), Len(FieldCard(Val(ActionKey))) - 1)) 'only accepts number cards
            If HealthStatus = 0 Then Health = Health + CardValue(FieldCard(Val(ActionKey)))
            If Health > 20 Then Health = 20
            HealthStatus = 1
            FieldCard(Val(ActionKey)) = ""
            FieldRemaining = FieldRemaining - 1
        End If
        If InStr(FieldCard(Val(ActionKey)), "") <> 0 Or InStr(FieldCard(Val(ActionKey)), "") <> 0 Then
            If WeaponToggle = 0 Then
                If LastFought = "" Or CardValue(LastFought) >= CardValue(FieldCard(Val(ActionKey))) Then
                    Damage = CardValue(FieldCard(Val(ActionKey))) - CardValue(Weapon)
                    LastFought = FieldCard(Val(ActionKey))
                Else
                    Exit Sub 'prevents you from accidentally attacking bearhanded
                    Damage = CardValue(FieldCard(Val(ActionKey)))
                End If
            Else
                Damage = CardValue(FieldCard(Val(ActionKey)))
            End If
            If Damage > 0 Then Health = Health - Damage
            FieldCard(Val(ActionKey)) = ""
            FieldRemaining = FieldRemaining - 1

        End If
        RunStatus = 0
        Delay 0.25
    End If
    KeyClear

End Sub

Function CardValue (Card$)
    Dim Buffer As String

    Buffer = Right$(Card$, Len(Card$) - 1)
    If Buffer = "J" Then Buffer = "11"
    If Buffer = "Q" Then Buffer = "12"
    If Buffer = "K" Then Buffer = "13"
    If Buffer = "A" Then Buffer = "14"

    CardValue = Val(Buffer)
End Function

Sub ChipPrint
    Locate 1, 1
    Color RGB(172, 172, 0)
    ENDPRINT "Chips: " + Trim$(Str$(Chips))
    Color RGB(255, 255, 255)
    Locate 1, 1
End Sub

Sub ScoundrelDrawBoard
    Dim i
    ChipPrint
    Color RGB(255, 255, 255)
    Print "ÚÄÄÄ¿ÚÄÄÄ¿ÚÄÄÄ¿ÚÄÄÄ¿ÚÄÄÄ¿"
    Print "³   ³³   ³³   ³³   ³³   ³"
    Print "ÀÄÄÄÙ³   ³³   ³³   ³³   ³"
    Print " HEL ÀÄÄÄÙÀÄÄÄÙÀÄÄÄÙÀÄÄÄÙ"
    Print "       1    2    3    4"
    Print "ÚÄÄÄ¿ÚÄÄÄ¿ÚÄÄÄ¿"
    Print "³   ³³   ³³   ³  R = Run"
    Print "³   ³³   ³³   ³  H = Switch(";
    If WeaponToggle = 0 Then Print "Weapon)"
    If WeaponToggle = 1 Then Print "Hand)"
    Print "ÀÄÄÄÙÀÄÄÄÙÀÄÄÄÙ"
    Print FieldRemaining; "Left in room"

    Locate 2, 2: Print Trim$(Str$(Health))
    Locate 7, 2: Print Trim$(Str$(DeckLeft))
    For i = 1 To 4
        If InStr(FieldCard(i), "") <> 0 Or InStr(FieldCard(i), "") <> 0 Then Color _RGB(255, 0, 0) Else Color _RGB(89, 89, 89)
        Locate 2, 7 + ((i - 1) * 5): Print Trim$(FieldCard(i))
    Next
    If InStr(Weapon, "") <> 0 Or InStr(Weapon, "") <> 0 Then Color _RGB(255, 0, 0) Else Color _RGB(89, 89, 89)
    Locate 7, 7: Print Trim$(Weapon)
    If InStr(LastFought, "") <> 0 Or InStr(LastFought, "") <> 0 Then Color _RGB(255, 0, 0) Else Color _RGB(89, 89, 89)
    Locate 7, 12: Print Trim$(LastFought)

End Sub
Sub ReplenishField
    Dim i
    HealthStatus = 0
    For i = 1 To 4
        If DeckLeft <= 0 Then Exit Sub
        If FieldCard(i) = "" Then FieldCard(i) = GameDeck(DeckLeft): DeckLeft = DeckLeft - 1: ResizeDeck
    Next
    FieldRemaining = 4
End Sub

Sub ResizeDeck
    If DeckLeft <= 0 Then Exit Sub
    ReDim Preserve GameDeck(DeckLeft)
End Sub

Sub ShuffleDeck
    Dim i
    For i = 1 To 54 * 4
        Swap GameDeck$(Ceil(Rnd * DeckLeft)), GameDeck$(Ceil(Rnd * DeckLeft))
    Next
End Sub

Sub DeckPrint
    Dim i
    Print "Current Cards in  Deck:"; DeckLeft
    For i = 1 To DeckLeft
        Print GameDeck(i); "     ";
        If i Mod 5 = 0 Then Print
    Next
End Sub

Sub ScoundrelRemove
    Dim i, ii
    For i = 1 To 54
        'Pull out
        Print GameDeck(i)
        If GameDeck(i) = "A" Then GameDeck(i) = ""
        If GameDeck(i) = "A" Then GameDeck(i) = ""
        If GameDeck(i) = "J" Then GameDeck(i) = ""
        If GameDeck(i) = "J" Then GameDeck(i) = ""
        If GameDeck(i) = "Q" Then GameDeck(i) = ""
        If GameDeck(i) = "Q" Then GameDeck(i) = ""
        If GameDeck(i) = "K" Then GameDeck(i) = ""
        If GameDeck(i) = "K" Then GameDeck(i) = ""
        Delay 0.05
        Print GameDeck(i)
        Delay 0.1
        'Shift over
        If GameDeck(i) = "" Then
            For ii = i To 53
                GameDeck(ii) = GameDeck(ii + 1)
            Next
            i = i - 1
            DeckLeft = DeckLeft - 1
        End If
    Next
    ResizeDeck

End Sub

Sub CENTERPRINT (nam$)
    _PrintMode _KeepBackground
    Dim i As _Byte
    For i = 0 To Int((640 / 2 / 8 / 2) - (Len(nam$) / 2) - 1)
        Print " ";
    Next
    _PrintMode _FillBackground
    Print nam$
End Sub

Sub ENDPRINT (nam$)
    _PrintMode _KeepBackground
    Dim i As Integer
    For i = 0 To Int((640 / 2 / 8) - (Len(nam$))) - 1
        Print " ";
    Next
    _PrintMode _FillBackground
    Print nam$
End Sub

