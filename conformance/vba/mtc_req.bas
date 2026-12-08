Attribute VB_Name = "MtcReq"
Option Explicit

Public N As Long
Private S As String
Private SegA As Long, SegB As Long, SegDir As Long, SegOpen As Boolean

Private Sub Flush()
    If SegOpen Then
        If SegA = SegB Then S = S & SegA & ";" Else S = S & SegA & "-" & SegB & ";"
    End If
    SegOpen = False
    SegDir = 0
End Sub

Private Sub Note(ByVal r As Long)
    If Not SegOpen Then
        SegA = r: SegB = r: SegDir = 0: SegOpen = True
    ElseIf SegDir = 0 And Abs(r - SegB) = 1 Then
        SegDir = r - SegB: SegB = r
    ElseIf SegDir <> 0 And r - SegB = SegDir Then
        SegB = r
    Else
        Flush
        SegA = r: SegB = r: SegDir = 0: SegOpen = True
    End If
End Sub

Public Function DoubleIt(x As Variant) As Variant
    Dim v As Variant
    If TypeName(x) = "Range" Then v = x.Value2 Else v = x
    N = N + 1
    Note Application.Caller.Row
    DoubleIt = v * 2
End Function

Public Function GetCount() As String
    Flush
    GetCount = "n=" & N
    N = 0
    S = ""
End Function

Public Function GetLog() As String
    Flush
    GetLog = "n=" & N & " " & S
    N = 0
    S = ""
End Function

Public Function Build() As Long
    Dim ws As Worksheet, r As Long
    Set ws = ActiveWorkbook.Worksheets("Sheet1")
    For r = 1 To 3000
        ws.Cells(r, 1).Value2 = ((r - 1) Mod 977) * 1.25
        ws.Cells(r, 2).Formula2 = "=IF(A" & r & ">500,A" & r & "*1.5,A" & r & "/3)"
        ws.Cells(r, 3).Formula2 = "=DoubleIt(A" & r & ")&TEXT(B" & r & ",""0.00"")"
        ws.Cells(r, 4).Formula2 = "=LEN(C" & r & ")+B" & r & "/1000"
    Next r
    ws.Range("K2").Formula2 = "=SUMIF($C$1:$C$3000,""2*"",$B$1:$B$3000)"
    Build = 3000
End Function
