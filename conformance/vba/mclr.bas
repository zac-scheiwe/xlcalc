Attribute VB_Name = "MClr"
Option Explicit

Private S As String

Public Function LogU(ByVal tag As String, x As Variant) As Variant
    Dim v As Variant
    If TypeName(x) = "Range" Then v = x.Value2 Else v = x
    S = S & tag & ";"
    LogU = v
End Function

Public Function GetCount() As String
    GetCount = "n=" & (Len(S) - Len(Replace(S, ";", "")))
    S = ""
End Function

Public Function GetLog() As String
    GetLog = S
    S = ""
End Function

Private Function RowAt(ByVal i As Long, ByVal n As Long, ByVal kind As Long) As Long
    If kind = 0 Then
        RowAt = i
    ElseIf kind = 1 Then
        RowAt = n + 1 - i
    Else
        RowAt = (((i - 1) * 37) Mod n) + 1
    End If
End Function

Public Function Build(ByVal sh As String, ByVal n As Long, ByVal kind As Long) As Long
    Dim ws As Worksheet, i As Long, r As Long
    Set ws = ActiveWorkbook.Worksheets(sh)
    For r = 1 To n
        ws.Cells(r, 1).Value2 = r
    Next r
    For i = 1 To n
        r = RowAt(i, n, kind)
        ws.Cells(r, 2).Formula2 = "=LogU(""B" & r & """,A" & r & ")"
        ws.Cells(r, 3).Formula2 = "=A" & r & "*2"
        ws.Cells(r, 4).Formula2 = "=LogU(""D" & r & """,C" & r & ")"
    Next i
    ws.Range("E1").Formula2 = "=LogU(""E1"",SUM(A1:A" & n & "))"
    ws.Range("E2").Formula2 = "=LogU(""E2"",A" & n & "+A1)"
    Build = n
End Function

Public Function Refill(ByVal sh As String, ByVal n As Long) As Long
    Dim ws As Worksheet, r As Long
    Set ws = ActiveWorkbook.Worksheets(sh)
    For r = 1 To n
        ws.Cells(r, 1).Value2 = r + 1
    Next r
    Refill = n
End Function
