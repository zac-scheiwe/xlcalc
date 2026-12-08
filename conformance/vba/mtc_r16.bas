Attribute VB_Name = "MtcR16"
Option Explicit

Private S As String

Private Function Show(v As Variant) As String
    If IsError(v) Then
        Show = "#"
    ElseIf IsEmpty(v) Then
        Show = "E"
    ElseIf VarType(v) = vbString Then
        Show = "'" & v
    ElseIf VarType(v) = vbBoolean Then
        If v Then Show = "T" Else Show = "F"
    Else
        Show = CStr(v)
    End If
End Function

Public Function Lg(r As Range) As Variant
    Dim v As Variant: v = r.Value2
    S = S & Application.Caller.Address(False, False) & ":" & Show(v) & " "
    Lg = v
End Function

Public Function GetLog() As String
    GetLog = S
    S = ""
End Function
