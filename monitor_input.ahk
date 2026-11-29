#SingleInstance Force

; monitor_input - switch the monitor's input source over DDC/CI
; (VCP code 0x60) via dxva2.dll. No extra tools needed.
;
; Tested on a Dell S3225QS: HDMI1 = 0x11, HDMI2 = 0x12.
; (The Dell reports the current value as 0x1111, so only the low byte is
; compared.)
;
;   Ctrl+Alt+M   toggle HDMI1 <-> HDMI2
;   Ctrl+Alt+1   HDMI1 (this PC)
;   Ctrl+Alt+2   HDMI2 (Mac Studio)

global INPUT_HDMI1 := 0x11
global INPUT_HDMI2 := 0x12

^!m::
    cur := GetMonitorInput()
    SetMonitorInput((cur & 0xFF) = INPUT_HDMI1 ? INPUT_HDMI2 : INPUT_HDMI1)
    return
^!1::SetMonitorInput(INPUT_HDMI1)
^!2::SetMonitorInput(INPUT_HDMI2)

; Return the HMONITOR containing the primary display's origin.
PrimaryHMonitor() {
    ; MONITOR_DEFAULTTOPRIMARY = 1; POINT {0,0} packed into an int64
    return DllCall("MonitorFromPoint", "Int64", 0, "UInt", 1, "Ptr")
}

; Call fn(hPhysical) on each physical monitor behind the primary HMONITOR.
; Returns the last result.
WithPhysicalMonitor(fn, arg := "") {
    hMon := PrimaryHMonitor()
    if !DllCall("dxva2\GetNumberOfPhysicalMonitorsFromHMONITOR", "Ptr", hMon, "UInt*", n) || n < 1
        return ""
    ; PHYSICAL_MONITOR = HANDLE + WCHAR[128]
    size := A_PtrSize + 256
    VarSetCapacity(buf, size * n, 0)
    if !DllCall("dxva2\GetPhysicalMonitorsFromHMONITOR", "Ptr", hMon, "UInt", n, "Ptr", &buf)
        return ""
    result := ""
    Loop % n {
        h := NumGet(buf, (A_Index - 1) * size, "Ptr")
        result := %fn%(h, arg)
    }
    DllCall("dxva2\DestroyPhysicalMonitors", "UInt", n, "Ptr", &buf)
    return result
}

_GetInput(h, unused) {
    if DllCall("dxva2\GetVCPFeatureAndVCPFeatureReply", "Ptr", h, "UChar", 0x60
             , "Ptr", 0, "UInt*", cur, "UInt*", max)
        return cur
    return ""
}

_SetInput(h, value) {
    return DllCall("dxva2\SetVCPFeature", "Ptr", h, "UChar", 0x60, "UInt", value)
}

GetMonitorInput() {
    return WithPhysicalMonitor("_GetInput")
}

SetMonitorInput(value) {
    if !WithPhysicalMonitor("_SetInput", value)
        TrayTip, monitor_input, Failed to set input 0x%value% over DDC/CI, 3
}
