#Persistent
#SingleInstance Force

; nosleep2 - jiggle the mouse when idle so the screen stays awake,
; but get out of the way when the computer is deliberately put to sleep
; (important on Modern Standby / S0 laptops, where timers keep firing
; during standby and would otherwise keep the machine busy and drain
; the battery).

global enabled := true
SetTimer, MoveMouse, 30000
; Pause on suspend, resume on wake (must be in the auto-execute section)
OnMessage(0x218, "OnPowerBroadcast")   ; WM_POWERBROADCAST
UpdateTip()

; --- Manual toggle: Win+F12 (change the hotkey if it conflicts) ---
#F12::
  enabled := !enabled
  UpdateTip()
  TrayTip, NoSleep, % (enabled ? "Keeping awake" : "Suspended - computer can sleep"), 1
Return

MoveMouse:
  if (!enabled)
    Return
  If ( A_TimeIdle > 29999 ) {
    MouseMove, 1 , 1,, R
    MouseMove, -1,-1,, R
  }
Return

OnPowerBroadcast(wParam, lParam) {
  global enabled
  if (wParam = 0x4) {                   ; PBT_APMSUSPEND - entering sleep/standby
    enabled := false
    UpdateTip()
  } else if (wParam = 0x7 || wParam = 0x12) { ; PBT_APMRESUMESUSPEND / PBT_APMRESUMEAUTOMATIC
    enabled := true
    UpdateTip()
  }
}

UpdateTip() {
  global enabled
  Menu, Tray, Tip, % "NoSleep: " . (enabled ? "ON" : "OFF")
}
