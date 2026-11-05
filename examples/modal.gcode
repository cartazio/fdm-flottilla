; Klipper-dialect interpreter example. No physical machine is involved.
G21
G90
M82
G1 X10 Y20 F600
G91
G1 X-2 E1
G90
G92 E0
M83
G1 X0 E2
G4 P250
M400
