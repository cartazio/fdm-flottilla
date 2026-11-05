; Author: Carter Schonwald
; Virtual frontend example: temporary relative motion, then restore XYZ.
G1 X10 E5 F600
SAVE_GCODE_STATE NAME="before excursion"
G91
G1 X2 E1
RESTORE_GCODE_STATE NAME="before excursion" MOVE=1 MOVE_SPEED=5
; E includes extrusion performed during the excursion; feed is restored to 10 mm/s.
G1 X11 E6
