!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Format parameters of GlobalData and their widths

PROGRAM main
USE GlobalData, ONLY: DDFP
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DI4B
USE GlobalData, ONLY: DInt16
USE GlobalData, ONLY: DInt32
USE GlobalData, ONLY: DInt64
USE GlobalData, ONLY: DInt8
USE GlobalData, ONLY: FDFP
USE GlobalData, ONLY: FI4B
USE GlobalData, ONLY: FI4BZP
USE GlobalData, ONLY: FInt16
USE GlobalData, ONLY: FInt32
USE GlobalData, ONLY: FInt64
USE GlobalData, ONLY: FInt8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the largest negative integer fits in the format
BLOCK
  CHARACTER(64) :: astr

  WRITE (astr, FInt8) - HUGE(1_INT8)
  CALL OK(INDEX(astr, "*") .EQ. 0, "FInt8 is wide enough")
  CALL OK(LEN_TRIM(astr) .EQ. DInt8, "width of FInt8 is DInt8")

  WRITE (astr, FInt16) - HUGE(1_INT16)
  CALL OK(INDEX(astr, "*") .EQ. 0, "FInt16 is wide enough")
  CALL OK(LEN_TRIM(astr) .EQ. DInt16, "width of FInt16 is DInt16")

  WRITE (astr, FInt32) - HUGE(1_INT32)
  CALL OK(INDEX(astr, "*") .EQ. 0, "FInt32 is wide enough")
  CALL OK(LEN_TRIM(astr) .EQ. DInt32, "width of FInt32 is DInt32")

  WRITE (astr, FInt64) - HUGE(1_INT64)
  CALL OK(INDEX(astr, "*") .EQ. 0, "FInt64 is wide enough")
  CALL OK(LEN_TRIM(astr) .EQ. DInt64, "width of FInt64 is DInt64")
END BLOCK

! Test 2: FI4B writes an integer that can be read back
BLOCK
  CHARACTER(64) :: astr
  INTEGER(I4B) :: a, b

  a = -12345_I4B
  WRITE (astr, FI4B) a
  CALL OK(LEN_TRIM(astr) .EQ. DI4B, "width of FI4B is DI4B")
  READ (astr, *) b
  CALL OK(a .EQ. b, "FI4B keeps the value")
END BLOCK

! Test 3: FI4BZP pads with zeros
BLOCK
  CHARACTER(64) :: astr
  INTEGER(I4B) :: b

  WRITE (astr, FI4BZP) 42_I4B
  CALL OK(LEN_TRIM(astr) .EQ. DI4B, "width of FI4BZP is DI4B")
  CALL OK(astr(2:2) .EQ. "0", "FI4BZP pads with zeros")
  READ (astr, *) b
  CALL OK(b .EQ. 42_I4B, "FI4BZP keeps the value")
END BLOCK

! Test 4: FDFP writes a real that can be read back
BLOCK
  CHARACTER(64) :: astr
  REAL(DFP) :: a, b

  a = -1.0_DFP / 3.0_DFP
  WRITE (astr, FDFP) a
  CALL OK(LEN_TRIM(astr) .EQ. DDFP, "width of FDFP is DDFP")
  READ (astr, *) b
  CALL OK(ABS(a - b) .LT. 10.0_DFP * EPSILON(a), "FDFP keeps the value")
END BLOCK

! Test 5: FDFP can hold the most negative real number
BLOCK
  CHARACTER(64) :: astr

  WRITE (astr, FDFP) - HUGE(1.0_DFP)
  CALL OK(INDEX(astr, "*") .EQ. 0, "FDFP is wide enough")
END BLOCK

END PROGRAM main
