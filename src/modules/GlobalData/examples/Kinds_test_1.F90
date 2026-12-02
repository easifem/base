!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Kind parameters of GlobalData and their sizes

PROGRAM main
USE GlobalData, ONLY: BIDFP
USE GlobalData, ONLY: BII4B
USE GlobalData, ONLY: BIInt16
USE GlobalData, ONLY: BIInt32
USE GlobalData, ONLY: BIInt64
USE GlobalData, ONLY: BIInt8
USE GlobalData, ONLY: BIReal32
USE GlobalData, ONLY: BIReal64
USE GlobalData, ONLY: BYDFP
USE GlobalData, ONLY: BYI4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: DIP
USE GlobalData, ONLY: DP
USE GlobalData, ONLY: Float
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: MaxDFP
USE GlobalData, ONLY: MaxI4B
USE GlobalData, ONLY: MinDFP
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE GlobalData, ONLY: SP
USE GlobalData, ONLY: smallDFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: DFP is one of the two real kinds, and the aliases follow it
BLOCK
  CALL OK(DFP .EQ. REAL64 .OR. DFP .EQ. REAL32, "DFP is REAL64 or REAL32")
  CALL OK(Float .EQ. DFP, "Float is DFP")
  CALL OK(DFPC .EQ. DFP, "DFPC is the complex kind of DFP")
  CALL OK(SP .EQ. REAL32, "SP is REAL32")
  CALL OK(DP .EQ. REAL64, "DP is REAL64")
END BLOCK

! Test 2: I4B is one of the two integer kinds
BLOCK
  CALL OK(I4B .EQ. INT32 .OR. I4B .EQ. INT64, "I4B is INT32 or INT64")
  CALL OK(DIP .EQ. I4B, "DIP is I4B")
  CALL OK(LGT .EQ. KIND(.TRUE.), "LGT is the default logical kind")
END BLOCK

! Test 3: precision and range of the kinds
BLOCK
  REAL(REAL64) :: x64
  REAL(REAL32) :: x32
  INTEGER(INT64) :: i64
  INTEGER(INT32) :: i32
  INTEGER(INT16) :: i16
  INTEGER(INT8) :: i8

  CALL OK(PRECISION(x64) .GE. 15, "REAL64 has 15 digits")
  CALL OK(PRECISION(x32) .GE. 6, "REAL32 has 6 digits")
  CALL OK(RANGE(i64) .GE. 18, "INT64 range")
  CALL OK(RANGE(i32) .GE. 9, "INT32 range")
  CALL OK(RANGE(i16) .GE. 4, "INT16 range")
  CALL OK(RANGE(i8) .GE. 2, "INT8 range")
END BLOCK

! Test 4: the BI parameters are sizes in bits
BLOCK
  CALL OK(INT(BIInt8) .EQ. 8, "BIInt8")
  CALL OK(INT(BIInt16) .EQ. 16, "BIInt16")
  CALL OK(INT(BIInt32) .EQ. 32, "BIInt32")
  CALL OK(INT(BIInt64) .EQ. 64, "BIInt64")
  CALL OK(INT(BIReal32) .EQ. 32, "BIReal32")
  CALL OK(INT(BIReal64) .EQ. 64, "BIReal64")
  CALL OK(INT(BIDFP) .EQ. STORAGE_SIZE(1.0_DFP), "BIDFP")
  CALL OK(INT(BII4B) .EQ. BIT_SIZE(1_I4B), "BII4B")
END BLOCK

! Test 5: the BY parameters are sizes in bytes
BLOCK
  CALL OK(8 * INT(BYDFP) .EQ. INT(BIDFP), "BYDFP is BIDFP / 8")
  CALL OK(8 * INT(BYI4B) .EQ. INT(BII4B), "BYI4B is BII4B / 8")
END BLOCK

! Test 6: largest and smallest values
BLOCK
  CALL OK(MaxI4B .EQ. HUGE(1_I4B), "MaxI4B")
  CALL OK(MaxDFP .EQ. HUGE(1.0_DFP), "MaxDFP")
  CALL OK(MinDFP .EQ. -HUGE(1.0_DFP), "MinDFP is the most negative")
  CALL OK(smallDFP .EQ. TINY(1.0_DFP), "smallDFP")
END BLOCK

END PROGRAM main
