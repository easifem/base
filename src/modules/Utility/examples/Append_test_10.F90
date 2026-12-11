!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Append when the result has a lower bound other than 1 on entry

PROGRAM main
USE AppendUtility, ONLY: Append
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
LOGICAL(LGT), PARAMETER :: yes = .TRUE._LGT, no = .FALSE._LGT

! Test 1: vector and scalar, the size of c already matches
BLOCK
  INTEGER(I4B), ALLOCATABLE :: c(:)
  ALLOCATE (c(0:2))
  c = -1
  CALL Append(c, [1, 2], 3)
  CALL CheckInt(c, [1, 2, 3], "vector and scalar")
END BLOCK

! Test 2: empty vector and scalar
BLOCK
  INTEGER(I4B), ALLOCATABLE :: c(:)
  INTEGER(I4B) :: noInt(0)
  ALLOCATE (c(0:0))
  c = -1
  CALL Append(c, noInt, 3)
  CALL CheckInt(c, [3], "empty vector and scalar")
END BLOCK

! Test 3: two vectors, lower bound larger than 1
BLOCK
  INTEGER(I4B), ALLOCATABLE :: c(:)
  ALLOCATE (c(5:8))
  c = -1
  CALL Append(c, [1, 2], [3, 4])
  CALL CheckInt(c, [1, 2, 3, 4], "two vectors")
END BLOCK

! Test 4: one of the two vectors is empty
BLOCK
  INTEGER(I4B), ALLOCATABLE :: c(:)
  INTEGER(I4B) :: noInt(0)
  ALLOCATE (c(0:1))
  c = -1
  CALL Append(c, [1, 2], noInt)
  CALL CheckInt(c, [1, 2], "second vector empty")

  DEALLOCATE (c)
  ALLOCATE (c(0:1))
  c = -1
  CALL Append(c, noInt, [3, 4])
  CALL CheckInt(c, [3, 4], "first vector empty")
END BLOCK

! Test 5: three vectors
BLOCK
  INTEGER(I4B), ALLOCATABLE :: d(:)
  ALLOCATE (d(0:3))
  d = -1
  CALL Append(D=d, A=[1], B=[2, 3], C=[4])
  CALL CheckInt(d, [1, 2, 3, 4], "three vectors")
END BLOCK

! Test 6: vector and scalar with a mask
BLOCK
  INTEGER(I4B), ALLOCATABLE :: c(:)
  ALLOCATE (c(0:2))
  c = -1
  CALL Append(c, [1, 2], 3, mask=yes)
  CALL CheckInt(c, [1, 2, 3], "scalar mask true")

  DEALLOCATE (c)
  ALLOCATE (c(0:1))
  c = -1
  CALL Append(c, [1, 2], 3, mask=no)
  CALL CheckInt(c, [1, 2], "scalar mask false")
END BLOCK

! Test 7: two vectors with a mask
BLOCK
  INTEGER(I4B), ALLOCATABLE :: c(:)
  ALLOCATE (c(0:2))
  c = -1
  CALL Append(c, [1, 2], [3, 4], mask=[no, yes])
  CALL CheckInt(c, [1, 2, 4], "vector mask")

  DEALLOCATE (c)
  ALLOCATE (c(0:1))
  c = -1
  CALL Append(c, [1, 2], [3, 4], mask=[no, no])
  CALL CheckInt(c, [1, 2], "vector mask all false")
END BLOCK

! Test 8: real vectors
BLOCK
  REAL(DFP), ALLOCATABLE :: c(:)
  ALLOCATE (c(0:2))
  c = -1.0_DFP
  CALL Append(c, [1.0_DFP, 2.0_DFP], 3.0_DFP)
  CALL OK(LBOUND(c, 1) .EQ. 1, "real: lower bound")
  CALL OK(SIZE(c) .EQ. 3, "real: size")
  CALL OK(ALL(ABS(c - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "real: values")
END BLOCK

CONTAINS

SUBROUTINE CheckInt(found, want, msg)
  INTEGER(I4B), ALLOCATABLE, INTENT(IN) :: found(:)
  !! result of Append, with its bounds
  INTEGER(I4B), INTENT(IN) :: want(:)
  !! expected values
  CHARACTER(*), INTENT(IN) :: msg
  !! label of the check

  CALL OK(LBOUND(found, 1) .EQ. 1, msg//": lower bound")
  CALL OK(SIZE(found) .EQ. SIZE(want), msg//": size")
  IF (SIZE(found) .EQ. SIZE(want)) THEN
    CALL OK(ALL(found .EQ. want), msg//": values")
  END IF
END SUBROUTINE CheckInt
END PROGRAM main
