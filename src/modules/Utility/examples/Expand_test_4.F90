!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Expand when no value is added or chunk_size is not positive

PROGRAM main
USE AppendUtility, ONLY: Expand
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: no value added
BLOCK
  INTEGER(I4B), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: n

  n = 0
  CALL Expand(vec=vec, n=n, chunk_size=10_I4B, finished=.TRUE.)
  CALL OK(ALLOCATED(vec), "no value: allocated")
  CALL OK(SIZE(vec) .EQ. 0, "no value: size")
  CALL OK(n .EQ. 0, "no value: n")
END BLOCK

! Test 2: no value added, n has an old value
BLOCK
  REAL(DFP), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: n

  n = 3
  CALL Expand(vec=vec, n=n, chunk_size=10_I4B, finished=.TRUE.)
  CALL OK(ALLOCATED(vec), "no value, old n: allocated")
  CALL OK(SIZE(vec) .EQ. 0, "no value, old n: size")
  CALL OK(n .EQ. 0, "no value, old n: n")
END BLOCK

! Test 3: chunk_size 0 counts as 1
BLOCK
  INTEGER(I4B), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: ii, n

  n = 0
  DO ii = 1, 3
    CALL Expand(vec=vec, n=n, chunk_size=0_I4B, val=10 * ii)
    CALL OK(SIZE(vec) .EQ. ii, "chunk_size 0: size")
  END DO
  CALL OK(n .EQ. 3, "chunk_size 0: n")
  CALL OK(ALL(vec .EQ. [10, 20, 30]), "chunk_size 0: values")
END BLOCK

! Test 4: a negative chunk_size counts as 1
BLOCK
  REAL(DFP), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: n

  n = 0
  CALL Expand(vec=vec, n=n, chunk_size=-2_I4B, val=1.0_DFP)
  CALL Expand(vec=vec, n=n, chunk_size=-2_I4B, val=2.0_DFP)
  CALL OK(n .EQ. 2, "chunk_size < 0: n")
  CALL OK(SIZE(vec) .EQ. 2, "chunk_size < 0: size")
  CALL OK(ALL(ABS(vec - [1.0_DFP, 2.0_DFP]) .LT. tol), &
          "chunk_size < 0: values")
END BLOCK
END PROGRAM main
