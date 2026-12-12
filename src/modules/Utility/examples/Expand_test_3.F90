!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Expand when the lower bound of vec is not 1

PROGRAM main
USE AppendUtility, ONLY: Expand
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: only finished, lower bound 0
BLOCK
  INTEGER(I4B), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: n

  ALLOCATE (vec(0:2))
  vec(0:2) = [1, 2, 3]
  n = 3
  CALL Expand(vec=vec, n=n, chunk_size=5_I4B, finished=.TRUE.)
  CALL OK(n .EQ. 3, "finished: n")
  CALL OK(LBOUND(vec, 1) .EQ. 1, "finished: lower bound")
  CALL OK(SIZE(vec) .EQ. 3, "finished: size")
  CALL OK(ALL(vec .EQ. [1, 2, 3]), "finished: values")
END BLOCK

! Test 2: a value is added in the spare capacity
BLOCK
  INTEGER(I4B), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: n

  ALLOCATE (vec(0:3))
  vec(0:3) = [1, 2, 3, -1]
  n = 3
  CALL Expand(vec=vec, n=n, chunk_size=5_I4B, val=4, finished=.TRUE.)
  CALL OK(n .EQ. 4, "spare capacity: n")
  CALL OK(SIZE(vec) .EQ. 4, "spare capacity: size")
  CALL OK(ALL(vec .EQ. [1, 2, 3, 4]), "spare capacity: values")
END BLOCK

! Test 3: vec is full and grows, lower bound larger than 1
BLOCK
  REAL(DFP), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: n

  ALLOCATE (vec(5:6))
  vec(5:6) = [1.0_DFP, 2.0_DFP]
  n = 2
  CALL Expand(vec=vec, n=n, chunk_size=3_I4B, val=3.0_DFP)
  CALL OK(n .EQ. 3, "full: n")
  CALL OK(SIZE(vec) .EQ. 5, "full: size")
  CALL Expand(vec=vec, n=n, chunk_size=3_I4B, finished=.TRUE.)
  CALL OK(SIZE(vec) .EQ. 3, "full, finished: size")
  CALL OK(ALL(ABS(vec - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "full, finished: values")
END BLOCK
END PROGRAM main
