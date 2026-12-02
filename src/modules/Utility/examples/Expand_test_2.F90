!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Expand in chunks, for real and int vectors

PROGRAM main
USE AppendUtility, ONLY: Expand
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: a real vector grows by one chunk when it is full
BLOCK
  REAL(DFP), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: ii, n

  n = 0
  DO ii = 1, 2
    CALL Expand(vec=vec, n=n, chunk_size=2_I4B, val=REAL(ii, DFP))
  END DO
  CALL OK(n .EQ. 2, "real, first chunk: n")
  CALL OK(SIZE(vec) .EQ. 2, "real, first chunk: size")

  CALL Expand(vec=vec, n=n, chunk_size=2_I4B, val=3.0_DFP)
  CALL OK(n .EQ. 3, "real, second chunk: n")
  CALL OK(SIZE(vec) .EQ. 4, "real, second chunk: size")

  ! only finished, no value: cut vec to n entries
  CALL Expand(vec=vec, n=n, chunk_size=2_I4B, finished=.TRUE.)
  CALL OK(n .EQ. 3, "real, finished: n")
  CALL OK(SIZE(vec) .EQ. 3, "real, finished: size")
  CALL OK(ALL(ABS(vec - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "real, finished: values")
END BLOCK

! Test 2: start from an allocated vector with n = SIZE(vec)
BLOCK
  INTEGER(I4B), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: n

  vec = [1, 2, 3]
  n = SIZE(vec)
  CALL Expand(vec=vec, n=n, chunk_size=5_I4B, val=4)
  CALL OK(n .EQ. 4, "int, allocated vec: n")
  CALL OK(SIZE(vec) .EQ. 8, "int, allocated vec: size")
  CALL OK(ALL(vec(1:4) .EQ. [1, 2, 3, 4]), "int, allocated vec: values")
END BLOCK

! Test 3: without val and finished nothing changes
BLOCK
  INTEGER(I4B), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: n

  vec = [1, 2, 3]
  n = SIZE(vec)
  CALL Expand(vec=vec, n=n, chunk_size=5_I4B)
  CALL OK(n .EQ. 3, "no val, no finished: n")
  CALL OK(SIZE(vec) .EQ. 3, "no val, no finished: size")
END BLOCK

! Test 4: chunk_size 1 keeps the size of vec equal to n
BLOCK
  INTEGER(I4B), ALLOCATABLE :: vec(:)
  INTEGER(I4B) :: ii, n

  n = 0
  DO ii = 1, 4
    CALL Expand(vec=vec, n=n, chunk_size=1_I4B, val=10 * ii)
  END DO
  CALL OK(n .EQ. 4, "chunk_size 1: n")
  CALL OK(SIZE(vec) .EQ. 4, "chunk_size 1: size")
  CALL OK(ALL(vec .EQ. [10, 20, 30, 40]), "chunk_size 1: values")
END BLOCK
END PROGRAM main
