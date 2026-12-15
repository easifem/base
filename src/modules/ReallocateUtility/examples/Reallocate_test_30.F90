!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Reallocate when a lower bound is not 1 on entry

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReallocateUtility, ONLY: Reallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: rank 1, the size already matches
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:)

  ALLOCATE (a(0:2))
  a = 7
  CALL Reallocate(a, 3_I4B)
  CALL OK(LBOUND(a, 1) .EQ. 1, "rank 1: lower bound")
  CALL OK(SIZE(a) .EQ. 3, "rank 1: size")
  CALL OK(ALL(a .EQ. 0), "rank 1: zero")
END BLOCK

! Test 2: rank 1 with isExpand, a larger vector keeps its size
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:)

  ALLOCATE (a(0:4))
  a = 7
  CALL Reallocate(a, 3_I4B, isExpand=.TRUE., expandFactor=4_I4B)
  CALL OK(LBOUND(a, 1) .EQ. 1, "rank 1, isExpand: lower bound")
  CALL OK(SIZE(a) .EQ. 5, "rank 1, isExpand: size is kept")
  CALL OK(ALL(a .EQ. 0), "rank 1, isExpand: zero")
END BLOCK

! Test 3: rank 2 and rank 3
BLOCK
  REAL(DFP), ALLOCATABLE :: m(:, :), c(:, :, :)

  ALLOCATE (m(1:2, 0:2), c(0:1, 1:2, 1:2))
  m = 7.0_DFP
  c = 7.0_DFP
  CALL Reallocate(m, 2_I4B, 3_I4B)
  CALL OK(ALL(LBOUND(m) .EQ. 1), "rank 2: lower bounds")
  CALL OK(ALL(SHAPE(m) .EQ. [2, 3]), "rank 2: shape")
  CALL OK(ALL(m .EQ. 0.0_DFP), "rank 2: zero")

  CALL Reallocate(c, 2_I4B, 1_I4B, 2_I4B, isExpand=.TRUE.)
  CALL OK(ALL(LBOUND(c) .EQ. 1), "rank 3, isExpand: lower bounds")
  CALL OK(ALL(SHAPE(c) .EQ. 2), "rank 3, isExpand: shape is kept")
  CALL OK(ALL(c .EQ. 0.0_DFP), "rank 3, isExpand: zero")
END BLOCK

! Test 4: rank 4
BLOCK
  REAL(DFP), ALLOCATABLE :: m(:, :, :, :)

  ALLOCATE (m(2, 2, 2, 0:1))
  m = 7.0_DFP
  CALL Reallocate(m, 2_I4B, 2_I4B, 2_I4B, 2_I4B)
  CALL OK(ALL(LBOUND(m) .EQ. 1), "rank 4: lower bounds")
  CALL OK(ALL(m .EQ. 0.0_DFP), "rank 4: zero")
END BLOCK

! Test 5: several vectors in one call
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:), b(:)

  ALLOCATE (a(0:2), b(0:4))
  a = 7
  b = 7
  CALL Reallocate(a, 3_I4B, b, 2_I4B, isExpand=.TRUE., &
                  expandFactor=4_I4B)
  CALL OK(LBOUND(a, 1) .EQ. 1, "vectors: lower bound of a")
  CALL OK(LBOUND(b, 1) .EQ. 1, "vectors: lower bound of b")
  CALL OK(SIZE(a) .EQ. 3, "vectors: size of a is kept")
  CALL OK(SIZE(b) .EQ. 5, "vectors: size of b is kept")
  CALL OK(ALL(a .EQ. 0) .AND. ALL(b .EQ. 0), "vectors: zero")
END BLOCK
END PROGRAM main
