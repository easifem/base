!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Reallocate integer arrays of rank 1 to 7 with isExpand
!
! Each block fills an array with ones and asks for a smaller shape. The
! array must keep its shape, and only the leading block must be zero.

PROGRAM main
USE GlobalData, ONLY: I4B
USE ReallocateUtility, ONLY: Reallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: rank 1
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:)

  ALLOCATE (a(5))
  a = 1_I4B
  CALL Reallocate(a, 2_I4B, isExpand=.TRUE.)
  CALL OK(SIZE(a) .EQ. 5_I4B, "rank 1: size is kept")
  CALL OK(ALL(a .EQ. [0_I4B, 0_I4B, 1_I4B, 1_I4B, 1_I4B]), &
          "rank 1: only a(1:2) is zero")
END BLOCK

! Test 2: rank 2
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:, :)

  ALLOCATE (a(3, 3))
  a = 1_I4B
  CALL Reallocate(a, 2_I4B, 1_I4B, isExpand=.TRUE.)
  CALL OK(ALL(SHAPE(a) .EQ. 3_I4B), "rank 2: shape is kept")
  CALL OK(ALL(a(1:2, 1) .EQ. 0_I4B), "rank 2: block is zero")
  CALL OK(SUM(a) .EQ. 9_I4B - 2_I4B, "rank 2: other entries are kept")
END BLOCK

! Test 3: rank 3
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:, :, :)

  ALLOCATE (a(3, 3, 3))
  a = 1_I4B
  CALL Reallocate(a, 2_I4B, 1_I4B, 2_I4B, isExpand=.TRUE.)
  CALL OK(ALL(SHAPE(a) .EQ. 3_I4B), "rank 3: shape is kept")
  CALL OK(ALL(a(1:2, 1:1, 1:2) .EQ. 0_I4B), "rank 3: block is zero")
  CALL OK(SUM(a) .EQ. 27_I4B - 4_I4B, "rank 3: other entries are kept")
END BLOCK

! Test 4: rank 4
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:, :, :, :)

  ALLOCATE (a(3, 3, 3, 3))
  a = 1_I4B
  CALL Reallocate(a, 2_I4B, 1_I4B, 2_I4B, 2_I4B, isExpand=.TRUE.)
  CALL OK(ALL(SHAPE(a) .EQ. 3_I4B), "rank 4: shape is kept")
  CALL OK(ALL(a(1:2, 1:1, 1:2, 1:2) .EQ. 0_I4B), &
          "rank 4: block is zero")
  CALL OK(SUM(a) .EQ. 81_I4B - 8_I4B, "rank 4: other entries are kept")
END BLOCK

! Test 5: rank 5
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:, :, :, :, :)

  ALLOCATE (a(3, 3, 3, 3, 3))
  a = 1_I4B
  CALL Reallocate(a, 2_I4B, 1_I4B, 2_I4B, 2_I4B, 2_I4B, &
                  isExpand=.TRUE.)
  CALL OK(ALL(SHAPE(a) .EQ. 3_I4B), "rank 5: shape is kept")
  CALL OK(ALL(a(1:2, 1:1, 1:2, 1:2, 1:2) .EQ. 0_I4B), &
          "rank 5: block is zero")
  CALL OK(SUM(a) .EQ. 243_I4B - 16_I4B, &
          "rank 5: other entries are kept")
END BLOCK

! Test 6: rank 6
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:, :, :, :, :, :)

  ALLOCATE (a(3, 3, 3, 3, 3, 3))
  a = 1_I4B
  CALL Reallocate(a, 2_I4B, 1_I4B, 2_I4B, 2_I4B, 2_I4B, 2_I4B, &
                  isExpand=.TRUE.)
  CALL OK(ALL(SHAPE(a) .EQ. 3_I4B), "rank 6: shape is kept")
  CALL OK(ALL(a(1:2, 1:1, 1:2, 1:2, 1:2, 1:2) .EQ. 0_I4B), &
          "rank 6: block is zero")
  CALL OK(SUM(a) .EQ. 729_I4B - 32_I4B, &
          "rank 6: other entries are kept")
END BLOCK

! Test 7: rank 7
BLOCK
  INTEGER(I4B), ALLOCATABLE :: a(:, :, :, :, :, :, :)

  ALLOCATE (a(3, 3, 3, 3, 3, 3, 3))
  a = 1_I4B
  CALL Reallocate(a, 2_I4B, 1_I4B, 2_I4B, 2_I4B, 2_I4B, 2_I4B, 2_I4B, &
                  isExpand=.TRUE.)
  CALL OK(ALL(SHAPE(a) .EQ. 3_I4B), "rank 7: shape is kept")
  CALL OK(ALL(a(1:2, 1:1, 1:2, 1:2, 1:2, 1:2, 1:2) .EQ. 0_I4B), &
          "rank 7: block is zero")
  CALL OK(SUM(a) .EQ. 2187_I4B - 64_I4B, &
          "rank 7: other entries are kept")
END BLOCK

END PROGRAM main
