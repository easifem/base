!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Reallocate real arrays of rank 3 to 7 with isExpand
!
! Each block fills an array with ones and asks for a smaller shape. The
! array must keep its shape, and only the leading block must be zero.
! Then one extent is too small, so the array grows and is zero
! everywhere.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReallocateUtility, ONLY: Reallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: rank 3
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:, :, :)

  ALLOCATE (a(3, 3, 3))
  a = 1.0_DFP
  CALL Reallocate(a, 2_I4B, 1_I4B, 2_I4B, isExpand=.TRUE.)
  CALL OK(ALL(SHAPE(a) .EQ. 3_I4B), "rank 3: shape is kept")
  CALL OK(ALL(a(1:2, 1:1, 1:2) .EQ. 0.0_DFP), "rank 3: block is zero")
  CALL OK(COUNT(a .EQ. 1.0_DFP) .EQ. 27_I4B - 4_I4B, &
          "rank 3: other entries are kept")

  CALL Reallocate(a, 1_I4B, 4_I4B, 1_I4B, isExpand=.TRUE., &
                  expandFactor=2_I4B)
  CALL OK(ALL(SHAPE(a) .EQ. [3_I4B, 8_I4B, 3_I4B]), &
          "rank 3: only extent 2 grows")
  CALL OK(ALL(a .EQ. 0.0_DFP), "rank 3: new array is zero")
END BLOCK

! Test 2: rank 4
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:, :, :, :)

  ALLOCATE (a(3, 3, 3, 3))
  a = 1.0_DFP
  CALL Reallocate(a, 2_I4B, 1_I4B, 2_I4B, 2_I4B, isExpand=.TRUE.)
  CALL OK(ALL(SHAPE(a) .EQ. 3_I4B), "rank 4: shape is kept")
  CALL OK(ALL(a(1:2, 1:1, 1:2, 1:2) .EQ. 0.0_DFP), &
          "rank 4: block is zero")
  CALL OK(COUNT(a .EQ. 1.0_DFP) .EQ. 81_I4B - 8_I4B, &
          "rank 4: other entries are kept")

  CALL Reallocate(a, 1_I4B, 4_I4B, 1_I4B, 1_I4B, isExpand=.TRUE., &
                  expandFactor=2_I4B)
  CALL OK(ALL(SHAPE(a) .EQ. [3_I4B, 8_I4B, 3_I4B, 3_I4B]), &
          "rank 4: only extent 2 grows")
  CALL OK(ALL(a .EQ. 0.0_DFP), "rank 4: new array is zero")
END BLOCK

! Test 3: rank 5
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:, :, :, :, :)

  ALLOCATE (a(3, 3, 3, 3, 3))
  a = 1.0_DFP
  CALL Reallocate(a, 2_I4B, 1_I4B, 2_I4B, 2_I4B, 2_I4B, &
                  isExpand=.TRUE.)
  CALL OK(ALL(SHAPE(a) .EQ. 3_I4B), "rank 5: shape is kept")
  CALL OK(ALL(a(1:2, 1:1, 1:2, 1:2, 1:2) .EQ. 0.0_DFP), &
          "rank 5: block is zero")
  CALL OK(COUNT(a .EQ. 1.0_DFP) .EQ. 243_I4B - 16_I4B, &
          "rank 5: other entries are kept")

  CALL Reallocate(a, 1_I4B, 4_I4B, 1_I4B, 1_I4B, 1_I4B, &
                  isExpand=.TRUE., expandFactor=2_I4B)
  CALL OK(ALL(SHAPE(a) .EQ. [3_I4B, 8_I4B, 3_I4B, 3_I4B, 3_I4B]), &
          "rank 5: only extent 2 grows")
  CALL OK(ALL(a .EQ. 0.0_DFP), "rank 5: new array is zero")
END BLOCK

! Test 4: rank 6
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:, :, :, :, :, :)

  ALLOCATE (a(3, 3, 3, 3, 3, 3))
  a = 1.0_DFP
  CALL Reallocate(a, 2_I4B, 1_I4B, 2_I4B, 2_I4B, 2_I4B, 2_I4B, &
                  isExpand=.TRUE.)
  CALL OK(ALL(SHAPE(a) .EQ. 3_I4B), "rank 6: shape is kept")
  CALL OK(ALL(a(1:2, 1:1, 1:2, 1:2, 1:2, 1:2) .EQ. 0.0_DFP), &
          "rank 6: block is zero")
  CALL OK(COUNT(a .EQ. 1.0_DFP) .EQ. 729_I4B - 32_I4B, &
          "rank 6: other entries are kept")

  CALL Reallocate(a, 1_I4B, 4_I4B, 1_I4B, 1_I4B, 1_I4B, 1_I4B, &
                  isExpand=.TRUE., expandFactor=2_I4B)
  CALL OK(ALL(SHAPE(a) .EQ. [3_I4B, 8_I4B, 3_I4B, 3_I4B, 3_I4B, &
                             3_I4B]), "rank 6: only extent 2 grows")
  CALL OK(ALL(a .EQ. 0.0_DFP), "rank 6: new array is zero")
END BLOCK

! Test 5: rank 7
BLOCK
  REAL(DFP), ALLOCATABLE :: a(:, :, :, :, :, :, :)

  ALLOCATE (a(3, 3, 3, 3, 3, 3, 3))
  a = 1.0_DFP
  CALL Reallocate(a, 2_I4B, 1_I4B, 2_I4B, 2_I4B, 2_I4B, 2_I4B, 2_I4B, &
                  isExpand=.TRUE.)
  CALL OK(ALL(SHAPE(a) .EQ. 3_I4B), "rank 7: shape is kept")
  CALL OK(ALL(a(1:2, 1:1, 1:2, 1:2, 1:2, 1:2, 1:2) .EQ. 0.0_DFP), &
          "rank 7: block is zero")
  CALL OK(COUNT(a .EQ. 1.0_DFP) .EQ. 2187_I4B - 64_I4B, &
          "rank 7: other entries are kept")

  CALL Reallocate(a, 1_I4B, 4_I4B, 1_I4B, 1_I4B, 1_I4B, 1_I4B, 1_I4B, &
                  isExpand=.TRUE., expandFactor=2_I4B)
  CALL OK(ALL(SHAPE(a) .EQ. [3_I4B, 8_I4B, 3_I4B, 3_I4B, 3_I4B, &
                             3_I4B, 3_I4B]), &
          "rank 7: only extent 2 grows")
  CALL OK(ALL(a .EQ. 0.0_DFP), "rank 7: new array is zero")
END BLOCK

END PROGRAM main
