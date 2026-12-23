!> author: Shion Shimizu
! date: 2026-12-23
! summary: Reallocate for complex arrays of rank 1 to 3
!
! The complex overloads follow the rules of the real ones. A new array
! is zero. An array of the right shape is kept and set to zero. An
! array of another shape is reallocated.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE ReallocateUtility, ONLY: Reallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

COMPLEX(REAL64), PARAMETER :: zero64 = (0.0_REAL64, 0.0_REAL64)
COMPLEX(REAL64), PARAMETER :: one64 = (1.0_REAL64, -1.0_REAL64)
COMPLEX(REAL32), PARAMETER :: zero32 = (0.0_REAL32, 0.0_REAL32)
COMPLEX(REAL64), ALLOCATABLE :: c1(:), c2(:, :), c3(:, :, :)
COMPLEX(REAL32), ALLOCATABLE :: d1(:), d2(:, :), d3(:, :, :)

! Test 1: vector, allocate, keep, reallocate
CALL Reallocate(c1, 4_I4B)
CALL OK(SIZE(c1) .EQ. 4, "vector, allocated")
CALL OK(ALL(c1 .EQ. zero64), "vector, zero")

c1 = one64
CALL Reallocate(c1, 4_I4B)
CALL OK(ALL(c1 .EQ. zero64), "vector, kept and set to zero")

CALL Reallocate(c1, 6_I4B)
CALL OK(SIZE(c1) .EQ. 6, "vector, reallocated")

! Test 2: vector with isExpand keeps a larger vector
c1 = one64
CALL Reallocate(c1, 3_I4B, isExpand=.TRUE.)
CALL OK(SIZE(c1) .EQ. 6, "vector, isExpand keeps the size")
CALL OK(ALL(c1(1:3) .EQ. zero64) .AND. ALL(c1(4:) .EQ. one64), &
        "vector, isExpand zeroes only the leading part")

CALL Reallocate(c1, 8_I4B, isExpand=.TRUE., expandFactor=2_I4B)
CALL OK(SIZE(c1) .EQ. 16, "vector, isExpand grows by expandFactor")

! Test 3: matrix, separate extents and shape vector
CALL Reallocate(c2, 3_I4B, 2_I4B)
CALL OK(ALL(SHAPE(c2) .EQ. [3, 2]), "matrix, allocated")
CALL OK(ALL(c2 .EQ. zero64), "matrix, zero")

CALL Reallocate(c2, [2_I4B, 5_I4B])
CALL OK(ALL(SHAPE(c2) .EQ. [2, 5]), "matrix, shape vector")

c2 = one64
CALL Reallocate(c2, 2_I4B, 5_I4B)
CALL OK(ALL(c2 .EQ. zero64), "matrix, kept and set to zero")

! Test 4: rank 3, separate extents and shape vector
CALL Reallocate(c3, 2_I4B, 3_I4B, 4_I4B)
CALL OK(ALL(SHAPE(c3) .EQ. [2, 3, 4]), "rank 3, allocated")
CALL OK(ALL(c3 .EQ. zero64), "rank 3, zero")

CALL Reallocate(c3, [4_I4B, 1_I4B, 2_I4B])
CALL OK(ALL(SHAPE(c3) .EQ. [4, 1, 2]), "rank 3, shape vector")

! Test 5: COMPLEX(REAL32) of rank 1 to 3
CALL Reallocate(d1, 5_I4B)
CALL OK(SIZE(d1) .EQ. 5 .AND. ALL(d1 .EQ. zero32), "REAL32, vector")

CALL Reallocate(d1, [7_I4B])
CALL OK(SIZE(d1) .EQ. 7, "REAL32, vector, shape vector")

CALL Reallocate(d2, 2_I4B, 3_I4B)
CALL OK(ALL(SHAPE(d2) .EQ. [2, 3]) .AND. ALL(d2 .EQ. zero32), &
        "REAL32, matrix")

CALL Reallocate(d2, [3_I4B, 1_I4B])
CALL OK(ALL(SHAPE(d2) .EQ. [3, 1]), "REAL32, matrix, shape vector")

CALL Reallocate(d3, 1_I4B, 2_I4B, 3_I4B)
CALL OK(ALL(SHAPE(d3) .EQ. [1, 2, 3]) .AND. ALL(d3 .EQ. zero32), &
        "REAL32, rank 3")

CALL Reallocate(d3, [2_I4B, 2_I4B, 2_I4B])
CALL OK(ALL(SHAPE(d3) .EQ. [2, 2, 2]), "REAL32, rank 3, shape vector")

END PROGRAM main
