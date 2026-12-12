!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Reallocate with a bad expandFactor still gives enough entries

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReallocateUtility, ONLY: Reallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! 4 * bigFac does not fit in INTEGER(I4B)
INTEGER(I4B), PARAMETER :: bigFac = 1073741824_I4B
INTEGER(I4B), ALLOCATABLE :: v1(:), v2(:), ia(:)
REAL(DFP), ALLOCATABLE :: r1(:), r2(:, :), r4(:, :, :, :), a(:)

! Test 1: one vector with a zero, a negative and a too large factor
CALL Reallocate(r1, 2_I4B)
CALL Reallocate(r1, 5_I4B, isExpand=.TRUE., expandFactor=0_I4B)
CALL OK(SIZE(r1) .EQ. 5_I4B, "vector, expandFactor = 0")

CALL Reallocate(r1, 2_I4B)
CALL Reallocate(r1, 5_I4B, isExpand=.TRUE., expandFactor=-2_I4B)
CALL OK(SIZE(r1) .EQ. 5_I4B, "vector, expandFactor = -2")

CALL Reallocate(r1, 2_I4B)
CALL Reallocate(r1, 4_I4B, isExpand=.TRUE., expandFactor=bigFac)
CALL OK(SIZE(r1) .EQ. 4_I4B, "vector, overflow")

! Test 2: a valid factor still works
CALL Reallocate(r1, 2_I4B)
CALL Reallocate(r1, 5_I4B, isExpand=.TRUE., expandFactor=3_I4B)
CALL OK(SIZE(r1) .EQ. 15_I4B, "vector, expandFactor = 3")

! Test 3: matrix, only the second extent must grow
CALL Reallocate(r2, 3_I4B, 2_I4B)
CALL Reallocate(r2, 2_I4B, 4_I4B, isExpand=.TRUE., expandFactor=0_I4B)
CALL OK(ALL(SHAPE(r2) .EQ. [3, 4]), "matrix, expandFactor = 0")

! Test 4: rank-4 array
CALL Reallocate(r4, 1_I4B, 1_I4B, 1_I4B, 1_I4B)
CALL Reallocate(r4, 2_I4B, 1_I4B, 2_I4B, 1_I4B, isExpand=.TRUE., &
                expandFactor=0_I4B)
CALL OK(ALL(SHAPE(r4) .EQ. [2, 1, 2, 1]), "rank 4, expandFactor = 0")

! Test 5: two vectors in one call
CALL Reallocate(v1, 2_I4B, v2, 2_I4B)
CALL Reallocate(v1, 5_I4B, v2, 2_I4B, isExpand=.TRUE., &
                expandFactor=0_I4B)
CALL OK(SIZE(v1) .EQ. 5_I4B, "two vectors, v1 has grown")
CALL OK(SIZE(v2) .EQ. 2_I4B, "two vectors, v2 is kept")
CALL OK(ALL(v1 .EQ. 0_I4B), "two vectors, v1 is zero")

! Test 6: sparse storage vectors
CALL Reallocate(a, 2_I4B, ia, 2_I4B)
CALL Reallocate(a, 5_I4B, ia, 4_I4B, isExpand=.TRUE., &
                expandFactor=bigFac)
CALL OK(SIZE(ia) .EQ. 4_I4B, "sparse vectors, overflow")
CALL Reallocate(a, 2_I4B, ia, 2_I4B)
CALL Reallocate(a, 5_I4B, ia, 4_I4B, isExpand=.TRUE., &
                expandFactor=0_I4B)
CALL OK(SIZE(a) .EQ. 5_I4B .AND. SIZE(ia) .EQ. 4_I4B, &
        "sparse vectors, expandFactor = 0")

END PROGRAM main
