!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Reallocate six real vectors and A, IA, JA with isExpand

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReallocateUtility, ONLY: Reallocate
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), ALLOCATABLE :: v1(:), v2(:), v3(:), v4(:), v5(:), v6(:)

! Test 1: six vectors that are not allocated, expandFactor is not used
CALL Reallocate(v1, 1_I4B, v2, 2_I4B, v3, 3_I4B, v4, 4_I4B, &
                v5, 5_I4B, v6, 6_I4B, isExpand=.TRUE., &
                expandFactor=3_I4B)
CALL OK(ALL([SIZE(v1), SIZE(v2), SIZE(v3), SIZE(v4), SIZE(v5), &
             SIZE(v6)] .EQ. [1, 2, 3, 4, 5, 6]), "sizes are 1 to 6")
CALL OK(ALL(v1 .EQ. 0.0_DFP) .AND. ALL(v2 .EQ. 0.0_DFP) .AND. &
        ALL(v3 .EQ. 0.0_DFP) .AND. ALL(v4 .EQ. 0.0_DFP) .AND. &
        ALL(v5 .EQ. 0.0_DFP) .AND. ALL(v6 .EQ. 0.0_DFP), &
        "all vectors are zero")

! Test 2: isExpand, v1 and v2 grow, v3 to v6 are kept
v1 = 1.0_DFP
v2 = 1.0_DFP
v3 = 1.0_DFP
v4 = 1.0_DFP
v5 = 1.0_DFP
v6 = 1.0_DFP
CALL Reallocate(v1, 3_I4B, v2, 3_I4B, v3, 3_I4B, v4, 3_I4B, &
                v5, 3_I4B, v6, 3_I4B, isExpand=.TRUE., &
                expandFactor=2_I4B)
CALL OK(ALL([SIZE(v1), SIZE(v2), SIZE(v3), SIZE(v4), SIZE(v5), &
             SIZE(v6)] .EQ. [6, 6, 3, 4, 5, 6]), &
        "v1 and v2 have 3 * 2 entries, the others keep their size")
CALL OK(ALL(v1 .EQ. 0.0_DFP) .AND. ALL(v2 .EQ. 0.0_DFP), &
        "the new v1 and v2 are zero")
CALL OK(ALL(v3 .EQ. 0.0_DFP), "v3 is zero")
CALL OK(ALL(v4(1:3) .EQ. 0.0_DFP) .AND. ALL(v4(4:) .EQ. 1.0_DFP), &
        "only v4(1:3) is zero")
CALL OK(ALL(v5(1:3) .EQ. 0.0_DFP) .AND. ALL(v5(4:) .EQ. 1.0_DFP), &
        "only v5(1:3) is zero")
CALL OK(ALL(v6(1:3) .EQ. 0.0_DFP) .AND. ALL(v6(4:) .EQ. 1.0_DFP), &
        "only v6(1:3) is zero")

! Test 3: without isExpand every vector gets the requested size
CALL Reallocate(v1, 2_I4B, v2, 2_I4B, v3, 2_I4B, v4, 2_I4B, &
                v5, 2_I4B, v6, 2_I4B)
CALL OK(ALL([SIZE(v1), SIZE(v2), SIZE(v3), SIZE(v4), SIZE(v5), &
             SIZE(v6)] .EQ. 2), "all sizes are 2")
CALL OK(ALL(v6 .EQ. 0.0_DFP), "v6 is zero")

! Test 4: A, IA and JA, only JA is too small
BLOCK
  REAL(DFP), ALLOCATABLE :: A(:)
  INTEGER(I4B), ALLOCATABLE :: IA(:), JA(:)

  CALL Reallocate(A, 5_I4B, IA, 4_I4B, JA, 2_I4B)
  A = 1.0_DFP
  IA = 1_I4B
  JA = 1_I4B
  CALL Reallocate(A, 2_I4B, IA, 3_I4B, JA, 3_I4B, isExpand=.TRUE., &
                  expandFactor=2_I4B)
  CALL OK(ALL(A .EQ. [0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP]), &
          "A is kept, only A(1:2) is zero")
  CALL OK(ALL(IA .EQ. [0_I4B, 0_I4B, 0_I4B, 1_I4B]), &
          "IA is kept, only IA(1:3) is zero")
  CALL OK(SIZE(JA) .EQ. 6_I4B, "JA has 3 * 2 entries")
  CALL OK(ALL(JA .EQ. 0_I4B), "the new JA is zero")
END BLOCK

! Test 5: A and IA, only IA is too small
BLOCK
  REAL(DFP), ALLOCATABLE :: A(:)
  INTEGER(I4B), ALLOCATABLE :: IA(:)

  CALL Reallocate(A, 3_I4B, IA, 2_I4B)
  A = 1.0_DFP
  IA = 1_I4B
  CALL Reallocate(A, 1_I4B, IA, 3_I4B, isExpand=.TRUE., &
                  expandFactor=2_I4B)
  CALL OK(ALL(A .EQ. [0.0_DFP, 1.0_DFP, 1.0_DFP]), &
          "A is kept, only A(1) is zero")
  CALL OK(SIZE(IA) .EQ. 6_I4B, "IA has 3 * 2 entries")
  CALL OK(ALL(IA .EQ. 0_I4B), "the new IA is zero")
END BLOCK

END PROGRAM main
