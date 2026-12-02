!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing Initiate, ReferencePyramid and ReferencePyramid_Pointer

PROGRAM main
USE BaseType, ONLY: ReferencePyramid_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Pyramid
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE ReferencePyramid_Method, ONLY: Initiate
USE ReferencePyramid_Method, ONLY: ReferencePyramid
USE ReferencePyramid_Method, ONLY: ReferencePyramid_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferencePyramid_) :: obj
REAL(DFP) :: xij(3, 5)

! Biunit pyramid: square base on z=0 and apex at (0, 0, 1)
xij(:, 1) = [-1.0_DFP, -1.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, -1.0_DFP, 0.0_DFP]
xij(:, 3) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 4) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 5) = [0.0_DFP, 0.0_DFP, 1.0_DFP]

CALL Initiate(obj=obj, nsd=3_I4B, xij=xij)

! Test 1: scalar data of the reference element
BLOCK
  CALL OK(obj%name == Pyramid .AND. obj%order == 1 .AND. &
          obj%nsd == 3 .AND. obj%xiDimension == 3, &
          "Initiate: name, order, nsd and xiDimension")
  CALL OK(ALL(obj%entityCounts == [5, 8, 5, 1]), &
          "Initiate: entity counts")
  CALL OK(MAXVAL(ABS(obj%xij - xij)) < 1.0E-12_DFP, &
          "Initiate: given coordinates are stored")
END BLOCK

! Test 2: point and edge topology
BLOCK
  LOGICAL :: isok
  INTEGER(I4B) :: ii
  isok = SIZE(obj%topology) == 19
  DO ii = 1, 5
    isok = isok .AND. obj%topology(ii)%name == Point
  END DO
  DO ii = 6, 13
    isok = isok .AND. obj%topology(ii)%name == Line2
  END DO
  CALL OK(isok, "Initiate: point and edge topology")
  CALL OK(ALL(obj%topology(6)%nptrs == [1, 2]), &
          "Initiate: first edge is 1-2")
END BLOCK

! Test 3: face topology, face 1 is the quadrangle base
BLOCK
  LOGICAL :: isok
  INTEGER(I4B) :: ii
  isok = obj%topology(14)%name == Quadrangle4
  isok = isok .AND. SIZE(obj%topology(14)%nptrs) == 4
  IF (isok) isok = ALL(obj%topology(14)%nptrs == [1, 4, 3, 2])
  DO ii = 15, 18
    isok = isok .AND. obj%topology(ii)%name == Triangle3
    isok = isok .AND. SIZE(obj%topology(ii)%nptrs) == 3
  END DO
  CALL OK(isok, "Initiate: face topology")
END BLOCK

! Test 4: cell topology
BLOCK
  CALL OK(obj%topology(19)%name == Pyramid .AND. &
          ALL(obj%topology(19)%nptrs == [1, 2, 3, 4, 5]), &
          "Initiate: cell topology")
END BLOCK

! Test 5: function and pointer constructors give the same object
BLOCK
  TYPE(ReferencePyramid_) :: obj2
  CLASS(ReferencePyramid_), POINTER :: ptr
  obj2 = ReferencePyramid(nsd=3_I4B, xij=xij)
  ptr => ReferencePyramid_Pointer(nsd=3_I4B, xij=xij)
  CALL OK(obj2%name == obj%name .AND. &
          ALL(obj2%entityCounts == obj%entityCounts), &
          "ReferencePyramid: same as Initiate")
  CALL OK(ASSOCIATED(ptr), "ReferencePyramid_Pointer: allocated")
  IF (ASSOCIATED(ptr)) THEN
    CALL OK(ALL(ptr%entityCounts == obj%entityCounts), &
            "ReferencePyramid_Pointer: same as Initiate")
    DEALLOCATE (ptr)
  END IF
END BLOCK
END PROGRAM main
