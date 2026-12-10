!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing the face topology made by Initiate (issue #641)

PROGRAM main
USE BaseType, ONLY: ReferencePyramid_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: FacetMatrix
USE ReferencePyramid_Method, ONLY: Initiate
USE ReferencePyramid_Method, ONLY: Measure_Simplex_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Face 1 is the quadrangle base, faces 2 to 5 are triangles
INTEGER(I4B), PARAMETER :: tnodes(5) = [4, 3, 3, 3, 3]
INTEGER(I4B), PARAMETER :: nodes(4, 5) = RESHAPE([ &
                           1, 4, 3, 2, &
                           2, 3, 5, 0, &
                           3, 4, 5, 0, &
                           1, 5, 4, 0, &
                           1, 2, 5, 0], [4, 5])

TYPE(ReferencePyramid_) :: obj
REAL(DFP) :: xij(3, 5)
INTEGER(I4B) :: names(5)

names = Triangle3
names(1) = Quadrangle4

! Biunit pyramid: square base on z=0 and apex at (0, 0, 1)
xij(:, 1) = [-1.0_DFP, -1.0_DFP, 0.0_DFP]
xij(:, 2) = [1.0_DFP, -1.0_DFP, 0.0_DFP]
xij(:, 3) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 4) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
xij(:, 5) = [0.0_DFP, 0.0_DFP, 1.0_DFP]

CALL Initiate(obj=obj, nsd=3_I4B, xij=xij)

! Test 1: the faces follow the 5 points and the 8 edges in topology
BLOCK
  LOGICAL :: isok
  INTEGER(I4B) :: ii, n

  isok = .TRUE.
  DO ii = 1, 5
    n = tnodes(ii)
    isok = isok .AND. obj%topology(13 + ii)%name == names(ii)
    isok = isok .AND. obj%topology(13 + ii)%xiDimension == 2
    isok = isok .AND. SIZE(obj%topology(13 + ii)%nptrs) == n
    IF (isok) isok = ALL(obj%topology(13 + ii)%nptrs == nodes(1:n, ii))
  END DO
  CALL OK(isok, "Initiate: name and nodes of each face")
END BLOCK

! Test 2: facet matrix has columns name, xiDimension, size and 4 nodes
BLOCK
  INTEGER(I4B), ALLOCATABLE :: fm(:, :)
  LOGICAL :: isok

  fm = FacetMatrix(obj)
  isok = ALL(SHAPE(fm) == [5, 7])
  CALL OK(isok, "FacetMatrix: shape is 5 by 7")
  IF (isok) THEN
    CALL OK(ALL(fm(:, 1) == names) .AND. ALL(fm(:, 3) == tnodes), &
            "FacetMatrix: face name and size")
    CALL OK(ALL(fm(:, 4:7) == TRANSPOSE(nodes)), &
            "FacetMatrix: face nodes")

    ! The volume uses the facet matrix: base area * height / 3
    CALL OK(ABS(Measure_Simplex_Pyramid(obj, xij) - 4.0_DFP / 3.0_DFP) &
            < 1.0E-10_DFP, "Measure_Simplex_Pyramid: volume is 4/3")
  END IF
END BLOCK
END PROGRAM main
