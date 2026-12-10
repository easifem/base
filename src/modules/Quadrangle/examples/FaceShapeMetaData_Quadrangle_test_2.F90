!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing FaceShapeMetaData_Quadrangle with a constant face,
! which needs INTENT(IN)

PROGRAM main
USE GlobalData, ONLY: I4B
USE ReferenceQuadrangle_Method, ONLY: FaceShapeMetaData_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: face(4) = [7, 3, 9, 5]

! Test 1: the face is a constant
! Rotated: [3, 9, 5, 7]. Canonical: [3, 7, 5, 9].
BLOCK
  INTEGER(I4B) :: sorted(4), orient(3)

  CALL FaceShapeMetaData_Quadrangle(face=face, sorted_face=sorted, &
                                    faceOrient=orient)
  CALL OK(ALL(sorted .EQ. [3, 7, 5, 9]), "constant face: sorted_face")
  CALL OK(ALL(orient .EQ. [1, 1, -1]), "constant face: faceOrient")
END BLOCK

END PROGRAM main
