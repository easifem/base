!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing GetFaceElemType_Hexahedron for Hexahedron125 and for an
! unknown element type

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceHexahedron_
USE BaseType, ONLY: TypeInterpolationOpt
USE GlobalData, ONLY: Hexahedron125
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle25
USE GlobalData, ONLY: Triangle3
USE ReferenceHexahedron_Method, ONLY: GetFaceElemType_Hexahedron
USE ReferenceHexahedron_Method, ONLY: HighorderElement_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: one face of Hexahedron125
BLOCK
  INTEGER(I4B) :: faceElemType, tFaceNodes

  CALL GetFaceElemType_Hexahedron(elemType=Hexahedron125, &
                                  localFaceNumber=1_I4B, &
                                  faceElemType=faceElemType, &
                                  tFaceNodes=tFaceNodes)
  CALL OK(faceElemType .EQ. Quadrangle25, &
          "Hexahedron125 face 1: Quadrangle25")
  CALL OK(tFaceNodes .EQ. 25, "Hexahedron125 face 1: 25 nodes")
END BLOCK

! Test 2: all faces of an unknown element type
BLOCK
  INTEGER(I4B) :: faceElemType(6), tFaceNodes(6)

  faceElemType = -1
  tFaceNodes = -1
  CALL GetFaceElemType_Hexahedron(elemType=Triangle3, &
                                  faceElemType=faceElemType, &
                                  tFaceNodes=tFaceNodes)
  CALL OK(ALL(faceElemType .EQ. 0), "unknown type: faceElemType is 0")
  CALL OK(ALL(tFaceNodes .EQ. 0), "unknown type: tFaceNodes is 0")
END BLOCK

! Test 3: one face of an unknown element type
BLOCK
  INTEGER(I4B) :: faceElemType, tFaceNodes

  CALL GetFaceElemType_Hexahedron(elemType=Triangle3, &
                                  localFaceNumber=1_I4B, &
                                  faceElemType=faceElemType, &
                                  tFaceNodes=tFaceNodes)
  CALL OK(faceElemType .EQ. 0, "unknown type, face 1: faceElemType is 0")
  CALL OK(tFaceNodes .EQ. 0, "unknown type, face 1: tFaceNodes is 0")
END BLOCK

! Test 4: the order 4 element. The 125 points and the 12 edges come before
! the faces in the topology.
BLOCK
  TYPE(ReferenceHexahedron_) :: ref
  TYPE(ReferenceElement_) :: high

  ref = ReferenceHexahedron(nsd=3_I4B)
  CALL HighorderElement_Hexahedron( &
    refelem=ref, order=4_I4B, obj=high, &
    ipType=TypeInterpolationOpt%Equidistance)
  CALL OK(high%name .EQ. Hexahedron125, "order 4: Hexahedron125")
  CALL OK(high%topology(138)%name .EQ. Quadrangle25, &
          "order 4: face 1 is Quadrangle25")
  CALL OK(SIZE(high%topology(138)%nptrs) .EQ. 25, &
          "order 4: face 1 has 25 nodes")
END BLOCK

END PROGRAM main
