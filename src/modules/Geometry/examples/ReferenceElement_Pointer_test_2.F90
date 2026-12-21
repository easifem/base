!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: ReferenceElement_Pointer for high order and unsupported types
!
! Description:
!   ReferenceElement_Pointer returns a null pointer when it does not
!   support the element type. Check the result with ASSOCIATED. Debug
!   builds print error messages for the unsupported types of this test.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Quadrangle25
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle15
USE GlobalData, ONLY: Triangle28
USE GlobalData, ONLY: Triangle9
USE ReferenceElement_Method, ONLY: ReferenceElement_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

CLASS(ReferenceElement_), POINTER :: p
LOGICAL :: isok

! Test 1: high order quadrangle
p => ReferenceElement_Pointer(xidim=2_I4B, nsd=2_I4B, &
                              elemType=Quadrangle25, ipType=Equidistance)
isok = IsElem(p, Quadrangle25, 25_I4B)
CALL OK(isok, "Quadrangle25: name and nodes")

! Test 2: Triangle28 gives a valid element or a null pointer
p => ReferenceElement_Pointer(xidim=2_I4B, nsd=2_I4B, &
                              elemType=Triangle28, ipType=Equidistance)
isok = IsElem(p, Triangle28, 28_I4B) .OR. .NOT. ASSOCIATED(p)
CALL OK(isok, "Triangle28: valid or null")

! Test 3: unsupported input gives a null pointer
p => ReferenceElement_Pointer(xidim=2_I4B, nsd=2_I4B, elemType=-1_I4B, &
                              ipType=Equidistance)
CALL OK(.NOT. ASSOCIATED(p), "unknown elemType: null")
p => ReferenceElement_Pointer(xidim=2_I4B, nsd=2_I4B, elemType=Line2, &
                              ipType=Equidistance)
CALL OK(.NOT. ASSOCIATED(p), "elemType does not match xidim: null")
p => ReferenceElement_Pointer(xidim=4_I4B, nsd=3_I4B, elemType=Line2, &
                              ipType=Equidistance)
CALL OK(.NOT. ASSOCIATED(p), "xidim is 4: null")

! Test 4: high order prism; a prism with 15 nodes is not supported
p => ReferenceElement_Pointer(xidim=3_I4B, nsd=3_I4B, elemType=Prism18, &
                              ipType=Equidistance)
isok = IsElem(p, Prism18, 18_I4B)
CALL OK(isok, "Prism18: name and nodes")
p => ReferenceElement_Pointer(xidim=3_I4B, nsd=3_I4B, elemType=Prism15, &
                              ipType=Equidistance)
CALL OK(.NOT. ASSOCIATED(p), "Prism15: null")

! Test 5: complete elements work, incomplete elements give null
p => ReferenceElement_Pointer(xidim=3_I4B, nsd=3_I4B, &
                              elemType=Hexahedron27, ipType=Equidistance)
isok = IsElem(p, Hexahedron27, 27_I4B)
CALL OK(isok, "Hexahedron27: name and nodes")
p => ReferenceElement_Pointer(xidim=3_I4B, nsd=3_I4B, &
                              elemType=Hexahedron20, ipType=Equidistance)
CALL OK(.NOT. ASSOCIATED(p), "Hexahedron20: null")
p => ReferenceElement_Pointer(xidim=2_I4B, nsd=2_I4B, &
                              elemType=Quadrangle9, ipType=Equidistance)
isok = IsElem(p, Quadrangle9, 9_I4B)
CALL OK(isok, "Quadrangle9: name and nodes")
p => ReferenceElement_Pointer(xidim=2_I4B, nsd=2_I4B, &
                              elemType=Quadrangle8, ipType=Equidistance)
CALL OK(.NOT. ASSOCIATED(p), "Quadrangle8: null")
p => ReferenceElement_Pointer(xidim=2_I4B, nsd=2_I4B, &
                              elemType=Triangle15, ipType=Equidistance)
isok = IsElem(p, Triangle15, 15_I4B)
CALL OK(isok, "Triangle15: name and nodes")
p => ReferenceElement_Pointer(xidim=2_I4B, nsd=2_I4B, &
                              elemType=Triangle9, ipType=Equidistance)
CALL OK(.NOT. ASSOCIATED(p), "Triangle9: null")

CONTAINS

! True if obj points to an element with this name and number of nodes
FUNCTION IsElem(obj, name, tnodes) RESULT(ans)
  CLASS(ReferenceElement_), POINTER, INTENT(IN) :: obj
  INTEGER(I4B), INTENT(IN) :: name, tnodes
  LOGICAL :: ans
  ans = ASSOCIATED(obj)
  IF (ans) ans = obj%name .EQ. name
  IF (ans) ans = SIZE(obj%xij, 2) .EQ. tnodes
END FUNCTION IsElem

END PROGRAM main
