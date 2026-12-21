! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(ReferenceElement_Method) ConstructorMethods
USE BaseMethod
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                       RefTopoReallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE RefTopoReallocate
INTEGER(I4B) :: tsize, ii
LOGICAL(LGT) :: isok

isok = ALLOCATED(obj)

IF (isok) THEN

  tsize = SIZE(obj)

  DO ii = 1, tsize
    CALL DEALLOCATE (obj(ii))
  END DO

  IF (tsize .NE. n) THEN
    DEALLOCATE (obj)
    ALLOCATE (obj(n))
  END IF

ELSE

  ALLOCATE (obj(n))

END IF

END PROCEDURE RefTopoReallocate

!----------------------------------------------------------------------------
!                                                                Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE RefTopoDeallocate
LOGICAL(LGT) :: isok
INTEGER(I4B) :: ii, tsize

isok = ALLOCATED(obj)

IF (isok) THEN
  tsize = SIZE(obj)

  DO ii = 1, tsize
    CALL DEALLOCATE (obj(ii))
  END DO

  DEALLOCATE (obj)

END IF

END PROCEDURE RefTopoDeallocate

!----------------------------------------------------------------------------
!                                                         ReferenceTopology
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_ReferenceTopology
CALL Reallocate(obj%nptrs, SIZE(nptrs))
obj%nptrs = nptrs
obj%name = name
obj%xiDimension = XiDimension(name)
END PROCEDURE refelem_ReferenceTopology

!----------------------------------------------------------------------------
!                                                            Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_Deallocate1
IF (ALLOCATED(obj%nptrs)) DEALLOCATE (obj%nptrs)
obj%name = 0_I4B
obj%XiDimension = 0_I4B
END PROCEDURE refelem_Deallocate1

!----------------------------------------------------------------------------
!                                                            Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_Deallocate2
INTEGER(I4B) :: ii
obj%domainName = "GENERAL"
obj%entityCounts = 0
obj%xiDimension = 0
obj%name = 0
obj%order = 0
obj%nsd = 0
obj%interpolationPointType = Equidistance
IF (ALLOCATED(obj%topology)) THEN
  DO ii = 1, SIZE(obj%topology)
    CALL DEALLOCATE (obj%topology(ii))
  END DO
  DEALLOCATE (obj%topology)
END IF
IF (ALLOCATED(obj%xiJ)) DEALLOCATE (obj%xiJ)
obj%highOrderElement => NULL()
END PROCEDURE refelem_Deallocate2

!----------------------------------------------------------------------------
!                                                                        NNE
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_NNE1
IF (ALLOCATED(obj%nptrs)) THEN
  ans = SIZE(obj%nptrs)
ELSE
  ans = 0
END IF
END PROCEDURE refelem_NNE1

!----------------------------------------------------------------------------
!                                                                        NNE
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_NNE2
IF (ALLOCATED(obj%XiJ)) THEN
  ans = SIZE(obj%XiJ, 2)
ELSE
  ans = 0
END IF
END PROCEDURE refelem_NNE2

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_Initiate1
obj%domainName = anotherobj%domainName
IF (ALLOCATED(anotherobj%xiJ)) THEN
  obj%xiJ = anotherobj%xiJ
ELSE IF (ALLOCATED(obj%xiJ)) THEN
  DEALLOCATE (obj%xiJ)
END IF
obj%entityCounts = anotherobj%entityCounts
obj%xiDimension = anotherobj%xiDimension
obj%nsd = anotherobj%nsd
obj%order = anotherobj%order
obj%name = anotherobj%name
obj%interpolationPointType = anotherobj%interpolationPointType
IF (ALLOCATED(anotherobj%topology)) THEN
  obj%topology = anotherobj%topology
ELSE IF (ALLOCATED(obj%topology)) THEN
  DEALLOCATE (obj%topology)
END IF
obj%highOrderElement => anotherobj%highOrderElement
END PROCEDURE refelem_Initiate1

!----------------------------------------------------------------------------
!                                                  ReferenceElement_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_constructor_1
CLASS(ReferenceElement_), POINTER :: refelem
INTEGER(I4B) :: elemOrder, topo
LOGICAL(LGT) :: isok

ans => NULL()

! topo is 0 when elemType is unknown or does not match xidim.
! A point ignores elemType.
topo = 0
IF (xidim .EQ. 0) THEN
  topo = TypeElemNameOpt%point
ELSE IF (XiDimension(elemType) .EQ. xidim) THEN
  topo = ElementTopology(elemType)
END IF

SELECT CASE (topo)
CASE (TypeElemNameOpt%point)
  refelem => ReferencePoint_Pointer(nsd=nsd)
CASE (TypeElemNameOpt%line)
  refelem => ReferenceLine_Pointer(nsd=nsd)
CASE (TypeElemNameOpt%triangle)
  refelem => ReferenceTriangle_Pointer(nsd=nsd)
CASE (TypeElemNameOpt%quadrangle)
  refelem => ReferenceQuadrangle_Pointer(nsd=nsd)
CASE (TypeElemNameOpt%tetrahedron)
  refelem => ReferenceTetrahedron_Pointer(nsd=nsd)
CASE (TypeElemNameOpt%hexahedron)
  refelem => ReferenceHexahedron_Pointer(nsd=nsd)
CASE (TypeElemNameOpt%prism)
  refelem => ReferencePrism_Pointer(nsd=nsd)
CASE (TypeElemNameOpt%pyramid)
  refelem => ReferencePyramid_Pointer(nsd=nsd)
CASE DEFAULT
  refelem => NULL()
END SELECT

IF (ASSOCIATED(refelem)) THEN
  elemOrder = 1
  IF (xidim .NE. 0) elemOrder = ElementOrder(elemType)

  IF (elemOrder .EQ. 1) THEN
    ans => refelem
  ELSE
    IF (elemOrder .GT. 1) THEN
      ALLOCATE (ans, MOLD=refelem)
      CALL refelem%highOrderElement(order=elemOrder, ipType=ipType, &
                                    highOrderObj=ans)
    END IF
    CALL DEALLOCATE (refelem)
    DEALLOCATE (refelem)
  END IF
  refelem => NULL()
END IF

isok = ASSOCIATED(ans)

! The name is 0 when highOrderElement does not support the order
IF (isok) THEN
  isok = ans%name .NE. 0
  ! highOrderElement builds only complete elements, for example a
  ! Hexahedron27 for Hexahedron20
  IF (elemOrder .GT. 1) isok = ans%name .EQ. elemType
  IF (.NOT. isok) THEN
    CALL DEALLOCATE (ans)
    DEALLOCATE (ans)
    ans => NULL()
  END IF
END IF

IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL Errormsg(msg="elemType is not supported, or it does not match xidim", &
                routine="refelem_Constructor_1()", file=__FILE__, &
                line=__LINE__, unitno=stderr)
#endif
  RETURN
END IF

ans%interpolationPointType = ipType
END PROCEDURE refelem_constructor_1

!----------------------------------------------------------------------------
!                                                  ReferenceElement_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_constructor_2
ans => NULL()

SELECT TYPE (refelem)
TYPE IS (ReferencePoint_)
  ALLOCATE (ReferencePoint_ :: ans)
TYPE IS (ReferenceLine_)
  ALLOCATE (ReferenceLine_ :: ans)
TYPE IS (ReferenceTriangle_)
  ALLOCATE (ReferenceTriangle_ :: ans)
TYPE IS (ReferenceQuadrangle_)
  ALLOCATE (ReferenceQuadrangle_ :: ans)
TYPE IS (ReferenceTetrahedron_)
  ALLOCATE (ReferenceTetrahedron_ :: ans)
TYPE IS (ReferenceHexahedron_)
  ALLOCATE (ReferenceHexahedron_ :: ans)
TYPE IS (ReferencePrism_)
  ALLOCATE (ReferencePrism_ :: ans)
TYPE IS (ReferencePyramid_)
  ALLOCATE (ReferencePyramid_ :: ans)
CLASS DEFAULT
  SELECT CASE (ElementTopology(refelem%name))
  CASE (TypeElemNameOpt%point)
    ALLOCATE (ReferencePoint_ :: ans)
  CASE (TypeElemNameOpt%line)
    ALLOCATE (ReferenceLine_ :: ans)
  CASE (TypeElemNameOpt%triangle)
    ALLOCATE (ReferenceTriangle_ :: ans)
  CASE (TypeElemNameOpt%quadrangle)
    ALLOCATE (ReferenceQuadrangle_ :: ans)
  CASE (TypeElemNameOpt%tetrahedron)
    ALLOCATE (ReferenceTetrahedron_ :: ans)
  CASE (TypeElemNameOpt%hexahedron)
    ALLOCATE (ReferenceHexahedron_ :: ans)
  CASE (TypeElemNameOpt%prism)
    ALLOCATE (ReferencePrism_ :: ans)
  CASE (TypeElemNameOpt%pyramid)
    ALLOCATE (ReferencePyramid_ :: ans)
  CASE DEFAULT
    ans => NULL()
  END SELECT
END SELECT

IF (.NOT. ASSOCIATED(ans)) THEN
#ifdef DEBUG_VER
  CALL Errormsg(msg="refelem%name is not a supported element type", &
                routine="refelem_Constructor_2()", file=__FILE__, &
                line=__LINE__, unitno=stderr)
#endif
  RETURN
END IF

ans = refelem
END PROCEDURE refelem_constructor_2

!----------------------------------------------------------------------------
!                                                              getnptrs
!----------------------------------------------------------------------------

MODULE PROCEDURE refelem_getnptrs
INTEGER(I4B) :: ii, tsize
LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
isok = ALLOCATED(obj%topology)
IF (.NOT. isok) THEN
  CALL Reallocate(ans, 0)
  RETURN
END IF
#endif

ii = SUM(obj%entityCounts)

#ifdef DEBUG_VER
tsize = SIZE(obj%topology)
isok = ii .LE. tsize

IF (.NOT. isok) THEN
  CALL Reallocate(ans, 0)
  RETURN
END IF

isok = ALLOCATED(obj%topology(ii)%nptrs)

IF (.NOT. isok) THEN
  CALL Reallocate(ans, 0)
  RETURN
END IF
#endif

ans = obj%topology(ii)%nptrs
END PROCEDURE refelem_getnptrs

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE ConstructorMethods
