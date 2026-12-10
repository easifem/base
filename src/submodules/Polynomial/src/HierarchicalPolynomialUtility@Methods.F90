! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
! Vikas Sharma, Ph.D., vickysharma0812@gmail.com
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

SUBMODULE(HierarchicalPolynomialUtility) Methods
USE GlobalData, ONLY: stderr

USE ReferenceElement_Method, ONLY: XiDimension, &
                                   GetTotalNodes, &
                                   ElementTopology, &
                                   GetTotalEdges

USE ErrorHandling, ONLY: ErrorMsg

USE BaseType, ONLY: elemopt => TypeElemNameOpt

USE LineInterpolationUtility, ONLY: HeirarchicalBasis_Line_, &
                                    HeirarchicalBasisGradient_Line_, &
                                    GetTotalInDOF_Line

USE TriangleInterpolationUtility, ONLY: HeirarchicalBasis_Triangle_, &
                                        HeirarchicalBasisGradient_Triangle_, &
                                        GetTotalInDOF_Triangle

USE QuadrangleInterpolationUtility, ONLY: HeirarchicalBasis_Quadrangle_, &
                                      HeirarchicalBasisGradient_Quadrangle_, &
                                          GetTotalInDOF_Quadrangle

USE TetrahedronInterpolationUtility, ONLY: HeirarchicalBasis_Tetrahedron_, &
                                     HeirarchicalBasisGradient_Tetrahedron_, &
                                           GetTotalInDOF_Tetrahedron

USE HexahedronInterpolationUtility, ONLY: HeirarchicalBasis_Hexahedron_, &
                                      HeirarchicalBasisGradient_Hexahedron_, &
                                          GetTotalInDOF_Hexahedron

USE PrismInterpolationUtility, ONLY: GetTotalInDOF_Prism

USE PyramidInterpolationUtility, ONLY: GetTotalInDOF_Pyramid

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE HierarchicalDOF
INTEGER(I4B) :: ii
LOGICAL(LGT) :: isok

ans = 0

ii = HierarchicalVertexDOF(elemType=elemType)
ans = ans + ii

isok = PRESENT(cellOrder)
IF (isok) THEN
  ii = HierarchicalCellDOF(elemType=elemType, order=cellOrder)
  ans = ans + ii
END IF

isok = PRESENT(faceOrder)
IF (isok) THEN
  ii = HierarchicalFaceDOF(elemType=elemType, order=faceOrder)
  ans = ans + ii
END IF

isok = PRESENT(edgeOrder)
IF (isok) THEN
  ii = HierarchicalEdgeDOF(elemType=elemType, order=edgeOrder)
  ans = ans + ii
END IF

END PROCEDURE HierarchicalDOF

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE HierarchicalVertexDOF
ans = GetTotalNodes(ElementTopology(elemType))
END PROCEDURE HierarchicalVertexDOF

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE HierarchicalEdgeDOF
INTEGER(I4B) :: topo, ii, tedges

topo = ElementTopology(elemType)
ans = 0

SELECT CASE (topo)
CASE (elemopt%Tetrahedron, elemopt%Hexahedron, elemopt%Prism, elemopt%Pyramid)

  tedges = GetTotalEdges(topo)

  DO ii = 1, tedges
    ans = ans + GetTotalInDOF_Line(order=order(ii), baseContinuity="H1", &
                                   baseInterpolation="HEIRARCHICAL")
  END DO

END SELECT

END PROCEDURE HierarchicalEdgeDOF

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE HierarchicalFaceDOF
INTEGER(I4B) :: topo, jj, ii

topo = ElementTopology(elemType)

ans = 0

SELECT CASE (topo)
CASE (elemopt%Point)
  ans = 0

CASE (elemopt%Line)
  ans = 0

CASE (elemopt%Triangle)
  DO ii = 1, 3
    jj = GetTotalInDOF_Line(order=order(1, ii), baseContinuity="H1", &
                            baseInterpolation="HEIRARCHICAL")
    ans = ans + jj
  END DO

CASE (elemopt%Quadrangle)
  DO ii = 1, 4
    jj = GetTotalInDOF_Line(order=order(1, ii), baseContinuity="H1", &
                            baseInterpolation="HEIRARCHICAL")
    ans = ans + jj
  END DO

CASE (elemopt%Tetrahedron)
  DO ii = 1, 4
    jj = TriangleInDOF(order=order(1, ii))
    ans = ans + jj
  END DO

CASE (elemopt%Hexahedron)
  DO ii = 1, 6
    jj = QuadrangleInDOF(p=order(1, ii), q=order(2, ii))
    ans = ans + jj
  END DO

CASE (elemopt%Prism)
  ! faces 1 and 5 are triangles, faces 2 to 4 are quadrangles
  DO ii = 1, 5
    IF (ii .EQ. 1 .OR. ii .EQ. 5) THEN
      jj = TriangleInDOF(order=order(1, ii))
    ELSE
      jj = QuadrangleInDOF(p=order(1, ii), q=order(2, ii))
    END IF
    ans = ans + jj
  END DO

CASE (elemopt%Pyramid)
  ! face 1 is a quadrangle, faces 2 to 5 are triangles
  DO ii = 1, 5
    IF (ii .EQ. 1) THEN
      jj = QuadrangleInDOF(p=order(1, ii), q=order(2, ii))
    ELSE
      jj = TriangleInDOF(order=order(1, ii))
    END IF
    ans = ans + jj
  END DO

CASE DEFAULT
  ! unknown topology: no face DOF
  ans = 0
END SELECT
END PROCEDURE HierarchicalFaceDOF

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE HierarchicalCellDOF
INTEGER(I4B) :: topo

ans = 0
topo = ElementTopology(elemType)

! The interior counts below are products of (order - k) terms.
! For an order below 1 they give wrong values, so return 0.
SELECT CASE (topo)
CASE (elemopt%Quadrangle)
  IF (MINVAL(order(1:2)) .LT. 1) RETURN
CASE (elemopt%Hexahedron)
  IF (MINVAL(order(1:3)) .LT. 1) RETURN
CASE (elemopt%Line, elemopt%Triangle, elemopt%Tetrahedron, &
      elemopt%Prism, elemopt%Pyramid)
  IF (order(1) .LT. 1) RETURN
CASE DEFAULT
  ! Point or unknown topology: no cell DOF
  RETURN
END SELECT

SELECT CASE (topo)
CASE (elemopt%Line)
  ans = GetTotalInDOF_Line(order=order(1), baseContinuity="H1", &
                           baseInterpolation="HEIRARCHICAL")
CASE (elemopt%Triangle)
  ans = TriangleInDOF(order=order(1))
CASE (elemopt%Quadrangle)
  ans = QuadrangleInDOF(p=order(1), q=order(2))
CASE (elemopt%Tetrahedron)
  ans = GetTotalInDOF_Tetrahedron(order=order(1), baseContinuity="H1", &
                                  baseInterpolation="HEIRARCHICAL")
CASE (elemopt%Hexahedron)
  ans = GetTotalInDOF_Hexahedron(p=order(1), q=order(2), r=order(3), &
                                 baseContinuity="H1", &
                                 baseInterpolation="HEIRARCHICAL")
CASE (elemopt%Prism)
  ans = GetTotalInDOF_Prism(order=order(1), baseContinuity="H1", &
                            baseInterpolation="HEIRARCHICAL")
CASE (elemopt%Pyramid)
  ans = GetTotalInDOF_Pyramid(order=order(1), baseContinuity="H1", &
                              baseInterpolation="HEIRARCHICAL")
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE HierarchicalCellDOF

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Returns the number of interior DOF of a hierarchical triangle.
! Returns 0 if `order` is below 1.

PURE FUNCTION TriangleInDOF(order) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the triangle
  INTEGER(I4B) :: ans
  !! number of interior DOF

  ans = 0
  IF (order .LT. 1) RETURN
  ans = GetTotalInDOF_Triangle(order=order, baseContinuity="H1", &
                               baseInterpolation="HEIRARCHICAL")
END FUNCTION TriangleInDOF

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Returns the number of interior DOF of a hierarchical quadrangle.
! Returns 0 if `p` or `q` is below 1.

PURE FUNCTION QuadrangleInDOF(p, q) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: p
  !! order in the first direction
  INTEGER(I4B), INTENT(IN) :: q
  !! order in the second direction
  INTEGER(I4B) :: ans
  !! number of interior DOF

  ans = 0
  IF (MIN(p, q) .LT. 1) RETURN
  ans = GetTotalInDOF_Quadrangle(p=p, q=q, baseContinuity="H1", &
                                 baseInterpolation="HEIRARCHICAL")
END FUNCTION QuadrangleInDOF

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE HierarchicalEvalAll
INTEGER(I4B) :: nrow, ncol

nrow = SIZE(xij, 2)
ncol = HierarchicalDOF(elemType=elemType, cellOrder=cellOrder, &
                       faceOrder=faceOrder, edgeOrder=edgeOrder)

ALLOCATE (ans(nrow, ncol))
! zero values if the subroutine returns early
ans = 0.0_DFP

CALL HierarchicalEvalAll_(elemType=elemType, xij=xij, ans=ans, &
           nrow=nrow, ncol=ncol, domainName=domainName, cellOrder=cellOrder, &
            faceOrder=faceOrder, edgeOrder=edgeOrder, cellOrient=cellOrient, &
                          faceOrient=faceOrient, edgeOrient=edgeOrient)

END PROCEDURE HierarchicalEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE HierarchicalEvalAll_
#ifdef DEBUG_VER
INTEGER(I4B) :: ierr
CHARACTER(*), PARAMETER :: routine = "HierarchicalEvalAll_()"
#endif

INTEGER(I4B) :: topo
REAL(DFP), ALLOCATABLE :: xbi(:, :)

nrow = 0; ncol = 0

topo = ElementTopology(elemType)

SELECT CASE (topo)

CASE (elemopt%Line)

#ifdef DEBUG_VER
  CALL check_error_1d(ierr=ierr, routine=routine, &
                      cellOrder=cellOrder, cellOrient=cellOrient)

  IF (ierr .LT. 0) RETURN
#endif

  CALL HeirarchicalBasis_Line_(order=cellOrder(1), xij=xij, ans=ans, &
               nrow=nrow, ncol=ncol, refLine=domainName, orient=cellOrient(1))

CASE (elemopt%Triangle)

#ifdef DEBUG_VER
  CALL check_error_2d(ierr=ierr, tface=3, routine=routine, &
              cellOrder=cellOrder, faceOrder=faceOrder, edgeOrder=edgeOrder, &
          cellOrient=cellOrient, faceOrient=faceOrient, edgeOrient=edgeOrient)
  IF (ierr .LT. 0) RETURN
#endif

  CALL HeirarchicalBasis_Triangle_(order=cellOrder(1), &
                                   pe1=faceOrder(1, 1), &
                                   pe2=faceOrder(1, 2), &
                                   pe3=faceOrder(1, 3), &
                                   xij=xij, &
                                   refTriangle=domainName, &
                                   ans=ans, nrow=nrow, ncol=ncol, &
                                   edgeOrient1=faceOrient(1, 1), &
                                   edgeOrient2=faceOrient(1, 2), &
                                   edgeOrient3=faceOrient(1, 3), &
                                   faceOrient=cellOrient)

CASE (elemopt%Quadrangle)

#ifdef DEBUG_VER
  CALL check_error_2d(ierr=ierr, tface=4, routine=routine, &
              cellOrder=cellOrder, faceOrder=faceOrder, edgeOrder=edgeOrder, &
          cellOrient=cellOrient, faceOrient=faceOrient, edgeOrient=edgeOrient)
  IF (ierr .LT. 0) RETURN
#endif

  ! The quadrangle basis works on BIUNIT only, so map UNIT points
  xbi = ToBiunitQuadrangle(xij=xij, domainName=domainName)

  CALL HeirarchicalBasis_Quadrangle_(pb=cellOrder(1), &
                                     qb=cellOrder(2), &
                                     pe3=faceOrder(1, 1), &
                                     pe4=faceOrder(1, 3), &
                                     qe1=faceOrder(1, 4), &
                                     qe2=faceOrder(1, 2), &
                                     xij=xbi, &
                                     ans=ans, nrow=nrow, ncol=ncol, &
                                     pe3Orient=faceOrient(1, 1), &
                                     pe4Orient=faceOrient(1, 3), &
                                     qe1Orient=faceOrient(1, 4), &
                                     qe2Orient=faceOrient(1, 2), &
                                     faceOrient=cellOrient)

! CASE (elemopt%Tetrahedron)

!   CALL HeirarchicalBasis_Tetrahedron_(order=cellOrder(1), pe1=edgeOrder(1), &
!      pe2=edgeOrder(2), pe3=edgeOrder(3), pe4=edgeOrder(4), pe5=edgeOrder(5), &
!                  pe6=edgeOrder(6), ps1=faceOrder(1, 1), ps2=faceOrder(1, 2), &
!                           ps3=faceOrder(1, 3), ps4=faceOrder(1, 4), xij=xij, &
!                                       refTetrahedron=domainName, ans=ans, &
!                                       nrow=nrow, ncol=ncol)

! CASE (elemopt%Hexahedron)

!   CALL HeirarchicalBasis_Hexahedron_( &
!     pb1=cellOrder(1), pb2=cellOrder(2), pb3=cellOrder(3), &
!     pxy1=faceOrder(1, 1), pxy2=faceOrder(2, 1), &
!     pxz1=faceOrder(1, 2), pxz2=faceOrder(2, 2), &
!     pyz1=faceOrder(1, 3), pyz2=faceOrder(2, 3), &
!     px1=edgeOrder(1), px2=edgeOrder(2), px3=edgeOrder(3), px4=edgeOrder(4), &
!     py1=edgeOrder(5), py2=edgeOrder(6), py3=edgeOrder(7), py4=edgeOrder(8), &
!     pz1=edgeOrder(9), pz2=edgeOrder(10), pz3=edgeOrder(11), &
!     pz4=edgeOrder(12), xij=xij, ans=ans, nrow=nrow, ncol=ncol)

! CASE (elemopt%Prism)

! CASE (elemopt%Pyramid)

CASE DEFAULT
  CALL ErrorMsg(msg="No case found for topology", &
                routine='HierarchicalEvalAll_()', &
                file=__FILE__, line=__LINE__, unitno=stderr)

  RETURN
END SELECT

END PROCEDURE HierarchicalEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE HierarchicalGradientEvalAll
INTEGER(I4B) :: dim1, dim2, dim3

dim1 = SIZE(xij, 2)
dim2 = HierarchicalDOF(elemType=elemType, cellOrder=cellOrder, &
                       faceOrder=faceOrder, edgeOrder=edgeOrder)
dim3 = XiDimension(elemType)

ALLOCATE (ans(dim1, dim2, dim3))
! zero values if the subroutine returns early
ans = 0.0_DFP

CALL HierarchicalGradientEvalAll_(elemType=elemType, xij=xij, &
            ans=ans, dim1=dim1, dim2=dim2, dim3=dim3, domainName=domainName, &
              cellOrder=cellOrder, faceOrder=faceOrder, edgeOrder=edgeOrder, &
          cellOrient=cellOrient, faceOrient=faceOrient, edgeOrient=edgeOrient)
END PROCEDURE HierarchicalGradientEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE HierarchicalGradientEvalAll_
#ifdef DEBUG_VER
INTEGER(I4B) :: ierr
CHARACTER(*), PARAMETER :: routine = "HierarchicalGradientEvalAll_()"
#endif

INTEGER(I4B) :: topo
REAL(DFP), ALLOCATABLE :: xbi(:, :)

dim1 = 0
dim2 = 0
dim3 = 0

topo = ElementTopology(elemType)

SELECT CASE (topo)

CASE (elemopt%Line)

#ifdef DEBUG_VER
  CALL check_error_1d(ierr=ierr, routine=routine, cellOrder=cellOrder, &
                      cellOrient=cellOrient)

  IF (ierr .LT. 0) RETURN
#endif

  CALL HeirarchicalBasisGradient_Line_(order=cellOrder(1), xij=xij, ans=ans, &
    dim1=dim1, dim2=dim2, dim3=dim3, refLine=domainName, orient=cellOrient(1))

CASE (elemopt%Triangle)

#ifdef DEBUG_VER
  CALL check_error_2d(ierr=ierr, tface=3, routine=routine, &
              cellOrder=cellOrder, faceOrder=faceOrder, edgeOrder=edgeOrder, &
          cellOrient=cellOrient, faceOrient=faceOrient, edgeOrient=edgeOrient)
  IF (ierr .LT. 0) RETURN
#endif

  CALL HeirarchicalBasisGradient_Triangle_(order=cellOrder(1), &
                                           pe1=faceOrder(1, 1), &
                                           pe2=faceOrder(1, 2), &
                                           pe3=faceOrder(1, 3), &
                                           xij=xij, &
                                           refTriangle=domainName, &
                                           ans=ans, tsize1=dim1, &
                                           tsize2=dim2, tsize3=dim3, &
                                           edgeOrient1=faceOrient(1, 1), &
                                           edgeOrient2=faceOrient(1, 2), &
                                           edgeOrient3=faceOrient(1, 3), &
                                           faceOrient=cellOrient)

CASE (elemopt%Quadrangle)

#ifdef DEBUG_VER
  CALL check_error_2d(ierr=ierr, tface=4, routine=routine, &
              cellOrder=cellOrder, faceOrder=faceOrder, edgeOrder=edgeOrder, &
          cellOrient=cellOrient, faceOrient=faceOrient, edgeOrient=edgeOrient)
  IF (ierr .LT. 0) RETURN
#endif

  ! The quadrangle basis works on BIUNIT only, so map UNIT points
  xbi = ToBiunitQuadrangle(xij=xij, domainName=domainName)

  CALL HeirarchicalBasisGradient_Quadrangle_(pb=cellOrder(1), &
                                             qb=cellOrder(2), &
                                             pe3=faceOrder(1, 1), &
                                             qe2=faceOrder(1, 2), &
                                             pe4=faceOrder(1, 3), &
                                             qe1=faceOrder(1, 4), &
                                             xij=xbi, &
                                             ans=ans, dim1=dim1, &
                                             dim2=dim2, dim3=dim3, &
                                             pe3Orient=faceOrient(1, 1), &
                                             qe2Orient=faceOrient(1, 2), &
                                             pe4Orient=faceOrient(1, 3), &
                                             qe1Orient=faceOrient(1, 4), &
                                             faceOrient=cellOrient)

  ! Chain rule: d/dx_unit = 2 d/dx_biunit
  SELECT CASE (domainName(1:1))
  CASE ("U", "u")
    ans(1:dim1, 1:dim2, 1:dim3) = 2.0_DFP * ans(1:dim1, 1:dim2, 1:dim3)
  CASE DEFAULT
    ! BIUNIT: the gradients need no scaling
  END SELECT

! CASE (elemopt%Tetrahedron)

  ! CALL HeirarchicalBasisGradient_Tetrahedron_(order=cellOrder(1), &
  !                      pe1=edgeOrder(1), pe2=edgeOrder(2), pe3=edgeOrder(3), &
  !                      pe4=edgeOrder(4), pe5=edgeOrder(5), pe6=edgeOrder(6), &
  !             ps1=faceOrder(1, 1), ps2=faceOrder(1, 2), ps3=faceOrder(1, 3), &
  !                   ps4=faceOrder(1, 4), xij=xij, refTetrahedron=domainName, &
  !                                    ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)

! CASE (elemopt%Hexahedron)

  ! CALL HeirarchicalBasisGradient_Hexahedron_( &
  !   pb1=cellOrder(1), pb2=cellOrder(2), pb3=cellOrder(3), &
  !   pxy1=faceOrder(1, 1), pxy2=faceOrder(2, 1), &
  !   pxz1=faceOrder(1, 2), pxz2=faceOrder(2, 2), &
  !   pyz1=faceOrder(1, 3), pyz2=faceOrder(2, 3), &
  !   px1=edgeOrder(1), px2=edgeOrder(2), px3=edgeOrder(3), px4=edgeOrder(4), &
  !   py1=edgeOrder(5), py2=edgeOrder(6), py3=edgeOrder(7), py4=edgeOrder(8), &
  !   pz1=edgeOrder(9), pz2=edgeOrder(10), pz3=edgeOrder(11), &
  !   pz4=edgeOrder(12), xij=xij, ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)

! CASE (elemopt%Prism)

! CASE (elemopt%Pyramid)

CASE DEFAULT
  CALL ErrorMsg(msg="No case found for topology", &
                routine='HierarchicalGradientEvalAll_()', &
                file=__FILE__, line=__LINE__, unitno=stderr)

  RETURN
END SELECT

END PROCEDURE HierarchicalGradientEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

! Returns the points of `xij` in the BIUNIT quadrangle.
! If `domainName` starts with "U", it maps x to 2x - 1.
! Otherwise it returns a copy of `xij`.

PURE FUNCTION ToBiunitQuadrangle(xij, domainName) RESULT(ans)
  REAL(DFP), INTENT(IN) :: xij(:, :)
  !! points, one per column
  CHARACTER(*), INTENT(IN) :: domainName
  !! domain of `xij`, "UNIT" or "BIUNIT"
  REAL(DFP) :: ans(SIZE(xij, 1), SIZE(xij, 2))
  !! points in the BIUNIT quadrangle

  SELECT CASE (domainName(1:1))
  CASE ("U", "u")
    ans = 2.0_DFP * xij - 1.0_DFP
  CASE DEFAULT
    ans = xij
  END SELECT
END FUNCTION ToBiunitQuadrangle

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE check_error_1d(ierr, routine, cellOrder, cellOrient)
  INTEGER(I4B), INTENT(OUT) :: ierr
  CHARACTER(*), INTENT(IN) :: routine
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)

  ! internal variables
  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: errmsg

  ierr = 0

  isok = PRESENT(cellOrder)
  IF (.NOT. isok) THEN
    ierr = -1
    errmsg = "cellOrder is not present"
    CALL print_error
    RETURN
  END IF

  isok = SIZE(cellOrder) .GE. 1
  IF (.NOT. isok) THEN
    ierr = -2
    errmsg = "size of cellOrder should be at least 1"
    CALL print_error
    RETURN
  END IF

  isok = PRESENT(cellOrient)
  IF (.NOT. isok) THEN
    ierr = -3
    errmsg = "cellOrient is not present"
    CALL print_error
    RETURN
  END IF

  isok = SIZE(cellOrient) .GE. 1
  IF (.NOT. isok) THEN
    ierr = -4
    errmsg = "size of cellOrient should be at least 1"
    CALL print_error
    RETURN
  END IF

CONTAINS
  SUBROUTINE print_error
    CALL ErrorMsg(msg=errmsg, routine=routine, file=__FILE__, &
                  line=__LINE__, unitno=stderr)
  END SUBROUTINE print_error

END SUBROUTINE check_error_1d

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

SUBROUTINE check_error_2d(ierr, tface, routine, cellOrder, &
                     faceOrder, edgeOrder, cellOrient, faceOrient, edgeOrient)
  INTEGER(I4B), INTENT(OUT) :: ierr
  INTEGER(I4B), INTENT(IN) :: tface
  CHARACTER(*), INTENT(IN) :: routine
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrder(:)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrder(:, :)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrder(:)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: cellOrient(:)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)

  LOGICAL(LGT) :: isok
  CHARACTER(:), ALLOCATABLE :: errmsg
  INTEGER(I4B) :: ncellOrder, ncellOrient

  ierr = 0

  ! Triangle (tface = 3) reads cellOrder(1) and cellOrient(1:2).
  ! Quadrangle (tface = 4) reads cellOrder(1:2) and cellOrient(1:3).
  ncellOrder = tface - 2
  ncellOrient = tface - 1

  isok = PRESENT(cellOrder)
  IF (.NOT. isok) THEN
    ierr = ierr - 1
    errmsg = "cellOrder is not present"
    CALL print_error
    RETURN
  END IF

  isok = SIZE(cellOrder) .GE. ncellOrder
  IF (.NOT. isok) THEN
    ierr = ierr - 1
    errmsg = "size of cellOrder is too small for the element"
    CALL print_error
    RETURN
  END IF

  isok = PRESENT(cellOrient)
  IF (.NOT. isok) THEN
    ierr = ierr - 1
    errmsg = "cellOrient is not present"
    CALL print_error
    RETURN
  END IF

  isok = SIZE(cellOrient) .GE. ncellOrient
  IF (.NOT. isok) THEN
    ierr = ierr - 1
    errmsg = "size of cellOrient is too small for the element"
    CALL print_error
    RETURN
  END IF

  isok = PRESENT(faceOrder)
  IF (.NOT. isok) THEN
    ierr = ierr - 1
    errmsg = "faceOrder is not present"
    CALL print_error
    RETURN
  END IF

  isok = SIZE(faceOrder, 2) .GE. tface
  IF (.NOT. isok) THEN
    ierr = ierr - 1
    errmsg = "colsize of faceOrder should be at least total face in elements"
    CALL print_error
    RETURN
  END IF

  isok = SIZE(faceOrder, 1) .GE. 1_I4B
  IF (.NOT. isok) THEN
    ierr = ierr - 1
    errmsg = "rowsize of faceOrder should be at least 1"
    CALL print_error
    RETURN
  END IF

  isok = PRESENT(faceOrient)
  IF (.NOT. isok) THEN
    ierr = ierr - 1
    errmsg = "faceOrient is not present"
    CALL print_error
    RETURN
  END IF

  isok = SIZE(faceOrient, 1) .GE. 1
  IF (.NOT. isok) THEN
    ierr = ierr - 1
    errmsg = "rowsize of faceOrient should be at least 1"
    CALL print_error
    RETURN
  END IF

  isok = SIZE(faceOrient, 2) .GE. tface
  IF (.NOT. isok) THEN
    ierr = ierr - 1
    errmsg = "colsize of faceOrient should be at least total face in elements"
    CALL print_error
    RETURN
  END IF

CONTAINS
  SUBROUTINE print_error
    CALL ErrorMsg(msg=errmsg, routine=routine, file=__FILE__, &
                  line=__LINE__, unitno=stderr)
  END SUBROUTINE print_error

END SUBROUTINE check_error_2d

END SUBMODULE Methods
