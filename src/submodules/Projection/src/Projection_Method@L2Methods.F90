! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

SUBMODULE(Projection_Method) L2Methods
#ifdef DEBUG_VER
USE Display_Method, ONLY: ToString
#endif
USE ForceVector_Method, ONLY: ForceVector_
USE Lapack_Method, ONLY: GetLU
USE Lapack_Method, ONLY: LUSolve
USE MassMatrix_Method, ONLY: MassMatrix_

IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "Projection_Method@L2Methods"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                       GetL2ProjectionDOFValueFromQuadrature
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetL2ProjectionDOFValueFromQuadrature1
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "obj_GetL2ProjectionDOFValueFromQuadrature1()"
LOGICAL(LGT) :: isok
INTEGER(I4B) :: n1
#endif

INTEGER(I4B) :: info, nrow, ncol

#ifdef DEBUG_VER
n1 = SIZE(func)
isok = n1 .GE. elemsd%nips
CALL AssertError1( &
  isok, myName, modName, __LINE__, &
  'Size of func='//ToString(n1)//' is lesser than elemsd%nips='// &
  ToString(elemsd%nips))

n1 = elemsd%nns
IF (skipVertices) n1 = MAX(n1 - tVertices, 0_I4B)
CALL CheckSizes(tdof=n1, ans=ans, massMat=massMat, ipiv=ipiv, &
                myName=myName)
#endif

CALL MassMatrix_( &
  N=elemsd%N, M=elemsd%N, js=elemsd%js, ws=elemsd%ws, &
  thickness=elemsd%thickness, nips=elemsd%nips, nns1=elemsd%nns, &
  nns2=elemsd%nns, skipVertices=skipVertices, tVertices=tVertices, &
  ans=massMat, nrow=nrow, ncol=ncol)

CALL ForceVector_( &
  N=elemsd%N, js=elemsd%js, ws=elemsd%ws, thickness=elemsd%thickness, &
  nips=elemsd%nips, nns=elemsd%nns, skipVertices=skipVertices, &
  tVertices=tVertices, ans=ans, tsize=tsize, c=func)

IF (tsize .EQ. 0) RETURN

CALL GetLU(A=massMat(1:nrow, 1:ncol), IPIV=ipiv(1:tsize), info=info)

#ifdef DEBUG_VER
isok = info .EQ. 0
CALL AssertError1( &
  isok, myName, modName, __LINE__, &
  'The mass matrix is singular, GetLU returned info='//ToString(info))
#endif

CALL LUSolve(A=massMat(1:nrow, 1:ncol), B=ans(1:tsize), &
             IPIV=ipiv(1:tsize), info=info)

#ifdef DEBUG_VER
isok = info .EQ. 0
CALL AssertError1( &
  isok, myName, modName, __LINE__, &
  'LUSolve failed, it returned info='//ToString(info))
#endif
END PROCEDURE obj_GetL2ProjectionDOFValueFromQuadrature1

!----------------------------------------------------------------------------
!                                       GetL2ProjectionDOFValueFromQuadrature
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetL2ProjectionDOFValueFromQuadrature2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "obj_GetL2ProjectionDOFValueFromQuadrature2()"
LOGICAL(LGT) :: isok
INTEGER(I4B) :: n1
#endif

INTEGER(I4B) :: info, nrow, ncol

#ifdef DEBUG_VER
n1 = SIZE(func, 1)
isok = n1 .GE. elemsd%nips
CALL AssertError1( &
  isok, myName, modName, __LINE__, &
  'Size of func='//ToString(n1)//' is lesser than elemsd%nips='// &
  ToString(elemsd%nips))
#endif

#ifdef DEBUG_VER
n1 = SIZE(func, 2)
isok = n1 .GE. timeElemsd%nips
CALL AssertError1( &
  isok, myName, modName, __LINE__, &
  'Size of func='//ToString(n1)//' is lesser than timeElemsd%nips='// &
  ToString(timeElemsd%nips))

n1 = elemsd%nns * timeElemsd%nns
IF (skipVertices) THEN
  n1 = MAX(elemsd%nns - tSpaceVertices, 0_I4B) &
       * MAX(timeElemsd%nns - tTimeVertices, 0_I4B)
END IF
CALL CheckSizes(tdof=n1, ans=ans, massMat=massMat, ipiv=ipiv, &
                myName=myName)
#endif

CALL MassMatrix_( &
  spaceN=elemsd%N, spaceM=elemsd%N, js=elemsd%js, ws=elemsd%ws, &
  spaceThickness=elemsd%thickness, nips=elemsd%nips, nns1=elemsd%nns, &
  nns2=elemsd%nns, skipVertices=skipVertices, tSpaceVertices=tSpaceVertices, &
  timeN=timeElemsd%N, timeM=timeElemsd%N, jt=timeElemsd%js, &
  wt=timeElemsd%ws, timeThickness=timeElemsd%thickness, &
  nipt=timeElemsd%nips, nnt1=timeElemsd%nns, nnt2=timeElemsd%nns, &
  tTimeVertices=tTimeVertices, ans=massMat, nrow=nrow, ncol=ncol)

CALL ForceVector_( &
  spaceN=elemsd%N, js=elemsd%js, ws=elemsd%ws, &
  spaceThickness=elemsd%thickness, nips=elemsd%nips, nns=elemsd%nns, &
  timeN=timeElemsd%N, jt=timeElemsd%js, wt=timeElemsd%ws, &
  timeThickness=timeElemsd%thickness, nipt=timeElemsd%nips, &
  nnt=timeElemsd%nns, skipVertices=skipVertices, &
  tSpaceVertices=tSpaceVertices, tTimeVertices=tTimeVertices, &
  c=func, ans=ans, tsize=tsize)

IF (tsize .EQ. 0) RETURN

CALL GetLU(A=massMat(1:nrow, 1:ncol), IPIV=ipiv(1:tsize), info=info)

#ifdef DEBUG_VER
isok = info .EQ. 0
CALL AssertError1( &
  isok, myName, modName, __LINE__, &
  'The mass matrix is singular, GetLU returned info='//ToString(info))
#endif

CALL LUSolve(A=massMat(1:nrow, 1:ncol), B=ans(1:tsize), &
             IPIV=ipiv(1:tsize), info=info)

#ifdef DEBUG_VER
isok = info .EQ. 0
CALL AssertError1( &
  isok, myName, modName, __LINE__, &
  'LUSolve failed, it returned info='//ToString(info))
#endif

END PROCEDURE obj_GetL2ProjectionDOFValueFromQuadrature2

!----------------------------------------------------------------------------
!                                       GetL2ProjectionDOFValueFromQuadrature
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetL2ProjectionDOFValueFromQuadrature3
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "obj_GetL2ProjectionDOFValueFromQuadrature3()"
LOGICAL(LGT) :: isok
INTEGER(I4B) :: n1
#endif

INTEGER(I4B) :: info, nrow, ncol

#ifdef DEBUG_VER
n1 = elemsd%nns
IF (skipVertices) n1 = MAX(n1 - tVertices, 0_I4B)
CALL CheckSizes(tdof=n1, ans=ans, massMat=massMat, ipiv=ipiv, &
                myName=myName)
#endif

CALL MassMatrix_( &
  N=elemsd%N, M=elemsd%N, js=elemsd%js, ws=elemsd%ws, &
  thickness=elemsd%thickness, nips=elemsd%nips, nns1=elemsd%nns, &
  nns2=elemsd%nns, skipVertices=skipVertices, tVertices=tVertices, &
  ans=massMat, nrow=nrow, ncol=ncol)

CALL ForceVector_( &
  N=elemsd%N, js=elemsd%js, ws=elemsd%ws, thickness=elemsd%thickness, &
  nips=elemsd%nips, nns=elemsd%nns, skipVertices=skipVertices, &
  tVertices=tVertices, ans=ans, tsize=tsize)

IF (tsize .EQ. 0) RETURN

CALL GetLU(A=massMat(1:nrow, 1:ncol), IPIV=ipiv(1:tsize), info=info)

#ifdef DEBUG_VER
isok = info .EQ. 0
CALL AssertError1( &
  isok, myName, modName, __LINE__, &
  'The mass matrix is singular, GetLU returned info='//ToString(info))
#endif

CALL LUSolve(A=massMat(1:nrow, 1:ncol), B=ans(1:tsize), &
             IPIV=ipiv(1:tsize), info=info)

#ifdef DEBUG_VER
isok = info .EQ. 0
CALL AssertError1( &
  isok, myName, modName, __LINE__, &
  'LUSolve failed, it returned info='//ToString(info))
#endif
END PROCEDURE obj_GetL2ProjectionDOFValueFromQuadrature3

!----------------------------------------------------------------------------
!                                       GetL2ProjectionDOFValueFromQuadrature
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetL2ProjectionDOFValueFromQuadrature4
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = &
                           "obj_GetL2ProjectionDOFValueFromQuadrature4()"
LOGICAL(LGT) :: isok
INTEGER(I4B) :: n1
#endif

INTEGER(I4B) :: info, nrow, ncol

#ifdef DEBUG_VER
n1 = elemsd%nns * timeElemsd%nns
IF (skipVertices) THEN
  n1 = MAX(elemsd%nns - tSpaceVertices, 0_I4B) &
       * MAX(timeElemsd%nns - tTimeVertices, 0_I4B)
END IF
CALL CheckSizes(tdof=n1, ans=ans, massMat=massMat, ipiv=ipiv, &
                myName=myName)
#endif

CALL MassMatrix_( &
  spaceN=elemsd%N, spaceM=elemsd%N, js=elemsd%js, ws=elemsd%ws, &
  spaceThickness=elemsd%thickness, nips=elemsd%nips, nns1=elemsd%nns, &
  nns2=elemsd%nns, skipVertices=skipVertices, tSpaceVertices=tSpaceVertices, &
  timeN=timeElemsd%N, timeM=timeElemsd%N, jt=timeElemsd%js, &
  wt=timeElemsd%ws, timeThickness=timeElemsd%thickness, &
  nipt=timeElemsd%nips, nnt1=timeElemsd%nns, nnt2=timeElemsd%nns, &
  tTimeVertices=tTimeVertices, ans=massMat, nrow=nrow, ncol=ncol)

CALL ForceVector_( &
  spaceN=elemsd%N, js=elemsd%js, ws=elemsd%ws, &
  spaceThickness=elemsd%thickness, nips=elemsd%nips, nns=elemsd%nns, &
  timeN=timeElemsd%N, jt=timeElemsd%js, wt=timeElemsd%ws, &
  timeThickness=timeElemsd%thickness, nipt=timeElemsd%nips, &
  nnt=timeElemsd%nns, skipVertices=skipVertices, &
  tSpaceVertices=tSpaceVertices, tTimeVertices=tTimeVertices, &
  ans=ans, tsize=tsize)

IF (tsize .EQ. 0) RETURN

CALL GetLU(A=massMat(1:nrow, 1:ncol), IPIV=ipiv(1:tsize), info=info)

#ifdef DEBUG_VER
isok = info .EQ. 0
CALL AssertError1( &
  isok, myName, modName, __LINE__, &
  'The mass matrix is singular, GetLU returned info='//ToString(info))
#endif

CALL LUSolve(A=massMat(1:nrow, 1:ncol), B=ans(1:tsize), &
             IPIV=ipiv(1:tsize), info=info)

#ifdef DEBUG_VER
isok = info .EQ. 0
CALL AssertError1( &
  isok, myName, modName, __LINE__, &
  'LUSolve failed, it returned info='//ToString(info))
#endif

END PROCEDURE obj_GetL2ProjectionDOFValueFromQuadrature4

!----------------------------------------------------------------------------
!                                                                 CheckSizes
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
! Stops if ans, massMat or ipiv is too small for tdof DOFs
SUBROUTINE CheckSizes(tdof, ans, massMat, ipiv, myName)
  INTEGER(I4B), INTENT(IN) :: tdof
  !! number of DOFs of the projection
  REAL(DFP), INTENT(IN) :: ans(:)
  !! DOF values
  REAL(DFP), INTENT(IN) :: massMat(:, :)
  !! work space for the mass matrix
  INTEGER(I4B), INTENT(IN) :: ipiv(:)
  !! work space for the pivot indices
  CHARACTER(*), INTENT(IN) :: myName
  !! name of the calling routine

  LOGICAL(LGT) :: isok
  INTEGER(I4B) :: n1, n2

  n1 = SIZE(ans)
  isok = n1 .GE. tdof
  CALL AssertError1( &
    isok, myName, modName, __LINE__, &
    'Size of ans='//ToString(n1)//' is lesser than number of DOFs='// &
    ToString(tdof))

  n1 = SIZE(massMat, 1)
  n2 = SIZE(massMat, 2)
  isok = (n1 .GE. tdof) .AND. (n2 .GE. tdof)
  CALL AssertError1( &
    isok, myName, modName, __LINE__, &
    'Size of massMat='//ToString(n1)//' by '//ToString(n2)// &
    ' is lesser than number of DOFs='//ToString(tdof))

  n1 = SIZE(ipiv)
  isok = n1 .GE. tdof
  CALL AssertError1( &
    isok, myName, modName, __LINE__, &
    'Size of ipiv='//ToString(n1)//' is lesser than number of DOFs='// &
    ToString(tdof))
END SUBROUTINE CheckSizes
#endif

!----------------------------------------------------------------------------
!                                                            Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE L2Methods

