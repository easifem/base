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

!> author: Vikas Sharma, Ph. D.
! date: 4 March 2021
! summary: Methods for IO of [[elemshapedata_]] and [[stelemshapedata_]]

SUBMODULE(ElemshapeData_IOMethods) Methods
USE Display_Method, ONLY: CardRound
USE Display_Method, ONLY: GetDisplayUnit
USE Display_Method, ONLY: SetDefaultSettings
USE Display_Method, ONLY: Tostring
USE Display_Method, ONLY: UseCard
USE DisplayCardUtility, ONLY: CARD_CHIP_HIGH
USE DisplayCardUtility, ONLY: CARD_ROWNUM
USE DisplayCardUtility, ONLY: GetCardChip
USE DisplayCardUtility, ONLY: UTF8_VDOTS
USE DisplayCardUtility, ONLY: UTF8_VLINE
USE DisplayColorUtility, ONLY: ApplyColorStyle
USE DisplayColorUtility, ONLY: GetEntryKind
USE DisplayColorUtility, ONLY: GetEntryStyle
USE DisplayTableUtility, ONLY: DISPTABLE_LEN
USE DisplayTableUtility, ONLY: DisplayTable
USE DisplayTableUtility, ONLY: DisplayTableHeader
USE DisplayTableUtility, ONLY: DisplayTableLine
USE DisplayTableUtility, ONLY: FormatReal
USE DisplayTableUtility, ONLY: GetRealFormat
USE DisplayTableUtility, ONLY: GetShownRows
USE DisplayTableUtility, ONLY: PadLeft
USE GlobalData, ONLY: CHAR_LF2
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: stdout
USE MdEncode_Method, ONLY: Util_MdEncode => MdEncode
USE String_Class, ONLY: StringReallocate => Reallocate
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                   ElemshapeData_MdEncode
!----------------------------------------------------------------------------

MODULE PROCEDURE ElemshapeData_MdEncode
INTEGER(I4B) :: ii
TYPE(String), ALLOCATABLE :: rh(:), ch(:)

IF (ALLOCATED(obj%N)) THEN
  CALL StringReallocate(rh, obj%nns)
  CALL StringReallocate(ch, obj%nips)

  DO ii = 1, obj%nns
    rh(ii) = "$N_{"//tostring(ii)//"}$"
  END DO

  DO ii = 1, obj%nips
    ch(ii) = "$ips_{"//tostring(ii)//"}$"
  END DO

  ans = ans//"**N**"//CHAR_LF2// &
        Util_MdEncode(val=obj%N(1:obj%nns, 1:obj%nips), rh=rh, &
                      ch=ch)//CHAR_LF2

ELSE
  ans = ans//"**N Not ALLOCATED**"//CHAR_LF2
END IF

IF (ALLOCATED(obj%dNdXi)) THEN
  CALL StringReallocate(rh, obj%nns)
  CALL StringReallocate(ch, obj%xidim)

  DO ii = 1, obj%nns
    rh(ii) = "$\frac{\partial N^{"//tostring(ii)//"}}{\partial \xi}$"
  END DO

  DO ii = 1, obj%xidim
    ch(ii) = "$\frac{\partial N}{\partial \xi_{"//tostring(ii)//"}}$"
  END DO

  DO ii = 1, obj%nips
    ans = ans//"**dNdXi(:, :, "//tostring(ii)//" )**"//CHAR_LF2// &
          Util_MdEncode(val=obj%dNdXi(1:obj%nns, 1:obj%xidim, ii), &
                        rh=rh, ch=ch)//CHAR_LF2
  END DO

ELSE

  ans = ans//"**dNdXi Not ALLOCATED**"//CHAR_LF2

END IF

IF (ALLOCATED(obj%dNdXt)) THEN
  CALL StringReallocate(rh, obj%nns)
  CALL StringReallocate(ch, obj%nsd)

  DO ii = 1, obj%nns
    rh(ii) = "$\frac{\partial N^{"//tostring(ii)//"}}{\partial x}$"
  END DO

  DO ii = 1, obj%nsd
    ch(ii) = "$\frac{\partial N}{\partial {x}_{"//tostring(ii)//"}}$"
  END DO

  DO ii = 1, obj%nips
    ans = ans//"**dNdXt(:, :, "//tostring(ii)//" )**"//CHAR_LF2// &
          Util_MdEncode(val=obj%dNdXt(1:obj%nns, 1:obj%nsd, ii), &
                        rh=rh, ch=ch)//CHAR_LF2
  END DO

ELSE

  ans = ans//"**dNdXt Not ALLOCATED**"//CHAR_LF2

END IF

IF (ALLOCATED(obj%NLaplacian)) THEN
  CALL StringReallocate(rh, obj%nns)
  CALL StringReallocate(ch, obj%nips)

  DO ii = 1, SIZE(rh)
    rh(ii) = "$N_{"//tostring(ii)//"}$"
  END DO

  DO ii = 1, SIZE(ch)
    ch(ii) = "$ips_{"//tostring(ii)//"}$"
  END DO

  ans = ans//"**NLaplacian**"//CHAR_LF2// &
        Util_MdEncode(val=obj%NLaplacian(1:obj%nns, 1:obj%nips), &
                      rh=rh, ch=ch)//CHAR_LF2
ELSE
  ans = ans//"**NLaplacian Not ALLOCATED**"//CHAR_LF2
END IF

IF (ALLOCATED(obj%jacobian)) THEN
  CALL StringReallocate(rh, obj%nsd)
  CALL StringReallocate(ch, obj%xidim)

  DO ii = 1, obj%nsd
    rh(ii) = "row-"//tostring(ii)
  END DO

  DO ii = 1, obj%xidim
    ch(ii) = "col-"//tostring(ii)
  END DO

  DO ii = 1, obj%nips
    ans = ans//"**jacobian(:, :, "//tostring(ii)//" )**"//CHAR_LF2// &
          Util_MdEncode(val=obj%jacobian(1:obj%nsd, 1:obj%xidim, ii), &
                        rh=rh, ch=ch)//CHAR_LF2
  END DO

ELSE
  ans = ans//"**jacobian Not ALLOCATED**"//CHAR_LF2
END IF

IF (ALLOCATED(obj%js)) THEN
  CALL StringReallocate(rh, 1)
  CALL StringReallocate(ch, obj%nips)
  rh(1) = "js"
  DO ii = 1, obj%nips
    ch(ii) = "$js_{"//tostring(ii)//"}$"
  END DO

  ans = ans//"**js**"//CHAR_LF2// &
        Util_MdEncode(val=obj%js(1:obj%nips), rh=rh, ch=ch)//CHAR_LF2

ELSE
  ans = ans//"**js Not ALLOCATED**"//CHAR_LF2
END IF

IF (ALLOCATED(obj%ws)) THEN
  CALL StringReallocate(rh, 1)
  CALL StringReallocate(ch, obj%nips)

  rh(1) = "ws"
  DO ii = 1, SIZE(ch)
    ch(ii) = "$ips_{"//tostring(ii)//"}$"
  END DO

  ans = ans//"**ws**"//CHAR_LF2// &
        Util_MdEncode(val=obj%ws(1:obj%nips), rh=rh, ch=ch)//CHAR_LF2
ELSE
  ans = ans//"**ws Not ALLOCATED**"//CHAR_LF2
END IF

IF (ALLOCATED(obj%thickness)) THEN
  CALL StringReallocate(rh, 1)
  CALL StringReallocate(ch, obj%nips)

  rh(1) = "thickness"
  DO ii = 1, obj%nips
    ch(ii) = "thickness${}_{"//tostring(ii)//"}$"
  END DO

  ans = ans//"**thickness**"//CHAR_LF2// &
        Util_MdEncode(val=obj%thickness(1:obj%nips), rh=rh, ch=ch)//CHAR_LF2
ELSE
  ans = ans//"**thickness Not ALLOCATED**"//CHAR_LF2
END IF

IF (ALLOCATED(obj%coord)) THEN
  CALL StringReallocate(rh, obj%nsd)
  CALL StringReallocate(ch, obj%nips)

  DO ii = 1, SIZE(rh)
    rh(ii) = "$x_{"//tostring(ii)//"}$"
  END DO

  DO ii = 1, SIZE(ch)
    ch(ii) = "$ips_{"//tostring(ii)//"}$"
  END DO

  ans = ans//"**coord**"//CHAR_LF2// &
        Util_MdEncode(val=obj%coord(1:obj%nsd, 1:obj%nips), &
                      rh=rh, ch=ch)//CHAR_LF2
ELSE
  ans = ans//"**coord Not ALLOCATED**"//CHAR_LF2
END IF

IF (ALLOCATED(obj%normal)) THEN
  ! a normal always has 3 components
  CALL StringReallocate(rh, 3)
  CALL StringReallocate(ch, obj%nips)

  DO ii = 1, SIZE(rh)
    rh(ii) = "$n_{"//tostring(ii)//"}$"
  END DO

  DO ii = 1, obj%nips
    ch(ii) = "$ips_{"//tostring(ii)//"}$"
  END DO

  ans = ans//"**normal**"//CHAR_LF2// &
        Util_MdEncode(val=obj%normal(1:3, 1:obj%nips), &
                      rh=rh, ch=ch)//CHAR_LF2
ELSE
  ans = ans//"**normal Not ALLOCATED**"//CHAR_LF2
END IF

END PROCEDURE ElemshapeData_MdEncode

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_display_1
INTEGER(I4B) :: iunit, ii
INTEGER(I4B), ALLOCATABLE :: ips(:)
LOGICAL(LGT) :: full_, iscard, ishidden
CHARACTER(:), ALLOCATABLE :: sep, note, missing

CALL SetDefaultSettings()
iunit = GetDisplayUnit(unitNo)
iscard = UseCard(iunit)

full_ = .FALSE.
IF (PRESENT(full)) full_ = full
! A file (neither stdout nor stderr) always gets everything
IF ((iunit .NE. stdout) .AND. (iunit .NE. stderr)) full_ = .TRUE.

! The screen shows the first and the last integration point
ishidden = (.NOT. full_) .AND. (obj%nips .GT. 2)
note = ""
IF (ishidden) THEN
  ips = [1_I4B, obj%nips]
  note = "showing 2 of "//CountText(obj%nips, "point")
ELSE
  ips = [(ii, ii=1, obj%nips)]
END IF

sep = ", "
IF (iscard) sep = " "//UTF8_VLINE//" "

CALL DisplayTableHeader(msg, "nsd "//Tostring(obj%nsd)//sep//"xidim "// &
                        Tostring(obj%xidim)//sep// &
                        CountText(obj%nns, "node"), &
                        CountText(obj%nips, "point"), note, iunit, iscard)

missing = MissingArrays(obj)
IF (LEN(missing) .GT. 0) THEN
  missing = "not allocated: "//missing
  IF (iscard) missing = " "//ApplyColorStyle(missing, CARD_ROWNUM)
  CALL DisplayTableLine(missing, iunit, iscard)
END IF

SELECT TYPE (obj)
TYPE IS (STElemShapeData_)
  CALL DisplayTime(obj, sep, iunit, iscard)
END SELECT

DO ii = 1, SIZE(ips)
  CALL DisplayPoint(obj, ips(ii), iunit, full_, iscard)

  SELECT TYPE (obj)
  TYPE IS (STElemShapeData_)
    CALL DisplaySpaceTime(obj, ips(ii), iunit, full_, iscard)
  END SELECT

  IF (ishidden .AND. (ii .EQ. 1)) THEN
    CALL DisplayTableLine(" ", iunit, iscard)
    IF (iscard) THEN
      CALL DisplayTableLine(" "//UTF8_VDOTS, iunit, iscard)
    ELSE
      CALL DisplayTableLine(":", iunit, iscard)
    END IF
  END IF
END DO
END PROCEDURE elemsd_display_1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_display_2
INTEGER(I4B) :: ii
DO ii = 1, SIZE(obj)
  CALL Display(obj=obj(ii), msg=TRIM(msg)//"("//tostring(ii)//"): ", &
               unitNo=unitNo, full=full)
END DO
END PROCEDURE elemsd_display_2

!----------------------------------------------------------------------------
!                                                                  CountText
!----------------------------------------------------------------------------

! Returns a number with a noun, for example `"1 node"` or `"4 nodes"`.

FUNCTION CountText(n, noun) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: n
  !! number
  CHARACTER(*), INTENT(IN) :: noun
  !! noun in the singular
  CHARACTER(:), ALLOCATABLE :: ans
  !! text

  ans = Tostring(n)//" "//noun
  IF (n .NE. 1) ans = ans//"s"
END FUNCTION CountText

!----------------------------------------------------------------------------
!                                                              MissingArrays
!----------------------------------------------------------------------------

! Returns the names of the arrays that are not allocated.
! A comma separates the names. The text is empty if none is missing.

FUNCTION MissingArrays(obj) RESULT(ans)
  CLASS(ElemshapeData_), INTENT(IN) :: obj
  !! element shape data
  CHARACTER(:), ALLOCATABLE :: ans
  !! names of the arrays

  ans = ""
  CALL AddMissing(ans, "N", ALLOCATED(obj%N))
  CALL AddMissing(ans, "dNdXi", ALLOCATED(obj%dNdXi))
  CALL AddMissing(ans, "dNdXt", ALLOCATED(obj%dNdXt))
  CALL AddMissing(ans, "NLaplacian", ALLOCATED(obj%NLaplacian))
  CALL AddMissing(ans, "jacobian", ALLOCATED(obj%jacobian))
  CALL AddMissing(ans, "js", ALLOCATED(obj%js))
  CALL AddMissing(ans, "ws", ALLOCATED(obj%ws))
  CALL AddMissing(ans, "thickness", ALLOCATED(obj%thickness))
  CALL AddMissing(ans, "coord", ALLOCATED(obj%coord))
  CALL AddMissing(ans, "normal", ALLOCATED(obj%normal))

  SELECT TYPE (obj)
  TYPE IS (STElemShapeData_)
    CALL AddMissing(ans, "T", ALLOCATED(obj%T))
    CALL AddMissing(ans, "dTdTheta", ALLOCATED(obj%dTdTheta))
    CALL AddMissing(ans, "dNTdt", ALLOCATED(obj%dNTdt))
    CALL AddMissing(ans, "dNTdXt", ALLOCATED(obj%dNTdXt))
  END SELECT
END FUNCTION MissingArrays

!----------------------------------------------------------------------------
!                                                                 AddMissing
!----------------------------------------------------------------------------

! Adds `name` to the list `names`, unless the array is allocated.

PURE SUBROUTINE AddMissing(names, name, isalloc)
  CHARACTER(:), ALLOCATABLE, INTENT(INOUT) :: names
  !! names, with a comma between them
  CHARACTER(*), INTENT(IN) :: name
  !! name of the array
  LOGICAL(LGT), INTENT(IN) :: isalloc
  !! true if the array is allocated

  IF (isalloc) RETURN
  IF (LEN(names) .GT. 0) names = names//", "
  names = names//name
END SUBROUTINE AddMissing

!----------------------------------------------------------------------------
!                                                                DisplayTime
!----------------------------------------------------------------------------

! Writes the time data: `jt`, `wt`, `T` and `dTdTheta`.

SUBROUTINE DisplayTime(obj, sep, iunit, iscard)
  TYPE(STElemShapeData_), INTENT(IN) :: obj
  !! space-time shape data
  CHARACTER(*), INTENT(IN) :: sep
  !! separator between the parts of the title
  INTEGER(I4B), INTENT(IN) :: iunit
  !! output unit
  LOGICAL(LGT), INTENT(IN) :: iscard
  !! true for a card
  CHARACTER(DISPTABLE_LEN), ALLOCATABLE :: head(:), cells(:, :)
  CHARACTER(DISPTABLE_LEN) :: jt, wt
  INTEGER(I4B), ALLOCATABLE :: ids(:)
  INTEGER(I4B) :: ii, jj, ncol

  jt = FormatReal(obj%jt, GetRealFormat([obj%jt]))
  wt = FormatReal(obj%wt, GetRealFormat([obj%wt]))
  CALL DisplayTableLine(" ", iunit, iscard)
  CALL DisplayTableHeader("time", CountText(obj%nnt, "node"), &
                          "jt "//TRIM(jt)//sep//"wt "//TRIM(wt), "", &
                          iunit, iscard)

  ncol = 1
  IF (ALLOCATED(obj%T)) ncol = ncol + 1
  IF (ALLOCATED(obj%dTdTheta)) ncol = ncol + 1
  IF ((ncol .EQ. 1) .OR. (obj%nnt .LE. 0)) RETURN

  ids = [(ii, ii=1, obj%nnt)]
  ALLOCATE (head(ncol), cells(ncol, obj%nnt))
  head(1) = "node"
  DO ii = 1, obj%nnt
    cells(1, ii) = Tostring(ii)
  END DO

  jj = 1
  IF (ALLOCATED(obj%T)) THEN
    CALL AddColumn(head, cells, jj, "T", obj%T(1:obj%nnt), &
                   GetRealFormat(obj%T(1:obj%nnt)), ids)
  END IF
  IF (ALLOCATED(obj%dTdTheta)) THEN
    CALL AddColumn(head, cells, jj, "dT/dtheta", &
                   obj%dTdTheta(1:obj%nnt), &
                   GetRealFormat(obj%dTdTheta(1:obj%nnt)), ids)
  END IF

  CALL DisplayTable(head, cells, iunit, iscard, nid=1, cuts=[0], &
                    rules=[0], minWidth=1)
END SUBROUTINE DisplayTime

!----------------------------------------------------------------------------
!                                                                  AddColumn
!----------------------------------------------------------------------------

! Fills the next column of a table.
! If the table has one row more than `ids`, that row gets the sum of
! `vals`.

SUBROUTINE AddColumn(head, cells, icol, name, vals, fmt, ids)
  CHARACTER(*), INTENT(INOUT) :: head(:)
  !! names of the columns
  CHARACTER(*), INTENT(INOUT) :: cells(:, :)
  !! cells, indexed as (column, row)
  INTEGER(I4B), INTENT(INOUT) :: icol
  !! number of columns filled so far, increased by 1
  CHARACTER(*), INTENT(IN) :: name
  !! name of the column
  REAL(DFP), INTENT(IN) :: vals(:)
  !! values at every node
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the numbers
  INTEGER(I4B), INTENT(IN) :: ids(:)
  !! numbers of the nodes to show
  INTEGER(I4B) :: ii

  icol = icol + 1
  head(icol) = name
  DO ii = 1, SIZE(ids)
    cells(icol, ii) = FormatReal(vals(ids(ii)), fmt)
  END DO
  IF (SIZE(cells, 2) .GT. SIZE(ids)) THEN
    cells(icol, SIZE(ids) + 1) = FormatReal(SUM(vals), fmt)
  END IF
END SUBROUTINE AddColumn

!----------------------------------------------------------------------------
!                                                               DisplayPoint
!----------------------------------------------------------------------------

! Writes the data of one integration point: first the values of the
! point, then a table with one row per node.

SUBROUTINE DisplayPoint(obj, ip, iunit, full, iscard)
  CLASS(ElemshapeData_), INTENT(IN) :: obj
  !! element shape data
  INTEGER(I4B), INTENT(IN) :: ip
  !! number of the integration point
  INTEGER(I4B), INTENT(IN) :: iunit
  !! output unit
  LOGICAL(LGT), INTENT(IN) :: full
  !! if true, the table has every node
  LOGICAL(LGT), INTENT(IN) :: iscard
  !! true for a card
  CHARACTER(:), ALLOCATABLE :: aline

  CALL DisplayTableLine(" ", iunit, iscard)
  aline = Tostring(ip)//" of "//Tostring(obj%nips)
  IF (iscard) THEN
    aline = GetCardChip("ip", aline, CARD_CHIP_HIGH, CardRound())
  ELSE
    aline = "ip "//aline
  END IF
  CALL DisplayTableLine(aline, iunit, iscard)

  CALL DisplayPointValues(obj, ip, iunit, iscard)
  CALL DisplayNodeTable(obj, ip, iunit, full, iscard)
END SUBROUTINE DisplayPoint

!----------------------------------------------------------------------------
!                                                         DisplayPointValues
!----------------------------------------------------------------------------

! Writes `coord`, `ws`, `js`, `thickness`, `normal` and `jacobian` at one
! integration point. It skips an array that is not allocated.

SUBROUTINE DisplayPointValues(obj, ip, iunit, iscard)
  CLASS(ElemshapeData_), INTENT(IN) :: obj
  !! element shape data
  INTEGER(I4B), INTENT(IN) :: ip
  !! number of the integration point
  INTEGER(I4B), INTENT(IN) :: iunit
  !! output unit
  LOGICAL(LGT), INTENT(IN) :: iscard
  !! true for a card
  CHARACTER(9) :: labels(5 + MAX(obj%nsd, 0))
  CHARACTER(DISPTABLE_LEN) :: cells(MAX(1, obj%nsd, obj%xidim), &
                                    5 + MAX(obj%nsd, 0))
  CHARACTER(:), ALLOCATABLE :: aline, acell
  CHARACTER(9) :: label
  INTEGER(I4B) :: ii, jj, nrow, n, width

  labels = ""
  cells = ""
  nrow = 0

  IF (ALLOCATED(obj%coord)) THEN
    n = MIN(obj%nsd, SIZE(obj%coord, 1))
    CALL AddValues(labels, cells, nrow, "x", obj%coord(1:n, ip), &
                   GetRealFormat(PACK(obj%coord(1:n, 1:obj%nips), .TRUE.)))
  END IF
  IF (ALLOCATED(obj%ws)) THEN
    CALL AddValues(labels, cells, nrow, "ws", obj%ws(ip:ip), &
                   GetRealFormat(obj%ws(1:obj%nips)))
  END IF
  IF (ALLOCATED(obj%js)) THEN
    CALL AddValues(labels, cells, nrow, "js", obj%js(ip:ip), &
                   GetRealFormat(obj%js(1:obj%nips)))
  END IF
  IF (ALLOCATED(obj%thickness)) THEN
    CALL AddValues(labels, cells, nrow, "thickness", &
                   obj%thickness(ip:ip), &
                   GetRealFormat(obj%thickness(1:obj%nips)))
  END IF
  IF (ALLOCATED(obj%normal)) THEN
    n = MIN(obj%nsd, SIZE(obj%normal, 1))
    CALL AddValues(labels, cells, nrow, "normal", obj%normal(1:n, ip), &
                   GetRealFormat(PACK(obj%normal(1:n, 1:obj%nips), .TRUE.)))
  END IF
  IF (ALLOCATED(obj%jacobian)) THEN
    n = MIN(obj%xidim, SIZE(obj%jacobian, 2))
    label = "jacobian"
    DO ii = 1, MIN(obj%nsd, SIZE(obj%jacobian, 1))
      CALL AddValues(labels, cells, nrow, label, &
                     obj%jacobian(ii, 1:n, ip), &
                     GetRealFormat(PACK(obj%jacobian(1:obj%nsd, 1:n, &
                                                     1:obj%nips), .TRUE.)))
      label = ""
    END DO
  END IF

  width = MAXVAL(LEN_TRIM(cells))
  DO ii = 1, nrow
    aline = labels(ii)
    IF (iscard) aline = " "//ApplyColorStyle(aline, CARD_ROWNUM)
    cellLoop: DO jj = 1, SIZE(cells, 1)
      IF (LEN_TRIM(cells(jj, ii)) .EQ. 0) EXIT cellLoop
      acell = PadLeft(cells(jj, ii), width)
      IF (iscard) acell = ApplyColorStyle(acell, &
                                          GetEntryStyle(GetEntryKind(acell, &
                                                                     "")))
      aline = aline//"  "//acell
    END DO cellLoop
    CALL DisplayTableLine(aline, iunit, iscard)
  END DO
END SUBROUTINE DisplayPointValues

!----------------------------------------------------------------------------
!                                                                  AddValues
!----------------------------------------------------------------------------

! Adds one line with a label and numbers.

SUBROUTINE AddValues(labels, cells, nrow, label, vals, fmt)
  CHARACTER(*), INTENT(INOUT) :: labels(:)
  !! labels of the lines
  CHARACTER(*), INTENT(INOUT) :: cells(:, :)
  !! numbers, indexed as (column, line)
  INTEGER(I4B), INTENT(INOUT) :: nrow
  !! number of lines filled so far, increased by 1
  CHARACTER(*), INTENT(IN) :: label
  !! label of the line
  REAL(DFP), INTENT(IN) :: vals(:)
  !! numbers of the line
  CHARACTER(*), INTENT(IN) :: fmt
  !! format of the numbers
  INTEGER(I4B) :: jj

  nrow = nrow + 1
  labels(nrow) = label
  DO jj = 1, SIZE(vals)
    cells(jj, nrow) = FormatReal(vals(jj), fmt)
  END DO
END SUBROUTINE AddValues

!----------------------------------------------------------------------------
!                                                           DisplayNodeTable
!----------------------------------------------------------------------------

! Writes `N`, `dNdXi`, `dNdXt` and `NLaplacian` at one integration point,
! with one row per node. The last row has the sum over all nodes.

SUBROUTINE DisplayNodeTable(obj, ip, iunit, full, iscard)
  CLASS(ElemshapeData_), INTENT(IN) :: obj
  !! element shape data
  INTEGER(I4B), INTENT(IN) :: ip
  !! number of the integration point
  INTEGER(I4B), INTENT(IN) :: iunit
  !! output unit
  LOGICAL(LGT), INTENT(IN) :: full
  !! if true, the table has every node
  LOGICAL(LGT), INTENT(IN) :: iscard
  !! true for a card
  CHARACTER(DISPTABLE_LEN), ALLOCATABLE :: head(:), cells(:, :)
  CHARACTER(8) :: fmt
  INTEGER(I4B), ALLOCATABLE :: ids(:)
  INTEGER(I4B) :: ii, jj, ncol, nshow, cut, nns

  nns = obj%nns
  ncol = 1
  IF (ALLOCATED(obj%N)) ncol = ncol + 1
  IF (ALLOCATED(obj%dNdXi)) ncol = ncol + obj%xidim
  IF (ALLOCATED(obj%dNdXt)) ncol = ncol + obj%nsd
  IF (ALLOCATED(obj%NLaplacian)) ncol = ncol + 1
  IF ((ncol .EQ. 1) .OR. (nns .LE. 0)) RETURN

  CALL GetShownRows(nns, full, ids, cut)
  nshow = SIZE(ids)
  ALLOCATE (head(ncol), cells(ncol, nshow + 1))

  head(1) = "node"
  DO ii = 1, nshow
    cells(1, ii) = Tostring(ids(ii))
  END DO
  cells(1, nshow + 1) = "sum"

  jj = 1
  IF (ALLOCATED(obj%N)) THEN
    fmt = GetRealFormat(PACK(obj%N(1:nns, 1:obj%nips), .TRUE.))
    CALL AddColumn(head, cells, jj, "N", obj%N(1:nns, ip), fmt, ids)
  END IF
  IF (ALLOCATED(obj%dNdXi)) THEN
    fmt = GetRealFormat(PACK(obj%dNdXi(1:nns, 1:obj%xidim, 1:obj%nips), &
                             .TRUE.))
    DO ii = 1, obj%xidim
      CALL AddColumn(head, cells, jj, "dN/dxi"//Tostring(ii), &
                     obj%dNdXi(1:nns, ii, ip), fmt, ids)
    END DO
  END IF
  IF (ALLOCATED(obj%dNdXt)) THEN
    fmt = GetRealFormat(PACK(obj%dNdXt(1:nns, 1:obj%nsd, 1:obj%nips), &
                             .TRUE.))
    DO ii = 1, obj%nsd
      CALL AddColumn(head, cells, jj, "dN/dx"//Tostring(ii), &
                     obj%dNdXt(1:nns, ii, ip), fmt, ids)
    END DO
  END IF
  IF (ALLOCATED(obj%NLaplacian)) THEN
    fmt = GetRealFormat(PACK(obj%NLaplacian(1:nns, 1:obj%nips), .TRUE.))
    CALL AddColumn(head, cells, jj, "NLaplacian", &
                   obj%NLaplacian(1:nns, ip), fmt, ids)
  END IF

  CALL DisplayTable(head, cells, iunit, iscard, nid=1, cuts=[cut], &
                    rules=[nshow], minWidth=1)
END SUBROUTINE DisplayNodeTable

!----------------------------------------------------------------------------
!                                                           DisplaySpaceTime
!----------------------------------------------------------------------------

! Writes `dNTdt` and `dNTdXt` at one integration point.
! The table has one block of rows per time node.

SUBROUTINE DisplaySpaceTime(obj, ip, iunit, full, iscard)
  TYPE(STElemShapeData_), INTENT(IN) :: obj
  !! space-time shape data
  INTEGER(I4B), INTENT(IN) :: ip
  !! number of the integration point
  INTEGER(I4B), INTENT(IN) :: iunit
  !! output unit
  LOGICAL(LGT), INTENT(IN) :: full
  !! if true, the table has every node
  LOGICAL(LGT), INTENT(IN) :: iscard
  !! true for a card
  CHARACTER(DISPTABLE_LEN), ALLOCATABLE :: head(:), cells(:, :)
  CHARACTER(8) :: fmt
  INTEGER(I4B), ALLOCATABLE :: ids(:), cuts(:), rules(:)
  INTEGER(I4B) :: ii, jj, aa, irow, ncol, nshow, cut

  ncol = 2
  IF (ALLOCATED(obj%dNTdt)) ncol = ncol + 1
  IF (ALLOCATED(obj%dNTdXt)) ncol = ncol + obj%nsd
  IF ((ncol .EQ. 2) .OR. (obj%nns .LE. 0) .OR. (obj%nnt .LE. 0)) RETURN

  CALL GetShownRows(obj%nns, full, ids, cut)
  nshow = SIZE(ids)
  ALLOCATE (head(ncol), cells(ncol, nshow * obj%nnt))
  ALLOCATE (cuts(obj%nnt), rules(obj%nnt))
  cuts = 0
  rules = 0

  head(1) = "time node"
  head(2) = "node"
  cells = ""
  DO aa = 1, obj%nnt
    irow = (aa - 1) * nshow
    cells(1, irow + 1) = Tostring(aa)
    DO ii = 1, nshow
      cells(2, irow + ii) = Tostring(ids(ii))
    END DO
    IF (cut .GT. 0) cuts(aa) = irow + cut
    IF (aa .LT. obj%nnt) rules(aa) = irow + nshow
  END DO

  jj = 2
  IF (ALLOCATED(obj%dNTdt)) THEN
    jj = jj + 1
    head(jj) = "dNT/dt"
    fmt = GetRealFormat(PACK(obj%dNTdt(1:obj%nns, 1:obj%nnt, 1:obj%nips), &
                             .TRUE.))
    DO aa = 1, obj%nnt
      DO ii = 1, nshow
        cells(jj, (aa - 1) * nshow + ii) = &
          FormatReal(obj%dNTdt(ids(ii), aa, ip), fmt)
      END DO
    END DO
  END IF
  IF (ALLOCATED(obj%dNTdXt)) THEN
    fmt = GetRealFormat(PACK(obj%dNTdXt(1:obj%nns, 1:obj%nnt, 1:obj%nsd, &
                                        1:obj%nips), .TRUE.))
    DO irow = 1, obj%nsd
      jj = jj + 1
      head(jj) = "dNT/dx"//Tostring(irow)
      DO aa = 1, obj%nnt
        DO ii = 1, nshow
          cells(jj, (aa - 1) * nshow + ii) = &
            FormatReal(obj%dNTdXt(ids(ii), aa, irow, ip), fmt)
        END DO
      END DO
    END DO
  END IF

  CALL DisplayTable(head, cells, iunit, iscard, nid=2, cuts=cuts, &
                    rules=rules, minWidth=1)
END SUBROUTINE DisplaySpaceTime

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
