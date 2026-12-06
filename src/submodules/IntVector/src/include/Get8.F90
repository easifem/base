! make sure _KIND_ is defined
LOGICAL(LGT) :: isok
INTEGER(I4B) :: ii, tsize
tsize = SIZE(indx)
CALL Reallocate(val, tsize)

! A position outside 1:obj%tsize gives 0
DO ii = 1, tsize
  isok = (indx(ii) .GE. 1) .AND. (indx(ii) .LE. obj%tsize)
  IF (isok) THEN
    val(ii) = INT(obj%val(indx(ii)), _KIND_)
  ELSE
    val(ii) = 0
  END IF
END DO
