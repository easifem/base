! make sure _KIND_ is defined
LOGICAL(LGT) :: isok
INTEGER(I4B) :: ii
tsize = SIZE(indx)

! A position outside 1:obj%tsize gives 0, as in Get8
DO ii = 1, tsize
  isok = (indx(ii) .GE. 1) .AND. (indx(ii) .LE. obj%tsize)
  IF (isok) THEN
    ans(ii) = INT(obj%val(indx(ii)), _KIND_)
  ELSE
    ans(ii) = 0
  END IF
END DO
