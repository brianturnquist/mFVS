!=============================================!
!   Find the range of indexed vector values   !
!=============================================!
! BASE $Id$
! External compatibility wrapper for CMRANG_MOD's CMRANG (MOD10b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
function CMRANG(LEN,INDX,ARR)
  use CMRANG_MOD, only: CMRANG_CHECKED => CMRANG
  implicit none
  integer :: LEN,INDX(*)
  real    :: ARR(*),CMRANG
  CMRANG = CMRANG_CHECKED(LEN,INDX,ARR)
  return
end function CMRANG
