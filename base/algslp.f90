!==================================!
!   Load expression slope values   !
!==================================!
! BASE $Id$
! External compatibility wrapper for ALGSLP_MOD's ALGSLP (MOD10b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
function ALGSLP(XX,X,Y,N)
  use ALGSLP_MOD, only: ALGSLP_CHECKED => ALGSLP
  implicit none
  real    :: XX,X(N),Y(N),ALGSLP
  integer :: N
  ALGSLP = ALGSLP_CHECKED(XX,X,Y,N)
  return
end function ALGSLP
