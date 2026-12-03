!================================!
!   Compute Behre taper volume   !
!================================!
! BASE $Id$
! External compatibility wrappers for BEHRE_MOD's BEHRE (MOD13c). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

function BEHRE(L1,L2)
  use BEHRE_MOD, only: BEHRE_CHECKED => BEHRE
  implicit none
  real :: L1
  real :: L2
  real :: BEHRE
  BEHRE = BEHRE_CHECKED(L1,L2)
  return
end function BEHRE
