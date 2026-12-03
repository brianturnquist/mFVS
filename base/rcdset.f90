!================================!
!   Set simulator return codes   !
!================================!
! BASE $Id$
! External compatibility wrappers for RCDSET_MOD's RCDSET (MOD13a). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.

subroutine RCDSET(IC,LRETRN)
  use RCDSET_MOD, only: RCDSET_CHECKED => RCDSET
  implicit none
  integer :: IC
  logical :: LRETRN
  call RCDSET_CHECKED(IC,LRETRN)
  return
end subroutine RCDSET
