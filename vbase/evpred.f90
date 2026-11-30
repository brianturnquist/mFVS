!====================!
!   vbase : evpred   !
!====================!
! VBASE $Id$
! External compatibility wrappers for EVPRED_MOD's EVPRED and FISHER (MOD11b).
! They keep the legacy external symbols and argument types for API clients and
! any caller not yet using the module.
subroutine EVPRED
  use EVPRED_MOD, only: EVPRED_CHECKED => EVPRED
  implicit none
  call EVPRED_CHECKED
  return
end subroutine EVPRED

subroutine FISHER(FINDX)
  use EVPRED_MOD, only: FISHER_CHECKED => FISHER
  implicit none
  real    :: FINDX
  call FISHER_CHECKED(FINDX)
  return
end subroutine FISHER
