!=====================================!
!   Compute overlapping crown cover   !
!=====================================!
! BASE $Id$
! External compatibility wrapper for COVOLP_MOD's COVOLP (MOD10b). It keeps
! the legacy external symbol and argument types for API clients and any caller
! not yet using the module.
subroutine COVOLP(DEBUG,JOSTND,NTREES,INDEX,CRAREA,COVER,CCCOEF)
  use COVOLP_MOD, only: COVOLP_CHECKED => COVOLP
  implicit none
  logical :: DEBUG
  integer :: JOSTND,NTREES,INDEX(*)
  real    :: CRAREA(*),COVER,CCCOEF
  call COVOLP_CHECKED(DEBUG,JOSTND,NTREES,INDEX,CRAREA,COVER,CCCOEF)
  return
end subroutine COVOLP
