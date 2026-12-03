!============================!
!   Add debugging requests   !
!============================!
! BASE $Id$
! External compatibility wrappers for DBADD_MOD's DBADD (MOD13a). It keeps the
! legacy external symbol and argument types for API clients and any caller not
! yet using the module.

subroutine DBADD(SUBIN,NC,ICYC,IRC)
  use DBADD_MOD, only: DBADD_CHECKED => DBADD
  implicit none
  character(len=*) :: SUBIN
  integer :: NC
  integer :: ICYC
  integer :: IRC
  call DBADD_CHECKED(SUBIN,NC,ICYC,IRC)
  return
end subroutine DBADD
