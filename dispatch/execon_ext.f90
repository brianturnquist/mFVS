!===========================!
!   dispatch : execon_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for EXECON_MOD's ECSETP, ECSTATUS, ECHARV,
! ECCALC, ECIN, ECKEY, ECINIT, ECNGET, ECNPUT, ECVOL, GETISPRETENDACTIVE (SP08
! + MOD14). They keep the legacy external symbol and argument types for callers
! outside the model and for callers not using the module. They are kept apart
! from the module so that no file uses a module it defines.


subroutine ECVOL(TREEID,LOGDIA,LOGVOL,ISCUBIC)
  use EXECON_MOD, only: ECVOL_CHECKED => ECVOL
  use ECNCOM_MOD, only: MAX_LOGS
  implicit none
  include 'PRGPRM.f90'
  integer, intent(in) :: TREEID
  real, intent(in) :: LOGDIA(MAX_LOGS+1,3)
  real, intent(in) :: LOGVOL(7,MAX_LOGS)
  logical :: ISCUBIC
  call ECVOL_CHECKED(TREEID,LOGDIA,LOGVOL,ISCUBIC)
  return
end subroutine ECVOL
