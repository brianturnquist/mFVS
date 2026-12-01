!==============================================!
!   Provide vegetation cover extension stubs   !
!==============================================!
! BASE $Id$
! External compatibility wrappers for EXCOV_STUB_MOD's EXCOV and CVACTV (SP08 +
! MOD14). They keep the legacy external symbol and argument types for any
! caller not using the module.
subroutine EXCOV()
  use EXCOV_STUB_MOD, only: EXCOV_CHECKED => EXCOV
  implicit none
  call EXCOV_CHECKED()
  return
end subroutine EXCOV

subroutine CVACTV(LACTV)
  use EXCOV_STUB_MOD, only: CVACTV_CHECKED => CVACTV
  implicit none
  logical :: LACTV
  call CVACTV_CHECKED(LACTV)
  return
end subroutine CVACTV
