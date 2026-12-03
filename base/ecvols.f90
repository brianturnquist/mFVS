!====================================!
!   Compute economic volume values   !
!====================================!
! BASE $Id$
! External compatibility wrappers for ECVOLS_MOD's ECVOLS, ECREMS, ECOUT,
! ECEND, ECACTV, ECAVAL and ECLBL (MOD13e). They keep the legacy external
! symbols and argument types for API clients and any caller not yet using the
! module.

subroutine ECVOLS()
  use ECVOLS_MOD, only: ECVOLS_CHECKED => ECVOLS
  implicit none
  call ECVOLS_CHECKED()
  return
end subroutine ECVOLS

subroutine ECREMS()
  use ECVOLS_MOD, only: ECREMS_CHECKED => ECREMS
  implicit none
  call ECREMS_CHECKED()
  return
end subroutine ECREMS

subroutine ECOUT()
  use ECVOLS_MOD, only: ECOUT_CHECKED => ECOUT
  implicit none
  call ECOUT_CHECKED()
  return
end subroutine ECOUT

subroutine ECEND()
  use ECVOLS_MOD, only: ECEND_CHECKED => ECEND
  implicit none
  call ECEND_CHECKED()
  return
end subroutine ECEND

subroutine ECACTV(LACTV)
  use ECVOLS_MOD, only: ECACTV_CHECKED => ECACTV
  implicit none
  logical :: LACTV
  call ECACTV_CHECKED(LACTV)
  return
end subroutine ECACTV

subroutine ECAVAL()
  use ECVOLS_MOD, only: ECAVAL_CHECKED => ECAVAL
  implicit none
  call ECAVAL_CHECKED()
  return
end subroutine ECAVAL

subroutine ECLBL()
  use ECVOLS_MOD, only: ECLBL_CHECKED => ECLBL
  implicit none
  call ECLBL_CHECKED()
  return
end subroutine ECLBL
