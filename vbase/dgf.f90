!========================================!
!   Compute large tree diameter growth   !
!========================================!
! VBASE $Id$
! External compatibility wrappers for DGF_MOD's DGF, DGCONS and DGCONS_EM
! (MOD13f). They keep the legacy external symbols and argument types for API
! clients and any caller not yet using the module.

subroutine DGF(DIAM)
  use DGF_MOD, only: DGF_CHECKED => DGF
  implicit none
  include 'PRGPRM.f90'
  include 'CALCOM.f90'
  include 'ARRAYS.f90'
  include 'COEFFS.f90'
  include 'CONTRL.f90'
  include 'OUTCOM.f90'
  include 'PLOT.f90'
  include 'PDEN.f90'
  include 'GGCOM.f90'
  include 'VARCOM.f90'
  include 'CICOM.f90'
  include 'KOTCOM.f90'
  include 'METRIC.f90'
  include 'BCPLOT.f90'
  real :: DIAM(MAXTRE)
  call DGF_CHECKED(DIAM)
  return
end subroutine DGF

subroutine DGCONS()
  use DGF_MOD, only: DGCONS_CHECKED => DGCONS
  implicit none
  call DGCONS_CHECKED()
  return
end subroutine DGCONS

subroutine DGCONS_EM(IDTYPE)
  use DGF_MOD, only: DGCONS_EM_CHECKED => DGCONS_EM
  implicit none
  integer :: IDTYPE
  call DGCONS_EM_CHECKED(IDTYPE)
  return
end subroutine DGCONS_EM
