!===========================!
!   dispatch : cftopk_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for CFTOPK_MOD's CFTOPK (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine CFTOPK(ISPC,D,H,TCF,MCF,SCF,VMAX,LCONE,BARK,ITHT)
  use CFTOPK_MOD, only: CFTOPK_CHECKED => CFTOPK
  implicit none
  integer :: ISPC
  real :: D
  real :: H
  real :: TCF
  real :: MCF
  real :: SCF
  real :: VMAX
  logical :: LCONE
  real :: BARK
  integer :: ITHT
  call CFTOPK_CHECKED(ISPC,D,H,TCF,MCF,SCF,VMAX,LCONE,BARK,ITHT)
  return
end subroutine CFTOPK
