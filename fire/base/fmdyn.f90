!=======================!
!   fire/base : fmdyn   !
!=======================!
! FIRE-BASE $Id$
! External compatibility wrapper for FMDYN_MOD's FMDYN (SP11 + MOD14). It keeps
! the legacy external symbol and argument types for any caller not using the
! module.
subroutine FMDYN(SM,LG,ITYP,XPTS,EQWT,IPTR,ICLSS,LDYN,FMD)
  use FMDYN_MOD, only: FMDYN_CHECKED => FMDYN
  implicit none
  real :: SM
  real :: LG
  integer :: ITYP(ICLSS)
  real :: XPTS(ICLSS,2)
  real :: EQWT(ICLSS)
  integer :: IPTR(ICLSS)
  integer :: ICLSS
  logical :: LDYN
  integer :: FMD
  call FMDYN_CHECKED(SM,LG,ITYP,XPTS,EQWT,IPTR,ICLSS,LDYN,FMD)
  return
end subroutine FMDYN
