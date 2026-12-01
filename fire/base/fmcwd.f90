!=======================!
!   fire/base : fmcwd   !
!=======================!
! FIRE-BASE $Id$
! External compatibility wrappers for FMCWD_MOD's FMCWD, CWD1, CWD1V, CWD2,
! CWD2V and CWD3 (SP11 + MOD14). They keep the legacy external symbol and
! argument types for any caller not using the module.
subroutine FMCWD(IYR)
  use FMCWD_MOD, only: FMCWD_CHECKED => FMCWD
  implicit none
  integer :: IYR
  call FMCWD_CHECKED(IYR)
  return
end subroutine FMCWD

subroutine CWD1(ISNG,DIH,DISIN)
  use FMCWD_MOD, only: CWD1_CHECKED => CWD1
  implicit none
  integer :: ISNG
  real :: DIH
  real :: DISIN
  call CWD1_CHECKED(ISNG,DIH,DISIN)
  return
end subroutine CWD1

subroutine CWD1V(ISNG,DIH,DISIN,PAIRVOL,PAIRREADY)
  use FMCWD_MOD, only: CWD1V_CHECKED => CWD1V
  implicit none
  integer :: ISNG
  real :: DIH
  real :: DISIN
  real :: PAIRVOL
  logical :: PAIRREADY
  call CWD1V_CHECKED(ISNG,DIH,DISIN,PAIRVOL,PAIRREADY)
  return
end subroutine CWD1V

subroutine CWD2(ISNG,DIH,DISIN,OLDHTH,OLDHTS)
  use FMCWD_MOD, only: CWD2_CHECKED => CWD2
  implicit none
  integer :: ISNG
  real :: DIH
  real :: DISIN
  real :: OLDHTH
  real :: OLDHTS
  call CWD2_CHECKED(ISNG,DIH,DISIN,OLDHTH,OLDHTS)
  return
end subroutine CWD2

subroutine CWD2V(ISNG,DIH,DISIN,OLDHTH,OLDHTS,PAIRVOL,PAIRREADY)
  use FMCWD_MOD, only: CWD2V_CHECKED => CWD2V
  implicit none
  integer :: ISNG
  real :: DIH
  real :: DISIN
  real :: OLDHTH
  real :: OLDHTS
  real :: PAIRVOL
  logical :: PAIRREADY
  call CWD2V_CHECKED(ISNG,DIH,DISIN,OLDHTH,OLDHTS,PAIRVOL,PAIRREADY)
  return
end subroutine CWD2V

subroutine CWD3(KSP,D,DIH,HTH,CRWNRTO)
  use FMCWD_MOD, only: CWD3_CHECKED => CWD3
  implicit none
  integer :: KSP
  real :: D
  real :: DIH
  real :: HTH
  integer :: CRWNRTO
  call CWD3_CHECKED(KSP,D,DIH,HTH,CRWNRTO)
  return
end subroutine CWD3
