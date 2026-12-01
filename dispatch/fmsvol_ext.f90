!===========================!
!   dispatch : fmsvol_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrappers for FMSVOL_MOD's FMSVOL, FMSVL2 (SP11 +
! MOD14). They keep the legacy external symbol and argument types for callers
! outside the model and for callers not using the module. They are kept apart
! from the module so that no file uses a module it defines.
subroutine FMSVOL(II,XHT,VOL2HT,DEBUG,IOUT)
  use FMSVOL_MOD, only: FMSVOL_CHECKED => FMSVOL
  implicit none
  integer :: II
  real :: XHT
  real :: VOL2HT
  logical :: DEBUG
  integer :: IOUT
  call FMSVOL_CHECKED(II,XHT,VOL2HT,DEBUG,IOUT)
  return
end subroutine FMSVOL

subroutine FMSVL2(JSP,XD,XH,XHT,VOL2HT,CRWNRTO,LIVEDEAD,LMERCHIN,DEBUG,IOUT)
  use FMSVOL_MOD, only: FMSVL2_CHECKED => FMSVL2
  implicit none
  integer :: JSP
  real :: XD
  real :: XH
  real :: XHT
  real :: VOL2HT
  integer :: CRWNRTO
  character(len=1) :: LIVEDEAD
  logical :: LMERCHIN
  logical :: DEBUG
  integer :: IOUT
  call FMSVL2_CHECKED(JSP,XD,XH,XHT,VOL2HT,CRWNRTO,LIVEDEAD,LMERCHIN,DEBUG,IOUT)
  return
end subroutine FMSVL2
