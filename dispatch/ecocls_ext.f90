!===========================!
!   dispatch : ecocls_ext   !
!===========================!
! DISPATCH $Id$
! External compatibility wrapper for ECOCLS_MOD's ECOCLS (MOD12 + SP10). It
! keeps the legacy external symbol and argument types for callers outside the
! model and for callers not using the module. It is kept apart from the module
! so that no file uses a module it defines.
subroutine ECOCLS(APASS,ASPEC,RSDI,RSI,ISFLAG,NUM,INDEX,ISEQ)
  use ECOCLS_MOD, only: ECOCLS_CHECKED => ECOCLS
  implicit none
  character(len=8) :: APASS
  character(len=4) :: ASPEC
  real :: RSDI
  real :: RSI
  integer :: ISFLAG
  integer :: NUM
  integer :: INDEX
  integer :: ISEQ
  call ECOCLS_CHECKED(APASS,ASPEC,RSDI,RSI,ISFLAG,NUM,INDEX,ISEQ)
  return
end subroutine ECOCLS
