!=======================!
!   dispatch : ecocls   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ECOCLS (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: ECOCLS_BM (BM); ECOCLS_CA (CA, OC); ECOCLS_EC (EC);
! ECOCLS_NC (NC); ECOCLS_PN (OP, PN); ECOCLS_SO (SO); ECOCLS_WC (WC).
! dispatch/ecocls_ext.f90 keeps the legacy external symbols (ECOCLS) for
! callers outside the model.
module ECOCLS_MOD
  implicit none
  private

  public :: ECOCLS, ECOCLS_BIND

  abstract interface
    subroutine ECOCLS_IFACE(APASS,ASPEC,RSDI,RSI,ISFLAG,NUM,INDEX,ISEQ)
      implicit none
      character(len=8) :: APASS
      character(len=4) :: ASPEC
      real :: RSDI
      real :: RSI
      integer :: ISFLAG
      integer :: NUM
      integer :: INDEX
      integer :: ISEQ
    end subroutine ECOCLS_IFACE
  end interface

  procedure(ECOCLS_IFACE), pointer :: ECOCLS_IMPL => null()

contains

  subroutine ECOCLS_BIND(IMPL)
    procedure(ECOCLS_IFACE) :: IMPL
    ECOCLS_IMPL => IMPL
  end subroutine ECOCLS_BIND

  subroutine ECOCLS(APASS,ASPEC,RSDI,RSI,ISFLAG,NUM,INDEX,ISEQ)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=8) :: APASS
    character(len=4) :: ASPEC
    real :: RSDI
    real :: RSI
    integer :: ISFLAG
    integer :: NUM
    integer :: INDEX
    integer :: ISEQ
    if (.not.associated(ECOCLS_IMPL)) call DISPATCH_UNBOUND('ECOCLS')
    call ECOCLS_IMPL(APASS,ASPEC,RSDI,RSI,ISFLAG,NUM,INDEX,ISEQ)
  end subroutine ECOCLS

end module ECOCLS_MOD
