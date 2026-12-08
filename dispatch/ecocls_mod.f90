!=======================!
!   dispatch : ecocls   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for ECOCLS (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant table binds at selection.
! Implementation: ECOCLS_SHARED (vbase/ecocls_family_mod.f90) for BM, CA,
! EC, NC, OC, OP, PN, SO and WC; MRG02 merged the seven per-variant
! implementations into it.
module ECOCLS_MOD
  implicit none
  private

  public :: ECOCLS, ECOCLS_BIND

  public :: ECOCLS_IFACE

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
