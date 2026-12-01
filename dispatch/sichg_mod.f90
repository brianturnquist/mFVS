!======================!
!   dispatch : sichg   !
!======================!
! DISPATCH $Id$
! Per-variant dispatcher for SICHG (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: SICHG_BM (BM); SICHG_CA (CA, OC); SICHG_EC (EC); SICHG_NC
! (NC); SICHG_PN (OP, PN); SICHG_SO (SO); SICHG_WC (WC); SICHG_WS (WS). SICHG
! has implementations with different argument lists, so its name is a generic
! interface with one specific per argument list and no legacy external symbol;
! each variant binds only the specific its implementation has.
module SICHG_MOD
  implicit none
  private

  include 'PRGPRM.f90'

  public :: SICHG, SICHG_ARGS3_BIND, SICHG_ARGS4_BIND

  abstract interface
    subroutine SICHG_ARGS3_IFACE(ISISP,SSITE,SIAGE)
      import :: MAXSP
      implicit none
      integer :: ISISP
      real :: SSITE
      real :: SIAGE(MAXSP)
    end subroutine SICHG_ARGS3_IFACE
    subroutine SICHG_ARGS4_IFACE(ISISP,SSITE,SIAGE,JOSTND)
      implicit none
      integer :: ISISP
      real :: SSITE
      real :: SIAGE(12)
      integer :: JOSTND
    end subroutine SICHG_ARGS4_IFACE
  end interface

  procedure(SICHG_ARGS3_IFACE), pointer :: SICHG_ARGS3_IMPL => null()
  procedure(SICHG_ARGS4_IFACE), pointer :: SICHG_ARGS4_IMPL => null()

  interface SICHG
    module procedure SICHG_ARGS3
    module procedure SICHG_ARGS4
  end interface

contains

  subroutine SICHG_ARGS3_BIND(IMPL)
    procedure(SICHG_ARGS3_IFACE) :: IMPL
    SICHG_ARGS3_IMPL => IMPL
  end subroutine SICHG_ARGS3_BIND

  subroutine SICHG_ARGS3(ISISP,SSITE,SIAGE)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISISP
    real :: SSITE
    real :: SIAGE(MAXSP)
    if (.not.associated(SICHG_ARGS3_IMPL)) call DISPATCH_UNBOUND('SICHG')
    call SICHG_ARGS3_IMPL(ISISP,SSITE,SIAGE)
  end subroutine SICHG_ARGS3

  subroutine SICHG_ARGS4_BIND(IMPL)
    procedure(SICHG_ARGS4_IFACE) :: IMPL
    SICHG_ARGS4_IMPL => IMPL
  end subroutine SICHG_ARGS4_BIND

  subroutine SICHG_ARGS4(ISISP,SSITE,SIAGE,JOSTND)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    integer :: ISISP
    real :: SSITE
    real :: SIAGE(12)
    integer :: JOSTND
    if (.not.associated(SICHG_ARGS4_IMPL)) call DISPATCH_UNBOUND('SICHG')
    call SICHG_ARGS4_IMPL(ISISP,SSITE,SIAGE,JOSTND)
  end subroutine SICHG_ARGS4

end module SICHG_MOD
