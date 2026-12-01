!=======================!
!   dispatch : pvref4   !
!=======================!
! DISPATCH $Id$
! Per-variant dispatcher for PVREF4 (MOD12 + SP10). Callers import the names
! from this module, so the compiler checks their arguments. Each call goes to
! the implementation that the variant's BINDIMPL routine bound when the
! program or library was loaded (base/blkinit.c runs BLKINIT, which calls it).
! Implementations: PVREF4_CI (CI); PVREF4_UT (TT, UT). PVREF4 has
! implementations with different argument lists, so its name is a generic
! interface with one specific per argument list and no legacy external symbol;
! each variant binds only the specific its implementation has.
module PVREF4_MOD
  implicit none
  private

  public :: PVREF4, PVREF4_ARGS3_BIND, PVREF4_ARGS4_BIND

  abstract interface
    subroutine PVREF4_ARGS3_IFACE(KARD2,LPVCOD,LPVREF)
      implicit none
      character(len=10) :: KARD2
      logical :: LPVCOD
      logical :: LPVREF
    end subroutine PVREF4_ARGS3_IFACE
    subroutine PVREF4_ARGS4_IFACE(KARD2,ARRAY2,LPVCOD,LPVREF)
      implicit none
      character(len=10) :: KARD2
      real :: ARRAY2
      logical :: LPVCOD
      logical :: LPVREF
    end subroutine PVREF4_ARGS4_IFACE
  end interface

  procedure(PVREF4_ARGS3_IFACE), pointer :: PVREF4_ARGS3_IMPL => null()
  procedure(PVREF4_ARGS4_IFACE), pointer :: PVREF4_ARGS4_IMPL => null()

  interface PVREF4
    module procedure PVREF4_ARGS3
    module procedure PVREF4_ARGS4
  end interface

contains

  subroutine PVREF4_ARGS3_BIND(IMPL)
    procedure(PVREF4_ARGS3_IFACE) :: IMPL
    PVREF4_ARGS3_IMPL => IMPL
  end subroutine PVREF4_ARGS3_BIND

  subroutine PVREF4_ARGS3(KARD2,LPVCOD,LPVREF)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=10) :: KARD2
    logical :: LPVCOD
    logical :: LPVREF
    if (.not.associated(PVREF4_ARGS3_IMPL)) call DISPATCH_UNBOUND('PVREF4')
    call PVREF4_ARGS3_IMPL(KARD2,LPVCOD,LPVREF)
  end subroutine PVREF4_ARGS3

  subroutine PVREF4_ARGS4_BIND(IMPL)
    procedure(PVREF4_ARGS4_IFACE) :: IMPL
    PVREF4_ARGS4_IMPL => IMPL
  end subroutine PVREF4_ARGS4_BIND

  subroutine PVREF4_ARGS4(KARD2,ARRAY2,LPVCOD,LPVREF)
    use DISPATCH_MOD, only: DISPATCH_UNBOUND
    implicit none
    character(len=10) :: KARD2
    real :: ARRAY2
    logical :: LPVCOD
    logical :: LPVREF
    if (.not.associated(PVREF4_ARGS4_IMPL)) call DISPATCH_UNBOUND('PVREF4')
    call PVREF4_ARGS4_IMPL(KARD2,ARRAY2,LPVCOD,LPVREF)
  end subroutine PVREF4_ARGS4

end module PVREF4_MOD
