!===============================!
!   fiavbc : nvb_region_check   !
!===============================!
! Checked home of NVB_REGION_CHECK (MOD12f). Internal callers import it from
! this module, so the compiler checks their arguments;
! fiavbc/nvb_region_check.f90 keeps the legacy external procedure.
module NVB_REGION_CHECK_MOD
  implicit none
  private
  public :: NVB_REGION_CHECK

contains

  subroutine NVB_REGION_CHECK
    use ERRGRO_MOD, only: ERRGRO
    use PLOT_MOD, only: ECOREG
    implicit none

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    character(LEN = 4) :: DIVS(19)
    logical :: VALIDDIV
    integer :: I

    data (DIVS(I), I = 1,19) /&
         &"130 ", "210 ", "220 ", "230 ", "240 ",&
         &"250 ", "260 ", "310 ", "330 ", "340 ",&
         &"M130", "M210", "M220", "M230", "M240",&
         &"M260", "M310", "M330", "M340"/

    I = SCAN(ECOREG, '0123456789', .true.)
    ! A digit-free code has no substring to normalize. Let it reach the
    ! invalid-division fallback without writing before ECOREG.
    if (I.gt.0) then
       ECOREG(I:I) = '0'
       ECOREG = ECOREG(:I)
    end if

    VALIDDIV = .false.
    do I = 1,19
       if (ECOREG .eq. DIVS(I)) VALIDDIV = .true.
    end do

    if (.not. VALIDDIV) then
       ECOREG = '0000'
       call ERRGRO(.true., 43)
    end if

  end subroutine NVB_REGION_CHECK

end module NVB_REGION_CHECK_MOD
