!==========================!
!   fire/base : fmchkfwt   !
!==========================!
! FIRE-BASE $Id$
  ! Variables
! Checked home of FMCHKFWT (SP11 + MOD14). Internal callers import it from this
! module, so the compiler checks their arguments; fire/base/fmchkfwt.f90 keeps
! the legacy external procedure.
module FMCHKFWT_MOD
  implicit none
  private
  public :: FMCHKFWT

contains

  logical function FMCHKFWT(I2)
    use RCDSET_MOD, only: RCDSET
    use CONTRL_MOD, only: ICYC, JOSTND
    implicit none

    !     CALLED FROM: FMDYN, FMCFMD (WS,NC,IC)

    !  PURPOSE:

    !     PREVENT PLACING MORE THAN MXFMOD ELEMENTS IN THE
    !     FMOD/FWT ARRAY

    ! Common blocks
    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    integer :: I2

    FMCHKFWT = .false.
    if (I2.le. MXFMOD) then
       FMCHKFWT = .true.
    else
       WRITE (JOSTND,"(/1X,'*** FFE MODEL WARNING: TOO ',              &
            &    'MANY FIRE MODELS SPECIFIED; MAXIMUM= ',I2,                   &
            &    ' CYCLE= ',I4)") MXFMOD, ICYC
       call RCDSET (2,.true.)
    end if

    return
  end function FMCHKFWT

end module FMCHKFWT_MOD
