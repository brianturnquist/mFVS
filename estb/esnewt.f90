!=================================!
!   estb : start a new tree record !
!=================================!
! New trees use records that other trees have left. ESNEWT clears the values of
! the earlier tree that the establishment and sprouting routines do not set.
module ESNEWT_MOD
  implicit none
  private
  public :: ESNEWT

contains

  subroutine ESNEWT(I)
    use ARRAYS_MOD, only: HT2TD, LBIRTH
    use FMCOM_MOD, only: CROWNW, GROW, OLDCRL, OLDCRW, OLDHT
    implicit none
    integer, intent(in) :: I

    ! Merchantable heights in the tree lists
    HT2TD(I,:) = 0.

    ! Whether the tree's age was input
    LBIRTH(I) = .false.

    ! Crown at the end of the last cycle, and crown burned by a fire
    OLDHT(I) = 0.
    OLDCRL(I) = 0.
    OLDCRW(I,:) = 0.
    CROWNW(I,:) = 0.
    GROW(I) = 1
  end subroutine ESNEWT

end module ESNEWT_MOD
