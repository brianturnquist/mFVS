!===============================================!
!   Request the down wood cover report in FMIN   !
!===============================================!
module FMDWCVREQ_MOD
  implicit none
  private
  public :: FMDWCVREQ

contains

  subroutine FMDWCVREQ(ICALL,KEYWRD,LKECHO)
    use GENRPT_MOD, only: GETID
    use FMFCOM_MOD, only: IDDWCV
    use CONTRL_MOD, only: JOSTND
    implicit none

    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    integer, intent(in) :: ICALL
    character(len=8), intent(in) :: KEYWRD
    logical, intent(in) :: LKECHO

    ! Landscape requests must leave any previous ID intact.
    ! The rejection is printed even when ordinary keyword echo is off.
    if (ICALL .eq.2) then
      write(JOSTND,5204) KEYWRD
      5204 format(/A8,'   ***KEYWORD IS A STAND-LEVEL KEYWORD ONLY',&
           &' AND CANNOT BE INCLUDED WITH THE LANDSCAPE-LEVEL KEYWORDS')
      return
    end if

    if (IDDWCV .eq.0) call GETID (IDDWCV)

    if (LKECHO)write(JOSTND,5215) KEYWRD
    5215 format(/A8,'   THE DOWN WOOD COVER REPORT WILL BE PRINTED.')
  end subroutine FMDWCVREQ

end module FMDWCVREQ_MOD
