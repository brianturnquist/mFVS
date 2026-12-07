!========================================!
!   Request the all fuels report in FMIN   !
!========================================!
module FMFUELREQ_MOD
  implicit none
  private
  public :: FMFUELREQ

contains

  subroutine FMFUELREQ(ICALL,KEYWRD,LKECHO)
    use GENRPT_MOD, only: GETID
    use FMFCOM_MOD, only: IDFLAL
    use CONTRL_MOD, only: JOSTND
    implicit none

    include 'PRGPRM.f90'
    include 'FMPARM.f90'

    integer, intent(in) :: ICALL
    character(len=8), intent(in) :: KEYWRD
    logical, intent(in) :: LKECHO

    ! Reject landscape requests before allocating an ID or changing state.
    if (ICALL .eq.2) then
      write(JOSTND,1504) KEYWRD
      1504 format(/A8,'   ***KEYWORD IS A STAND-LEVEL KEYWORD ONLY',&
           &' AND CANNOT BE INCLUDED WITH THE LANDSCAPE-LEVEL KEYWORDS')
      return
    end if

    if (IDFLAL .eq.0) call GETID (IDFLAL)

    if (LKECHO)write(JOSTND,1515) KEYWRD
    1515 format(/A8,'   THE ALL FUELS REPORT WILL BE PRINTED.')
  end subroutine FMFUELREQ

end module FMFUELREQ_MOD
