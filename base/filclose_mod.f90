!=========================================!
!   Close model input and output files    !
!=========================================!
! BASE $Id$
module FILCLOSE_MOD
  implicit none
  private
  public :: FILClose

contains

  subroutine FILClose
    use DBSCLOSE_MOD, only: DBSCLOSE
    use SVS_STATE_MOD, only: JSVOUT
    use ECON_MOD, only: JOSUME
    use CONTRL_MOD, only: IREAD, ISTDAT, JOLIST, JOSTND, JOSUM, JOTREE
    implicit none

    ! Use the same units as the former FILOPN entry, including the SQLite
    ! resources. Keep file cleanup callable from FILOPN's error path.
    include 'PRGPRM.f90'

    logical :: LOPEN

    call DBSCLOSE(.true.,.true.)
    inquire(unit = iread,opened = LOPEN)
    if (LOPEN) close(unit = iread)
    if (JOSTND.ne.6) then
       inquire(unit = JOSTND,opened = LOPEN)
       if (LOPEN) close(unit = JOSTND)
    end if
    inquire(unit = ISTDAT,opened = LOPEN)
    if (LOPEN) close(unit = ISTDAT)
    inquire(unit = JOTREE,opened = LOPEN)
    if (LOPEN) close(unit = JOTREE)
    inquire(unit = JOSUM,opened = LOPEN)
    if (LOPEN) close(unit = JOSUM)
    inquire(unit = JOLIST,opened = LOPEN)
    if (LOPEN) close(unit = JOLIST)
    inquire(unit = JOSUME,opened = LOPEN)
    if (LOPEN) close(unit = JOSUME)
    if (JSVOUT.gt.0) then
       inquire(unit = JSVOUT,opened = LOPEN)
       if (LOPEN) close(unit = JSVOUT)
    end if

    return
  end subroutine FILClose

end module FILCLOSE_MOD
