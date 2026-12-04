!==================!
!   strp : esout   !
!==================!
! STRP $Id$
! BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS
! implementation of ESOUT (SP09 + MOD14), renamed ESOUT_STRP. Each of these
! variants' BINDIMPL routine binds it to the dispatcher in
! dispatch/esout_mod.f90 when the program is loaded; callers use the
! dispatcher. The bodies are unchanged.
module ESOUT_STRP_MOD
  implicit none
  private
  public :: ESOUT_STRP

contains

  subroutine ESOUT_STRP (LFG)
    use ISTLNB_MOD, only: ISTLNB
    use ESHAP_MOD, only: IPRINT, JOREGT
    use CONTRL_MOD, only: JOSTND
    implicit none

    !     PART OF THE ESTABLISHMENT MODEL SUBSYSTEM.  COPIES THE
    !     PRINT DATA FROM FILE JOREGT TO JOSTND. CALLED FROM MAIN.

    ! Common blocks
    include 'PRGPRM.f90'

    ! Variables
    integer :: ISTAT,ICOUNT
    character(len=132) :: RECORD
    logical :: LFG,LL

    !     IF NO OUTPUT IS ASKED FOR (IPRINT = 0), DO NOT OPEN THE FILE.

    if (IPRINT.eq.0.or. JOREGT.eq.JOSTND) return

    !     IS FILE OPENED?

    inquire(UNIT = JOREGT,OPENED = LL)
    if (.not.LL) return

    !     REWIND THE ESTAB OUTPUT FILE.

    ENDFILE JOREGT
    rewind JOREGT

    !     COPY THE FILE TO THE PRINTER.

    10 continue
    read (JOREGT,20,end = 40) RECORD
    20 format (A)
    if (.not.LFG) then
       LFG = .true.
       write (JOSTND,30)
       30 format (132('-'))
    end if

    write (JOSTND,20) RECORD(1:MAX0(1,ISTLNB(RECORD)))
    goto 10
    40 continue

    !     PREPARE THE FILE FOR THE NEXT STAND.

    !      REWIND JOREGT
    close (JOREGT, STATUS = "DELETE",IOSTAT = ISTAT)
    ICOUNT = 0
    do while (ISTAT /= 0)
       ICOUNT = ICOUNT + 1
       call SLEEP(1)
       close (JOREGT, STATUS = "DELETE",IOSTAT = ISTAT)
       if (ICOUNT .ge.5) then
          write(*,*) 'ATTEMPT TO CLOSE FILE AT ESOUT LINE 60 FAILED'
          exit
       end if
    end do
    return
  end subroutine ESOUT_STRP

end module ESOUT_STRP_MOD
