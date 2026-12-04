!===================!
!   estb : esinit   !
!===================!
! ESTB $Id$
! AK, EM, IE, KT implementation of ESINIT, ESEZCR (SP09 + MOD14), renamed
! ESINIT_ESTB, ESEZCR_ESTB. Each of these variants' BINDIMPL routine binds them
! to the dispatcher in dispatch/esinit_mod.f90 when the program is loaded;
! callers use the dispatcher. The bodies are unchanged.
module ESINIT_ESTB_MOD
  implicit none
  private
  public :: ESINIT_ESTB, ESEZCR_ESTB

contains

  subroutine ESINIT_ESTB
    use MYOPEN_MOD, only: MYOPEN
    use VARCFG_MOD, only: CFG_MAXSP
    use ESRANN_MOD, only: ESRNSD
    use ESHAP_MOD, only: LAUTAL, LINGRW, LSPRUT, IBLK, IDSDAT, INADV, IPINFO, IPRINT, ITRNRM, &
         &IYRLRM, JOREGT, KDTOLD, LOAD, MINREP, NPTIDS, NTALLY, CONFID, STOADJ, THRES1, THRES2, &
         &XTES, HTADJ, XESMLT
    use ESHAP2_MOD, only: NSTK => SUMPRB_INT
    use ESWSBW_MOD, only: NBWHST
    use CONTRL_MOD, only: KWDFIL
    implicit none

    !     CALLED FROM INITRE, ONLY ONCE, TO INITIALIZE REGEN. MODEL.

    ! Common blocks
    include 'PRGPRM.f90'
    include 'ESRNCM.f90'

    ! Variables
    integer :: I,KODE,JSTND,ICOUNT
    real    :: X
    character(len=256) :: CNAME
    logical :: LTEMP,LKECHO
    do I = 1,CFG_MAXSP
       HTADJ(I) = 0.0
       XESMLT(I) = 1.0
       10 continue
    end do
    ICOUNT = 0
    ITRNRM = 0
    NSTK = 0
    NBWHST = 0
    STOADJ = 1.0
    CONFID = 5.0
    LINGRW = .true.
    LAUTAL = .true.
    LSPRUT = .true.
    IPRINT = 1
    INADV = 0
    LOAD = 0
    IBLK = 0
    MINREP = 50
    KDTOLD = -99
    IPINFO = 0
    NTALLY = 0
    IDSDAT = -9999
    IYRLRM = -9999
    XTES = 0.0
    THRES1 = 0.10
    THRES2 = 0.30
    call ESRNSD (.false.,X)
    NPTIDS = 0
    inquire (UNIT = JOREGT,OPENED = LTEMP)
    CNAME = TRIM(KWDFIL)//'_RegenRpt.txt'
    !        CALL MYOPEN (JOREGT,CNAME,4,133, 0,1,1,0,KODE)
    call MYOPEN (JOREGT,CNAME,1,133, 0,1,1,0,KODE)
    do while (KODE /= 0)
       ICOUNT = ICOUNT + 1
       call SLEEP(100)
       call MYOPEN (JOREGT,CNAME,1,133, 0,1,1,0,KODE)
       if (ICOUNT .ge.5) then
          write(*,'(''OPEN FAILED FOR '',I4)') JOREGT
          exit
       end if
    end do
    return

    !     CALLED FROM INITRE WHEN NOTREES KEYWORD IS ENTERED.

    entry ESEZCR_ESTB (JSTND,LKECHO)
    INADV = 1
    if (LKECHO)write(JSTND,30)
    30 format(T12,'(EZCRUISE OPTION IN REGENERATION ESTABLISHMENT ',&
         &'MODEL IS AUTOMATICALLY INVOKED.)'  )
    return
  end subroutine ESINIT_ESTB

end module ESINIT_ESTB_MOD
