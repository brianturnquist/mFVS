!=========================!
!   Compute bark ratios   !
!=========================!
! UT $Id$
! UT implementation of BRATIO (MOD12 + SP10), renamed BRATIO_UT. The UT
! BINDIMPL routine binds it to the dispatcher in dispatch/bratio_mod.f90 when
! the program is loaded; callers use the dispatcher. The bodies are unchanged.
module BRATIO_UT_MOD
  implicit none
  private
  public :: BRATIO_UT

contains

  function BRATIO_UT(IS,D,H) result(BRATIO)
    implicit none

    ! FUNCTION TO COMPUTE BARK RATIOS AS A FUNCTION OF DIAMETER AND SPECIES.
    ! REPLACES ARRAY BKRAT IN BASE MODEL.

    !  SPECIES ORDER:
    !  1=WB,  2=LM,  3=DF,  4=WF,  5=BS,  6=AS,  7=LP,  8=ES,  9=AF, 10=PP,
    ! 11=PI, 12=WJ, 13=GO, 14=PM, 15=RM, 16=UJ, 17=GB, 18=NC, 19=FC, 20=MC,
    ! 21=BI, 22=BE, 23=OS, 24=OH

    ! VARIANT EXPANSION:
    ! GO AND OH USE OA (OAK SP.) EQUATIONS FROM UT
    ! PM USES PI (COMMON PINYON) EQUATIONS FROM UT
    ! RM AND UJ USE WJ (WESTERN JUNIPER) EQUATIONS FROM UT
    ! GB USES BC (BRISTLECONE PINE) EQUATIONS FROM CR
    ! NC, FC, AND BE USE NC (NARROWLEAF COTTONWOOD) EQUATIONS FROM CR
    ! MC USES MC (CURL-LEAF MTN-MAHOGANY) EQUATIONS FROM SO
    ! BI USES BM (BIGLEAF MAPLE) EQUATIONS FROM SO
    ! OS USES OT (OTHER SP.) EQUATIONS FROM UT

    ! Variables
    real    :: BARK1(24),BARK2(24),H,D,BRATIO,TEMD
    integer :: IMAP(24),IS,IEQN
    real    :: RDANUW

    data BARK1/ 0.9625,  0.9625,    0.867,    0.890,  0.9502,&
         &0.950,  0.9625,   0.9502,    0.890,  0.8967,&
         &0.,      0.,  0.93789,       0.,      0.,&
         &0.,  0.9625,    0.892,    0.892,     0.9,&
         &0.94782,   0.892,   0.9625,  0.93789/

    data BARK2/ -.1141,  -.1141,       0.,       0., -0.2528,&
         &0.,  -.1141,   -.2528,       0.,  -.4448,&
         &0.,      0., -0.24096,       0.,      0.,&
         &0., -0.1141,   -0.086,   -0.086,      0.,&
         &0.0836,  -0.086,   -.1141, -0.24096/

    data IMAP/ 3, 3, 2, 2, 3, 2, 3, 3, 2, 3,&
         &1, 1, 3, 1, 1, 1, 3, 3, 3, 2,&
         &3, 3, 3, 3/

    !  PI, JU, BS, AND OA USE EQUATIONS FROM CR MODEL TYPE 3-5
    !  WB, LM, LP, OT USE EQUATIONS FROM CR VARIANT
    !  ES USES THE EQUATION FROM THE CR VARIANT
    !  PP USES THE EQUATION FROM THE CA VARIANT
    !  WF AND AF USE THE CONSTANT RATIO FROM NI VARIANT

    !  DUMMY ARGUMENT NOT USED WARNING SUPPRESSION SECTION

    RDANUW = H

    IEQN = IMAP(IS)
    TEMD = D
    if (TEMD.lt.1.)TEMD = 1.

    if (IEQN .eq.1) then
       if (BARK1(IS).eq.0.0.and. BARK2(IS).eq.0.0) then
          if (TEMD.gt.19.)TEMD = 19.
          BRATIO = 0.9002 - 0.3089*(1/TEMD)
       else
          BRATIO = BARK1(IS)+BARK2(IS)*D
          BRATIO = 1.0/BRATIO
       end if

    else if (IEQN .eq.2) then
       BRATIO = BARK1(IS)

    else if (IEQN .eq.3) then
       BRATIO = BARK1(IS)+BARK2(IS)*(1.0/TEMD)
    end if

    if (BRATIO .gt.0.99) BRATIO = 0.99
    if (BRATIO .lt.0.80) BRATIO = 0.80

    return
  end function BRATIO_UT

end module BRATIO_UT_MOD
