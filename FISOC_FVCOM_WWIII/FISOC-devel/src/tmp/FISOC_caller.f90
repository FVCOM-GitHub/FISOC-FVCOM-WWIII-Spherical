
PROGRAM FISOC_main

  USE ESMF
  USE FISOC_utils_MOD
  USE FISOC_parent_MOD, ONLY : FISOC_parent_register

  IMPLICIT NONE
  TYPE(ESMF_GridComp)     :: FISOC_parent 
  TYPE(ESMF_config)       :: FISOC_config
  TYPE(ESMF_state)        :: importstate, exportstate


!  CALL ESMF_Initialize(defaultCalKind=ESMF_CALKIND_GREGORIAN, &
!       defaultlogfilename="FISOC.log", &
!       logkindflag=ESMF_LOGKIND_SINGLE, rc=rc)
!       defaultlogfilename="ESMF_logs/FISOC.log", &
  CALL ESMF_Initialize(defaultCalKind=ESMF_CALKIND_360DAY, &
       logkindflag=ESMF_LOGKIND_MULTI, rc=rc)

  CALL ESMF_LogSet(flush=.TRUE., rc=rc)

  msg = "Initialised ESMF framework"  

  ! Load configuration file
  FISOC_config = ESMF_ConfigCreate(rc=rc)
  CALL ESMF_ConfigLoadFile(FISOC_config, "./FISOC_config.rc", rc=rc)

  msg = "Loaded FISOC configuration file"  
  
  FISOC_parent = ESMF_GridCompCreate(name="FISOC parent gridded component", config=FISOC_config, &
       contextflag=ESMF_CONTEXT_PARENT_VM,rc=rc)

  CALL ESMF_GridCompSetServices(FISOC_parent, FISOC_parent_register, &
       userRc=urc, rc=rc)
  
  msg = "Completed FISOC_parent creation and registration"  
  
  CALL FISOC_setClocks(FISOC_config, FISOC_clock, rc=rc)
  
  importState = ESMF_StateCreate(name='parent import state', stateintent=ESMF_STATEINTENT_IMPORT, rc=rc) 
  exportState = ESMF_StateCreate(name='parent export state', stateintent=ESMF_STATEINTENT_IMPORT, rc=rc) 

  CALL ESMF_GridCompInitialize(FISOC_parent, &
       importState=importState, exportState=exportState, &
       clock=FISOC_clock, userRc=urc, rc=rc)
  
  CALL ESMF_GridCompRun(FISOC_parent, &
       importState=importState, exportState=exportState, &
       clock=FISOC_clock, userRc=urc, rc=rc)

  CALL ESMF_GridCompGet(FISOC_parent, vm=vm, rc=rc)

  CALL ESMF_VMGet(vm, localPet=localPet, rc=rc)

  msg = "FISOC run complete, tidying up..."  

  CALL ESMF_GridCompFinalize(FISOC_parent, &
       importState=importState, exportState=exportState, &
       clock=FISOC_clock, userRc=urc, rc=rc)
    
  msg = "FISOC finished"  

  CALL ESMF_VMBarrier(vm, rc=rc)
  CALL ESMF_Finalize()
  

END PROGRAM FISOC_main
!------------------------------------------------------------------------------
