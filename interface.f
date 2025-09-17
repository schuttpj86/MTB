subroutine mtb_t_vmode_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:129, 138:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case(130:137)
        tx = [0.0]
        sy = [1.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_t_vmode_signal

subroutine mtb_s_vref_pu_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(13)
    real :: sy(13)
    real :: ry(13)

    real :: frout(11) 

    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:6, 9:27, 29, 32:40, 53:64, 67:81, 83:96, 98:129, 138:141, 144:152)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.0651315789473685, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(7)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-0.968, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(8)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.118, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(28)
        tx = [0.0, 3.5, 23.5, 43.5, 83.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.0651315789473685, 1.118, 1.0651315789473685, 0.968, 1.0651315789473685, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(30)
        tx = [0.0, 3.5, 23.5, 43.5, 83.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.0651315789473685, 1.118, 1.0651315789473685, 1.028, 1.0651315789473685, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(31)
        tx = [0.0, 3.5, 23.5, 43.5, 83.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.0651315789473685, 1.108, 1.0651315789473685, 0.968, 1.0651315789473685, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(41)
        tx = [0.0, 5.5, 11.5, 23.5, 29.5, 43.5, 49.5, 54.5, 68.5, 74.5, 76.5, 0.0, 0.0]
        sy = [-1.0, 0.85, 1.0, 0.84, 1.0, 0.86, 0.7999999999999999, 1.0, 0.86, 0.75, 1.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 11         
    case(42)
        tx = [0.0, 5.5, 8.9, 13.9, 15.600000000000001, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.0, -1.0, 0.83, 0.83, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, -0.05, 0.0, 0.1, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(43, 48)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.0651315789473685, 1.118, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(44, 49)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.118, 1.15, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(45, 50)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.0651315789473685, 0.968, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(46, 51)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-0.968, 0.9, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(47, 52)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-0.9, 0.85, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(65)
        tx = [0.0, 3.5, 3.6498, 3.6499, 3.65, 5.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.0651315789473685, 0.0, 0.0, 0.0, 0.0, 0.85, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.6296296296296295, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 6         
    case(66)
        tx = [0.0, 3.5, 3.6, 33.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.0651315789473685, 1.3, 1.2, 1.15, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 4         
    case(82)
        tx = [0.0, 3.5, 3.7, 3.9, 4.1, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.0651315789473685, 0.7, 0.5, 0.3, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(97)
        tx = [0.0, 3.5, 3.7, 18.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-1.0651315789473685, 0.2, 0.86, 1.0651315789473685, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 4         
    case(130:133)
        NSTORI = NSTORI + 2
        call FILEREAD2("MTB_files\DK1_fault1_1_1.0651315789473685_3.5.out", 0, 2, 0, 0, 0.0, 1.0, 0.0, frout)
        y = frout(2)
    case(134,135)
        NSTORI = NSTORI + 2
        call FILEREAD2("MTB_files\DK1_fault2_1_1.0651315789473685_3.5.out", 0, 2, 0, 0, 0.0, 1.0, 0.0, frout)
        y = frout(2)
    case(136,137)
        NSTORI = NSTORI + 2
        call FILEREAD2("MTB_files\slow_recovery_1_1.0651315789473685_3.5.out", 0, 2, 0, 0, 0.0, 1.0, 0.0, frout)
        y = frout(2)
    case(142,143)
        tx = [0.0, 3.5, 3.6, 4.5, 4.6, 5.5, 5.6, 6.5, 6.6, 7.5, 7.6, 8.5, 8.6]
        sy = [-1.0651315789473685, 1.3, 1.0, 1.5, 1.0, 1.7, 1.0, 1.9, 1.0, 2.1, 1.0, 2.3, 1.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 13         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_vref_pu_signal

subroutine mtb_s_dvref_pu_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(13)
    real :: sy(13)
    real :: ry(13)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:28, 30:37, 41:92, 97:137, 142:152)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(29)
        tx = [0.0, 3.5, 23.5, 43.5, 83.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.052868421052631565, 0.0, -0.09713157894736857, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(38:40)
        tx = [0.0, 3.5, 10.5, 17.5, 24.5, 31.5, 38.5, 45.5, 52.5, 59.5, 66.5, 73.5, 80.5]
        sy = [0.0, 0.02130263157894737, 0.0, -0.02130263157894737, 0.0, 0.04260526315789474, 0.0, -0.04260526315789474, 0.0, 0.052868421052631565, 0.0, -0.09713157894736857, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 13         
    case(93)
        tx = [0.0, 3.5, 8.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, -0.1, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(94)
        tx = [0.0, 3.52, 18.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, -0.075, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(95)
        tx = [0.0, 3.6, 18.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, -0.075, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(96)
        tx = [0.0, 3.951, 18.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, -0.075, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(138)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.2, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(139)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.3, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(140)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.4, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(141)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_dvref_pu_signal

subroutine mtb_s_phref_deg_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(7)
    real :: sy(7)
    real :: ry(7)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:58, 61:93, 95:98, 100,101, 104:152)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(59)
        tx = [0.0, 3.5, 6.0, 8.5, 11.0, 0.0, 0.0]
        sy = [0.0, 20.0, 0.0, -20.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(60)
        tx = [0.0, 3.5, 3.52, 3.54, 6.0, 6.02, 6.04]
        sy = [0.0, 6.5, 13.25, 20.0, 13.5, 6.75, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 7         
    case(94)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 20.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(99)
        tx = [0.0, 3.5, 6.0, 8.5, 11.0, 0.0, 0.0]
        sy = [0.0, 30.0, 0.0, -40.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(102)
        tx = [0.0, 3.521, 3.641, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, -20.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(103)
        tx = [0.0, 3.521, 3.641, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 20.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_phref_deg_signal

subroutine mtb_s_fref_hz_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(13)
    real :: sy(13)
    real :: ry(13)

    real :: frout(11) 

    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:16, 28:60, 65:87, 94:99, 104:123, 128:147, 152)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(17)
        tx = [0.0, 3.5, 18.5, 33.5, 48.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.199000000000005, 50.0, 49.800999999999995, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(18)
        tx = [0.0, 3.5, 18.5, 33.5, 48.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.15, 50.0, 49.85, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(19)
        tx = [0.0, 3.5, 23.5, 43.5, 63.5, 83.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 51.5, 50.0, 48.5, 47.5, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 6         
    case(20)
        tx = [0.0, 3.5, 6.5, 8.5, 14.999999999999986, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 51.5, 51.5, 50.2, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.5, 0.0, -0.2, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(21)
        tx = [0.0, 3.5, 6.5, 8.5, 14.999999999999986, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 48.5, 48.5, 49.8, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, -0.5, 0.0, 0.2, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(22)
        tx = [0.0, 3.5, 11.0, 12.5, 20.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 51.5, 51.5, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.2, 0.0, -0.2, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(23)
        tx = [0.0, 3.5, 11.0, 12.5, 20.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 48.5, 48.5, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, -0.2, 0.0, 0.2, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(24)
        tx = [0.0, 3.5, 8.5, 13.5, 18.5, 28.5, 38.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.2, 50.5, 50.2, 50.150000000000006, 50.5, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 7         
    case(25)
        tx = [0.0, 3.5, 8.5, 13.5, 18.5, 28.5, 38.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 49.8, 49.5, 49.8, 49.849999999999994, 49.5, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 7         
    case(26)
        tx = [0.0, 13.5, 33.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 51.0, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(27)
        tx = [0.0, 8.5, 23.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 48.5, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(61)
        tx = [0.0, 3.5, 4.0, 4.5, 5.5, 7.5, 9.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 51.0, 50.0, 50.0, 49.0, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 2.0, -2.0, 0.0, -0.5, 0.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 7         
    case(62)
        tx = [0.0, 3.5, 3.58, 3.6, 3.7, 3.72, 3.8, 3.82, 3.92, 4.5, 4.52, 4.54, 4.5600000000000005]
        sy = [50.0, 50.0, 49.68, 49.68, 50.0, 50.0, 50.32, 50.32, 49.92, 49.92, 49.52, 49.52, 49.92]
        ry = [0.0, -4.0, 0.0, 4.0, 0.0, 4.0, 0.0, -4.0, 0.0, -20.0, 0.0, 20.0, 0.0]
        events = 13         
    case(63)
        tx = [0.0, 3.5, 3.55, 3.65, 4.4, 5.4, 7.4, 8.4, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 50.2, 50.400000000000006, 51.150000000000006, 51.50000000000001, 51.50000000000001, 50.50000000000001, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 4.0, 2.0, 1.0, 0.35, 0.0, -1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 8         
    case(64)
        tx = [0.0, 3.5, 3.55, 3.65, 4.4, 5.4, 7.4, 8.4, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 49.8, 49.599999999999994, 48.849999999999994, 48.49999999999999, 48.49999999999999, 49.49999999999999, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, -4.0, -2.0, -1.0, -0.35, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 8         
    case(88)
        tx = [0.0, 3.5, 23.5, 43.5, 63.5, 83.5, 103.5, 123.5, 143.5, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.825, 50.0, 49.175, 50.0, 51.45, 50.0, 48.55, 50.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 9         
    case(89)
        tx = [0.0, 3.5, 23.5, 43.5, 63.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 51.5, 50.0, 48.5, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(90)
        NSTORI = NSTORI + 2
        call FILEREAD2("MTB_files\DK1_frekvens_1_1.0_3.5.out", 0, 2, 0, 0, 0.0, 1.0, 0.0, frout)
        y = frout(2)
    case(91)
        tx = [0.0, 3.5, 18.5, 23.5, 32.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 51.125, 51.125, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.075, 0.0, -0.125, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(92)
        tx = [0.0, 4.5, 28.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 51.0, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(93)
        tx = [0.0, 4.0, 5.0, 7.0, 9.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 51.0, 51.0, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 1.0, 0.0, -0.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(100)
        tx = [0.0, 3.5, 3.75, 4.5, 6.0, 8.0, 9.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 51.0, 52.0, 52.5, 52.5, 51.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 4.0, 1.3333333333333333, 0.3333333333333333, 0.0, -1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 7         
    case(101)
        tx = [0.0, 3.5, 3.75, 4.5, 6.0, 8.0, 9.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 49.0, 48.0025, 47.503, 47.503, 49.003, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, -4.0, -1.33, -0.333, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 7         
    case(102,103)
        tx = [0.0, 3.5, 3.52, 3.54, 3.56, 3.58, 3.6, 3.64, 3.66, 3.68, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 49.98, 49.98, 49.959999999999994, 49.98, 49.959999999999994, 49.99999999999999, 49.99999999999999, 49.97999999999999, 0.0, 0.0, 0.0]
        ry = [0.0, -1.0, 0.0, -1.0, 1.0, -1.0, 1.0, 0.0, -1.0, 0.0, 0.0, 0.0, 0.0]
        events = 10         
    case(124)
        tx = [0.0, 4.71, 4.76, 4.859999999999999, 5.609999999999999, 6.609999999999999, 8.61, 9.61, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 50.2, 50.400000000000006, 51.150000000000006, 51.50000000000001, 51.50000000000001, 50.50000000000001, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 4.0, 2.0, 1.0, 0.35, 0.0, -1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 8         
    case(125)
        tx = [0.0, 4.71, 4.76, 4.859999999999999, 5.609999999999999, 6.609999999999999, 8.61, 9.61, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 50.0, 49.8, 49.599999999999994, 48.849999999999994, 48.49999999999999, 48.49999999999999, 49.49999999999999, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, -4.0, -2.0, -1.0, -0.35, 0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 8         
    case(126)
        tx = [0.0, 3.705, 9.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 51.0, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(127)
        tx = [0.0, 3.705, 7.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 51.0, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(148)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 51.6, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(149)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 47.4, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(150)
        tx = [0.0, 3.5, 11.5, 19.5, 27.5, 35.5, 38.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 52.0, 53.0, 54.0, 55.0, 56.0, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 7         
    case(151)
        tx = [0.0, 3.5, 11.5, 19.5, 27.5, 35.5, 38.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [50.0, 47.0, 46.0, 45.0, 44.0, 43.0, 50.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 7         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_fref_hz_signal

subroutine mtb_s_varef_pu_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_varef_pu_signal

subroutine mtb_s_vbref_pu_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_vbref_pu_signal

subroutine mtb_s_vcref_pu_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_vcref_pu_signal

subroutine mtb_s_scr_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(3)
    real :: sy(3)
    real :: ry(3)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:6, 9:27, 29, 32:38, 53:64, 67:81, 83:85, 88:94, 96, 98:114, 117:120, 124,125, 132,133, 138:142, 144:151)
        tx = [0.0, 0.0, 0.0]
        sy = [10.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 1         
    case(7,8, 28, 30,31, 41:52, 65,66, 82, 97, 130,131, 134:137)
        tx = [0.0, 0.0, 0.0]
        sy = [-1.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 1         
    case(39)
        tx = [0.0, 0.0, 0.0]
        sy = [20.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 1         
    case(40, 143, 152)
        tx = [0.0, 0.0, 0.0]
        sy = [30.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 1         
    case(86,87, 115,116)
        tx = [0.0, 3.649, 0.0]
        sy = [20.0, 10.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 2         
    case(95)
        tx = [0.0, 3.5, 0.0]
        sy = [20.0, 10.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 2         
    case(121)
        tx = [0.0, 5.2989999999999995, 0.0]
        sy = [20.0, 10.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 2         
    case(122,123)
        tx = [0.0, 0.0, 0.0]
        sy = [2.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 1         
    case(126,127)
        tx = [0.0, 3.699, 0.0]
        sy = [20.0, 10.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 2         
    case(128,129)
        tx = [0.0, 3.5, 8.5]
        sy = [30.0, 10.0, 30.0]
        ry = [0.0, 0.0, 0.0]
        events = 3         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_scr_signal

subroutine mtb_s_xr_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(3)
    real :: sy(3)
    real :: ry(3)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:6, 9:27, 29, 32:38, 53:64, 67:81, 83:85, 88:94, 96, 98:114, 117:120, 124,125, 132,133, 138:142, 144:152)
        tx = [0.0, 0.0, 0.0]
        sy = [10.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 1         
    case(7,8, 28, 30,31, 41:52, 65,66, 82, 97, 130,131, 134:137)
        tx = [0.0, 0.0, 0.0]
        sy = [0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 1         
    case(39)
        tx = [0.0, 0.0, 0.0]
        sy = [15.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 1         
    case(40, 143)
        tx = [0.0, 0.0, 0.0]
        sy = [20.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 1         
    case(86,87, 115,116)
        tx = [0.0, 3.649, 0.0]
        sy = [15.0, 10.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 2         
    case(95)
        tx = [0.0, 3.5, 0.0]
        sy = [15.0, 10.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 2         
    case(121)
        tx = [0.0, 5.2989999999999995, 0.0]
        sy = [15.0, 10.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 2         
    case(122,123)
        tx = [0.0, 0.0, 0.0]
        sy = [3.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 1         
    case(126,127)
        tx = [0.0, 3.699, 0.0]
        sy = [15.0, 10.0, 0.0]
        ry = [0.0, 0.0, 0.0]
        events = 2         
    case(128,129)
        tx = [0.0, 3.5, 8.5]
        sy = [20.0, 10.0, 20.0]
        ry = [0.0, 0.0, 0.0]
        events = 3         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_xr_signal





subroutine mtb_t_r0_ohm_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_t_r0_ohm_signal

subroutine mtb_t_x0_ohm_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_t_x0_ohm_signal

subroutine mtb_s_pref_pu_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(5)
    real :: sy(5)
    real :: ry(5)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(2,3, 27, 88)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.5, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(4:6, 26, 28:31, 38:55, 57:60, 65:87, 98,99, 104:147, 152)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [1.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(7:10, 17:25, 61:64, 89, 92:97, 100:103, 148:151)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.7, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(11)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.0, 0.5, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(12)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.5, 0.7, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(13)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.7, 1.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(14)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [1.0, 0.7, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(15)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.7, 0.5, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(16, 33, 35, 37)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.5, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(32, 34, 36)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [1.0, 0.5, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(56)
        tx = [0.0, 3.5, 38.5, 73.5, 103.5]
        sy = [0.3, 0.4, 0.5, 0.6, 0.7]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(90)
        tx = [0.0, 4.5, 0.0, 0.0, 0.0]
        sy = [0.7, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(91)
        tx = [0.0, 3.6, 0.0, 0.0, 0.0]
        sy = [0.5, 1.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_pref_pu_signal

subroutine mtb_s_qref_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(5)
    real :: sy(5)
    real :: ry(5)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1, 6, 11:29, 32,33, 43:47, 57:91, 98:103, 118,119, 121:128, 130, 132, 134, 136, 138:152)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(2)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.2, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(3)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-0.2, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(4, 31, 36,37)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.33, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(5, 30, 34,35)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-0.33, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(7,8, 38:40, 48:52, 93:97, 104:117, 120, 129, 131, 133, 135, 137)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [1.0651315789473685, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(9)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.949, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(10)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-0.949, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(41,42)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [1.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(53)
        tx = [0.0, 3.5, 33.5, 63.5, 93.5]
        sy = [0.0, 0.1, 0.2, 0.33, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(54)
        tx = [0.0, 3.5, 33.5, 63.5, 93.5]
        sy = [0.0, -0.1, -0.2, -0.33, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(55)
        tx = [0.0, 3.5, 33.5, 63.5, 93.5]
        sy = [1.0, 0.95, 1.0, -0.95, 1.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(56)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.99, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(92)
        tx = [0.0, 3.5, 30.5, 0.0, 0.0]
        sy = [0.1, 0.25, 0.1, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_qref_signal

subroutine mtb_s_qref_q_pu_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(5)
    real :: sy(5)
    real :: ry(5)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1, 6:29, 32,33, 38:52, 55:91, 93:152)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(2)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.2, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(3)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-0.2, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(4, 31, 36,37)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.33, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(5, 30, 34,35)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-0.33, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(53)
        tx = [0.0, 3.5, 33.5, 63.5, 93.5]
        sy = [0.0, 0.1, 0.2, 0.33, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(54)
        tx = [0.0, 3.5, 33.5, 63.5, 93.5]
        sy = [0.0, -0.1, -0.2, -0.33, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(92)
        tx = [0.0, 3.5, 30.5, 0.0, 0.0]
        sy = [0.1, 0.25, 0.1, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_qref_q_pu_signal

subroutine mtb_s_qref_qu_pu_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:6, 9:37, 43:47, 53:92, 98:103, 118,119, 121:128, 130, 132, 134, 136, 138:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case(7,8, 38:40, 48:52, 93:97, 104:117, 120, 129, 131, 133, 135, 137)
        tx = [0.0]
        sy = [1.0651315789473685]
        ry = [0.0]
        events = 1         
    case(41,42)
        tx = [0.0]
        sy = [1.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_qref_qu_pu_signal

subroutine mtb_s_qref_pf_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(5)
    real :: sy(5)
    real :: ry(5)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:8, 11:54, 57:152)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(9)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.949, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(10)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [-0.949, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(55)
        tx = [0.0, 3.5, 33.5, 63.5, 93.5]
        sy = [1.0, 0.95, 1.0, -0.95, 1.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(56)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.99, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_qref_pf_signal

subroutine mtb_s_qref_3_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_qref_3_signal

subroutine mtb_s_qref_4_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_qref_4_signal

subroutine mtb_s_qref_5_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_qref_5_signal

subroutine mtb_s_qref_6_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_qref_6_signal

subroutine mtb_t_qmode_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:6, 11:37, 43:47, 53,54, 57:92, 98:103, 118,119, 121:128, 130, 132, 134, 136, 138:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case(7,8, 38:42, 48:52, 93:97, 104:117, 120, 129, 131, 133, 135, 137)
        tx = [0.0]
        sy = [1.0]
        ry = [0.0]
        events = 1         
    case(9,10, 55,56)
        tx = [0.0]
        sy = [2.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_t_qmode_signal

subroutine mtb_t_pmode_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:16, 19:21, 26:88, 91:152)
        tx = [0.0]
        sy = [1.0]
        ry = [0.0]
        events = 1         
    case(17,18, 22:25, 89,90)
        tx = [0.0]
        sy = [3.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_t_pmode_signal

subroutine mtb_c_pn_const(y)
    implicit none
    real, intent(out) :: y

    y = 200.0

end subroutine mtb_c_pn_const



subroutine mtb_c_vbase_const(y)
    implicit none
    real, intent(out) :: y

    y = 152.0

end subroutine mtb_c_vbase_const

subroutine mtb_c_vc_const(y)
    implicit none
    real, intent(out) :: y

    y = 161.9

end subroutine mtb_c_vc_const

subroutine mtb_c_inittime_s_const(y)
    implicit none
    real, intent(out) :: y

    y = 3.5

end subroutine mtb_c_inittime_s_const





subroutine mtb_t_simtimePscad_s_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:10, 17,18, 138:141, 144:149, 152)
        tx = [0.0]
        sy = [63.5]
        ry = [0.0]
        events = 1         
    case(11, 16, 32:37)
        tx = [0.0]
        sy = [158.5]
        ry = [0.0]
        events = 1         
    case(12, 15, 89)
        tx = [0.0]
        sy = [83.5]
        ry = [0.0]
        events = 1         
    case(13,14, 19, 28:31)
        tx = [0.0]
        sy = [103.5]
        ry = [0.0]
        events = 1         
    case(20,21)
        tx = [0.0]
        sy = [24.999999999999986]
        ry = [0.0]
        events = 1         
    case(22,23)
        tx = [0.0]
        sy = [30.0]
        ry = [0.0]
        events = 1         
    case(24,25, 57,58)
        tx = [0.0]
        sy = [48.5]
        ry = [0.0]
        events = 1         
    case(26, 43:52, 66)
        tx = [0.0]
        sy = [53.5]
        ry = [0.0]
        events = 1         
    case(27, 90, 130:135)
        tx = [0.0]
        sy = [33.5]
        ry = [0.0]
        events = 1         
    case(38:41)
        tx = [0.0]
        sy = [88.5]
        ry = [0.0]
        events = 1         
    case(42, 59:61, 63:65, 98,99, 122,123, 126,127)
        tx = [0.0]
        sy = [23.5]
        ry = [0.0]
        events = 1         
    case(53:55)
        tx = [0.0]
        sy = [123.5]
        ry = [0.0]
        events = 1         
    case(56)
        tx = [0.0]
        sy = [138.5]
        ry = [0.0]
        events = 1         
    case(62, 128,129)
        tx = [0.0]
        sy = [13.5]
        ry = [0.0]
        events = 1         
    case(67:81, 100:114, 117:119)
        tx = [0.0]
        sy = [15.5]
        ry = [0.0]
        events = 1         
    case(82)
        tx = [0.0]
        sy = [8.5]
        ry = [0.0]
        events = 1         
    case(83:87, 93, 115,116, 120,121, 124,125)
        tx = [0.0]
        sy = [18.5]
        ry = [0.0]
        events = 1         
    case(88)
        tx = [0.0]
        sy = [163.5]
        ry = [0.0]
        events = 1         
    case(91,92, 136,137, 150,151)
        tx = [0.0]
        sy = [43.5]
        ry = [0.0]
        events = 1         
    case(94:97)
        tx = [0.0]
        sy = [28.5]
        ry = [0.0]
        events = 1         
    case(142,143)
        tx = [0.0]
        sy = [10.5]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_t_simtimePscad_s_signal

subroutine mtb_t_simtimePf_s_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:10, 17,18, 138:141, 144:149, 152)
        tx = [0.0]
        sy = [60.1]
        ry = [0.0]
        events = 1         
    case(11, 16, 32:37)
        tx = [0.0]
        sy = [155.1]
        ry = [0.0]
        events = 1         
    case(12, 15, 89)
        tx = [0.0]
        sy = [80.1]
        ry = [0.0]
        events = 1         
    case(13,14, 19, 28:31)
        tx = [0.0]
        sy = [100.1]
        ry = [0.0]
        events = 1         
    case(20,21)
        tx = [0.0]
        sy = [21.599999999999987]
        ry = [0.0]
        events = 1         
    case(22,23)
        tx = [0.0]
        sy = [26.6]
        ry = [0.0]
        events = 1         
    case(24,25, 57,58)
        tx = [0.0]
        sy = [45.1]
        ry = [0.0]
        events = 1         
    case(26, 43:52, 66)
        tx = [0.0]
        sy = [50.1]
        ry = [0.0]
        events = 1         
    case(27)
        tx = [0.0]
        sy = [30.1]
        ry = [0.0]
        events = 1         
    case(38:41)
        tx = [0.0]
        sy = [85.1]
        ry = [0.0]
        events = 1         
    case(42, 59:61, 63:65, 98,99, 122,123, 126,127)
        tx = [0.0]
        sy = [20.1]
        ry = [0.0]
        events = 1         
    case(53:55)
        tx = [0.0]
        sy = [120.1]
        ry = [0.0]
        events = 1         
    case(56)
        tx = [0.0]
        sy = [135.1]
        ry = [0.0]
        events = 1         
    case(62, 128,129)
        tx = [0.0]
        sy = [10.1]
        ry = [0.0]
        events = 1         
    case(67:81, 100:114, 117:119)
        tx = [0.0]
        sy = [12.1]
        ry = [0.0]
        events = 1         
    case(82)
        tx = [0.0]
        sy = [5.1]
        ry = [0.0]
        events = 1         
    case(83:87, 93, 115,116, 120,121, 124,125)
        tx = [0.0]
        sy = [15.1]
        ry = [0.0]
        events = 1         
    case(88)
        tx = [0.0]
        sy = [160.1]
        ry = [0.0]
        events = 1         
    case(90, 130:137)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case(91,92, 150,151)
        tx = [0.0]
        sy = [40.1]
        ry = [0.0]
        events = 1         
    case(94:97)
        tx = [0.0]
        sy = [25.1]
        ry = [0.0]
        events = 1         
    case(142,143)
        tx = [0.0]
        sy = [7.1]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_t_simtimePf_s_signal

subroutine mtb_s_task_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1)
        tx = [0.0]
        sy = [82.0]
        ry = [0.0]
        events = 1         
    case(2)
        tx = [0.0]
        sy = [62.0]
        ry = [0.0]
        events = 1         
    case(3)
        tx = [0.0]
        sy = [67.0]
        ry = [0.0]
        events = 1         
    case(4)
        tx = [0.0]
        sy = [68.0]
        ry = [0.0]
        events = 1         
    case(5)
        tx = [0.0]
        sy = [69.0]
        ry = [0.0]
        events = 1         
    case(6)
        tx = [0.0]
        sy = [70.0]
        ry = [0.0]
        events = 1         
    case(7)
        tx = [0.0]
        sy = [71.0]
        ry = [0.0]
        events = 1         
    case(8)
        tx = [0.0]
        sy = [72.0]
        ry = [0.0]
        events = 1         
    case(9)
        tx = [0.0]
        sy = [73.0]
        ry = [0.0]
        events = 1         
    case(10)
        tx = [0.0]
        sy = [74.0]
        ry = [0.0]
        events = 1         
    case(11)
        tx = [0.0]
        sy = [75.0]
        ry = [0.0]
        events = 1         
    case(12)
        tx = [0.0]
        sy = [76.0]
        ry = [0.0]
        events = 1         
    case(13)
        tx = [0.0]
        sy = [77.0]
        ry = [0.0]
        events = 1         
    case(14)
        tx = [0.0]
        sy = [78.0]
        ry = [0.0]
        events = 1         
    case(15)
        tx = [0.0]
        sy = [79.0]
        ry = [0.0]
        events = 1         
    case(16)
        tx = [0.0]
        sy = [80.0]
        ry = [0.0]
        events = 1         
    case(17)
        tx = [0.0]
        sy = [81.0]
        ry = [0.0]
        events = 1         
    case(18)
        tx = [0.0]
        sy = [100.0]
        ry = [0.0]
        events = 1         
    case(19)
        tx = [0.0]
        sy = [101.0]
        ry = [0.0]
        events = 1         
    case(20)
        tx = [0.0]
        sy = [102.0]
        ry = [0.0]
        events = 1         
    case(21)
        tx = [0.0]
        sy = [103.0]
        ry = [0.0]
        events = 1         
    case(22)
        tx = [0.0]
        sy = [104.0]
        ry = [0.0]
        events = 1         
    case(23)
        tx = [0.0]
        sy = [105.0]
        ry = [0.0]
        events = 1         
    case(24)
        tx = [0.0]
        sy = [106.0]
        ry = [0.0]
        events = 1         
    case(25)
        tx = [0.0]
        sy = [107.0]
        ry = [0.0]
        events = 1         
    case(26)
        tx = [0.0]
        sy = [108.0]
        ry = [0.0]
        events = 1         
    case(27)
        tx = [0.0]
        sy = [109.0]
        ry = [0.0]
        events = 1         
    case(28)
        tx = [0.0]
        sy = [110.0]
        ry = [0.0]
        events = 1         
    case(29)
        tx = [0.0]
        sy = [111.0]
        ry = [0.0]
        events = 1         
    case(30)
        tx = [0.0]
        sy = [112.0]
        ry = [0.0]
        events = 1         
    case(31)
        tx = [0.0]
        sy = [113.0]
        ry = [0.0]
        events = 1         
    case(32)
        tx = [0.0]
        sy = [114.0]
        ry = [0.0]
        events = 1         
    case(33)
        tx = [0.0]
        sy = [83.0]
        ry = [0.0]
        events = 1         
    case(34)
        tx = [0.0]
        sy = [84.0]
        ry = [0.0]
        events = 1         
    case(35)
        tx = [0.0]
        sy = [85.0]
        ry = [0.0]
        events = 1         
    case(36)
        tx = [0.0]
        sy = [86.0]
        ry = [0.0]
        events = 1         
    case(37)
        tx = [0.0]
        sy = [87.0]
        ry = [0.0]
        events = 1         
    case(38)
        tx = [0.0]
        sy = [93.0]
        ry = [0.0]
        events = 1         
    case(39)
        tx = [0.0]
        sy = [42.0]
        ry = [0.0]
        events = 1         
    case(40)
        tx = [0.0]
        sy = [59.0]
        ry = [0.0]
        events = 1         
    case(41)
        tx = [0.0]
        sy = [60.0]
        ry = [0.0]
        events = 1         
    case(42)
        tx = [0.0]
        sy = [61.0]
        ry = [0.0]
        events = 1         
    case(43)
        tx = [0.0]
        sy = [63.0]
        ry = [0.0]
        events = 1         
    case(44)
        tx = [0.0]
        sy = [64.0]
        ry = [0.0]
        events = 1         
    case(45)
        tx = [0.0]
        sy = [65.0]
        ry = [0.0]
        events = 1         
    case(46)
        tx = [0.0]
        sy = [98.0]
        ry = [0.0]
        events = 1         
    case(47)
        tx = [0.0]
        sy = [99.0]
        ry = [0.0]
        events = 1         
    case(48)
        tx = [0.0]
        sy = [20.0]
        ry = [0.0]
        events = 1         
    case(49)
        tx = [0.0]
        sy = [21.0]
        ry = [0.0]
        events = 1         
    case(50)
        tx = [0.0]
        sy = [94.0]
        ry = [0.0]
        events = 1         
    case(51)
        tx = [0.0]
        sy = [95.0]
        ry = [0.0]
        events = 1         
    case(52)
        tx = [0.0]
        sy = [96.0]
        ry = [0.0]
        events = 1         
    case(53)
        tx = [0.0]
        sy = [97.0]
        ry = [0.0]
        events = 1         
    case(54)
        tx = [0.0]
        sy = [22.0]
        ry = [0.0]
        events = 1         
    case(55)
        tx = [0.0]
        sy = [23.0]
        ry = [0.0]
        events = 1         
    case(56)
        tx = [0.0]
        sy = [27.0]
        ry = [0.0]
        events = 1         
    case(57)
        tx = [0.0]
        sy = [91.0]
        ry = [0.0]
        events = 1         
    case(58)
        tx = [0.0]
        sy = [92.0]
        ry = [0.0]
        events = 1         
    case(59)
        tx = [0.0]
        sy = [24.0]
        ry = [0.0]
        events = 1         
    case(60)
        tx = [0.0]
        sy = [25.0]
        ry = [0.0]
        events = 1         
    case(61)
        tx = [0.0]
        sy = [57.0]
        ry = [0.0]
        events = 1         
    case(62)
        tx = [0.0]
        sy = [58.0]
        ry = [0.0]
        events = 1         
    case(63)
        tx = [0.0]
        sy = [26.0]
        ry = [0.0]
        events = 1         
    case(64)
        tx = [0.0]
        sy = [43.0]
        ry = [0.0]
        events = 1         
    case(65)
        tx = [0.0]
        sy = [44.0]
        ry = [0.0]
        events = 1         
    case(66)
        tx = [0.0]
        sy = [45.0]
        ry = [0.0]
        events = 1         
    case(67)
        tx = [0.0]
        sy = [46.0]
        ry = [0.0]
        events = 1         
    case(68)
        tx = [0.0]
        sy = [47.0]
        ry = [0.0]
        events = 1         
    case(69)
        tx = [0.0]
        sy = [48.0]
        ry = [0.0]
        events = 1         
    case(70)
        tx = [0.0]
        sy = [49.0]
        ry = [0.0]
        events = 1         
    case(71)
        tx = [0.0]
        sy = [50.0]
        ry = [0.0]
        events = 1         
    case(72)
        tx = [0.0]
        sy = [51.0]
        ry = [0.0]
        events = 1         
    case(73)
        tx = [0.0]
        sy = [52.0]
        ry = [0.0]
        events = 1         
    case(74)
        tx = [0.0]
        sy = [66.0]
        ry = [0.0]
        events = 1         
    case(75)
        tx = [0.0]
        sy = [1.0]
        ry = [0.0]
        events = 1         
    case(76)
        tx = [0.0]
        sy = [2.0]
        ry = [0.0]
        events = 1         
    case(77)
        tx = [0.0]
        sy = [3.0]
        ry = [0.0]
        events = 1         
    case(78)
        tx = [0.0]
        sy = [4.0]
        ry = [0.0]
        events = 1         
    case(79)
        tx = [0.0]
        sy = [5.0]
        ry = [0.0]
        events = 1         
    case(80)
        tx = [0.0]
        sy = [6.0]
        ry = [0.0]
        events = 1         
    case(81)
        tx = [0.0]
        sy = [7.0]
        ry = [0.0]
        events = 1         
    case(82)
        tx = [0.0]
        sy = [8.0]
        ry = [0.0]
        events = 1         
    case(83)
        tx = [0.0]
        sy = [9.0]
        ry = [0.0]
        events = 1         
    case(84)
        tx = [0.0]
        sy = [10.0]
        ry = [0.0]
        events = 1         
    case(85)
        tx = [0.0]
        sy = [17.0]
        ry = [0.0]
        events = 1         
    case(86)
        tx = [0.0]
        sy = [18.0]
        ry = [0.0]
        events = 1         
    case(87)
        tx = [0.0]
        sy = [12.0]
        ry = [0.0]
        events = 1         
    case(88)
        tx = [0.0]
        sy = [15.0]
        ry = [0.0]
        events = 1         
    case(89)
        tx = [0.0]
        sy = [89.0]
        ry = [0.0]
        events = 1         
    case(90)
        tx = [0.0]
        sy = [38.0]
        ry = [0.0]
        events = 1         
    case(91)
        tx = [0.0]
        sy = [39.0]
        ry = [0.0]
        events = 1         
    case(92)
        tx = [0.0]
        sy = [40.0]
        ry = [0.0]
        events = 1         
    case(93)
        tx = [0.0]
        sy = [41.0]
        ry = [0.0]
        events = 1         
    case(94)
        tx = [0.0]
        sy = [13.0]
        ry = [0.0]
        events = 1         
    case(95)
        tx = [0.0]
        sy = [14.0]
        ry = [0.0]
        events = 1         
    case(96)
        tx = [0.0]
        sy = [19.0]
        ry = [0.0]
        events = 1         
    case(97)
        tx = [0.0]
        sy = [28.0]
        ry = [0.0]
        events = 1         
    case(98)
        tx = [0.0]
        sy = [29.0]
        ry = [0.0]
        events = 1         
    case(99)
        tx = [0.0]
        sy = [30.0]
        ry = [0.0]
        events = 1         
    case(100)
        tx = [0.0]
        sy = [31.0]
        ry = [0.0]
        events = 1         
    case(101)
        tx = [0.0]
        sy = [53.0]
        ry = [0.0]
        events = 1         
    case(102)
        tx = [0.0]
        sy = [54.0]
        ry = [0.0]
        events = 1         
    case(103)
        tx = [0.0]
        sy = [55.0]
        ry = [0.0]
        events = 1         
    case(104)
        tx = [0.0]
        sy = [56.0]
        ry = [0.0]
        events = 1         
    case(105)
        tx = [0.0]
        sy = [11.0]
        ry = [0.0]
        events = 1         
    case(106)
        tx = [0.0]
        sy = [16.0]
        ry = [0.0]
        events = 1         
    case(107)
        tx = [0.0]
        sy = [32.0]
        ry = [0.0]
        events = 1         
    case(108)
        tx = [0.0]
        sy = [33.0]
        ry = [0.0]
        events = 1         
    case(109)
        tx = [0.0]
        sy = [34.0]
        ry = [0.0]
        events = 1         
    case(110)
        tx = [0.0]
        sy = [35.0]
        ry = [0.0]
        events = 1         
    case(111)
        tx = [0.0]
        sy = [36.0]
        ry = [0.0]
        events = 1         
    case(112)
        tx = [0.0]
        sy = [37.0]
        ry = [0.0]
        events = 1         
    case(113)
        tx = [0.0]
        sy = [88.0]
        ry = [0.0]
        events = 1         
    case(114)
        tx = [0.0]
        sy = [90.0]
        ry = [0.0]
        events = 1         
    case(115)
        tx = [0.0]
        sy = [142.0]
        ry = [0.0]
        events = 1         
    case(116)
        tx = [0.0]
        sy = [143.0]
        ry = [0.0]
        events = 1         
    case(117)
        tx = [0.0]
        sy = [128.0]
        ry = [0.0]
        events = 1         
    case(118)
        tx = [0.0]
        sy = [129.0]
        ry = [0.0]
        events = 1         
    case(119)
        tx = [0.0]
        sy = [117.0]
        ry = [0.0]
        events = 1         
    case(120)
        tx = [0.0]
        sy = [118.0]
        ry = [0.0]
        events = 1         
    case(121)
        tx = [0.0]
        sy = [119.0]
        ry = [0.0]
        events = 1         
    case(122)
        tx = [0.0]
        sy = [115.0]
        ry = [0.0]
        events = 1         
    case(123)
        tx = [0.0]
        sy = [116.0]
        ry = [0.0]
        events = 1         
    case(124)
        tx = [0.0]
        sy = [120.0]
        ry = [0.0]
        events = 1         
    case(125)
        tx = [0.0]
        sy = [121.0]
        ry = [0.0]
        events = 1         
    case(126)
        tx = [0.0]
        sy = [124.0]
        ry = [0.0]
        events = 1         
    case(127)
        tx = [0.0]
        sy = [125.0]
        ry = [0.0]
        events = 1         
    case(128)
        tx = [0.0]
        sy = [122.0]
        ry = [0.0]
        events = 1         
    case(129)
        tx = [0.0]
        sy = [123.0]
        ry = [0.0]
        events = 1         
    case(130)
        tx = [0.0]
        sy = [126.0]
        ry = [0.0]
        events = 1         
    case(131)
        tx = [0.0]
        sy = [127.0]
        ry = [0.0]
        events = 1         
    case(132)
        tx = [0.0]
        sy = [130.0]
        ry = [0.0]
        events = 1         
    case(133)
        tx = [0.0]
        sy = [131.0]
        ry = [0.0]
        events = 1         
    case(134)
        tx = [0.0]
        sy = [132.0]
        ry = [0.0]
        events = 1         
    case(135)
        tx = [0.0]
        sy = [133.0]
        ry = [0.0]
        events = 1         
    case(136)
        tx = [0.0]
        sy = [134.0]
        ry = [0.0]
        events = 1         
    case(137)
        tx = [0.0]
        sy = [135.0]
        ry = [0.0]
        events = 1         
    case(138)
        tx = [0.0]
        sy = [136.0]
        ry = [0.0]
        events = 1         
    case(139)
        tx = [0.0]
        sy = [137.0]
        ry = [0.0]
        events = 1         
    case(140)
        tx = [0.0]
        sy = [150.0]
        ry = [0.0]
        events = 1         
    case(141)
        tx = [0.0]
        sy = [151.0]
        ry = [0.0]
        events = 1         
    case(142)
        tx = [0.0]
        sy = [138.0]
        ry = [0.0]
        events = 1         
    case(143)
        tx = [0.0]
        sy = [139.0]
        ry = [0.0]
        events = 1         
    case(144)
        tx = [0.0]
        sy = [140.0]
        ry = [0.0]
        events = 1         
    case(145)
        tx = [0.0]
        sy = [141.0]
        ry = [0.0]
        events = 1         
    case(146)
        tx = [0.0]
        sy = [144.0]
        ry = [0.0]
        events = 1         
    case(147)
        tx = [0.0]
        sy = [145.0]
        ry = [0.0]
        events = 1         
    case(148)
        tx = [0.0]
        sy = [146.0]
        ry = [0.0]
        events = 1         
    case(149)
        tx = [0.0]
        sy = [147.0]
        ry = [0.0]
        events = 1         
    case(150)
        tx = [0.0]
        sy = [148.0]
        ry = [0.0]
        events = 1         
    case(151)
        tx = [0.0]
        sy = [149.0]
        ry = [0.0]
        events = 1         
    case(152)
        tx = [0.0]
        sy = [152.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_task_signal

subroutine flt_s_type_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(9)
    real :: sy(9)
    real :: ry(9)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:57, 59:66, 82, 88:95, 97:103, 128:143, 148:151)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(58)
        tx = [0.0, 4.5, 4.95, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 7.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(67, 86, 104, 115)
        tx = [0.0, 3.5, 3.65, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 7.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(68, 96, 105)
        tx = [0.0, 3.5, 3.95, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 7.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(69, 106)
        tx = [0.0, 3.5, 4.25, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 7.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(70,71, 107,108, 117,118)
        tx = [0.0, 3.5, 4.85, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 7.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(72)
        tx = [0.0, 3.5, 3.65, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 5.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(73, 109)
        tx = [0.0, 3.5, 3.95, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 5.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(74, 110)
        tx = [0.0, 3.5, 4.25, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 5.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(75,76, 111)
        tx = [0.0, 3.5, 4.85, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 5.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(77)
        tx = [0.0, 3.5, 3.65, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(78, 112)
        tx = [0.0, 3.5, 3.95, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(79, 113)
        tx = [0.0, 3.5, 4.25, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(80,81, 114, 119)
        tx = [0.0, 3.5, 4.85, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(83)
        tx = [0.0, 3.5, 3.65, 4.85, 5.0, 6.5, 6.65, 6.949999999999999, 7.1]
        sy = [0.0, 1.0, 0.0, 1.0, 0.0, 1.0, 0.0, 1.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 9         
    case(84)
        tx = [0.0, 3.5, 3.65, 5.15, 5.3, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 7.0, 0.0, 7.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(85, 120)
        tx = [0.0, 3.5, 3.65, 5.15, 5.3, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 3.0, 0.0, 5.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(87, 116)
        tx = [0.0, 3.5, 3.65, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 3.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(121)
        tx = [0.0, 3.5, 3.65, 5.15, 5.3, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 3.0, 0.0, 7.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(122, 124:127)
        tx = [0.0, 3.5, 3.7, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 7.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(123)
        tx = [0.0, 3.5, 3.7, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 5.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(144:147)
        tx = [0.0, 3.5, 63.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 7.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(152)
        tx = [0.0, 3.5, 63.5, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 1.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine flt_s_type_signal

subroutine flt_s_rf_ohm_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine flt_s_rf_ohm_signal

subroutine flt_s_resxf_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(5)
    real :: sy(5)
    real :: ry(5)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:57, 59:66, 82, 88:95, 97:103, 128:143, 148:151)
        tx = [0.0, 0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(58)
        tx = [0.0, 4.5, 0.0, 0.0, 0.0]
        sy = [0.0, 0.2, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(67, 72, 77, 104)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.0, 0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(68, 73, 78, 96, 105, 109, 112, 122,123, 147)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.0, 0.2, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(69, 74, 79, 106, 110, 113, 124:127, 146)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.0, 0.4, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(70, 75, 80, 107, 111, 114, 144)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.0, 0.8, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(71, 76, 81, 108)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.0, 0.85, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(83)
        tx = [0.0, 3.5, 4.85, 6.5, 6.949999999999999]
        sy = [0.0, 0.05, 0.05, 0.2, 0.2]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 5         
    case(84,85, 120)
        tx = [0.0, 3.5, 5.15, 0.0, 0.0]
        sy = [0.0, 0.1, 0.2, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(86, 115, 152)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.0, 0.05, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(87, 116)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.0, 0.1, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(117:119)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.0, 0.83, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case(121)
        tx = [0.0, 3.5, 5.15, 0.0, 0.0]
        sy = [0.0, 0.3, 0.3, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 3         
    case(145)
        tx = [0.0, 3.5, 0.0, 0.0, 0.0]
        sy = [0.0, 0.6, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0, 0.0]
        events = 2         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine flt_s_resxf_signal

subroutine mtb_s_1_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(4)
    real :: sy(4)
    real :: ry(4)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:56, 59:152)
        tx = [0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(57)
        tx = [0.0, 4.5, 18.5, 33.5]
        sy = [1.0, 0.5, 0.25, 1.0]
        ry = [0.0, 0.0, 0.0, 0.0]
        events = 4         
    case(58)
        tx = [0.0, 4.15, 33.5, 0.0]
        sy = [1.0, 0.25, 1.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0]
        events = 3         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_1_signal

subroutine mtb_s_2_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(4)
    real :: sy(4)
    real :: ry(4)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:25, 28:97, 99:152)
        tx = [0.0, 0.0, 0.0, 0.0]
        sy = [0.0, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(26)
        tx = [0.0, 0.0, 0.0, 0.0]
        sy = [0.5, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(27)
        tx = [0.0, 0.0, 0.0, 0.0]
        sy = [0.8, 0.0, 0.0, 0.0]
        ry = [0.0, 0.0, 0.0, 0.0]
        events = 1         
    case(98)
        tx = [0.0, 4.5, 8.5, 13.5]
        sy = [1.0, 0.75, 0.25, 1.0]
        ry = [0.0, 0.0, 0.0, 0.0]
        events = 4         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_2_signal

subroutine mtb_s_3_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(2)
    real :: sy(2)
    real :: ry(2)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:56, 59:152)
        tx = [0.0, 0.0]
        sy = [0.0, 0.0]
        ry = [0.0, 0.0]
        events = 1         
    case(57,58)
        tx = [0.0, 3.5]
        sy = [0.0, 1.0]
        ry = [0.0, 0.0]
        events = 2         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_3_signal

subroutine mtb_s_4_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_4_signal

subroutine mtb_s_5_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_5_signal

subroutine mtb_s_6_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_6_signal

subroutine mtb_s_7_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_7_signal

subroutine mtb_s_8_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_8_signal

subroutine mtb_s_9_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_9_signal

subroutine mtb_s_10_signal(rank, y)
    include 'emtstor.h'
    include 's1.h'  
    implicit none

    integer, intent(in) :: rank
    real, intent(out) ::  y
    integer :: inrank, events, index
    real  :: tx(1)
    real :: sy(1)
    real :: ry(1)


    if(TIMEZERO) then
        index = 1
        inrank = rank
        STORI(NSTORI + 1) = inrank
    else    
        index = STORI(NSTORI)
        inrank = STORI(NSTORI + 1)
    endif
    
    events = -1

    ranks: select case(inrank)
    case(1:152)
        tx = [0.0]
        sy = [0.0]
        ry = [0.0]
        events = 1         
    case default
        y = 0.0
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    end select ranks

    if( events > -1) then
        if ( index < events ) then
            if ( TIME >= tx(index + 1) ) then
                index = index + 1
            endif
        endif
        y =  sy(index) + (TIME - tx(index)) * ry(index)
        STORI(NSTORI) = index
        NSTORI = NSTORI + 5
        NSTORF = NSTORF + 35
    endif
end subroutine mtb_s_10_signal





































