program test_dlasq2
    implicit none

    external dlasq2

    integer, parameter :: n = 2
    double precision :: z(16)
    integer :: info
    integer :: i

    ! Test data
    z = (/ &
		100.0d0, 50.0d0, 90.0d0, 0.0d0, &
		0.0d0,  0.0d0,  0.0d0, 0.0d0, &
		0.0d0,  0.0d0,  0.0d0, 0.0d0, &
		0.0d0,  0.0d0,  0.0d0, 0.0d0 /)



    print *, 'Z before DLASQ2:'
    do i = 1, 16
        write(*,'(ES25.17E3)') z(i)
    end do

    call dlasq2( n, z, info )

    print *
    print *, 'INFO = ', info

    print *
    print *, 'Z after DLASQ2:'
    do i = 1, 16
        write(*,'(ES25.17E3)') z(i)
    end do

end program test_dlasq2