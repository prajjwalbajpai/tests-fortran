program test_dlasq2
    implicit none

    external dlasq2

    integer, parameter :: n = 5
    double precision :: z(40)
    integer :: info
    integer :: i

    ! Test data
    z = (/ &
		1.0d0, 1.033074d0, 1.1d0, 0.962918d0, &
		1.2d0, 0.365277d0, 1.3d0, 0.392244d0, &
		1.4d0, 1.670586d0, 101.0d0, 0.0d0, &
		0.0d0, 0.0d0, 0.0d0, 0.0d0, &
		0.0d0, 0.0d0, 0.0d0, 0.0d0, &
		0.0d0, 0.0d0, 0.0d0, 0.0d0, &
		0.0d0, 0.0d0, 0.0d0, 0.0d0, &
		0.0d0, 0.0d0, 0.0d0, 0.0d0, &
		0.0d0, 0.0d0, 0.0d0, 0.0d0, &
		0.0d0, 0.0d0, 0.0d0, 0.0d0 /)


    print *, 'Z before DLASQ2:'
    do i = 1, 40
        write(*,'(ES25.17E3)') z(i)
    end do

    call dlasq2( n, z, info )

    print *
    print *, 'INFO = ', info

    print *
    print *, 'Z after DLASQ2:'
    do i = 1, 40
        write(*,'(ES25.17E3)') z(i)
    end do

end program test_dlasq2