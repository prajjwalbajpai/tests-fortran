program test_dorglq_blocked
    integer, parameter :: m = 130
    integer, parameter :: n = 131
    integer, parameter :: k = 129
    integer, parameter :: lda = m
    integer, parameter :: lwork_full = 5000
    integer, parameter :: lwork_reduced = 300

    double precision :: a(lda, n), a_copy(lda, n)
    double precision :: tau(k)
    double precision :: work(lwork_full)
    integer :: info
    integer :: i, j

    external dgelqf, dorglq

    ! Generate deterministic matrix: A(i,j) = sin(i*j + i/3.0)
    do j = 1, n
        do i = 1, m
            a(i,j) = sin(dble(i*j) + dble(i)/3.0d0)
        end do
    end do

    ! Factor A = LQ using DGELQF
    work = 0.0d0
    call dgelqf(m, n, a, lda, tau, work, lwork_full, info)
    if (info /= 0) then
        print *, '"error": "DGELQF failed with info =', info, '"'
        stop
    end if

    a_copy = a

    call print_input(a, tau, m, n, k, lda)

    ! Case 1: LWORK = 5000
    print '("BLOCKED_FULL")'
    call dorglq(m, n, k, a, lda, tau, work, lwork_full, info)
    call print_output(a, work, m, n, k, lda, lwork_full, info)

    ! Case 2: LWORK = 300
    print '("BLOCKED_REDUCED_NB")'
    a = a_copy
    work = 0.0d0
    call dorglq(m, n, k, a, lda, tau, work, lwork_reduced, info)
    call print_output(a, work, m, n, k, lda, lwork_reduced, info)

contains

    subroutine print_input(a, tau, m, n, k, lda)
        integer, intent(in) :: m, n, k, lda
        double precision, intent(in) :: a(lda, *), tau(*)
        integer :: i, j

        print '("{")'
        print '("  ""order"": ""column-major"",")'
        print '(A,I0,A)', '  "M": ', m, ','
        print '(A,I0,A)', '  "N": ', n, ','
        print '(A,I0,A)', '  "K": ', k, ','
        print '(A,I0,A)', '  "LDA": ', lda, ','

        write(*,'(A)', advance='no') '  "A": ['
        do j = 1, n
            do i = 1, m
                if (i == 1) then
                    write(*,'(A)', advance='no') char(10)//'    '
                end if
                write(*,'(ES25.17E3)', advance='no') a(i,j)
                if (.not. (i == m .and. j == n)) then
                    write(*,'(A)', advance='no') ', '
                end if
            end do
        end do
        write(*,'(A)') char(10)//'  ],'

        write(*,'(A)', advance='no') '  "TAU": ['
        do i = 1, k
            if (i == 1) then
                write(*,'(A)', advance='no') char(10)//'    '
            end if
            write(*,'(F30.25)', advance='no') tau(i)
            if (i /= k) then
                write(*,'(A)', advance='no') ', '
            end if
        end do
        write(*,'(A)') char(10)//'  ],'

        print '(A,I0)', '  "WORK_SIZE": ', max(lwork_full, lwork_reduced)
        print '("}")'
    end subroutine print_input

    subroutine print_output(a, work, m, n, k, lda, lwork, info)
        integer, intent(in) :: m, n, k, lda, lwork, info
        double precision, intent(in) :: a(lda, *), work(*)
        integer :: i, j

        print '("{")'
        print '("  ""order"": ""column-major"",")'
        print '(A,I0,A)', '  "M": ', m, ','
        print '(A,I0,A)', '  "N": ', n, ','
        print '(A,I0,A)', '  "K": ', k, ','
        print '(A,I0,A)', '  "LDA": ', lda, ','
        print '(A,I0,A)', '  "LWORK": ', lwork, ','
        print '(A,I0,A)', '  "info": ', info, ','

        write(*,'(A)', advance='no') '  "A_out": ['
        do j = 1, n
            do i = 1, m
                if (i == 1) then
                    write(*,'(A)', advance='no') char(10)//'    '
                end if
                write(*,'(ES25.17E3)', advance='no') a(i,j)
                if (.not. (i == m .and. j == n)) then
                    write(*,'(A)', advance='no') ', '
                end if
            end do
        end do
        write(*,'(A)') char(10)//'  ],'

        write(*,'(A)', advance='no') '  "WORK_out": ['
        do i = 1, lwork
            if (i == 1) then
                write(*,'(A)', advance='no') char(10)//'    '
            end if
            write(*,'(F30.25)', advance='no') work(i)
            if (i /= lwork) then
                write(*,'(A)', advance='no') ', '
            end if
        end do
        write(*,'(A)') char(10)//'  ]'
        print '("}")'
    end subroutine print_output

end program test_dorglq_blocked
