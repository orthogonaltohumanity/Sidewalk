
module algebra
        implicit none
        type :: rep 
                complex,dimension(:,:),allocatable::table
                integer,dimension(:),allocatable::multi
        end type
        type :: group
                integer,dimension(:,:),allocatable::cayley_table
        end type
        contains
        subroutine init_rep(R,character_table,multi)

                type(rep),intent(inout)::R
                complex,dimension(:,:),allocatable,intent(in)::character_table
                integer,dimension(:),allocatable,intent(in)::multi
                integer::x
                R%table=character_table
                do x = 1,size(multi)
                        R%table(x,1)=int(R%table(x,1)) 
                end do
                R%multi=multi
        end subroutine init_rep
        subroutine check_fuzzy_abelian(R,abelian,error_bound)
                type(rep),intent(in)::R
                logical,intent(out)::abelian
                real,intent(in)::error_bound
                real::error
                integer::x
                abelian = .false.
                error = 0
                do x=1,size(R%multi)
                        error=error + (1.0 - real(R%table(x,1)))**2 + aimag(R%table(x,1))**2
                end do
                if (error<error_bound) then
                        abelian=.true.
                end if
        end subroutine check_fuzzy_abelian
        subroutine check_abelian(R,abelian)
                type(rep),intent(in)::R
                logical,intent(out)::abelian
                integer::x
                abelian = .true.
                do x=1,size(R%multi)
                        if(R%table(x,1)/=(1.0,0.0))then
                                abelian=.false.
                        end if
                end do
        end subroutine check_abelian
        subroutine get_group_order(R,order)
                type(rep),intent(in)::R
                real,intent(out)::order
                integer::x
                order = 0.0
                do x=1,size(R%multi)
                        order = order +real(R%table(x,1))**2+aimag(R%table(x,1))**2
                end do

        end subroutine
        subroutine can_rep_group(G,R,val)
                type(rep),intent(in)::G
                type(group),intent(in)::R
                integer,intent(out)::val
        end subroutine
end module algebra
module syntax
        implicit none
       !TOKEN CLASSES FOR STACK
        integer,parameter::REAL_INIT=1
        integer,parameter::INT_INIT=2
        integer,parameter::CMPLX_INIT=3
        integer,parameter::BOOL_INIT=4
        integer,parameter::EXPR=5
        integer,parameter::START_PARENS=5
        integer,parameter::END_PARENS=6
        integer,parameter::VAR_NAME=7
        integer,parameter::EQUAL=8
        integer,parameter::SUM=9
        integer,parameter::DIFF=10
        integer,parameter::PRODUCT=11
        integer,parameter::QUOTIENT=12
        integer,parameter::INNER_PROD=13
        integer,parameter::OUTER_PROD=14
        integer,parameter::HADA_PROD=15
        integer,parameter::UNKNOWN=16
        integer,parameter::LET_BE=17
        integer,parameter::START_BRKT=18
        integer,parameter::END_BRKT=19
        integer,parameter::TOGGLE_FORTRAN=20
        integer,parameter::COMMENT_TOKEN=21
        integer,parameter::VERBATIM=22
        integer,parameter::VERBATIM_TOKEN=24
        integer,parameter::EMPTY=23
        integer,parameter::PRINT_TOKEN=25
	integer,parameter::START_CURLY=26
	integer,parameter::END_CURLY=27
	integer,parameter::GT=28
        integer,parameter::SPACE_TOKEN=29
        integer,parameter::NOT_TOKEN=30
        integer,parameter::LOOP_TOKEN=31
        integer,parameter::IFELSE_TOKEN=33
        integer,parameter::BREAK_TOKEN=32
        integer,parameter::FUNC_TOKEN=34
        integer,parameter::MAPSTO_TOKEN=35
        integer,parameter::SENDS_TOKEN=36
        integer,parameter::ST_TOKEN=37
        integer,parameter::TO_TOKEN=38
        integer,parameter::MAP_TOKEN=39
        integer,parameter::WITH_TOKEN=40
        integer,parameter::INDEX_TOKEN=41
        integer,parameter::LT=42
        integer,parameter::STR_INIT=43
        integer,parameter::CHAR_INIT=44
        integer,parameter::FALSE_TOKEN=45
        integer,parameter::TRUE_TOKEN=46
        integer,parameter::AND_TOKEN=47
        integer,parameter::OR_TOKEN=48
        integer,parameter::NOT_STR_TOKEN=49
        integer,parameter::RANDOM_TOKEN=50
        integer,parameter::MULTILINE_COMMENT=51
        !PUSHDOWN AUTOMATA DEFAULT STATE
        integer,parameter::DEFAULT=1
        integer,parameter::DECLARE=2
        integer,parameter::ASSIGN=3
        integer,parameter::DIMS=4
        integer,parameter::NESTED_BRKT=5
        integer,parameter::FORTRAN=6
        integer,parameter::COMMENT=7
        integer,parameter::STR_A=8
        integer,parameter::STR_B=9
        integer,parameter::FORTRAN_COMMENT=10
        integer,parameter::PRINTING=11
	integer,parameter::IFELSE=12
	integer,parameter::LOOP=13
        integer,parameter::FUNC=14
        integer,parameter::ARG_DIMS=15
        integer,parameter::ARG_NAMES=16
        integer,parameter::FUNC_CALL=17
        integer,parameter::WITH=18
        integer,parameter::SET_INDEX=19
        integer,parameter::LOGIC_EXPR=20
end module syntax




program walk
        use syntax
        implicit none
        character(len=2048)::line
        character(len=256)::token
        integer::iostatus
        integer::idx
        logical::token_flag
        integer::token_counter
        character(len=:),allocatable::token_list(:)
        character(len=:),allocatable::token_stack_1(:)
        character(len=:),allocatable::token_stack_2(:)
        character(len=:),allocatable::token_stack_3(:)
        character(len=:),allocatable::token_stack_4(:)
        character(len=:),allocatable::token_stack_5(:)
        character(len=:),allocatable::variable_dims_char(:,:)
        character(len=:),allocatable::func_dims_char(:)
        character(len=:),allocatable::variable_names(:)
        logical,dimension(:),allocatable::variable_in_use
        logical,dimension(:),allocatable::variable_allocated
        integer,dimension(:,:),allocatable::variable_dims
        integer,allocatable,dimension(:)::token_class_list
        integer,dimension(5)::pda_state
        integer,dimension(4)::global_state
        integer::x,y,z
        character(len=256)::c

        integer::line_number

        integer::dim_counter 
        integer::arg_counter 
        character(len=2048)::string,temp_string
        integer,dimension(:,:),allocatable::stack
        integer,dimension(:),allocatable::construct_stack
        logical::space_flag
        logical::add_space
        character(len=256)::filename
        integer::num_args

        num_args=command_argument_count()
        if(num_args<1)then
                filename="main.wlk"
        else
                call get_command_argument(1,filename)
        end if
	



	
        print*,"STARTING"
        !!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
        allocate(character(len=256)::variable_names(512))
        allocate(character(len=256)::variable_dims_char(512,128))
        allocate(character(len=256)::func_dims_char(128))
        allocate(variable_in_use(512))
        allocate(variable_allocated(512))
        allocate(construct_stack(512))
        allocate(variable_dims(512,128))
        variable_names = "<NONAME>"
        variable_in_use = .false.
        variable_allocated = .false.
        variable_dims=0
        variable_dims_char="<NODIM>"
        func_dims_char=""
        global_state=DEFAULT
        open(1,file=filename,status='old')
        open(2,file='main.f90',status='replace',position='append')
        line_number=1
        do 
                !print*,"PARSING LINE: ",line_number
                line_number=line_number+1
                read(1,'(A)',iostat=iostatus) line
                if(iostatus/=0)then
                        exit
                end if

                token_counter = 0
                allocate(character(len=256)::token_list(512))
                !allocate(character(len=256)::token_stack(512,512))
                allocate(character(len=256)::token_stack_1(512))
                allocate(character(len=256)::token_stack_2(512))
                allocate(character(len=256)::token_stack_3(512))
                allocate(character(len=256)::token_stack_4(512))
                allocate(character(len=256)::token_stack_5(512))
                allocate(token_class_list(512))
                token_list = "<EOL>"
                token_stack_1 = "<EMPTY>"
                token_stack_2 = "<EMPTY>"
                token_stack_3 = "<EMPTY>"
                token_stack_4 = "<EMPTY>"
                token_stack_5 = "<EMPTY>"
                pda_state = DEFAULT
                pda_state(5)=LOGIC_EXPR
		!ROUTE THIS
		!pda_state(4)=global_state(4)



                dim_counter = 1 
                idx=1
                add_space=.false.
                token=''!line(idx:idx)
                do while(len_trim(line(idx:))>0)
                        call consume(idx,line,token,token_flag,space_flag)
                        if(token_flag .eqv. .true.) then
                                if (trim(token)/='') then
                                        token_counter=token_counter+1
                                        token_list(token_counter)=trim(token)
                                end if
                                token=''!line(idx:idx)
                                if(space_flag .eqv. .true.)then
                                        token_counter=token_counter+1
                                        token_list(token_counter)="<space>"
                                end if
                        end if
                                
                end do
                if (trim(token)/='') then
                        token_counter=token_counter+1
                        token_list(token_counter)=trim(token)
                end if
                token=''!line(idx:idx)
                if(space_flag .eqv. .true.)then
                        token_counter=token_counter+1
                        token_list(token_counter)="<space>"
                end if

                string=""
                if(global_state(1)==MULTILINE_COMMENT)then
                string="!"
                end if
                allocate(stack(2,token_counter))
                !HERE WE GO PARSING AGAIN!
                !PROBLEM: VERBATIM TOKEN CLASS INDICATES REPEATING THE ENTIRE LINE 
                do x=1,token_counter
                        if(global_state(2)==STR_A )then
                                select case(trim(token_list(x)))
                                case("'")
                                        global_state(2)=DEFAULT
                                        token_class_list(x)=VERBATIM_TOKEN
                                case default 
                                        token_class_list(x)=VERBATIM_TOKEN
                                end select
                        else if(global_state(2)==STR_B )then
                                select case(trim(token_list(x)))
                                case('"')
                                        global_state(2)=DEFAULT
                                        token_class_list(x)=VERBATIM_TOKEN
                                case default 
                                        token_class_list(x)=VERBATIM_TOKEN
                                end select

                        else
                                select case(global_state(1))
                                case(FORTRAN_COMMENT)
                                        token_class_list(x)=VERBATIM_TOKEN
                                case(FORTRAN)
                                        select case(trim(token_list(x)))
                                        case(char(63))
                                                global_state(1)=DEFAULT
                                                token_class_list(x)=EMPTY
                                        case("!")
                                                global_state(1)=FORTRAN_COMMENT
                                                token_class_list(x)=VERBATIM_TOKEN
                                        case("'")
                                                global_state(2)=STR_A
                                                token_class_list(x)=VERBATIM_TOKEN
                                        case('"')
                                                global_state(2)=STR_B
                                                token_class_list(x)=VERBATIM_TOKEN
                                        
                                        case default
                                                token_class_list(x)=VERBATIM_TOKEN
                                        end select 
                                case(MULTILINE_COMMENT)
                                        token_class_list(x)=UNKNOWN
                                case(COMMENT)
                                        token_class_list(x)=UNKNOWN
                                case(DEFAULT)
                                        select case(trim(token_list(x)))
                                        case("false")
                                                token_class_list(x)=FALSE_TOKEN
                                        case("true")
                                                token_class_list(x)=TRUE_TOKEN
                                        case("and")
                                                token_class_list(x)=AND_TOKEN
                                        case("or")
                                                token_class_list(x)=OR_TOKEN
                                        case("not")
                                                token_class_list(x)=NOT_STR_TOKEN
                                        case("map")
                                                token_class_list(x)=MAP_TOKEN
                                        case("with")
                                                token_class_list(x)=WITH_TOKEN
                                        case("_index_")
                                                token_class_list(x)=INDEX_TOKEN
                                        case("_func_")
                                                token_class_list(x)=FUNC_TOKEN 
                                        case("mapsto")
                                                token_class_list(x)=MAPSTO_TOKEN 
                                        case("sends")
                                                token_class_list(x)=SENDS_TOKEN 
                                        case("to")
                                                token_class_list(x)=TO_TOKEN 
                                        case("st")
                                                token_class_list(x)=ST_TOKEN 
                                        case("break")
                                                token_class_list(x)=BREAK_TOKEN
                                        case("loop")
                                                token_class_list(x)=LOOP_TOKEN
                                        case(";")
                                                token_class_list(x)=PRINT_TOKEN
                                        case("'")
                                                global_state(2)=STR_A
                                                token_class_list(x)=VERBATIM_TOKEN
                                        case('"')
                                                global_state(2)=STR_B
                                                token_class_list(x)=VERBATIM_TOKEN
                                        case("_init_")
                                                variable_names = "<NONAME>"
                                                variable_in_use = .false.
                                                variable_allocated = .false.
                                                variable_dims=0
                                                variable_dims_char="<NODIM>"
                                                write(2,*) "end module sw_func"
                                                write(2,*) "program main"
                                                write(2,*) "use sw_func"
                                                write(2,*) "use sw_index"
                                                write(2,*) "implicit none"
                                        case("_uninit_")
                                                y=1
                                                do while(trim(variable_names(y))/="<NONAME>")
                                                if(variable_allocated(y))then
                                                write(2,*) "deallocate("//trim(variable_names(y))//")"
                                                end if
                                                y=y+1

                                                end do
                                                write(2,*) "end program main"
                                        case(char(63))
                                                global_state(1)=FORTRAN
                                                token_class_list(x)=EMPTY
                                        case("real")
                                                token_class_list(x)=REAL_INIT
                                        case("integer")
                                                token_class_list(x)=INT_INIT
                                        case("complex")
                                                token_class_list(x)=CMPLX_INIT
                                        case("logical")
                                                token_class_list(x)=BOOL_INIT
                                        case("char")
                                                token_class_list(x)=CHAR_INIT
                                        case("sample_std_uni")
                                                token_class_list(x)=RANDOM_TOKEN
                                        case("string")
                                                token_class_list(x)=STR_INIT
                                        case("[")
						token_class_list(x)=START_BRKT
                                        case("]")
						token_class_list(x)=END_BRKT
                                        case("(")
                                                token_class_list(x)=START_PARENS
                                        case(")")
                                                token_class_list(x)=END_PARENS
                                        case("=")
                                                token_class_list(x)=EQUAL
                                        case("+")
                                                token_class_list(x)=SUM
                                        case("-")
						token_class_list(x)=DIFF
						
                                        case("*")
                                                token_class_list(x)=PRODUCT

						
                                        case("/")
                                                token_class_list(x)=QUOTIENT
						
                                        case("@")
                                                token_class_list(x)=INNER_PROD

						c="@"
						call push_char_stack(token_stack_3(:),c)
                                        case("&")
                                                token_class_list(x)=OUTER_PROD

						c="&"
						call push_char_stack(token_stack_3(:),c)

                                        case("#")
                                                token_class_list(x)=HADA_PROD
						c="#"
						call push_char_stack(token_stack_3(:),c)
                                        case("let")
                                                token_class_list(x)=LET_BE
                                        case("be")
                                                token_class_list(x)=LET_BE
                                        case("<")
						token_class_list(x)=LT
                                        case(">")
						token_class_list(x)=GT
					case("{")
						token_class_list(x)=START_CURLY
                                        case("}")
						token_class_list(x)=END_CURLY
					case("!")
                                                token_class_list(x)=NOT_TOKEN
                                        case("<space>")
                                                token_class_list(x)=SPACE_TOKEN
                                        case("%")
						token_class_list(x)=COMMENT_TOKEN
					case default
                                                token_class_list(x)=UNKNOWN
                                        end select
                                end select
                        end if
                end do
                !SECOND STEP
                !PARSING 
                stack=0
                do x=1,token_counter
                        !print*,token_stack_1(1)
                        select case(token_class_list(x))
                        case(RANDOM_TOKEN)
                                string=trim(string)//"call random_number"
                        case(FALSE_TOKEN)
                                string=trim(string)//".false."
                                c=".false."
                                call push_char_stack(token_stack_3,c)
                                pda_state(5)=LOGIC_EXPR
                        case(TRUE_TOKEN)
                                 c=".true."
                                call push_char_stack(token_stack_3,c)
                               string=trim(string)//".true."
                                pda_state(5)=LOGIC_EXPR
                        case(AND_TOKEN)
                                  c=".and."
                                call push_char_stack(token_stack_3,c)
                              string=trim(string)//".and."
                                pda_state(5)=LOGIC_EXPR
                        case(OR_TOKEN)
                                   c=".or."
                                call push_char_stack(token_stack_3,c)
                             string=trim(string)//".or."
                                pda_state(5)=LOGIC_EXPR
                        case(NOT_STR_TOKEN)
                                    c=".not."
                                call push_char_stack(token_stack_3,c)
                            string=trim(string)//".not."
                                pda_state(5)=LOGIC_EXPR
                        case(INDEX_TOKEN)
                                call f_INDEX_TOKEN(pda_state)
                        case(WITH_TOKEN)
                                call f_WITH_TOKEN(pda_state)
                        case(MAP_TOKEN)
                                call f_MAP_TOKEN(pda_state)
                        case(FUNC_TOKEN)
                                call f_FUNC_TOKEN()
                        case(ST_TOKEN)
                                arg_counter=1
                                call f_ST_TOKEN(stack,pda_state)
                        case(TO_TOKEN)
                                call push_stack(stack(1,:),TO_TOKEN)
                                call f_TO_TOKEN(pda_state,arg_counter)
                        case(SENDS_TOKEN)
                                arg_counter = 1
                                func_dims_char=""
                                call f_SENDS_TOKEN(pda_state,stack,construct_stack)
                        case(BREAK_TOKEN)
                                call f_BREAK_TOKEN(pda_state)
                        case(LOOP_TOKEN)
                                call f_LOOP_TOKEN(pda_state,construct_stack)
                        case(NOT_TOKEN)
                                call f_NOT_TOKEN(token_stack_3)
                        case(LT)
                                call f_LT(pda_state,string,token_stack_3,construct_stack)
                        case(GT)
                                call f_GT(pda_state,string,token_stack_3,construct_stack)
                        case(SPACE_TOKEN)
                                add_space=.true.
                                call f_UNKNOWN(stack,string,token_list(x),pda_state,token_stack_1,token_stack_2,token_stack_3,variable_names,variable_in_use,variable_allocated,variable_dims,variable_dims_char,dim_counter,arg_counter,global_state,add_space,func_dims_char)

                        case(PRINT_TOKEN)
                                call f_PRINT_TOKEN(stack,string,token_list(x),pda_state)
                        case(REAL_INIT)
                                call f_REAL_INIT(stack,string,token_list(x),pda_state,token_stack_4)
                        case(CHAR_INIT)
                                call f_CHAR_INIT(stack,string,token_list(x),pda_state,token_stack_4)
                        case(STR_INIT)
                                call f_STR_INIT(stack,string,token_list(x),pda_state,token_stack_4)
                        case(INT_INIT)
                                call f_INT_INIT(stack,string,token_list(x),pda_state,token_stack_4)
                        case(CMPLX_INIT)
                                call f_CMPLX_INIT(stack,string,token_list(x),pda_state,token_stack_4)
                        case(BOOL_INIT)
                                call f_BOOL_INIT(stack,string,token_list(x),pda_state,token_stack_4)
			case(START_CURLY)
                                call f_START_CURLY(stack,string,token_list(x),pda_state,token_stack_3,global_state,arg_counter,func_dims_char)
			case(END_CURLY)
                                call f_END_CURLY(stack,string,token_list(x),pda_state,global_state,construct_stack)
                        case(START_BRKT)
                                call f_START_BRKT(stack,string,token_list(x),pda_state,token_stack_1,token_stack_2,token_stack_3,variable_names,variable_dims_char,func_dims_char,dim_counter,arg_counter)
                        case(END_BRKT)
                                 call f_END_BRKT(stack,string,token_list(x),pda_state,token_stack_1,token_stack_2,token_stack_3,variable_names,variable_dims_char,func_dims_char,dim_counter,arg_counter)
                        case(START_PARENS)
                                call f_START_PARENS(stack,string,token_list(x),pda_state,token_stack_3)
                        case(END_PARENS)
                                 call f_END_PARENS(stack,string,token_list(x),pda_state,token_stack_3)
                        case(EQUAL)
                                call f_EQUAL(stack,string,token_list(x),pda_state,token_stack_3,construct_stack)
                        case(SUM)
                                call f_SUM(stack,string,token_list(x),pda_state,token_stack_3)
                        case(DIFF)
                                call f_DIFF(stack,string,token_list(x),pda_state,token_stack_3)
                        case(PRODUCT)
                                call f_PRODUCT(stack,string,token_list(x),pda_state,token_stack_3)
                        case(QUOTIENT)
                                call f_QUOTIENT(stack,string,token_list(x),pda_state,token_stack_3)
                        case(INNER_PROD)
                                !call f_INNER_PROD(stack,string,token_list(x),pda_state)
                        case(OUTER_PROD)
                                !call f_OUTER_PROD(stack,string,token_list(x),pda_state,token_stack)
                        case(HADA_PROD)
                                !call f_HADA_PROD(stack,string,token_list(x),pda_state,token_stack)
                        case(UNKNOWN)
                                call f_UNKNOWN(stack,string,token_list(x),pda_state,token_stack_1,token_stack_2,token_stack_3,variable_names,variable_in_use,variable_allocated,variable_dims,variable_dims_char,dim_counter,arg_counter,global_state,add_space,func_dims_char)
                        case(LET_BE)
                                call f_LET_BE(stack,string,token_list(x),pda_state)
                        case(COMMENT_TOKEN)
                                if (global_state(1)==DEFAULT) then
                                        global_state(1)=COMMENT
                                        string=trim(string)//char(33)
                                else if(global_state(1)==COMMENT)then
                                        global_state(1)=MULTILINE_COMMENT
                                end if
                        case(VERBATIM_TOKEN)
                                select case(add_space)
                                case(.true.)
                                        select case(trim(token_list(x)))
                                        case("*")
                                        string=trim(string)//trim(token_list(x))
                                        add_space=.false.
                                        case("=")
                                        string=trim(string)//trim(token_list(x))
                                        add_space=.false.
                                        case("/")
                                        string=trim(string)//trim(token_list(x))
                                        add_space=.false.
                                        case('"')
                                        string=trim(string)//char(32)//trim(token_list(x))
                                        add_space=.false.
                                        case("'")
                                        string=trim(string)//char(32)//trim(token_list(x))
                                        add_space=.false.
                                        case("<space>")
                                        add_space=.true.
                                        case default
                                        string=trim(string)//char(32)//trim(token_list(x))
                                        add_space=.false.
                                        end select

                                case(.false.)
                                        select case(trim(token_list(x)))
                                        case("*")
                                        string=trim(string)//trim(token_list(x))
                                        case("=")
                                        string=trim(string)//trim(token_list(x))
                                        case("/")
                                        string=trim(string)//trim(token_list(x))
                                        case('"')
                                        string=trim(string)//trim(token_list(x))
                                        case("'")
                                        string=trim(string)//trim(token_list(x))
                                        case("<space>")
                                        add_space=.true.
                                        case default
                                        string=trim(string)//trim(token_list(x))
                                        end select
                                end select
                        case(VERBATIM)
                                string=trim(line)
                        case(EMPTY) 
                                string=""
                        end select

                end do
                temp_string=string
                !print*,"TOKEN_STACK2:",token_stack_2(1:5)
                !call sleep(1)
                !VARIABLE MEMORY MANAGEMENT
                do x=1,512
                        if(variable_in_use(x) .and. .not. variable_allocated(x) .and. pda_state(2)==ASSIGN.and.trim(token_stack_2(1))==trim(variable_names(x)))then
                                string="allocate("//trim(variable_names(x))//"("
                                
                                call pop_char_stack(token_stack_2(:),c) 
                                string=trim(string)//trim(variable_dims_char(x,1))
                                do y=2,128
                                        if(trim(variable_dims_char(x,y))/="<NODIM>")then
                                                string=trim(string)//","//trim(variable_dims_char(x,y))
                                        else
                                                exit
                                        end if
                                end do
                                string=trim(string)//"))"
                                write(2,*) trim(string)
                                variable_allocated(x)=.true.
                        end if
                end do


                pda_state(2)=DEFAULT
                if(global_state(1)==COMMENT)then
                        global_state(1)=DEFAULT
		end if
                if(global_state(1)==FORTRAN_COMMENT)then
                        global_state(1)=FORTRAN
                end if
                write(2,*) trim(temp_string)
                !deallocate(variable_names)
                !deallocate(variable_in_use)
                deallocate(stack) 
                deallocate(token_list)
                deallocate(token_class_list)
                deallocate(token_stack_1)
                deallocate(token_stack_2)
                deallocate(token_stack_3)
                deallocate(token_stack_4)
                deallocate(token_stack_5)
        end do
        close(1)
        close(2)
contains
subroutine f_INDEX_TOKEN(state)
        integer,dimension(:),intent(inout)::state
        state(1)=SET_INDEX
end subroutine f_INDEX_TOKEN
subroutine f_WITH_TOKEN(state)
integer,dimension(:),intent(inout)::state
state(1)=WITH
end subroutine f_WITH_TOKEN 

subroutine f_MAP_TOKEN(state)
        integer,dimension(:),intent(inout)::state
        state(4)=FUNC_CALL
end subroutine f_MAP_TOKEN
subroutine f_FUNC_TOKEN()
        write(2,*) "module sw_func"
        write(2,*) "use sw_index"
        write(2,*) "implicit none"
        write(2,*) "contains" 
end subroutine f_FUNC_TOKEN
subroutine f_SENDS_TOKEN(state,stack,construct_stack)
        integer,dimension(:),intent(inout)::state
        integer,dimension(:),intent(inout)::construct_stack
        integer,dimension(:,:),intent(inout)::stack
        call push_stack(construct_stack,FUNC_TOKEN) 
        call push_stack(stack(1,:),SENDS_TOKEN) 
        state(4)=FUNC
end subroutine f_SENDS_TOKEN
subroutine f_TO_TOKEN(state,arg_counter)
        integer,intent(inout)::arg_counter
        integer,dimension(:),intent(inout)::state

        arg_counter=arg_counter+1
        if(state(4)==FUNC_CALL)then
                string=trim(string)//","
        end if
end subroutine f_TO_TOKEN
subroutine f_ST_TOKEN(stack,state)
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        call push_stack(stack(1,:),TO_TOKEN)
        state(1)=ARG_NAMES
end subroutine f_ST_TOKEN
subroutine f_MAPSTO_TOKEN(token_stack)
        character(len=256),dimension(:),intent(inout)::token_stack
        character(len=256)::c
        c="mapsto"
        call push_char_stack(token_stack,c) 
end subroutine f_MAPSTO_TOKEN



subroutine f_BREAK_TOKEN(state)
        integer,dimension(:),intent(inout)::state
        string=trim(string)//" exit "
        state(4)=DEFAULT
        
end subroutine f_BREAK_TOKEN

subroutine f_LOOP_TOKEN(state,construct_stack)
        integer,dimension(:),intent(inout)::state
        integer,dimension(:),intent(inout)::construct_stack
        state(4)=LOOP
        call push_stack(construct_stack,LOOP_TOKEN)
end subroutine f_LOOP_TOKEN
subroutine f_NOT_TOKEN(token_stack)
        character(len=256),dimension(:),intent(inout)::token_stack
        character(len=256)::c
        c="/"
        call push_char_stack(token_stack,c)
end subroutine f_NOT_TOKEN
subroutine f_GT(state,string,token_stack,construct_stack)
	character(len=2048),intent(inout)::string
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:),intent(inout)::construct_stack
        integer,dimension(:),intent(inout)::state
        if(state(4)==ASSIGN)then
                state(4)=IFELSE
                call push_stack(construct_stack,IFELSE_TOKEN)
		string=""
        else if (state(4)/=IFELSE)then
        	string=trim(string)//">"
                c=">"
                call push_char_stack(token_stack,c)
                state(5)=GT
	end if
        
end subroutine f_GT
subroutine f_LT(state,string,token_stack,construct_stack)
	character(len=2048),intent(inout)::string
        integer,dimension(:),intent(inout)::state
        integer,dimension(:),intent(inout)::construct_stack
        character(len=256),dimension(:),intent(inout)::token_stack
        string=trim(string)//"<"
        c="<"
        call push_char_stack(token_stack,c)
        state(5)=LT
end subroutine f_LT


subroutine f_START_CURLY(stack,string,token,state,token_stack,global_state,arg_counter,func_dims_char)
	character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        character(len=256),dimension(:),intent(inout)::func_dims_char
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        integer,dimension(:),intent(inout)::global_state
        integer,intent(inout)::arg_counter
	logical::patchbool
        integer::x,y
	if(state(4)==IFELSE)then
                string=""
                global_state(4)=IFELSE
                do
                        
                        call pop_char_stack(token_stack(:),c)
                        if(trim(c)/="<space>")then
                                if(state(5)==LT .and. trim(c)=="<")then
                                        string="<"//string
                                else if(state(5)==GT .and. trim(c)==">")then
                                        string=">"//string
                                else
                                        if(c=="<EMPTY>")then
                                                exit
                                        else if(trim(c)=="=" .and. trim(token_stack(1))=="<")then
                                                string="="//string
                                        else if(trim(c)=="=" .and. trim(token_stack(1))==">")then
                                                string="="//string
                                        else if(trim(c)=="=" .and. trim(token_stack(1))=="/")then
                                                string="="//string
                                       else if(trim(c)=="=".and. state(5)/=LT .and. state(5)/=GT .and. state(5)/=LOGIC_EXPR)then
                                               string="=="//string
                                        else if(trim(c)/="=")then
                                                string=trim(c)//string
                                        end if
                                end if
                        end if
                end do
                string="if("//trim(string)//")then"
        else if(state(4)==LOOP)then
                string="do"
        else if(state(4)==FUNC)then
                x=arg_counter+1
                token_stack_4(x)=trim(token_stack_4(x))//trim(func_dims_char(arg_counter+2-x))//"::"//trim(token_stack_5(x))
                string="subroutine "//trim(string)//"("//trim(token_stack_5(x))
                do while(x>1)
                        if(trim(token_stack_5(x))/="<EMPTY>")then

                                x=x-1
                                string=trim(string)//","//trim(token_stack_5(x))
                                token_stack_4(x)=trim(token_stack_4(x))//trim(func_dims_char(arg_counter+2-x))//"::"//trim(token_stack_5(x))
                        end if
                end do
                string=trim(string)//")"//NEW_LINE('A')
                do y =arg_counter+1,1,-1
                        string=trim(string)//trim(token_stack_4(y))//NEW_LINE('A')
                end do
        end if
end subroutine f_START_CURLY
subroutine f_END_CURLY(stack,string,token,state,global_state,construct_stack)
	character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        integer,dimension(:),intent(inout)::global_state
        integer,dimension(:),intent(inout)::construct_stack
        integer::x
        if(state(4)==IFELSE.or.global_state(4)==IFELSE.or.construct_stack(1)==IFELSE_TOKEN)then
		string=trim(string)//" end if"
		global_state(4)=DEFAULT
                call pop_stack(construct_stack,x)
        else if(state(4)==FUNC.or.global_state(4)==FUNC.or.construct_stack(1)==FUNC_TOKEN)then
                string="end subroutine"
        else if(state(4)==LOOP.or.global_state(4)==LOOP.or.construct_stack(1)==LOOP_TOKEN)then
                string=" end do"

                call pop_stack(construct_stack,x)
        end if

end subroutine f_END_CURLY

subroutine f_PRINT_TOKEN(stack,string,token,state)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        state(1)=PRINTING
        string=trim(string)//"print*,"
end subroutine f_PRINT_TOKEN
subroutine f_START_FORTRAN(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:,:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        state(1)=FORTRAN
end subroutine f_START_FORTRAN
subroutine f_END_FORTRAN(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:,:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        state(1)=DEFAULT
end subroutine f_END_FORTRAN
subroutine f_CHAR_INIT(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        character(len=256)::c
        select case (stack(1,1))
                case (LET_BE)
                        string="character,allocatable,dimension"
                        state(1)=DIMS
                case(SENDS_TOKEN)
                        !FUNCTIONS
                        c="character,intent(in),dimension"
                        call push_char_stack(token_stack,c)
                        state(1)=ARG_DIMS
                case(TO_TOKEN)
                        !FUNCTIONS
                        c="character,intent(out),dimension"
                        call push_char_stack(token_stack,c)
                        state(1)=ARG_DIMS
                case default
                        !Error           
        end select
end subroutine f_CHAR_INIT


subroutine f_STR_INIT(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        character(len=256)::c
        select case (stack(1,1))
                case (LET_BE)
                        string="character(len=1024),allocatable,dimension"
                        state(1)=DIMS
                case(SENDS_TOKEN)
                        !FUNCTIONS
                        c="character(len=1024),intent(in),dimension"
                        call push_char_stack(token_stack,c)
                        state(1)=ARG_DIMS
                case(TO_TOKEN)
                        !FUNCTIONS
                        c="character(len=1024),intent(out),dimension"
                        call push_char_stack(token_stack,c)
                        state(1)=ARG_DIMS
                case default
                        !Error           
        end select
end subroutine f_STR_INIT

subroutine f_REAL_INIT(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        character(len=256)::c
        select case (stack(1,1))
                case (LET_BE)
                        string="real,allocatable,dimension"
                        state(1)=DIMS
                case(SENDS_TOKEN)
                        !FUNCTIONS
                        c="real,intent(in),dimension"
                        call push_char_stack(token_stack,c)
                        state(1)=ARG_DIMS
                case(TO_TOKEN)
                        !FUNCTIONS
                        c="real,intent(out),dimension"
                        call push_char_stack(token_stack,c)
                        state(1)=ARG_DIMS
                case default
                        !Error           
        end select
end subroutine f_REAL_INIT
subroutine f_INT_INIT(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        character(len=256)::c
        select case (stack(1,1))
                case (LET_BE)
                        string="integer,allocatable,dimension"
                        state(1)=DIMS
                case(SENDS_TOKEN)
                        !FUNCTIONS
                        c="integer,intent(in),dimension"
                        call push_char_stack(token_stack,c)
                        state(1)=ARG_DIMS
                case(TO_TOKEN)
                        !FUNCTIONS
                        c="integer,intent(out),dimension"
                        call push_char_stack(token_stack,c)
                        state(1)=ARG_DIMS
                case default
                        !Error           
        end select
end subroutine f_INT_INIT
subroutine f_CMPLX_INIT(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        character(len=256)::c
        select case (stack(1,1))
                case (LET_BE)
                        string="complex,allocatable,dimension"
                        state(1)=DIMS
                case(SENDS_TOKEN)
                        !FUNCTIONS
                        c="complex,intent(in),dimension"
                        call push_char_stack(token_stack,c)
                        state(1)=ARG_DIMS
                case(TO_TOKEN)
                        !FUNCTIONS
                        c="complex,intent(out),dimension"
                        call push_char_stack(token_stack,c)
                        state(1)=ARG_DIMS
                case default
                        !Error           
        end select
end subroutine f_CMPLX_INIT
subroutine f_BOOL_INIT(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        character(len=256)::c
        select case (stack(1,1))
                case (LET_BE)
                        string="logical,allocatable,dimension"
                        state(1)=DIMS
                case(SENDS_TOKEN)
                        !FUNCTIONS
                        c="logical,intent(in),dimension"
                        call push_char_stack(token_stack,c)
                        state(1)=ARG_DIMS
                case(TO_TOKEN)
                        !FUNCTIONS
                        c="logical,intent(out),dimension"
                        call push_char_stack(token_stack,c)
                        state(1)=ARG_DIMS
                case default
                        !Error           
        end select
end subroutine f_BOOL_INIT
subroutine f_START_BRKT(stack,string,token,state,token_stack_1,token_stack_2,token_stack_3,variable_names,variable_dims_char,func_dims_char,dim_counter,arg_counter)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack_3
        character(len=256),dimension(:),intent(inout)::token_stack_1
        character(len=256),dimension(:),intent(inout)::token_stack_2
        character(len=256),dimension(:),intent(inout)::variable_names
        character(len=256),dimension(:,:),intent(inout)::variable_dims_char
        character(len=256),dimension(:),intent(inout)::func_dims_char
        integer,dimension(:),intent(inout)::state
        integer,intent(inout)::dim_counter
        integer,intent(inout)::arg_counter
        integer,dimension(:,:),intent(inout)::stack
        integer::x
	character(len=256)::c
	c="("
	call push_char_stack(token_stack_3(:),c)
        select case(state(1))
        case (ARG_DIMS)

                func_dims_char(arg_counter)=trim(func_dims_char(arg_counter))//"("
                if(stack(2,1)==START_BRKT)then

                        state(3)=NESTED_BRKT
                end if

        call push_stack(stack(2,:),START_BRKT)

        case default
        select case(state(4))
        case(FUNC_CALL)
                string=trim(string)//"("   
        case(ASSIGN)
             string=trim(string)//"("  
        case(DEFAULT)
                if(stack(2,1)/=START_BRKT)then
                        string=trim(string)//"("

                        call push_stack(stack(2,:),START_BRKT)
                else
                        string=trim(string)//"("
                        x=1
                        do while(x<=size(variable_names))
                                
                                
                                if(trim(token_stack_2(1))==trim(variable_names(x)))then
					        exit
                                
				else 
					x=x+1
				end if

                        end do
                        variable_dims_char(x,dim_counter)=trim(variable_dims_char(x,dim_counter))//"("
                        state(3)=NESTED_BRKT
                end if
        end select
        end select
end subroutine f_START_BRKT
subroutine f_END_BRKT(stack,string,token,state,token_stack_1,token_stack_2,token_stack_3,variable_names,variable_dims_char,func_dims_char,dim_counter,arg_counter)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack_3
        character(len=256),dimension(:),intent(inout)::token_stack_1
        character(len=256),dimension(:),intent(inout)::token_stack_2
        character(len=256),dimension(:),intent(inout)::variable_names
        character(len=256),dimension(:,:),intent(inout)::variable_dims_char
        character(len=256),dimension(:),intent(inout)::func_dims_char
        integer,dimension(:),intent(inout)::state
        integer,intent(inout)::dim_counter
        integer,intent(inout)::arg_counter
        integer,dimension(:,:),intent(inout)::stack
        integer::x
       character(len=256)::cpop
        integer::pop
        call pop_stack(stack(2,:),pop)		
        if(state(4)==FUNC)then
                c=")"
	        call push_char_stack(token_stack_3(:),c)

               func_dims_char(arg_counter)=trim(func_dims_char(arg_counter))//")" 
        else if(state(4)/=IFELSE)then
                c="+1-sw_idx_)"
	        call push_char_stack(token_stack_3(:),c)
		if(stack(2,1)/=START_BRKT)then
                        if(state(1)==DEFAULT)then
                                string=trim(string)//"+1-sw_idx_"//")"
                        else
                                string=trim(string)//")"
                                if(state(1)==DIMS)then
                                       string=trim(string)//"::"//trim(token_stack_1(1))
                                       state(2)=DEFAULT
                                       state(1)=DEFAULT
                                       state(3)=DEFAULT
                                end if
		        end if	
		else
			x=1
			do while(x<=size(variable_names))

                                !WHICH TOKEN STACK???
                                !TOKEN STACK 2 HAS VAR NAMES
                                !TOKEN STACK 1 HAS NON-BRACKET TOKENS
                                !print*,"TOKEN_STACK2:",token_stack_2(1:5)  
                                if(trim(token_stack_2(1))==trim(variable_names(x)))then
                                        exit
				else 
					x=x+1
				end if

			end do

			variable_dims_char(x,dim_counter)=trim(variable_dims_char(x,dim_counter))//")"
			if(stack(2,2)/=START_BRKT)then
				state(3)=DEFAULT
			end if
			
		end if
        else

        end if
end subroutine f_END_BRKT
subroutine f_START_PARENS(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
	character(len=256)::c

        string=trim(string)//trim(token)
	c="("
	call push_char_stack(token_stack(:),c)

end subroutine f_START_PARENS


subroutine f_END_PARENS(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(3),intent(inout)::state
	character(len=256)::c
        string=trim(string)//trim(token)
	c=")"
	call push_char_stack(token_stack(:),c)

end subroutine f_END_PARENS

subroutine f_VAR_NAME(stack,string,token,state)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        string=trim(string)//trim(token)
end subroutine f_VAR_NAME
subroutine f_EQUAL(stack,string,token,state,token_stack,construct_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        integer,dimension(:),intent(inout)::construct_stack
	character(len=256)::pop,tmpop
	if (state(4)/=ASSIGN)then
		string=trim(string)//"="
		state(2)=ASSIGN
		state(3)=ASSIGN
		state(4)=ASSIGN
		pop="="
		call push_char_stack(token_stack(:),pop)
        else
		state(4)=IFELSE
                call push_stack(construct_stack,IFElSE_TOKEN)
		string=""
                state(5)=DEFAULT
	end if
end subroutine f_EQUAL
subroutine f_SUM(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
	character(len=256)::c
        string=trim(string)//"+"
	c="+"
	call push_char_stack(token_stack(:),c)

end subroutine f_SUM
subroutine f_DIFF(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        character(len=256),dimension(:),intent(inout)::token_stack

	character(len=256)::c
	c="-"
	call push_char_stack(token_stack(:),c)

        string=trim(string)//"-"
end subroutine f_DIFF
subroutine f_PRODUCT(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
	character(len=256)::c
	c="*"
	call push_char_stack(token_stack(:),c)

        string=trim(string)//"*"
end subroutine f_PRODUCT
subroutine f_QUOTIENT(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
	character(len=256)::c
	c="/"
	call push_char_stack(token_stack(:),c)

        string=trim(string)//"/"
end subroutine f_QUOTIENT
subroutine f_INNER_PROD(stack,string,token,state)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        string=trim(string)
end subroutine f_INNER_PROD 
subroutine f_OUTER_PROD(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:,:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        string=trim(string)
end subroutine f_OUTER_PROD
subroutine f_HADA_PROD(stack,string,token,state,token_stack)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:,:),intent(inout)::token_stack
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state
        string=trim(string)
end subroutine f_HADA_PROD
subroutine f_UNKNOWN(stack,string,token,state,token_stack_1,token_stack_2,token_stack_3,variable_names,variable_in_use,variable_allocated,variable_dims,variable_dims_char,dim_counter,arg_counter,global_state,add_space,func_dims_char)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        character(len=256),dimension(:),intent(inout)::token_stack_1
        character(len=256),dimension(:),intent(inout)::token_stack_2
        character(len=256),dimension(:),intent(inout)::token_stack_3
        character(len=256),dimension(:),intent(inout)::variable_names
        logical,dimension(:),intent(inout)::variable_in_use
        logical,dimension(:),intent(inout)::variable_allocated
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:,:),intent(inout)::variable_dims
        character(len=256),dimension(:,:),intent(inout)::variable_dims_char
        character(len=256),dimension(:),intent(inout)::func_dims_char
        integer,dimension(:),intent(inout)::state
        integer,dimension(:),intent(inout)::global_state
        integer,intent(inout)::dim_counter
        integer,intent(inout)::arg_counter
        logical,intent(inout)::add_space
        logical::var_in_use
        integer::x,d,y,z
        character::c
        character(len=256)::k
        integer::is_integer,is_real,int_num
        real::real_num
	call push_char_stack(token_stack_3(:),token)
        select case(global_state(1))
        case(FORTRAN)
                if(add_space)then
                string=trim(string)//char(32)//trim(token)
                add_space=.false.
                else
                string=trim(string)//trim(token)
                end if

        case(COMMENT)
                print*,trim(token)
                if(trim(token)=="%")then
                        global_state(1)=MULTILINE_COMMENT
                        print*,"MULTILINE COMMENT FOUND"
                end if
                if(add_space)then
                string=trim(string)//char(32)//trim(token)
                add_space=.false.
                else
                string=trim(string)//trim(token)
                end if
        case(MULTILINE_COMMENT)
                if(trim(token_stack_3(1))=="%".and. trim(token)=="%")then
                        global_state(1)=DEFAULT
                end if
                if(add_space)then
                string=trim(string)//char(32)//trim(token)
                add_space=.false.
                else
                string=trim(string)//trim(token)
                end if
        case(DEFAULT)
                select case(state(1))

                case(SET_INDEX)
                        if(trim(token)/="<space>")then
                                write(2,*) "module sw_index"
                                write(2,*) "implicit none"
                                k="integer,parameter::sw_idx_="//trim(token)
                                write(2,*) trim(k)
                                write(2,*) "end module sw_index"
                        end if
                case(WITH)
                        if(trim(token)/="<space>")then
                                string="call "//trim(token)//"("//trim(string)//")"
                                state(1)=DEFAULT  
                        end if
                case(PRINTING)
                        if(trim(token)/="<space>")then
                                string=trim(string)//trim(token)
                                c=""
                                x=0
                                do while(trim(c)/=trim(token))
                                        x=x+1
                                        if(x>size(variable_names))then
                                                exit
                                        end if
                                        c=trim(variable_names(x))
                                end do
                                if(x<=size(variable_names))then
                                        variable_in_use(x)=.true.
                                end if
                        end if
                case (DECLARE)
                        if(trim(token)/="<space>")then
                                call push_char_stack(token_stack_1,token) 
                                call push_stack(stack(1,:),UNKNOWN)
                                
                                x=1
                                var_in_use=variable_in_use(x)
                                do while(var_in_use)
                                        x=x+1 
                                        var_in_use=variable_in_use(x)
                                end do
                                variable_names(x)=token
                                variable_in_use(x) = .true.
                                variable_allocated(x)=.false.
                                state(1)=DIMS
                        end if
                case (ARG_NAMES)
                        select case(trim(token))
                        case (",")
                                                
                                        arg_counter=arg_counter+1
                        case default
                                if (trim(token)/="<space>")then
                                        do z=1,size(variable_names)
                                                if(trim(variable_names(z))=="<NONAME>")then
                                                        variable_names(z)=token
                                                        variable_in_use(z)=.true.
                                                        variable_allocated(z)=.true.
                                                        exit
                                                end if
                                        end do
                                        call push_char_stack(token_stack_5,token)

                                end if                       
                        end select


                case (ARG_DIMS)
                        select case(trim(token))
                        case (",")
                                if(state(3)/=NESTED_BRKT)then
                                                
                                        arg_counter=arg_counter+1
                                        func_dims_char(arg_counter)=""
                                else if (trim(token)/="<space>")then
                                        func_dims_char(arg_counter)=trim(func_dims_char(arg_counter))//trim(token)
                                end if
                        case default
                                if (trim(token)/="<space>")then
                                        func_dims_char(arg_counter)=trim(func_dims_char(arg_counter))//trim(token)
                                end if                       
                                end select

                case (DIMS)
                        select case(trim(token))
                        case (",")
                                if(state(3)/=NESTED_BRKT)then
                                        string=trim(string)//trim(token)

                                        dim_counter=dim_counter+1
                                else
                                        
                                        variable_dims_char(x,dim_counter)=trim(variable_dims_char(x,dim_counter))//trim(token)
                                end if
                        case default
                                if(state(3)/=NESTED_BRKT)then
                                        string=trim(string)//":"
                                        c=""
                                        x=1
                                        do while(x<=size(variable_names))
                                                c=trim(variable_names(x))

                                                if(x>size(variable_names).or.trim(token_stack_1(1))==trim(variable_names(x))) then
                                                        exit
                                                else 
                                                        x=x+1
                                                end if

                                        end do
                                        if(x<=size(variable_names)) then
                                                y=1
                                                do while(variable_dims_char(x,y)/="<NODIM>")
                                                        y=y+1
                                                end do
                                                if(trim(token)/="<space>")then
                                                        variable_dims_char(x,y)=token
                                                end if
                                        end if
                                else
                                        x=1
                                        do while(x<=size(variable_names))
                                                c=trim(variable_names(x))

                                                if(x>size(variable_names).or.trim(token_stack_1(1))==trim(variable_names(x))) then
                                                        exit
                                                else 
                                                        x=x+1
                                                end if

                                        end do

                                        variable_dims_char(x,dim_counter)=trim(variable_dims_char(x,dim_counter))//trim(token)  
                                end if
                        end select
                case (DEFAULT)
                        if(trim(token)/="<space>")then

                                call push_char_stack(token_stack_1,token) 
                                string=trim(string)//trim(token)
                                c=""
                                x=0
                                do while(trim(c)/=trim(token))
                                        x=x+1
                                        if(x>size(variable_names))then
                                                exit
                                        end if
                                        c=trim(variable_names(x))
                                end do
                                if(x<=size(variable_names))then
                                        variable_in_use(x)=.true.
                                end if
                        end if
                end select
                select case (state(3))
                case (ASSIGN)!ASSIGN IS GIVEN BY THE '=' TOKEN
                !PROBLEM: HOW TO SKIP OVER NUMBERS and comma in brackets
                !This step is pushing variable names to the second token stack
                !CURRENTLY WE HAVE A PROBLEM WHERE
                !THE DIMENSION NUMBERS AND COMMAS ARE PASSED TO TOKEN STACK 2
                !WHICH IS THEN FUCKING UP VARIABLE NAME DETECTION
                !WE NEED TO STACK ALL TOKENS BEFORE THE '=' TO TOKEN_STACK 2
                !WAIT! HOW IS VARIABLE NAMES BEING DETECTED
                !VARIABLE NAMES IS POPPING THE TOKEN SECOND TOKEN STACK
                !WHAT WE WANT TO DO IS STOP ADDING TO THE TOKEN STACK AFTER AND "=" IS FOUND
                case default
                        read(token,*,iostat=is_integer) int_num
                        read(token,*,iostat=is_real) int_num
                        if(is_integer/=0.and.trim(token)/="<space>")then
                                call push_char_stack(token_stack_2,token)
                        end if
                end select

        end select
end subroutine f_UNKNOWN
subroutine f_LET_BE(stack,string,token,state)
        character(len=2048),intent(inout)::string
        character(len=256),intent(inout)::token
        integer,dimension(:,:),intent(inout)::stack
        integer,dimension(:),intent(inout)::state

        call push_stack(stack(1,:),LET_BE)
        if(state(1)==DEFAULT)then 
                state(1)=DECLARE
        end if
end subroutine f_LET_BE









subroutine push_char_stack(stack,pushed_val)
        character(len=256),dimension(:),intent(inout)::stack
        character(len=256),intent(in)::pushed_val
        integer::x
        do x = size(stack),2,-1
                stack(x)=stack(x-1)
        end do

        stack(1)=pushed_val
end subroutine push_char_stack

subroutine pop_char_stack(stack,popped_val)
        character(len=256),dimension(:),intent(inout)::stack
        character(len=256),intent(out)::popped_val
        integer::x
        popped_val = stack(1)
        do x = 1,size(stack)-1
                stack(x)=stack(x+1)
        end do
        stack(size(stack))="<EMPTY>" 
end subroutine pop_char_stack



subroutine push_stack(stack,pushed_val)
        integer,dimension(:),intent(inout)::stack
        integer,intent(in)::pushed_val
        integer::x
        do x = size(stack),2,-1
                stack(x)=stack(x-1)
        end do

        stack(1)=pushed_val
end subroutine push_stack

subroutine pop_stack(stack,popped_val)
        integer,dimension(:),intent(inout)::stack
        integer,intent(out)::popped_val
        integer::x
        popped_val = stack(1)
        do x = 1,size(stack)-1
                stack(x)=stack(x+1)
        end do
        stack(size(stack))=0 
end subroutine pop_stack

subroutine pop_1D_hyperstack(hyperstack,substack,axis)
        integer,dimension(:,:),intent(inout)::hyperstack
        integer,dimension(:),intent(out)::substack
        integer,intent(in)::axis
        integer::x,y,dx,dy
        integer,dimension(2)::stack_shape
        stack_shape=shape(hyperstack)
        select case (axis)
        case(1)
                dx=1
                dy=0
                substack=hyperstack(1,:)
        case(2)
                dx=0
                dy=1
                substack=hyperstack(:,1)
        end select
        do x = 1,stack_shape(1)-dx
                do y = 1,stack_shape(2)-dy
                        hyperstack(x,y)=hyperstack(x+dx,y+dy)
                end do
        end do
        select case (axis)
        case(1)
                hyperstack(stack_shape(1),:)=0
        case(2)
                hyperstack(:,stack_shape(2))=0
        end select
end subroutine pop_1D_hyperstack
subroutine push_1D_hyperstack(hyperstack,substack,axis)
        integer,dimension(:,:),intent(inout)::hyperstack
        integer,dimension(:),intent(in)::substack
        integer,intent(in)::axis
        integer::x,y,dx,dy
        integer,dimension(2)::stack_shape
        stack_shape=shape(hyperstack)
        select case (axis)
        case(1)
                dx=1
                dy=0
        case(2)
                dx=0
                dy=1
        end select
        do x = stack_shape(1),1+dx,-1
                do y = stack_shape(2),1+dy,-1
                        hyperstack(x,y)=hyperstack(x-dx,y-dy)
                end do
        end do
        select case (axis)
        case(1)
                hyperstack(1,:)=substack
        case(2)
                hyperstack(2,:)=substack
        end select

end subroutine push_1D_hyperstack
subroutine consume(idx,line,token,token_flag,space_flag)
        implicit none
        character(len=2048),intent(in)::line
        character(len=256),intent(inout)::token
        integer,intent(inout)::idx
        logical,intent(out)::token_flag
        logical,intent(out)::space_flag
        space_flag=.false.
        select case (trim(line(idx:idx)))
                case (char(9))
                        token_flag = .true.
                        space_flag = .true.
                        token = token 
                        idx = idx +1
                case (char(32))
                        token_flag = .true.
                        space_flag = .true.
                        token = token 
                        idx = idx +1
                case (';')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = ';' 
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if
                case ('[')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '[' 
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if
                case (']')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = ']' 
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if
                case ('+')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '+' 
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if
                case ('-')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '-'
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if      
                case (',')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = ','
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if
                case (char(63))
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = char(63)
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if
                case ('*')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '*'
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if                        
                case ('=')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '='
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if                        
                case ('/')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '/'
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if                        

                case('(')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '('
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if                        
                case(')')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = ')'
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if                        
                 case("'")
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = "'"
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if                                                
                 case('"')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '"'
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if                                                
                case('!')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '!'
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if                                                
                case('%')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '%'
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if
                case('<')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '<'
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if                                                
                case('>')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '>'
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if                                              
		case('{')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '{'
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if                                                
                case('}')
                        if(trim(token)=='')then
                                token_flag = .true.
                                token = '}'
                                idx = idx +1
                        else
                                token_flag = .true.
                                token = token 
                        end if
                case default
                        token_flag = .false.
                        token = trim(token) // line(idx:idx)
                        idx = idx +1

       end select 

end subroutine consume


end program walk

