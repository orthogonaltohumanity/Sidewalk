_index_ 1

_func_

apply_rule sends logical[8],logical[3] to logical[1] st rule,n mapsto strip{
	n[1] and n[2] and n[3] =>{
		rule[1]=>{
			strip = true
		}
		not rule[1]=>{
			strip = false 
		}
	}
	n[1] and n[2] and not n[3] =>{
		rule[2]=>{
			strip = true
		}
		not rule[2]=>{
			strip = false 
		}
	}
	n[1] and not n[2] and n[3] =>{
		rule[3]=>{
			strip = true
		}
		not rule[3]=>{
			strip = false 
		}
	}
	n[1] and not n[2] and not n[3] =>{
		rule[4]=>{
			strip = true
		}
		not rule[4]=>{
			strip = false 
		}
	}
	not n[1] and n[2] and n[3] =>{
		rule[5]=>{
			strip = true
		}
		not rule[5]=>{
			strip = false 
		}
	}
	not n[1] and n[2] and not n[3] =>{
		rule[6]=>{
			strip = true
		}
		not rule[6]=>{
			strip = false 
		}
	}
	not n[1] and not n[2] and n[3] =>{
		rule[7]=>{
			strip = true
		}
		not rule[7]=>{
			strip = false 
		}
	}
	not(n[1] or n[2] or n[3]) =>{
		rule[8]=>{
			strip = true
		}
		not rule[8]=>{
			strip = false 
		}
	}
}


_init_

let bob be char[2,2]
let rule be logical[8]
let strip be logical[1000]
let tmp_strip be logical[1000]
let n be logical[3]
let visual be char[1000]
let i be integer[1]
let j be integer[1]
let t be integer[1]
let r be real[1]


rule[1]=false
rule[2]=false
rule[3]=false
rule[4]=true
rule[5]=true
rule[6]=true
rule[7]=true
rule[8]=false

%%
rule[1]=false
rule[2]=true
rule[3]=true
rule[4]=false
rule[5]=true
rule[6]=true
rule[7]=true
rule[8]=false
%%
rule[1]=false
rule[2]=true
rule[3]=false
rule[4]=true
rule[5]=true
rule[6]=false
rule[7]=true
rule[8]=false
t=1
i=1
j=1
n=false
strip=false
tmp_strip=true
visual=""
r=0

i=1
loop{
	sample_std_uni(r)
	r[1]>0.3=>{
		strip[i]=true	
	}
	r[1]<=0.3=>{
		strip[i]=false
	}
	i=i+1
	i[1]>1000=>{
		break
	}
}
strip=false
strip[500]=true

loop{
	t=t+1
	i=1
	tmp_strip = false
	;visual
	loop{
		i[1]=1=>{
			n[1]=strip[1000]
			n[2]=strip[i[1]]
			n[3]=strip[i[1]+1]
		}
		i[1]=1000=>{
			n[1]=strip[i[1]-1]
			n[2]=strip[i[1]]
			n[3]=strip[1]
		}
		i[1]!=1=>{
			i[1]!=1000=>{
				n[1]=strip[i[1]-1]
				n[2]=strip[i[1]]
				n[3]=strip[i[1]+1]
			}
		}
		
		map rule,n to tmp_strip[i[1]] with apply_rule 	

		tmp_strip[i[1]]=>{
			visual[i]="#"
		}

		not tmp_strip[i[1]]=>{
			visual[i]=" "
		}
		i=i+1
		i[1]>=1000=>{
			break
		}



	}
	strip=tmp_strip
	t[1]>500=>{
		break
	}
}
_uninit_
