--!native
--!optimize 2

local Sets = {"k","M","B"}
local FirstOnes = {"", "U","D","T","Qd","Qn","Sx","Sp","Oc","No"}
local SecondOnes = {"", "De","Vt","Tg","qg","Qg","sg","Sg","Og","Ng"}
local ThirdOnes = {"", "Ce", "Du","Tr","Qa","Qi","Se","Si","Ot","Ni"}
local MultOnes = {
	"", "Mi","Mc","Na","Pi","Fm","At","Zp","Yc", "Xo", "Ve", "Me", 
	"Due", "Tre", "Te", "Pt", "He", "Hp", "Oct", "En", "Ic", "Mei", 
	"Dui", "Tri", "Teti", "Pti", "Hei", "Hp", "Oci", "Eni", "Tra","TeC",
	"MTc","DTc","TrTc","TeTc","PeTc","HTc","HpT","OcT","EnT","TetC","MTetc",
	"DTetc","TrTetc","TeTetc","PeTetc","HTetc","HpTetc","OcTetc","EnTetc","PcT",
	"MPcT","DPcT","TPCt","TePCt","PePCt","HePCt","HpPct","OcPct","EnPct","HCt",
	"MHcT","DHcT","THCt","TeHCt","PeHCt","HeHCt","HpHct","OcHct","EnHct","HpCt",
	"MHpcT","DHpcT","THpCt","TeHpCt","PeHpCt","HeHpCt","HpHpct","OcHpct","EnHpct",
	"OCt","MOcT","DOcT","TOCt","TeOCt","PeOCt","HeOCt","HpOct","OcOct","EnOct","Ent","MEnT",
	"DEnT","TEnt","TeEnt","PeEnt","HeEnt","HpEnt","OcEnt","EnEnt","Hect", "MeHect"}

local DefaultDigits = 2
local SuffixLimitExp = '9e1E14'

function new(sign: number, layer: number, exp: number): buffer
	local size = buffer.create(17)
	buffer.writei8(size, 0, sign)
	buffer.writef64(size, 1, layer)
	buffer.writef64(size, 9, exp)
	return size
end

local Zero: buffer = new(0, 0, 0)
local One: buffer = new(1, 0, 1)
local Nan: buffer = new(1, -0, 1)
local Inf: buffer = new(1, math.huge, 1)

local EN = {}

function EN.new(sign: number, layer: number, exp: number): buffer
	if sign == 0 and layer == 0 and exp == 0 then
		sign = 0
		layer = 0
		exp = 0
	elseif layer == math.huge or exp == math.huge then
		sign = 1
		layer = math.huge
		exp = 1
	elseif sign ~= sign then
		sign = 1
		layer = -0
		exp = 1
	else
		if layer == 0 then
			if exp < 0 then
				exp = -exp
				sign = -sign
			end
			if exp < 1e-10 then
				layer += 1
				exp = math.log10(exp)
			else
				local absE = math.abs(exp)

				if absE >= 1e10 then
					layer += 1
					exp = (exp < 0 and -1 or 1) * math.log10(absE)
				end
			end
		else
			local absE = math.abs(exp)
			local signE = math.sign(exp)
			while absE < 10 and layer > 0 do
				layer -= 1

				if layer == 0 then
					exp = math.pow(10, exp)
				else
					exp = signE * math.pow(10, absE)
					absE = math.abs(exp)
					signE = math.sign(exp)
				end
			end
			if layer == 0 then
				if exp < 0 then
					exp = -exp
					sign = -sign
				end
			elseif exp == 0 then
				sign = 0
			end
		end
	end
	local buff = buffer.create(17)
	buffer.writei8(buff, 0, sign)
	buffer.writef64(buff, 1, layer)
	buffer.writef64(buff, 9, exp)
	return buff
end

function EN.fromNumber(val: number): buffer
	local buff = buffer.create(17)
	if val == 0 then
		buffer.copy(buff, 0, Zero, 0, 17)
		return val
	elseif val ~= val then
		buffer.copy(buff, 0, Nan, 0, 17)
		return val
	elseif val > math.huge then
		buffer.copy(buff, 0, Inf, 0, 17)
		return val
	end
	buffer.writei8(buff, 0, math.sign(val))
	buffer.writef64(buff, 1, 0)
	buffer.writef64(buff, 9, math.abs(val))
	return buff
end

function EN.fromString(Value: string): buffer
	local buff = buffer.create(17)
	if Value == "NaN" then
		buffer.writei8(buff, 0, 1)
		buffer.writef64(buff, 1, -0)
		buffer.writef64(buff, 9, 1)
		return buff
	end
	if Value == "Inf" then
		buffer.writei8(buff, 0, 1)
		buffer.writef64(buff, 1, math.huge)
		buffer.writef64(buff, 9, 1)
		return buff
	end
	local semi = string.find(Value, ";", 1, true)
	if semi then
		local rawSign = tonumber(string.sub(Value, 1, semi - 1))
		local exp = tonumber(string.sub(Value, semi + 1))
		local sign = math.sign(rawSign)
		if sign == 0 then sign = 1 end
		local layer = math.abs(rawSign)
		buffer.writei8(buff, 0, sign)
		buffer.writef64(buff, 1, layer)
		buffer.writef64(buff, 9, exp)
		return buff
	end
	local ePos = string.find(Value, "e", 1, true)
	if ePos then
		local mantissa = tonumber(string.sub(Value, 1, ePos - 1))
		local exp = tonumber(string.sub(Value, ePos + 1))
		if not mantissa or not exp then error("Invalid scientific string") end
		local sign = math.sign(mantissa)
		if mantissa < 0 then mantissa = -mantissa end
		if mantissa == 0 then
			buffer.writei8(buff, 0, 0)
			buffer.writef64(buff, 1, 0)
			buffer.writef64(buff, 9, 0)
			return buff
		end
		local overflow = math.floor(math.log10(mantissa))
		if overflow > 0 then
			mantissa = mantissa / (10 ^ overflow)
			exp = exp + overflow
		end
		local layer = 0
		local newExp = 0
		if exp == 0 then
			layer = 0
			newExp = mantissa
		elseif exp < 0 then
			if exp < -100 then
				layer = 0
				newExp = 0
			else
				layer = 1
				newExp = math.log10(mantissa) + exp
			end
		else
			newExp = math.log10(mantissa) + exp
			layer = 1
			if newExp > 1e10 then
				newExp = math.log10(newExp)
				layer = layer + 1
			end
		end
		buffer.writei8(buff, 0, sign)
		buffer.writef64(buff, 1, layer)
		buffer.writef64(buff, 9, newExp)
		return buff
	end
	local num = tonumber(Value)
	if not num then error("Invalid number string") end
	local sign = math.sign(num)
	if num < 0 then num = -num end
	buffer.writei8(buff, 0, sign)
	buffer.writef64(buff, 1, 0)
	buffer.writef64(buff, 9, num)
	return buff
end

function EN.ensure(val: any): buffer
	local buff = buffer.create(17)
	if type(val) == 'buffer' then
		return val
	end
	if type(val) == 'string' then
		if val == "NaN" then
			buffer.writei8(buff, 0, 1)
			buffer.writef64(buff, 1, -0)
			buffer.writef64(buff, 9, 1)
			return buff
		end
		if val == "Inf" then
			buffer.writei8(buff, 0, 1)
			buffer.writef64(buff, 1, math.huge)
			buffer.writef64(buff, 9, 1)
			return buff
		end
		local semi = string.find(val, ";", 1, true)
		if semi then
			local rawSign = tonumber(string.sub(val, 1, semi - 1))
			local exp = tonumber(string.sub(val, semi + 1))
			local sign = math.sign(rawSign)
			if sign == 0 then sign = 1 end
			local layer = math.abs(rawSign)
			buffer.writei8(buff, 0, sign)
			buffer.writef64(buff, 1, layer)
			buffer.writef64(buff, 9, exp)
			return buff
		end
		local ePos = string.find(val, "e", 1, true)
		if ePos then
			local mantissa = tonumber(string.sub(val, 1, ePos - 1))
			local exp = tonumber(string.sub(val, ePos + 1))
			if not mantissa or not exp then error("Invalid scientific string") end
			local sign = math.sign(mantissa)
			if mantissa < 0 then mantissa = -mantissa end
			if mantissa == 0 then
				buffer.writei8(buff, 0, 0)
				buffer.writef64(buff, 1, 0)
				buffer.writef64(buff, 9, 0)
				return buff
			end
			local overflow = math.floor(math.log10(mantissa))
			if overflow > 0 then
				mantissa = mantissa / (10 ^ overflow)
				exp = exp + overflow
			end
			local layer = 0
			local newExp = 0
			if exp == 0 then
				layer = 0
				newExp = mantissa
			elseif exp < 0 then
				if exp < -100 then
					layer = 0
					newExp = 0
				else
					layer = 1
					newExp = math.log10(mantissa) + exp
				end
			else
				newExp = math.log10(mantissa) + exp
				layer = 1
				if newExp > 1e10 then
					newExp = math.log10(newExp)
					layer = layer + 1
				end
			end
			buffer.writei8(buff, 0, sign)
			buffer.writef64(buff, 1, layer)
			buffer.writef64(buff, 9, newExp)
			return buff
		end
		local num = tonumber(val)
		if not num then error("Invalid number string") end
		local sign = math.sign(num)
		if num < 0 then num = -num end
		buffer.writei8(buff, 0, sign)
		buffer.writef64(buff, 1, 0)
		buffer.writef64(buff, 9, num)
		return buff
	end
	if type(val) == 'number' then
		if val == 0 then
			buffer.copy(buff, 0, Zero, 0, 17)
			return buff
		elseif val ~= val then
			buffer.copy(buff, 0, Nan, 0, 17)
			return buff
		elseif val > math.huge then
			buffer.copy(buff, 0, Inf, 0, 17)
			return buff
		end
		buffer.writei8(buff, 0, math.sign(val))
		buffer.writef64(buff, 1, 0)
		buffer.writef64(buff, 9, math.abs(val))
		return buff
	end
end

function EN.maxAbs(val1: any, val2: any): buffer
	val1, val2 = EN.ensure(val1), EN.ensure(val2)
	if EN.cmpAbs(val1, val2) < 0 then
		return val2
	end
	return val1
end

function EN.cmpAbs(val1: any, val2: any): number
	local sign1, layer1, exp1 = buffer.readi8(val1, 0), buffer.readf64(val1, 1), buffer.readf64(val1, 9)
	local sign2, layer2, exp2 = buffer.readi8(val2, 0), buffer.readf64(val2, 1), buffer.readf64(val2, 9)
	local la = (exp1 > 0) and layer1 or -layer1
	local lb = (exp2 > 0) and layer2 or -layer2
	if la > lb then return 1
	elseif la < lb then return -1
	end
	if exp1 > exp2 then return 1
	elseif exp1 < exp2 then return -1
	end
	return 0
end

function EN.cmp(val1: any, val2: any): number
	val1, val2 = EN.ensure(val1), EN.ensure(val2)
	local sign1, layer1, exp1 = buffer.readi8(val1, 0), buffer.readf64(val1, 1), buffer.readf64(val1, 9)
	local sign2, layer2, exp2 = buffer.readi8(val2, 0), buffer.readf64(val2, 1), buffer.readf64(val2, 9)
	if sign1 > sign2 then return 1 elseif sign1 < sign2 then return -1 end
	return sign1 * EN.cmpAbs(val1, val2)
end

function EN.le(val1: any, val2: any): boolean
	return EN.cmp(val1, val2) == -1
end

function EN.me(val1: any, val2: any): boolean
	return EN.cmp(val1, val2) == 1
end

function EN.eq(val1: any, val2: any): boolean
	return EN.cmp(val1, val2) == 0
end

function EN.leeq(val1: any, val2: any)
	return not (EN.cmp(val1, val2) == 1)
end

function EN.meeq(val1: any, val2: any)
	return not (EN.cmp(val1, val2) == -1)
end

function EN.add(val1: any, val2: any): buffer
	val1, val2 = EN.ensure(val1), EN.ensure(val2)
	local s1, l1, e1 = buffer.readi8(val1, 0), buffer.readf64(val1, 1), buffer.readf64(val1, 9)
	local s2, l2, e2 = buffer.readi8(val2, 0), buffer.readf64(val2, 1), buffer.readf64(val2, 9)
	if (s1 == 1 and l1 == -0 and e1 == 1) or (s2 == 1 and l2 == -0 and e2 == 1) then
		buffer.copy(val1, 0, Nan, 0, 17)
		return val1
	end
	if (s1 == 1 and l1 == math.huge and e1 == 1) or (s2 == 1 and l2 == math.huge and e2 == 1) then
		buffer.copy(val1, 0, Inf, 0, 17)
		return val1
	end
	if s1 == 0 and l1 == 0 and e1 == 0 then
		buffer.copy(val1, 0, val2, 0, 17)
		return val1
	elseif s2 == 0 and l2 == 0 and e2 == 0 then
		buffer.copy(val1, 0, val1, 0, 17)
		return val1
	end
	if s1 == -s2 and l1 == l2 and e1 == e2 then
		buffer.copy(val1, 0, Zero, 0, 17)
		return val1
	end
	local aS, aL, aE, bS, bL, bE
	if EN.cmpAbs(val1, val2) > 0 then
		aS, aL, aE = s1, l1, e1
		bS, bL, bE = s2, l2, e2
	else
		aS, aL, aE = s2, l2, e2
		bS, bL, bE = s1, l1, e1
	end
	if aL >= 2 or bL >= 2 then
		buffer.copy(val1, 0, EN.maxAbs(val1, val2), 0, 17)
		return val1
	end
	if aL == 0 and bL == 0 then
		local sum = aS * aE + bS * bE
		buffer.writei8(val1, 0, math.sign(sum))
		buffer.writef64(val1, 1, 0)
		buffer.writef64(val1, 9, math.abs(sum))
		return val1
	end
	local layerA = aL * math.sign(aE)
	local layerB = bL * math.sign(bE)
	local msd = 15
	if layerA == 0 and layerB == -1 then
		if math.abs(bE - math.log10(aE)) > msd then
			buffer.writei8(val1, 0, aS)
			buffer.writef64(val1, 1, aL)
			buffer.writef64(val1, 9, aE)
			return val1
		end
		local magdif = 10 ^ (math.log10(aE) - bE)
		local mantissa = bS + aS * magdif
		buffer.writei8(val1, 0, math.sign(mantissa))
		buffer.writef64(val1, 1, 1)
		buffer.writef64(val1, 9, bE + math.log10(math.abs(mantissa)))
		return val1
	end
	if layerA == 1 and layerB == 0 then
		if math.abs(aE - math.log10(bE)) > msd then
			buffer.writei8(val1, 0, aS)
			buffer.writef64(val1, 1, aL)
			buffer.writef64(val1, 9, aE)
			return val1
		end
		local magdif = 10 ^ (aE - math.log10(bE))
		local mantissa = bS + aS * magdif
		buffer.writei8(val1, 0, math.sign(mantissa))
		buffer.writef64(val1, 1, 1)
		buffer.writef64(val1, 9, math.log10(bE) + math.log10(math.abs(mantissa)))
		return val1
	end
	if math.abs(aE - bE) > msd then
		buffer.writei8(val1, 0, aS)
		buffer.writef64(val1, 1, aL)
		buffer.writef64(val1, 9, aE)
		return val1
	end
	local magdif = 10 ^ (aE - bE)
	local mantissa = bS + aS * magdif
	buffer.writei8(val1, 0, math.sign(mantissa))
	buffer.writef64(val1, 1, 1)
	buffer.writef64(val1, 9, bE + math.log10(math.abs(mantissa)))
	return val1
end

function EN.sub(val1: any, val2: any): buffer
	val1, val2 = EN.ensure(val1), EN.ensure(val2)
	local s1, l1, e1 = buffer.readi8(val1, 0), buffer.readf64(val1, 1), buffer.readf64(val1, 9)
	local s2, l2, e2 = buffer.readi8(val2, 0), buffer.readf64(val2, 1), buffer.readf64(val2, 9)
	if (s1 == 1 and l1 == -0 and e1 == 1) or (s2 == 1 and l2 == -0 and e2 == 1) then
		buffer.copy(val1, 0, Nan, 0, 17)
		return val1
	end
	if (s1 == 1 and l1 == math.huge and e1 == 1) or
		(s2 == 1 and l2 == math.huge and e2 == 1) then
		buffer.copy(val1, 0, Inf, 0, 17)
		return val1
	end
	if s1 == 0 and l1 == 0 and e1 == 0 then
		buffer.writei8(val1, 0, -s2)
		buffer.writef64(val1, 1, l2)
		buffer.writef64(val1, 9, e2)
		return val1
	elseif s2 == 0 and l2 == 0 and e2 == 0 then
		return val1
	end
	if s1 == s2 and l1 == l2 and e1 == e2 then
		buffer.copy(val1, 0, Zero, 0, 17)
		return val1
	end
	local aS, aL, aE, bS, bL, bE
	local swap = EN.cmpAbs(val1, val2) < 0
	if not swap then
		aS, aL, aE = s1, l1, e1
		bS, bL, bE = s2, l2, e2
	else
		aS, aL, aE = s2, l2, e2
		bS, bL, bE = s1, l1, e1
	end
	if aL >= 2 or bL >= 2 then
		buffer.copy(val1, 0, EN.maxAbs(val1, val2), 0, 17)
		return val1
	end
	if aL == 0 and bL == 0 then
		local diff = (s1 * e1) - (s2 * e2)
		buffer.writei8(val1, 0, math.sign(diff))
		buffer.writef64(val1, 1, 0)
		buffer.writef64(val1, 9, math.abs(diff))
		return val1
	end
	local msd = 15
	local layerA = aL * math.sign(aE)
	local layerB = bL * math.sign(bE)
	if layerA == 0 and layerB == -1 then
		if math.abs(bE - math.log10(aE)) > msd then
			buffer.writei8(val1, 0, aS)
			buffer.writef64(val1, 1, aL)
			buffer.writef64(val1, 9, aE)
			return val1
		end
		local magdif = 10 ^ (math.log10(aE) - bE)
		local mantissa = (aS * magdif) - bS
		buffer.writei8(val1, 0, math.sign(mantissa))
		buffer.writef64(val1, 1, 1)
		buffer.writef64(val1, 9, bE + math.log10(math.abs(mantissa)))
		return val1
	end
	if layerA == 1 and layerB == 0 then
		if math.abs(aE - math.log10(bE)) > msd then
			buffer.writei8(val1, 0, aS)
			buffer.writef64(val1, 1, aL)
			buffer.writef64(val1, 9, aE)
			return val1
		end
		local magdif = 10 ^ (aE - math.log10(bE))
		local mantissa = (aS * magdif) - bS
		buffer.writei8(val1, 0, math.sign(mantissa))
		buffer.writef64(val1, 1, 1)
		buffer.writef64(val1, 9, math.log10(bE) + math.log10(math.abs(mantissa)))
		return val1
	end
	if math.abs(aE - bE) > msd then
		buffer.writei8(val1, 0, aS)
		buffer.writef64(val1, 1, aL)
		buffer.writef64(val1, 9, aE)
		return val1
	end
	local magdif = 10 ^ (aE - bE)
	local mantissa = (aS * magdif) - bS
	buffer.writei8(val1, 0, math.sign(mantissa))
	buffer.writef64(val1, 1, 1)
	buffer.writef64(val1, 9, bE + math.log10(math.abs(mantissa)))
	return val1
end

function EN.mul(val1: any, val2: any): buffer
	val1, val2 = EN.ensure(val1), EN.ensure(val2)
	local s1, l1, e1 = buffer.readi8(val1,0), buffer.readf64(val1,1), buffer.readf64(val1,9)
	local s2, l2, e2 = buffer.readi8(val2,0), buffer.readf64(val2,1), buffer.readf64(val2,9)
	local result = val1
	local sign = s1 * s2
	if (l1 == math.huge) or (l2 == math.huge) then
		buffer.copy(result,0,Inf,0,17)
		return result
	end
	if (s1 == 0 and l1 == 0 and e1 == 0) or
		(s2 == 0 and l2 == 0 and e2 == 0) then
		buffer.copy(result,0,Zero,0,17)
		return result
	end
	if l1 == l2 and e1 == -e2 then
		buffer.writei8(result,0,sign)
		buffer.writef64(result,1,0)
		buffer.writef64(result,9,1)
		return result
	end
	local aS,aL,aE,bS,bL,bE
	if (l1 > l2) or (l1 == l2 and math.abs(e1) > math.abs(e2)) then
		aS,aL,aE = s1,l1,e1
		bS,bL,bE = s2,l2,e2
	else
		aS,aL,aE = s2,l2,e2
		bS,bL,bE = s1,l1,e1
	end
	if aL == 0 and bL == 0 then
		local n = sign * aE * bE
		buffer.writei8(result,0,math.sign(n))
		buffer.writef64(result,1,0)
		buffer.writef64(result,9,math.abs(n))
		return result
	end
	if aL >= 3 or (aL - bL >= 2) then
		buffer.writei8(result,0,sign)
		buffer.writef64(result,1,aL)
		buffer.writef64(result,9,aE)
		return result
	end
	if aL == 1 and bL == 0 then
		buffer.writei8(result,0,sign)
		buffer.writef64(result,1,1)
		buffer.writef64(result,9,aE + math.log10(bE))
		return result
	end
	if aL == 1 and bL == 1 then
		buffer.writei8(result,0,sign)
		buffer.writef64(result,1,1)
		buffer.writef64(result,9,aE + bE)
		return result
	end
	if (aL == 2 and bL == 1) or (aL == 2 and bL == 2) then
		local tempS = math.sign(bE)
		local tempL = bL - 1
		local tempE = math.abs(bE)
		local baseS = math.sign(aE)
		local baseL = aL - 1
		local baseE = math.abs(aE)
		local nL, nE

		if baseL == tempL then
			nL = baseL
			nE = baseE + tempE
		else
			nL = math.max(baseL, tempL)
			nE = math.max(baseE, tempE)
		end
		buffer.writei8(result,0,sign)
		buffer.writef64(result,1,nL + 1)
		buffer.writef64(result,9,math.sign(nE) * math.abs(nE))
		return result
	end
	buffer.copy(result,0,Nan,0,17)
	return result
end

function EN.div(val1: any, val2: any): buffer
	val1, val2 = EN.ensure(val1), EN.ensure(val2)
	local s1,l1,e1 = buffer.readi8(val1,0), buffer.readf64(val1,1), buffer.readf64(val1,9)
	local s2,l2,e2 = buffer.readi8(val2,0), buffer.readf64(val2,1), buffer.readf64(val2,9)
	local result = val1
	local sign = s1 * s2
	if l1 == math.huge or l2 == math.huge then
		buffer.copy(result,0,Inf,0,17)
		return result
	end
	if s2 == 0 and l2 == 0 and e2 == 0 then
		buffer.copy(result,0,Inf,0,17)
		return result
	end
	if s1 == 0 and l1 == 0 and e1 == 0 then
		buffer.copy(result,0,Zero,0,17)
		return result
	end
	if l1 == l2 and e1 == e2 then
		buffer.writei8(result,0,sign)
		buffer.writef64(result,1,0)
		buffer.writef64(result,9,1)
		return result
	end
	local aS,aL,aE,bS,bL,bE
	if (l1 > l2) or (l1 == l2 and math.abs(e1) > math.abs(e2)) then
		aS,aL,aE = s1,l1,e1
		bS,bL,bE = s2,l2,e2
	else
		aS,aL,aE = s2,l2,e2
		bS,bL,bE = s1,l1,e1
		sign = s2 * s1
	end
	if aL == 0 and bL == 0 then
		local n = sign * (aE / bE)
		buffer.writei8(result,0,math.sign(n))
		buffer.writef64(result,1,0)
		buffer.writef64(result,9,math.abs(n))
		return result
	end
	if aL >= 3 or (aL - bL >= 2) then
		buffer.writei8(result,0,sign)
		buffer.writef64(result,1,aL)
		buffer.writef64(result,9,aE)
		return result
	end
	if aL == 1 and bL == 0 then
		buffer.writei8(result,0,sign)
		buffer.writef64(result,1,1)
		buffer.writef64(result,9,aE - math.log10(bE))
		return result
	end
	if aL == 1 and bL == 1 then
		buffer.writei8(result,0,sign)
		buffer.writef64(result,1,1)
		buffer.writef64(result,9,aE - bE)
		return result
	end
	if (aL == 2 and bL == 1) or (aL == 2 and bL == 2) then
		local baseL = aL - 1
		local baseE = math.abs(aE)

		local tempL = bL - 1
		local tempE = math.abs(bE)
		local nL, nE
		if baseL == tempL then
			nL = baseL
			nE = baseE - tempE
		else
			nL = math.max(baseL, tempL)
			nE = math.max(baseE, tempE)
		end
		buffer.writei8(result,0,sign)
		buffer.writef64(result,1,nL + 1)
		buffer.writef64(result,9,nE)
		return result
	end
	buffer.copy(result,0,Nan,0,17)
	return result
end

function EN.abslog10(val: any): buffer
	val = EN.ensure(val)
	local s, l, e = buffer.readi8(val,0), buffer.readf64(val,1), buffer.readf64(val,9)
	local result = val
	if s == 0 and l == 0 and e == 0 then
		buffer.copy(result,0,Nan,0,17)
		return result
	end
	if l > 0 then
		buffer.writei8(result,0,math.sign(e))
		buffer.writef64(result,1,l - 1)
		buffer.writef64(result,9,math.abs(e))
		return result
	end
	buffer.writei8(result,0,1)
	buffer.writef64(result,1,0)
	buffer.writef64(result,9,math.log10(math.abs(e)))
	return result
end

function EN.pow10(val: any): buffer
	val = EN.ensure(val)
	local s, l, e = buffer.readi8(val,0), buffer.readf64(val,1), buffer.readf64(val,9)
	local result = val
	if l == math.huge then
		buffer.copy(result,0,Inf,0,17)
		return result
	end
	if l == 0 then
		local power = s * e
		local nmag = 10 ^ power
		if nmag < 1.8e308 and math.abs(nmag) > 0.1 then
			buffer.writei8(result,0,1)
			buffer.writef64(result,1,0)
			buffer.writef64(result,9,nmag)
			return result
		else
			if s == 0 then
				buffer.copy(result,0,One,0,17)
				return result
			end
			buffer.writei8(result,0,s)
			buffer.writef64(result,1,1)
			buffer.writef64(result,9,math.log10(e))
			return result
		end
	end
	if s > 0 and e > 0 then
		buffer.writei8(result,0,s)
		buffer.writef64(result,1,l + 1)
		buffer.writef64(result,9,e)
		return result
	end
	if s < 0 and e > 0 then
		buffer.writei8(result,0,-s)
		buffer.writef64(result,1,l + 1)
		buffer.writef64(result,9,-e)
		return result
	end
	buffer.copy(result,0,One,0,17)
	return result
end

function EN.pow(val1: any, val2: any): buffer
	val1, val2 = EN.ensure(val1), EN.ensure(val2)
	local s1,l1,e1 = buffer.readi8(val1,0), buffer.readf64(val1,1), buffer.readf64(val1,9)
	local s2,l2,e2 = buffer.readi8(val2,0), buffer.readf64(val2,1), buffer.readf64(val2,9)
	local result = val1
	if s1 == 0 and l1 == 0 and e1 == 0 then
		buffer.copy(result,0,Zero,0,17)
		return result
	end
	if s1 == 1 and l1 == 0 and e1 == 1 then
		buffer.copy(result,0,One,0,17)
		return result
	end
	if s2 == 0 and l2 == 0 and e2 == 0 then
		buffer.copy(result,0,One,0,17)
		return result
	end
	if s2 == 1 and l2 == 0 and e2 == 1 then
		return result
	end
	local aS, aL, aE

	if l1 > 0 then
		aS = math.sign(e1)
		aL = l1 - 1
		aE = math.abs(e1)
	else
		aS = 1
		aL = 0
		aE = math.log10(math.abs(e1))
	end
	local mS = aS * s2
	local mL, mE
	if aL == 0 and l2 == 0 then
		local n = mS * aE * e2
		mS = math.sign(n)
		mL = 0
		mE = math.abs(n)
	elseif aL == 1 and l2 == 0 then
		mL = 1
		mE = aE + math.log10(e2)

	elseif aL == 1 and l2 == 1 then
		mL = 1
		mE = aE + e2
	else
		mL = math.max(aL, l2)
		mE = math.max(aE, e2)
	end
	local rS, rL, rE
	if mL == 0 then
		local power = mS * mE
		local nmag = 10 ^ power

		if nmag < 1.8e308 and math.abs(nmag) > 0.1 then
			rS = 1
			rL = 0
			rE = nmag
		else
			rS = mS
			rL = 1
			rE = mE
		end
	else
		if mS > 0 and mE > 0 then
			rS = mS
			rL = mL + 1
			rE = mE
		elseif mS < 0 and mE > 0 then
			rS = -mS
			rL = mL + 1
			rE = -mE
		else
			buffer.copy(result,0,One,0,17)
			return result
		end
	end
	if s1 == -1 then
		if l2 == 0 then
			if e2 % 2 == 1 then
				rS = -rS
			end
		end
	end
	buffer.writei8(result,0,rS)
	buffer.writef64(result,1,rL)
	buffer.writef64(result,9,rE)
	return result
end

local ln10 = 2.302585092994046
function EN.log(val: any, base: any?): buffer
	val = EN.ensure(val)
	local s,l,e = buffer.readi8(val,0), buffer.readf64(val,1), buffer.readf64(val,9)
	local result = val
	if s <= 0 or l ~= l then
		buffer.copy(result,0,Nan,0,17)
		return result
	end
	if base then
		base = EN.ensure(base)
		local bs,bl,be = buffer.readi8(base,0), buffer.readf64(base,1), buffer.readf64(base,9)
		if bs <= 0 or bl ~= bl then
			buffer.copy(result,0,Nan,0,17)
			return result
		end
		local xs,xl,xe = s,l,e
		local lnS, lnL, lnE
		if xl == 0 then
			lnS = 1
			lnL = 0
			lnE = math.log(xe)
		elseif xl == 1 then
			lnS = math.sign(xe)
			lnL = 0
			lnE = math.abs(xe) * ln10
		else
			lnS = math.sign(xe)
			lnL = xl - 1
			lnE = math.abs(xe)
		end
		local bnS, bnL, bnE
		if bl == 0 then
			bnS = 1
			bnL = 0
			bnE = math.log(be)
		elseif bl == 1 then
			bnS = math.sign(be)
			bnL = 0
			bnE = math.abs(be) * ln10
		else
			bnS = math.sign(be)
			bnL = bl - 1
			bnE = math.abs(be)
		end
		local sign = lnS * bnS
		if lnL == 0 and bnL == 0 then
			local n = sign * (lnE / bnE)
			buffer.writei8(result,0,math.sign(n))
			buffer.writef64(result,1,0)
			buffer.writef64(result,9,math.abs(n))
			return result
		end
		if lnL > bnL then
			buffer.writei8(result,0,sign)
			buffer.writef64(result,1,lnL)
			buffer.writef64(result,9,lnE)
			return result
		else
			buffer.writei8(result,0,sign)
			buffer.writef64(result,1,bnL)
			buffer.writef64(result,9,lnE - bnE)
			return result
		end
	end
	if l == 0 then
		buffer.writei8(result,0,1)
		buffer.writef64(result,1,0)
		buffer.writef64(result,9,math.log(e))
		return result
	end
	if l == 1 then
		buffer.writei8(result,0,math.sign(e))
		buffer.writef64(result,1,0)
		buffer.writef64(result,9,math.abs(e) * ln10)
		return result
	end
	buffer.writei8(result,0,math.sign(e))
	buffer.writef64(result,1,l - 1)
	buffer.writef64(result,9,math.abs(e))
	return result
end

local lne = 0.4342944819032518

function EN.exp(val: any): buffer
	val = EN.ensure(val)
	local s,l,e = buffer.readi8(val,0), buffer.readf64(val,1), buffer.readf64(val,9)
	local result = val
	if l == 0 then
		local power = s * e
		if e <= 709.7 then
			local n = math.exp(power)
			buffer.writei8(result,0,math.sign(n))
			buffer.writef64(result,1,0)
			buffer.writef64(result,9,math.abs(n))
			return result
		else
			buffer.writei8(result,0,1)
			buffer.writef64(result,1,1)
			buffer.writef64(result,9,power * lne)
			return result
		end
	end
	if l == 1 then
		buffer.writei8(result,0,1)
		buffer.writef64(result,1,2)
		buffer.writef64(result,9,s * (e + math.log10(math.abs(lne))))
		return result
	end
	buffer.writei8(result,0,1)
	buffer.writef64(result,1,l + 1)
	buffer.writef64(result,9,s * e)

	return result
end

function EN.toScientific(val: any, AllowOverflow: boolean?): string
	val = EN.ensure(val)
	AllowOverflow = AllowOverflow or true
	local s, l, e = buffer.readi8(val,0), buffer.readf64(val,1), buffer.readf64(val,9)
	if l > 2 then
		if AllowOverflow then return "" end
		return "Inf"
	end
	if l == 2 and e > 308 then
		return "Inf"
	end
	if s == 0 and l == 0 and e == 0 then
		return "0e0"
	end
	local mantissa, exponent
	if l == 0 then
		exponent = math.floor(math.log10(e))
		mantissa = s * e / (10 ^ exponent)
	elseif l == 1 then
		exponent = math.floor(e)
		mantissa = s * (10 ^ (e - exponent))
	else
		local expVal = 10 ^ e
		exponent = math.floor(expVal)
		mantissa = s * (10 ^ (expVal - exponent))
	end
	return mantissa .. "e" .. exponent
end

function EN.short(val: any, Digits: number): string
	Digits = Digits or DefaultDigits
	val = EN.ensure(val)
	local s, l, e = buffer.readi8(val,0), buffer.readf64(val,1), buffer.readf64(val,9)
	if s == 0 and l == 0 and e == 0 then return "0" end
	local function CutDigits(v, d)
		if d < 0 then return v end
		return math.floor(v * 10^d) / 10^d
	end
	local function isSmall()
		return l == 0 and e <= SuffixLimitExp
	end
	local mantissa, exponent
	if l == 0 then
		exponent = math.floor(math.log10(e))
		mantissa = s * e / (10^exponent)
	elseif l == 1 then
		exponent = math.floor(e)
		mantissa = s * (10^(e - exponent))
	else
		local expVal = 10^e
		exponent = math.floor(expVal)
		mantissa = s * (10^(expVal - exponent))
	end
	local mod3 = exponent % 3
	local expDiv3 = math.floor(exponent / 3) - 1
	if expDiv3 <= -1 then
		return tostring(CutDigits(mantissa * 10^mod3, Digits))
	end
	if expDiv3 < 3 then
		return tostring(CutDigits(mantissa * 10^mod3, Digits)) .. Sets[expDiv3 + 1]
	end
	if l >= 2 or expDiv3 >= 1000 then
		if s == 1 and l == 0 and e < 1 then
			local recipVal = buffer.create(17)
			buffer.writei8(recipVal, 0, 1)
			buffer.writef64(recipVal, 1, 0)
			buffer.writef64(recipVal, 9, 1/e)
			return "1 / " .. EN.shortBuf(recipVal, Digits)
		end
		local absExp = math.abs(e)
		return "E(" .. l .. ")" .. CutDigits(absExp, Digits)
	end
	local OutString = ""
	local function SuffixPartOne(n)
		local H = math.floor(n / 100); n = n % 100
		local T = math.floor(n / 10);  n = n % 10
		local O = math.floor(n)
		OutString = OutString .. FirstOnes[O+1] .. SecondOnes[T+1] .. ThirdOnes[H+1]
	end
	local function SuffixPartTwo(n)
		if n > 0 then n = n + 1 end
		if n > 1000 then n = n % 1000 end
		SuffixPartOne(n)
	end
	if expDiv3 < 1000 then
		SuffixPartOne(expDiv3)
		return tostring(CutDigits(mantissa * 10^mod3, Digits)) .. OutString
	end
	local maxPow = math.floor(math.log10(expDiv3)/3)
	for i=maxPow,0,-1 do
		if expDiv3 >= 10^(i*3) then
			SuffixPartTwo(math.floor(expDiv3 / 10^(i*3)) - 1)
			OutString = OutString .. MultOnes[i+1]
			expDiv3 = expDiv3 % 10^(i*3)
		end
	end
	return tostring(CutDigits(mantissa * 10^mod3, Digits)) .. OutString
end

function EN.root(Value, N) : buffer
	Value = EN.ensure(Value)
	N = EN.ensure(N)
	local sV, lV, eV = buffer.readi8(Value,0), buffer.readf64(Value,1), buffer.readf64(Value,9)
	local sN, lN, eN = buffer.readi8(N,0), buffer.readf64(N,1), buffer.readf64(N,9)
	local buf = buffer.create(17)
	if sN == 0 or lN == math.huge or sV < 0 and (lN == 0 and eN % 2 ~= 0) then
		buffer.copy(buf,0,Nan,0,17)
		return buf
	end
	if sV == 0 then
		buffer.copy(buf,0,Zero,0,17)
		return buf
	elseif sV == 1 and lV == 0 and eV == 1 then
		buffer.copy(buf,0,One,0,17)
		return buf
	elseif sN == 1 and lN == 0 and eN == 1 then
		buffer.copy(buf,0,Value,0,17)
		return buf
	end
	if lV == 0 and lN == 0 then
		local val = (sV * eV)^(1 / eN)
		buffer.writei8(buf,0,math.sign(val))
		buffer.writef64(buf,1,0)
		buffer.writef64(buf,9,math.abs(val))
		return buf
	end
	local layer = lV
	local exp = eV / eN
	local sign = sV
	if lV == 1 and lN == 0 then
		buffer.writei8(buf,0,sign)
		buffer.writef64(buf,1,1)
		buffer.writef64(buf,9,exp)
		return buf
	end
	buffer.writei8(buf,0,sign)
	buffer.writef64(buf,1,lV)
	buffer.writef64(buf,9,eV / eN)
	return buf
end

function EN.sqrt(val: any): buffer
	return EN.root(val, 2)
end

function EN.lbencode(enum) : number
	enum = EN.ensure(enum)
	if EN.eq(enum, 1) then return 1 end
	local s, l, e = buffer.readi8(enum,0), buffer.readf64(enum,1), buffer.readf64(enum,9)
	local mode = 0
	if s == -1 and l > 9999 and math.sign(e) == 1 then
		mode = 0
	elseif s == -1 and l < 9999 and math.sign(e) == 1 then
		mode = 1
	elseif s == -1 and l > 9999 and math.sign(e) == -1 then
		mode = 2
	elseif s == -1 and l < 9999 and math.sign(e) == -1 then
		mode = 3
	elseif s == 0 then
		return 4e18
	elseif s == 1 and l < 9999 and math.sign(e) == -1 then
		mode = 5
	elseif s == 1 and l > 9999 and math.sign(e) == -1 then
		mode = 6
	elseif s == 1 and l < 9999 and math.sign(e) == 1 then
		mode = 7
	elseif s == 1 and l > 9999 and math.sign(e) == 1 then
		mode = 8
	end
	local VAL = mode * 1e18
	if mode == 0 then
		local offset = (1e18 - ((math.log10(l + (math.log10(e)/10))) * 3.2440674117208e15))
		VAL = VAL + offset
	elseif mode == 1 then
		local offset = (1e18 - 0)  -- can adjust if needed
		VAL = VAL + (l * 1e14 + math.log10(e) * 1e13 + offset)
	elseif mode == 2 then
		local offset = (1e18 - 0)
		VAL = VAL + 1e18 - ((math.log10(l + math.log10(math.abs(e))/10) * 3.2440674117208e15)) + offset
	elseif mode == 3 then
		local offset = (1e18 - 0)
		VAL = VAL + (l * 1e14 + 1e14 - math.log10(math.abs(e)) * 1e13) + offset
	elseif mode == 5 then
		VAL = VAL + (l * 1e14 + 1e14 - math.log10(math.abs(e)) * 1e13)
	elseif mode == 6 then
		VAL = VAL + 1e18 - ((math.log10(l + math.log10(math.abs(e))/10) * 3.2440674117208e15))
	elseif mode == 7 then
		VAL = VAL + (l * 1e14 + math.log10(e) * 1e13)
	elseif mode == 8 then
		VAL = VAL + ((math.log10(l + math.log10(e)/10) * 3.2440674117208e15))
	end
	return VAL
end

function EN.lbdecode(enum: number) : buffer
	local buf = buffer.create(17)
	local function writeBuffer(sign, layer, exp)
		buffer.writei8(buf, 0, sign)
		buffer.writef64(buf, 1, layer)
		buffer.writef64(buf, 9, exp)
		return buf
	end
	if enum == 1 then return writeBuffer(1, 0, 1) end
	if enum == 2e18 then return writeBuffer(-1, 0, 1) end
	if enum == 3e18 then return writeBuffer(-1, 10000, -1) end
	if enum == 1e18 then return writeBuffer(-1, 0, -1) end
	if enum == 6e18 then return writeBuffer(1, 0, 1) end
	if enum == 7e18 then return writeBuffer(1, 10000, 1) end
	if enum == 5e18 then return writeBuffer(1, 10000, -1) end
	local mode = math.floor(enum / 1e18)
	local v, layers, e, sign
	if mode == 4 then
		return writeBuffer(0, 0, 0)
	end
	if mode == 0 then
		v = 1e18 - enum
		v = v / 3.2440674117208e15
		v = 10 ^ v
		layers = math.floor(v)
		e = 10 ^ (math.fmod(v, 1) * 10)
		sign = -1
	elseif mode == 8 then
		v = enum - 8e18
		v = v / 3.2440674117208e15
		v = 10 ^ v
		layers = math.floor(v)
		e = 10 ^ (math.fmod(v, 1) * 10)
		sign = 1
	elseif mode == 1 then
		v = 1e18 - enum
		layers = math.floor(v / 1e14)
		e = 10 ^ (math.fmod(v, 1e14) / 1e13)
		sign = -1
	elseif mode == 7 then
		v = enum - 7e18
		layers = math.floor(v / 1e14)
		e = 10 ^ (math.fmod(v, 1e14) / 1e13)
		sign = 1
	elseif mode == 2 then
		v = enum - 2e18
		v = v / 3.2440674117208e15
		v = 10 ^ v
		layers = math.floor(v)
		e = -10 ^ (math.fmod(v, 1) * 10)
		sign = -1
	elseif mode == 6 then
		v = 1e18 - (enum - 6e18)
		v = v / 3.2440674117208e15
		v = 10 ^ v
		layers = math.floor(v)
		e = -10 ^ (math.fmod(v, 1) * 10)
		sign = 1
	elseif mode == 5 then
		v = enum - 5e18
		layers = math.floor(v / 1e14)
		e = -10 ^ ((1e14 - math.fmod(v, 1e14)) / 1e13)
		sign = 1
	elseif mode == 3 then
		v = 1e18 - (enum - 3e18)
		layers = math.floor(v / 1e14)
		e = -10 ^ ((1e14 - math.fmod(v, 1e14)) / 1e13)
		sign = -1
	else
		return writeBuffer(0, 0, 0)
	end
	return writeBuffer(sign, layers, e)
end

function EN.maxBuy(val1, val2, multi)
	val1  = EN.ensure(val1)
	val2  = EN.ensure(val2)
	multi = EN.ensure(multi)
	local s1,l1,e1 = buffer.readi8(val1,0), buffer.readf64(val1,1), buffer.readf64(val1,9)
	local s2,l2,e2 = buffer.readi8(val2,0), buffer.readf64(val2,1), buffer.readf64(val2,9)
	local sm,lm,em = buffer.readi8(multi,0), buffer.readf64(multi,1), buffer.readf64(multi,9)
	if s1 <= 0 then
		return 0, val1
	end
	local log1 = (l1 == 0) and math.log10(e1) or e1
	local log2 = (l2 == 0) and math.log10(e2) or e2
	local logm = (lm == 0) and math.log10(em) or em
	if logm <= 0 then
		return 0, val1
	end
	local minLog = logm + math.log10(1 - 10^-logm)
	local divLog = log1 + minLog - log2
	local inLog  = (divLog > 16) and divLog or math.log10(10^divLog + 1)
	local totalAmount = math.floor(inLog / logm)
	if totalAmount <= 0 then
		return 0, val1
	end
	local mpLog  = totalAmount * logm
	local mpsLog = (mpLog > 16) and mpLog or math.log10(10^mpLog - 1)
	local costLog = mpsLog - minLog + log2
	buffer.writei8(val1,0,1)
	if l1 == 0 then
		buffer.writef64(val1,1,0)
		buffer.writef64(val1,9,10^costLog)
	else
		buffer.writef64(val1,1,1)
		buffer.writef64(val1,9,costLog)
	end
	return totalAmount, val1
end

return EN
