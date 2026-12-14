
local function rep(w, rules)
    for i = 1, #rules, 2 do w = w:gsub(rules[i], rules[i + 1]) end
    return w
end

local function u8(str, map, keep)
    return str:gsub("[%z\1-\127\194-\244][\128-\191]*", function(c)
        return map[c] or c:lower():match(keep) or ""
    end)
end


-- 9.1 pronunciation-core repair:
-- Lua patterns do not support regex alternation (|). All multi-choice token
-- checks below use lookup tables or explicit Lua patterns so digraphs,
-- affricates, suffixes and language-specific transitions are recognized.
local function assemble(w, md)
    local tk, i = {}, 1
    while i <= #w do
        local s4, s3, s2, c = w:sub(i,i+3), w:sub(i,i+2), w:sub(i,i+1), w:sub(i,i)
        if s4 == "SHCH" then tk[#tk+1]="SH"; tk[#tk+1]="CH"; i=i+4
        elseif s3 == "YUU" or s3 == "ICH" then tk[#tk+1]=(s3=="ICH" and "C" or "YUU"); i=i+3
        elseif s3 == "SHP" or s3 == "SHT" then tk[#tk+1]="SH"; tk[#tk+1]=s3:sub(3,3); i=i+3
        elseif ({AI=true,UU=true,II=true,EI=true,OU=true,AO=true,OI=true,OO=true,AA=true,WA=true,WE=true,CH=true,SH=true,TS=true,DZ=true,TH=true,NY=true,LY=true})[s2] then tk[#tk+1]=s2; i=i+2
        elseif ({KW=true,KS=true,PF=true})[s2] then tk[#tk+1]=s2:sub(1,1); tk[#tk+1]=s2:sub(2,2); i=i+2
        elseif c == "'" and #tk > 0 then tk[#tk] = tk[#tk] .. "'"; i = i + 1
        else
            if c ~= "'" and (tk[#tk] ~= c or not c:match("[BCDFGHJKMNPQRSTVWYZ]")) then tk[#tk+1] = c end
            i = i + 1
        end
    end

    local cM = {
        B="b",D="d",F="p\\",G="g",H="h",J="dZ",K="k",M="m",N="n",P="p",R="4",S="s",T="t",W="w",Y="j",Z="z",
        CH="tS",SH="S",TS="ts",DZ="dz",TH="s",NY="J",LY="4'",C="C"
    }
    local vM = {
        A="a",E="e",I="i",O="o",U="M",AI="a i",UU="M",II="i",EI="e i",OU="o",
        AO="a o",OI="o i",OO="o",AA="a",YUU="j M",WA="w a",WE="w e"
    }

    local function cv(rc, v)
        local sf, c = rc:sub(-1) == "'", rc:gsub("'", "")
        if c == "TH" then return v == "i" and "t' s i" or "t s " .. v
        elseif c == "C" then return "C " .. (v == "M" and "i" or v)
        elseif c == "LY" or c == "NY" or c == "SH" or c == "CH" then return cM[c] .. " " .. v
        elseif md == "fra_qc" and (c == "T" or c == "D") and (v == "i" or v == "M") then return (c == "T" and "ts " or "dz ") .. v
        elseif (md == "fra" or md == "fra_qc") and c == "Z" then return "dZ " .. v
        elseif ({eng=true,spa=true,fra=true,fra_qc=true,ger=true})[md] and v == "i" and (c == "S" or c == "T" or c == "D") then return ({S="s i",T="t' i",D="d' i"})[c]
        elseif (md == "spa" or md == "ger") and c == "T" and v == "M" then return "t M"
        elseif (md == "fra" or md == "fra_qc") and v == "M" and (c == "T" or c == "D" or c == "N") then return ({T="t' M",D="d' M",N="J M"})[c]
        elseif ({S=true,T=true,D=true,Z=true,DZ=true,TS=true,H=true,N=true})[c] and (v == "i" or sf) then return ({S="S i",T="tS i",D="dZ i",Z="dZ i",DZ="dZ i",TS="tS i",H="C i",N="J i"})[c]
        elseif (c == "T" or c == "H") and v == "M" then return c == "T" and "ts M" or "p\\ M"
        elseif sf or (c:match("[KGPBRM]") and (v == "i" or v:sub(1,1) == "j" or ((md == "fra" or md == "fra_qc") and v == "M"))) then return cM[c] .. "' " .. v end
        return cM[c] .. " " .. v
    end

    local function isC(t) return t and cM[t:gsub("'", "")] ~= nil end
    local function hasV(p) for k = p, #tk do if vM[tk[k]] then return true end end return false end
    local function isOnsetCluster(c1, c2)
        local b1, b2 = c1:gsub("'", ""), c2:gsub("'", "")
        return (b1:match("^[PBTDKGF]$") and (b2 == "R" or b2 == "Y" or b2 == "W"))
            or (b1 == "S" and b2:match("^[PTKMNW]$"))
            or (b1 == "SH" and b2:match("^[PTKMNRLW]$"))
    end

    local syl, idx = {}, 1
    while idx <= #tk do
        local c, n, n2 = tk[idx], tk[idx+1], tk[idx+2]
        if vM[c] then
            syl[#syl+1] = vM[c]; idx = idx + 1
        elseif c == "N" and (not n or not vM[n]) then
            if #syl > 0 then syl[#syl] = syl[#syl] .. " N\\" else syl = { "N\\" } end; idx = idx + 1
        elseif isC(c) then
            local bc = c:gsub("'", "")
            if isC(n) and vM[n2] then
                if #syl > 0 and bc:match("^[RSMKPTZF]$") and not isOnsetCluster(c, n) then
                    syl[#syl] = syl[#syl] .. " " .. cM[bc]; idx = idx + 1
                else
                    syl[#syl+1] = cv(c, (bc == "T" or bc == "D") and "o" or "M"); idx = idx + 1
                end
            elseif vM[n] then
                syl[#syl+1] = cv(c, vM[n]); idx = idx + 2
            elseif not hasV(idx) and #syl > 0 then
                syl[#syl] = syl[#syl] .. " " .. cM[bc]; idx = idx + 1
            else
                syl[#syl+1] = cv(c, (bc == "T" or bc == "D") and "o" or (({CH=true,SH=true,C=true,J=true})[bc] and "i" or "M")); idx = idx + 1
            end
        else
            idx = idx + 1
        end
    end
    return syl
end

-- 1. ENGLISH (legacy intermediate phoneme representation; output adapter follows below)

function engToJpn(word, nextWord)
    local raw = word:lower():gsub("[^a-z']", "")
    if raw == "" then return {} end

    -- Connected-speech vowel shift for "the" ("the end" -> "z i", "the star" -> "z a")
    if raw == "the" then
        local nw = (nextWord or ""):lower():gsub("[^a-z]", "")
        if nw:match("^[aeiou]") and not nw:match("^u[ns]?i") and not nw:match("^eu") then
            return {"z i"}
        end
        return {"z a"}
    end


    -- Direct syllable-accurate dictionary for common English words (no ghost vowels)
    local ex = {
        ["i"]={"a i"}, ["i'm"]={"a i m"}, ["im"]={"a i m"}, ["i've"]={"a i p\\"}, ["ive"]={"a i p\\"},
        ["i'll"]={"a i 4"}, ["ill"]={"a i 4"}, ["i'd"]={"a i d"}, ["id"]={"a i d"},
        ["you"]={"j M"}, ["your"]={"j o 4"}, ["you're"]={"j o a"}, ["youre"]={"j o a"},
        ["he"]={"h i"}, ["she"]={"S i"}, ["we"]={"w i"}, ["they"]={"z e i"}, ["them"]={"z e m"}, ["their"]={"z e a"},
        ["this"]={"z i s"}, ["that"]={"z a t"}, ["these"]={"z i z"}, ["those"]={"z o M z"},
        ["there"]={"z e a"}, ["then"]={"z e n"}, ["than"]={"z a n"}, ["though"]={"z o M"}, ["through"]={"s 4 M"},
        ["the"]={"z a"}, ["a"]={"a"}, ["an"]={"a n"}, ["to"]={"t' M"}, ["into"]={"i n","t' M"}, ["of"]={"o p\\"},
        ["are"]={"a 4"}, ["were"]={"w a 4"}, ["was"]={"w a z"}, ["is"]={"i z"}, ["been"]={"b i n"},
        ["have"]={"h a p\\"}, ["has"]={"h a z"}, ["had"]={"h a d"}, ["do"]={"d' M"}, ["does"]={"d a z"}, ["done"]={"d a n"},
        ["go"]={"g o M"}, ["goes"]={"g o M z"}, ["gone"]={"g o n"}, ["come"]={"k a m"}, ["some"]={"s a m"},
        ["one"]={"w a n"}, ["two"]={"t' M"}, ["who"]={"h M"}, ["what"]={"w a t"}, ["where"]={"w e a"},
        ["when"]={"w e n"}, ["why"]={"w a i"}, ["how"]={"h a o"}, ["now"]={"n a o"}, ["know"]={"n o M"}, ["knew"]={"n' M"},
        ["new"]={"n' M"}, ["all"]={"o 4"}, ["always"]={"o 4","w e i z"}, ["never"]={"n e","p\\ a 4"}, ["ever"]={"e","p\\ a 4"},
        ["every"]={"e","p\\ 4 i"}, ["over"]={"o M","p\\ a 4"}, ["under"]={"a n","d a 4"}, ["again"]={"a","g e n"}, ["away"]={"a","w e i"},
        ["alone"]={"a","4 o M n"}, ["around"]={"a","4 a o n d"}, ["about"]={"a","b a o t"}, ["together"]={"t' M","g e","z a 4"},
        ["forever"]={"p\\ o","e","p\\ a 4"}, ["tonight"]={"t' M","n a i t"}, ["today"]={"t' M","d e i"}, ["tomorrow"]={"t' M","m o","4 o M"},
        ["love"]={"4 a p\\"}, ["heart"]={"h a 4 t"}, ["soul"]={"s o M 4"}, ["mind"]={"m a i n d"}, ["eyes"]={"a i z"},
        ["tears"]={"t' i a z"}, ["voice"]={"p\\ o i s"}, ["breath"]={"b 4 e s"}, ["breathe"]={"b 4 i z"},
        ["dream"]={"d 4 i m"}, ["world"]={"w a 4 d"}, ["word"]={"w a 4 d"}, ["work"]={"w a 4 k"},
        ["girl"]={"g a 4"}, ["boy"]={"b o i"}, ["friend"]={"p\\ 4 e n d"}, ["people"]={"p i","p o 4"},
        ["little"]={"4 i","t o 4"}, ["beautiful"]={"b' M","t' i","p\\ M 4"}, ["wonderful"]={"w a n","d a","p\\ M 4"},
        ["believe"]={"b i","4 i p\\"}, ["remember"]={"4 i","m e m","b a 4"}, ["heaven"]={"h e","p\\ e n"}, ["ocean"]={"o M","S a n"},
        ["angel"]={"e i n","dZ e 4"}, ["danger"]={"d e i n","dZ a 4"}, ["change"]={"tS e i n dZ"}, ["strange"]={"s t 4 e i n dZ"},
        ["water"]={"w o","t a 4"}, ["fire"]={"p\\ a i","a 4"}, ["wind"]={"w i n d"}, ["earth"]={"a 4 s"},
        ["star"]={"s t a 4"}, ["sky"]={"s k a i"}, ["fly"]={"p\\ 4 a i"}, ["cry"]={"k 4 a i"}, ["smile"]={"s m a i 4"},
        ["light"]={"4 a i t"}, ["night"]={"n a i t"}, ["right"]={"4 a i t"}, ["time"]={"t a i m"}, ["life"]={"4 a i p\\"},
        ["live"]={"4 i p\\"}, ["give"]={"g i p\\"}, ["good"]={"g M d"}, ["look"]={"4 M k"}, ["book"]={"b M k"},
        ["true"]={"t 4 M"}, ["blue"]={"b 4 M"}, ["music"]={"m' M","z i k"}, ["thought"]={"s o t"},
        ["enough"]={"i","n a p\\"}, ["laugh"]={"4 a p\\"}, ["young"]={"j a N\\"}, ["touch"]={"t a tS"}, ["blood"]={"b 4 a d"},
        ["shooting"]={"S M","t' i N\\"}, ["shining"]={"S a i","n i N\\"}, ["falling"]={"p\\ o","4 i N\\"}, ["dreaming"]={"d 4 i","m i N\\"}
    }
    if ex[raw] then return ex[raw] end

    local w = raw:gsub("'", "")

    -- Prefix & suffix boundary separation for cleaner multi-syllable splitting
    w = rep(w, {
        "^un([bcdfghjklmnpqrstvwxyz])","a n %1",
        "^re([bcdfghjklmnpqrstvwxyz])","4 i %1",
        "^dis([bcdfghjklmnpqrstvwxyz])","d' i s %1",
        "^con([bcdfghjklmnpqrstvwxyz])","k o N\\ %1",
        "^pre([bcdfghjklmnpqrstvwxyz])","p 4 i %1",
        "able$","a b o 4", "ingly$","i N\\ 4 i"
    })
	
    -- 1. Silent letters & digraphs
    w = rep(w, {
        "^kn","N", "^wr","R", "^ps","S", "^gn","N",
        "mb$","M", "mn$","M", "([aeiou])gh","%1",
        "tch","CH", "dge","J", "ck","K", "qu","KW", "wh","W", "ph","F"
    })

    -- 2. Consonants & Suffixes (no ghost vowels added)
    w = rep(w, {
        "^th([aeiou])","S%1", "([aeiou])th([aeiou])","%1Z%2", "th","S",
        "sh","SH", "ch","CH", "ng","NG",
        "tions$","SHONZ", "tion$","SHON",
        "([aeiou])sion$","%1JON", "sion$","SHON",
        "([tc])ian$","SHAN", "([tc])ious$","SHAS",
        "ture$","CHA", "([aeiou])sure$","%1JA", "ous$","AS",
        "ful$","FUR", "less$","RES", "ness$","NES", "ment$","MENT",
        "([bcdfghjklmnpqrstvwxyz])le$","%1OR",
        "ing$","ING",
        "([td])ed$","%1ID", "CHed$","CHT", "SHed$","SHT", "([kpsf])ed$","%1T", "Sed$","ST", "ed$","D",
        "ly$","RI"
    })

    -- 3. Magic-E vowel lengthening
    w = rep(w, {
        "a([bcdfghjklmnpqrstvwxyz])e$","EI%1",
        "e([bcdfghjklmnpqrstvwxyz])e$","II%1",
        "i([bcdfghjklmnpqrstvwxyz])e$","AI%1",
        "o([bcdfghjklmnpqrstvwxyz])e$","OU%1",
         "([rlj])u([bcdfghjklmnpqrstvwxyz])e$","%1UU%2", "CHu([bcdfghjklmnpqrstvwxyz])e$","CHUU%1", "SHu([bcdfghjklmnpqrstvwxyz])e$","SHUU%1",
        "u([bcdfghjklmnpqrstvwxyz])e$","YUU%1"
    })
    if #w > 2 then w = w:gsub("([bcdfghjklmnpqrstvwxyz])e$", "%1") end

    -- 4. Final 'y' and open-syllable 'u'
    w = w:match("^[^aeiouAEIOU]+y$") and w:gsub("y$", "AI") or w:gsub("([^aeiouAEIOU])y", "%1I")
    if not raw:match("^[bcs]ut") and not raw:match("^sun") and not raw:match("^und") then
        w = w:gsub("^u([bcdfghjklmnpqrstvwxyz][aeiouAEIOU])", "YUU%1")
        w = w:gsub("([bpmfvkgh])u([bcdfghjklmnpqrstvwxyz][aeiouAEIOU])", "%1YUU%2")
    end

    -- 5. Vowel Digraphs & R-Controlled Vowels
    w = rep(w, {
        "eigh","EI", "igh","AI", "ought","OT", "aught","OT",
         "ind$","AInd", "ild$","AIld", "old$","OUld", "olt$","OUlt", "ost$","OUst",
         "all","Oll", "alk","Olk", "alt","Olt", "wa([rs])","WO%1", "wor","WAR",
        "ear([bcdfghjklmnpqrstvwxyz])","AR%1", "ear$","IA", "eer","IA", "ere$","IA",
        "air","EA", "are$","EA", "oor","OA", "ore$","OA", "ire$","AIA", "our$","AWA",
        "ar","AR", "er","AR", "ir","AR", "ur","AR", "or","OR",
        "ook","UK", "oo","UU", "ee","II", "ea","II", "ai","EI", "ay","EI", "oa","OU", "ie","II",
         "([rlj])ew","%1UU", "CHew","CHUU", "SHew","SHUU", "ew","YUU", "ue","UU", "ui","UU",
        "ow(ing)$","OUing", "ow(ed)$","OUed", "ow(er)$","OUer", "ow(s)$","OUs", "ow$","OU",
        "ow","AO", "ou","AO", "oi","OI", "oy","OI", "au","O", "aw","O"
    })

    -- 6. Soft C/G, X, and collapse duplicate consonants
    w = rep(w, { "c([eiyEIY])","S%1", "g([eiyEIY])","J%1", "c","K", "x","KS" })
    w = w:gsub("([a-z])%1+", "%1")

    -- 7. Tokenize into the script's legacy intermediate phoneme representation (no Katakana padding).
    local cMap = {
        CH="tS", SH="S", KW="k w", KS="k s", NG="N\\",
        b="b", d="d", f="p\\", F="p\\", g="g", h="h", j="dZ", J="dZ",
        k="k", K="k", l="4", m="m", n="n", N="n", p="p", r="4", R="4",
        s="s", S="s", t="t", v="p\\", w="w", W="w", y="j", z="z", Z="z"
    }
    local vMap = {
        A="a", E="e", I="i", O="o", U="M",
        a="a", e="e", i="i", o="o", u="M",
        AI="a i", EI="e i", II="i", OU="o M", UU="M",
        AO="a o", OI="o i", YUU="j M", IA="i a", EA="e a", OA="o a", AIA="a i a", AWA="a w a"
    }

    local tk, p = {}, 1
    while p <= #w do
        local s3, s2, s1 = w:sub(p, p+2), w:sub(p, p+1), w:sub(p, p)
        if vMap[s3] then tk[#tk+1] = {t="V", v=vMap[s3]}; p = p + 3
        elseif vMap[s2] then tk[#tk+1] = {t="V", v=vMap[s2]}; p = p + 2
        elseif cMap[s2] then tk[#tk+1] = {t="C", v=cMap[s2]}; p = p + 2
        elseif vMap[s1] then tk[#tk+1] = {t="V", v=vMap[s1]}; p = p + 1
        elseif cMap[s1] then tk[#tk+1] = {t="C", v=cMap[s1]}; p = p + 1
        else p = p + 1 end
    end

    -- 8. Group into real English syllables with native VOCALOID Japanese consonant-vowel transitions
    local syls, i = {}, 1
    while i <= #tk do
        local onset = {}
        while i <= #tk and tk[i].t == "C" do
            onset[#onset+1] = tk[i].v
            i = i + 1
        end
        if i <= #tk and tk[i].t == "V" then
            local nuc = tk[i].v
            i = i + 1
            local coda = {}
            while i <= #tk and tk[i].t == "C" do
                if i + 1 <= #tk and tk[i+1].t == "V" then break end
                coda[#coda+1] = tk[i].v
                i = i + 1
            end

            -- Adjust onset consonant for authentic Japanese voicebank transitions (e.g. ti -> t' i, tu -> t' M)
            if #onset > 0 then
                local lastC = onset[#onset]
                local fv = nuc:sub(1, 1)
                if fv == "i" or fv == "j" then
                    if lastC == "t" then onset[#onset] = "t'"
                    elseif lastC == "d" then onset[#onset] = "d'"
                    elseif lastC == "h" then onset[#onset] = "C"
                    elseif lastC:match("^[kgpbm4n]$") then onset[#onset] = lastC .. "'" end
                    if fv == "j" and onset[#onset]:sub(-1) == "'" then nuc = nuc:sub(3) end
                elseif fv == "M" then
                    if lastC == "t" then onset[#onset] = "t'"
                    elseif lastC == "d" then onset[#onset] = "d'" end
                end
            end

            local part = {}
            for _, c in ipairs(onset) do part[#part+1] = c end
            part[#part+1] = nuc
            for _, c in ipairs(coda) do part[#part+1] = c end
            syls[#syls+1] = table.concat(part, " ")
        elseif #onset > 0 and #syls > 0 then
            syls[#syls] = syls[#syls] .. " " .. table.concat(onset, " ")
        end
    end
    return syls
end
-- 1B. DEDICATED ENGLISH -> SPANISH X-SAMPA (NO JAPANESE GHOST VOWELS)
function engToSpa(word)
    local raw = word:lower():gsub("[^a-z']", "")
    if raw == "" then return {} end

    -- Common English words mapped directly to Spanish (SynthV Phonemes) syllables
    local ex = {
        ["i"]={"a i"}, ["i'm"]={"a i m"}, ["im"]={"a i m"}, ["i've"]={"a i B"}, ["ive"]={"a i B"},
        ["i'll"]={"a i l"}, ["ill"]={"a i l"}, ["i'd"]={"a i D"}, ["id"]={"a i D"},
        ["a"]={"a"}, ["an"]={"a n"}, ["the"]={"d a"}, ["to"]={"t u"}, ["into"]={"i n","t u"},
        ["you"]={"j u"}, ["your"]={"j o r"}, ["you're"]={"j u r"}, ["are"]={"a r"}, ["were"]={"w e r"},
        ["was"]={"w a s"}, ["have"]={"x a B"}, ["has"]={"x a s"}, ["had"]={"x a D"},
        ["do"]={"d u"}, ["does"]={"d a s"}, ["done"]={"d a n"}, ["one"]={"w a n"}, ["two"]={"t u"},
        ["who"]={"x u"}, ["what"]={"w a t"}, ["where"]={"w e r"}, ["when"]={"w e n"}, ["why"]={"w a i"},
        ["how"]={"x a u"}, ["all"]={"o l"}, ["love"]={"l a B"}, ["come"]={"k a m"}, ["some"]={"s a m"},
        ["good"]={"g u D"}, ["look"]={"l u k"}, ["book"]={"b u k"}, ["world"]={"w e r l"}, ["word"]={"w e r D"},
        ["work"]={"w e r k"}, ["girl"]={"g e r l"}, ["bird"]={"b e r D"}, ["heart"]={"x a r t"},
        ["light"]={"l a i t"}, ["night"]={"n a i t"}, ["right"]={"r a i t"}, ["time"]={"t a i m"},
        ["life"]={"l a i f"}, ["smile"]={"s m a i l"}, ["star"]={"s t a r"}, ["sky"]={"s k a i"},
        ["fly"]={"f l a i"}, ["cry"]={"k r a i"}, ["true"]={"t r u"}, ["blue"]={"b l u"},
        ["new"]={"n u"}, ["music"]={"m j u","s i k"}, ["people"]={"p i","p o l"}, ["little"]={"l i","t o l"},
        ["water"]={"w o","t e r"}, ["fire"]={"f a i","e r"}, ["wind"]={"w i n d"}, ["earth"]={"e r s"},
        ["through"]={"s r u"}, ["though"]={"d o u"}, ["thought"]={"s o t"}, ["shooting"]={"tS u","t i n"},
        ["shining"]={"tS a i","n i n"}, ["falling"]={"f o","l i n"}, ["dreaming"]={"d r i","m i n"}
    }
    if ex[raw] then return ex[raw] end

    local w = raw:gsub("'", "")
    -- English orthographic rules -> Phonetic tokens
    w = rep(w, {
        "tch","CH", "ch","CH", "sh","CH", "th","S", "ph","F", "wh","W", "ck","K", "qu","KW", "ng","N",
        "oo","U", "ee","I", "ea","I", "ai","EI", "ay","EI", "oa","OU", "ie","I", "ue","U", "ui","U",
        "igh","AI", "ought","OT", "aught","OT", "all","OL", "alk","OK", "wor","WER", "our","OR",
        "ow(ing)$","OUing", "ow(ed)$","OUed", "ow(er)$","OUer", "ow(s)$","OUs", "ow$","OU",
        "ow","AU", "ou","AU", "oi","OI", "oy","OI", "au","O", "aw","O",
        "ar","AR", "er","ER", "ir","ER", "ur","ER", "or","OR"
    })
    -- Collapse double letters (e.g. "tt" -> "t", "ll" -> "l")
    w = w:gsub("([a-z])%1+", "%1")
    -- Silent final 'e'
    if #w > 2 then w = w:gsub("([bcdfghjklmnpqrstvwxyz])e$", "%1") end
    -- Final 'y' -> AI (monosyllables like "my") or I (multisyllables like "happy")
    w = w:match("^[^aeiouAEIOU]+y$") and w:gsub("y$", "AI") or w:gsub("y$", "I")
    -- Soft c/g and x
    w = rep(w, { "c([eiyEIY])","S%1", "g([eiyEIY])","CH%1", "c","K", "x","KS" })

    -- Map characters to Spanish (SynthV Phonemes) symbols
    local cMap = {
        CH="tS", SH="tS", KW="k w", KS="k s",
        b="b", d="d", f="f", g="g", h="x", j="tS", k="k", l="l",
        m="m", n="n", N="n", p="p", r="r", s="s", S="s", t="t",
        v="B", w="w", W="w", y="j", z="s"
    }
    local vMap = {
        A="a", E="e", I="i", O="o", U="u",
        a="a", e="e", i="i", o="o", u="u",
        AI="a i", EI="e i", OU="o u", AU="a u", OI="o i"
    }

    -- Tokenize into Consonant (C) and Vowel (V) units
    local tk, p = {}, 1
    while p <= #w do
        local s2, s1 = w:sub(p, p+1), w:sub(p, p)
        if vMap[s2] then tk[#tk+1] = {t="V", v=vMap[s2]}; p = p + 2
        elseif cMap[s2] then tk[#tk+1] = {t="C", v=cMap[s2]}; p = p + 2
        elseif vMap[s1] then tk[#tk+1] = {t="V", v=vMap[s1]}; p = p + 1
        elseif cMap[s1] then tk[#tk+1] = {t="C", v=cMap[s1]}; p = p + 1
        else p = p + 1 end
    end

    -- Group into natural Spanish syllables (Onset + Vowel + Coda) without adding ghost vowels
    local syls, i = {}, 1
    while i <= #tk do
        local onset = {}
        while i <= #tk and tk[i].t == "C" do
            onset[#onset+1] = tk[i].v
            i = i + 1
        end
        if i <= #tk and tk[i].t == "V" then
            local nuc = tk[i].v
            i = i + 1
            local coda = {}
            -- Grab trailing consonants that belong to this syllable's coda
            while i <= #tk and tk[i].t == "C" do
                -- If there is a vowel right after this consonant, leave it as onset for the next syllable
                if i + 1 <= #tk and tk[i+1].t == "V" then break end
                -- Keep only valid Spanish single codas (n, l, r, s, d, k, m, p, t) to avoid voicebank errors
                if #coda == 0 and tk[i].v:match("^[nlrsdkmptB]$") then
                    coda[#coda+1] = tk[i].v
                end
                i = i + 1
            end
            local part = {}
            for _, c in ipairs(onset) do part[#part+1] = c end
            part[#part+1] = nuc
            for _, c in ipairs(coda) do part[#part+1] = c end
            syls[#syls+1] = table.concat(part, " ")
        elseif #onset > 0 and #syls > 0 then
            -- Attach leftover word-final consonant to previous syllable if valid
            local lastC = onset[1]
            if lastC:match("^[nlrsdkmptB]$") then
                syls[#syls] = syls[#syls] .. " " .. lastC
            end
        end
    end
    return syls
end

-- 2. SLAVIC (RU / UK / BE)
function slavicToJpn(word, mode)
    local lg = (mode=="Russian" and "ru") or (mode=="Ukrainian" and "uk") or (mode=="Belarusian" and "be") or ((word:find("[ўЎ]") and "be") or (word:find("[їЇєЄґҐіІ]") and "uk") or "ru")
    local map = {
        ["А"]="a",["а"]="a",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",["Г"]=lg=="ru" and "g" or "h",["г"]=lg=="ru" and "g" or "h",
        ["Д"]="d",["д"]="d",["Е"]=lg=="uk" and "e" or "je",["е"]=lg=="uk" and "e" or "je",["Ё"]="jo",["ё"]="jo",
        ["Ж"]="zh",["ж"]="zh",["З"]="z",["з"]="z",["И"]=lg=="uk" and "y" or "i",["и"]=lg=="uk" and "y" or "i",
        ["Й"]="j",["й"]="j",["К"]="k",["к"]="k",["Л"]="l",["л"]="l",["М"]="m",["м"]="m",["Н"]="n",["н"]="n",
        ["О"]="o",["о"]="o",["П"]="p",["п"]="p",["Р"]="r",["р"]="r",["С"]="s",["с"]="s",["Т"]="t",["т"]="t",
        ["У"]="u",["у"]="u",["Ф"]="f",["ф"]="f",["Х"]="h",["х"]="h",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",
        ["Ш"]="sh",["ш"]="sh",["Щ"]=lg=="uk" and "shch" or "sh",["щ"]=lg=="uk" and "shch" or "sh",
        ["Ъ"]="",["ъ"]="",["Ы"]="y",["ы"]="y",["Ь"]="'",["ь"]="'",["Э"]="e",["э"]="e",["Ю"]="ju",["ю"]="ju",
        ["Я"]="ja",["я"]="ja",["І"]="i",["і"]="i",["Ї"]="ji",["ї"]="ji",["Є"]="je",["є"]="je",["Ґ"]="g",["ґ"]="g",["Ў"]="w",["ў"]="w"
    }
    local w = u8(word, map, "[%a']"); if w == "" then return {} end
    local irr = {
        chto={"S t o"},kto={"k t o"},ego={"j e","b o"},kogo={"k a","b o"},privet={"p' 4' i","b' e t"},spasibo={"s p a","S i","b a"},
        ljublju={"4' M","b' 4' M"},horosho={"h a","4 a","S o"},zdravstvujte={"z d 4 a","s t b M i","t' e"},shcho={"S tS o"},
        djakuju={"dZ a","k M","j M"},pryvit={"p 4 M","b' i t"},budlaska={"b M d","4 a","s k a"},ukrajina={"M","k 4 a","j i","n a"},
        shto={"S t o"},dzjakuj={"dZ a","k M i"},pryvitannie={"p 4 M","b' i","t a","J e"},belarus={"b' e","4 a","4 M s'"},kalilaska={"k a","4' i","4 a","s k a"}
    }
    if irr[w] then return irr[w] end
    if lg == "be" then w = rep(w, { "d(['i])","dz%1","dj([aeou])","dz'%1","t(['i])","ts%1","tj([aeou])","ts'%1" }) end
    w = rep(w, { "([bpmvftdnszlrkgh])'j([aeou])","%1Y%2","([bpmvftdnszlrkgh])j([aeou])","%1'%2","'","","shch","SHCH","dz","DZ","zh","Z","ch","CH","sh","SH","ts","TS" })
    if lg ~= "uk" then
        w = rep(w, { "([ZSH])i","%1E","TSi","TSE","DZ('?)$","TS%1" })
        w = w:gsub("([bvgdZz])('?)$", function(c, s) return ({b="p",v="f",g="k",d="t",z="s",Z="SH"})[c] .. s end)
    end
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="U",w="W",b="B",v="B",g="G",d="D",z="Z",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",f="F",h="H",j="Y"}), "slav")
end
-- 3. SPANISH (5 DIALECTS)
function spaToJpn(word, dia)
    local w = u8(word, {["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",["Ü"]="u",["ü"]="u",["Ñ"]="NY",["ñ"]="NY"}, "%a")
    if w == "" then return {} end
    local irr = { y={"i"},que={"k e"},quien={"k' i","e N\\"},quienes={"k' i","e","n e s"},por={"p o 4"},porque={"p o 4","k e"},hoy={"o i"},hay={"a i"},soy={"s o i"},muy={"m M i"} }
    if irr[w] then return irr[w] end
    local zT = (dia == "Castilian") and "TH" or "S"
    w = rep(w, { "qu([ei])","K%1","gu([ei])","G%1","g([ei])","H%1","c([ei])",zT.."%1","ch","CH","h","","j","H","z",zT,"v","B","x","KS","c","K" })
    w = (dia == "Rioplatense") and rep(w, {"ll","SH","^y([aeiou])","SH%1","([aeiou])y([aeiou])","%1SH%2"}) or rep(w, {"ll",dia=="Castilian" and "LY" or "Y","y","Y"})
    w = (dia == "Caribbean") and rep(w, {"rr","H","r([^aeiouAEIOU])","l%1","r$","l"}) or w:gsub("rr", "R")
    if dia == "Caribbean" or dia == "Rioplatense" or dia == "Andalusian" then w = rep(w, {"s([^aeiouAEIOU])","H%1","s$",""}) end
    if dia == "Andalusian" then w = rep(w, {"([ao])d([ao])$","%1%2","d$",""}) end
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y"}), "spa")
end

-- 4. FRENCH (STANDARD / CANADIAN + SUNG / SPOKEN + LIAISON)
function fraToJpn(word, style, nextWord)
    local map = {
        ["À"]="a",["à"]="a",["Â"]="a",["â"]="a",["Æ"]="e",["æ"]="e",["Ç"]="s",["ç"]="s",["É"]="e",["é"]="e",["È"]="e",["è"]="e",
        ["Ê"]="e",["ê"]="e",["Ë"]="e",["ë"]="e",["Î"]="i",["î"]="i",["Ï"]="i",["ï"]="i",["Ô"]="o",["ô"]="o",["Œ"]="e",["œ"]="e",
        ["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u",["Ü"]="u",["ü"]="u",["Ÿ"]="i",["ÿ"]="i"
    }
    local w = u8(word, map, "[%a']"); if w == "" then return {} end
    w = rep(w, { "^qu'","k","^([ldjmtsnc])'","%1" })
    local isQc, isSg, nextV = style:find("Canadian") ~= nil, style:find("Sung") ~= nil, false
    if nextWord then
        local nw = u8(nextWord, map, "%a")
        if nw:match("^[aeiouyh]") and not nw:match("^h[ao]ut") and not nw:match("^heros") then nextV = true end
    end
    local irr = {
        et={"e"},est={nextV and "e t" or "e"},es={"e"},les={nextV and "4 e z" or "4 e"},des={nextV and "d e z" or "d e"},
        mes={nextV and "m e z" or "m e"},tes={nextV and "t e z" or "t e"},ses={nextV and "s e z" or "s e"},ces={nextV and "s e z" or "s e"},
        je={"Z e"},tu={isQc and "ts M" or "t' M"},il={"i 4"},elle={"e 4"},on={nextV and "o n" or "o N\\"},
        nous={nextV and "n M z" or "n M"},vous={nextV and "b M z" or "b M"},ils={nextV and "i 4 z" or "i 4"},elles={nextV and "e 4 z" or "e 4"},
        un={nextV and "a n" or "a N\\"},une={"M","n e"},dans={nextV and "d a N\\ z" or "d a N\\"},sans={nextV and "s a N\\ z" or "s a N\\"},
        pour={"p M 4"},avec={"a","b e k"},oui={"w i"},moi={isQc and "m w e" or "m w a"},toi={isQc and "t w e" or "t w a"},
        soi={isQc and "s w e" or "s w a"},roi={isQc and "4 w e" or "4 w a"},voix={isQc and "b w e" or "b w a"},
        nuit={isQc and "n' M i t" or "n' M i"},amour={"a","m M 4"},coeur={"k a 4"},fleur={"p\\ 4 a 4"},monde={"m o N\\ d"},temps={"t a N\\"},toujours={"t M","Z M 4"}
    }
    if irr[w] then return irr[w] end
    if #w > 4 then w = w:gsub("ent$", "e") end
    if nextV then w = w:gsub("([sxz])$", "z"):gsub("([td])$", "t") end
    w = isQc and rep(w, {"([iu])t$","%1T","([bdghmpsxz])$",""}) or w:gsub("([bdghmpstxz])$", "")
    if not isSg and #w > 2 then w = w:gsub("([^aeiouy])e$", "%1") end
    w = rep(w, {
        "([aeiouy])[nm]([^aeiouyh])","%1N%2","([aeiouy])[nm]$","%1N","eau","O","au","O","ou","UU","oi",isQc and "WE" or "WA",
        "eu","E","oeu","E","ai","E","ei","E","qu","K","gu([eiy])","G%1","g([eiy])","Z%1","c([eiy])","S%1",
        "ch","SH","ph","F","gn","NY","ill","Y","h","","j","Z","v","B","x","KS","c","K","u","UU"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",y="I",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), isQc and "fra_qc" or "fra")
end

-- 5. GERMAN (STANDARD / AUSTRIAN / SWISS)
function gerToJpn(word, dia)
    local isSw = (dia == "Swiss")
    local w = u8(word, {["Ä"]="e",["ä"]="e",["Ö"]="e",["ö"]="e",["Ü"]="u",["ü"]="u",["ß"]="ss"}, "%a"); if w == "" then return {} end
    local irr = {
        ich={"i C"},dich={"d' i C"},mich={"m' i C"},sich={"z' i C"},nicht={"n' i C t"},und={"M n t"},ist={"i s t"},sind={"z' i n t"},
        wir={"b' i a"},ihr={"i a"},sie={"z' i"},ja={"j a"},nein={"n a i N\\"},danke={"d a N\\","k e"},bitte={"b' i","t e"},
        liebe={"4' i","b e"},herz={"h e 4 ts"},welt={"b e 4 t"},nacht={"n a h t"},tschuss={"tS M s"},hallo={"h a","4 o"},auf={"a o p\\"},wiedersehen={"b' i","d a","z e","e N\\"}
    }
    if irr[w] then return irr[w] end
    w = rep(w, {
        "sch","SH","tsch","CH","pf","PF","qu","KW","ck","K","tz","TS","^sp","SHP","^st","SHT","^ch",isSw and "H" or "K",
        "([ei])ch","%1ICH","ch","H","([aeiou])h","%1","ie","II","ei","AI","ai","AI","eu","OI","au","AO","er$",isSw and "ER" or "AA",
        "ig$",isSw and "IK" or "ICH","^s([aeiou])","Z%1","([aeiou])s([aeiou])","%1Z%2","v","F","w","B","z","TS","j","Y"
    }):gsub("([bdg])$", function(c) return ({b="p",d="t",g="k"})[c] end)
    return assemble(w:gsub("([a-z])", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "ger")
end

-- 6. KOREAN (AUTO-SPLIT)

local function hangulToRom(str)
    local ini = {"g","kk","n","d","tt","r","m","b","pp","s","ss","","j","jj","ch","k","t","p","h"}
    local med = {"a","ae","ya","yae","eo","e","yeo","ye","o","wa","wae","oe","yo","u","wo","we","wi","yu","eu","ui","i"}
    local fin = {"","k","k","k","n","n","n","t","l","l","l","l","l","l","l","l","m","p","p","t","t","ng","t","t","k","t","p","t"}
    return str:gsub("[\234-\237][\128-\191][\128-\191]", function(ch)
        local b1, b2, b3 = ch:byte(1, 3)
        local cp = (b1 - 224) * 4096 + (b2 - 128) * 64 + (b3 - 128)
        if cp >= 0xAC00 and cp <= 0xD7A3 then
            local s = cp - 0xAC00
            local i = math.floor(s / 588) + 1
            local m = math.floor((s % 588) / 28) + 1
            local f = (s % 28) + 1
            return ini[i] .. med[m] .. fin[f] .. " "
        end
        return ch
    end)
end

function korToJpn(word)
    word = hangulToRom(word)
    local w = word:gsub("[^%a]", ""):lower(); if w == "" then return {} end
    local vS = {yeo=1,yae=1,wae=1,eo=1,eu=1,ae=1,ya=1,yo=1,yu=1,ye=1,wa=1,oe=1,wo=1,we=1,wi=1,ui=1,a=1,o=1,u=1,i=1,e=1}
    local cS, tk, p = {kk=1,tt=1,pp=1,ss=1,jj=1,ch=1}, {}, 1
    while p <= #w do
        local s3, s2, s1 = w:sub(p,p+2), w:sub(p,p+1), w:sub(p,p)
        if vS[s3] then tk[#tk+1]={t="V",v=s3}; p=p+3 elseif vS[s2] then tk[#tk+1]={t="V",v=s2}; p=p+2 elseif vS[s1] then tk[#tk+1]={t="V",v=s1}; p=p+1
        elseif s2=="ng" or cS[s2] then tk[#tk+1]={t="C",v=s2}; p=p+2 else tk[#tk+1]={t="C",v=s1}; p=p+1 end
    end
    local out, idx, bM = {}, 1, {k="k",g="k",n="N\\",t="t",d="t",s="t",j="t",l="4",r="4",m="m",p="p",b="p",ng="N\\"}
    while idx <= #tk do
        local it, vw, cd = "", "", ""
        if tk[idx].t == "C" and tk[idx].v ~= "ng" then it = tk[idx].v; idx = idx + 1 end
        if idx <= #tk and tk[idx].t == "V" then vw = tk[idx].v; idx = idx + 1 elseif idx <= #tk then idx = idx + 1 end
        if idx <= #tk and tk[idx].t == "C" and (not (idx+1 <= #tk and tk[idx+1].t == "V") or tk[idx].v == "ng") then cd = tk[idx].v; idx = idx + 1 end
        local v = ({a="a",eo="o",o="o",u="M",eu="M",i="i",ae="e",e="e",ya="j a",yeo="j o",yo="j o",yu="j M",yae="j e",ye="j e",wa="w a",wae="w e",oe="w e",wo="w o",we="w e",wi="w i",ui="M i"})[vw] or vw
        local c = ({g="g",kk="k",k="k",n="n",d="d",tt="t",t="t",r="4",l="4",m="m",b="b",pp="p",p="p",s="s",ss="s",j="dZ",jj="tS",ch="tS",h="h",[""]=""})[it] or ""
        local fv = v:sub(1, 1)
        if c ~= "" and (fv == "i" or fv == "j") then c = ({s="S",d="dZ",t="tS",h="C"})[c] or (c:match("[kgpbmrn4]") and c.."'" or c); if fv == "j" and (c == "dZ" or c == "tS" or c == "S") then v = v:sub(3) end
        elseif c ~= "" and fv == "M" then c = ({h="p\\",t="ts",d="dz"})[c] or c end
        if v ~= "" then out[#out+1] = ((c ~= "") and (c .. " " .. v) or v) .. ((cd ~= "" and bM[cd]) and (" " .. bM[cd]) or "") end
    end
    return out
end

-- 7. CHINESE (MANDARIN PINYIN & CANTONESE JYUTPING/YALE - FIXED)
function chnToJpn(word, isCant)
    local toneMap = {
        ["ā"]="a",["á"]="a",["ǎ"]="a",["à"]="a",["Ā"]="a",["Á"]="a",["Ǎ"]="a",["À"]="a",
        ["ē"]="e",["é"]="e",["ě"]="e",["è"]="e",["Ē"]="e",["É"]="e",["Ě"]="e",["È"]="e",
        ["ī"]="i",["í"]="i",["ǐ"]="i",["ì"]="i",["Ī"]="i",["Í"]="i",["Ǐ"]="i",["Ì"]="i",
        ["ō"]="o",["ó"]="o",["ǒ"]="o",["ò"]="o",["Ō"]="o",["Ó"]="o",["Ǒ"]="o",["Ò"]="o",
        ["ū"]="u",["ú"]="u",["ǔ"]="u",["ù"]="u",["Ū"]="u",["Ú"]="u",["Ǔ"]="u",["Ù"]="u",
        ["ǖ"]="v",["ǘ"]="v",["ǚ"]="v",["ǜ"]="v",["Ǖ"]="v",["Ǘ"]="v",["Ǚ"]="v",["Ǜ"]="v"
    }
    local raw = u8(word, toneMap, "[%a1-9üÜvV]"):lower():gsub("ü", "v")
    if raw == "" then return {} end

    -- Split glued syllables (supports tone numbers e.g. "ni3hao3" or glued "zhongwen")
    local chunks = {}
    for seg in raw:gmatch("%a+[1-9]?") do
        if isCant then
            local p = 1
            while p <= #seg do
                local sub = seg:sub(p)
                local m = sub:match("^([bpmfdtnlgkhwzcsjy]?[gw]?h?[aeiou]+[iumnptk]?g?[1-9]?)")
                if m and #m > 0 then chunks[#chunks + 1] = m; p = p + #m
                else chunks[#chunks + 1] = seg:sub(p, p); p = p + 1 end
            end
        else
            local p = 1
            while p <= #seg do
                local sub = seg:sub(p)
                local m = sub:match("^(zh[aeiouv]+[ngr]*[1-9]?)")
                    or sub:match("^(ch[aeiouv]+[ngr]*[1-9]?)")
                    or sub:match("^(sh[aeiouv]+[ngr]*[1-9]?)")
                    or sub:match("^([bpmfdtnlgkhjqxrzcsyw][aeiouv]+[ngr]*[1-9]?)")
                    or sub:match("^([aeo][irn]*g?[1-9]?)")
                if m and #m > 0 then chunks[#chunks + 1] = m; p = p + #m
                else chunks[#chunks + 1] = seg:sub(p, p); p = p + 1 end
            end
        end
    end

    local out = {}
    for _, syl in ipairs(chunks) do
        local w = syl:gsub("[1-9]", "")
        local hasErhua = (not isCant and #w > 2 and w:sub(-1) == "r" and w ~= "er")
        if hasErhua then w = w:sub(1, -2) end

        if isCant then
            w = rep(w, { "([aeiou])h","%1", "^y","j", "^ch","c", "eui","eoi", "eu","oe" })
            if w == "m" then out[#out + 1] = "m"
            elseif w == "ng" then out[#out + 1] = "N\\"
            else
                local it, fn = "", w
                if w:sub(1, 2) == "ng" or w:sub(1, 2) == "gw" or w:sub(1, 2) == "kw" then
                    it = w:sub(1, 2); fn = w:sub(3)
                elseif w:sub(1, 1):match("[bpmfdtnlgkhwzcsj]") then
                    it = w:sub(1, 1); fn = w:sub(2)
                end

                local c = ({
                    b="p",p="p",m="m",f="p\\",d="t",t="t",n="n",l="4",g="k",k="k",ng="g",
                    h="h",gw="k w",kw="k w",w="w",z="dz",c="ts",s="s",j="j",[""]=""
                })[it] or ""
                local v = ({
                    aa="a",aai="a i",aau="a o",ai="a i",au="a o",e="e",ei="e i",i="i",iu="i M",
                    o="o",oi="o i",ou="o M",u="M",ui="M i",oe="o",eoi="o i",yu="j M",
                    aam="a m",aan="a N\\",aang="a N\\",am="a m",an="a N\\",ang="a N\\",
                    em="e m",en="e N\\",eng="e N\\",im="i m",["in"]="i N\\",ing="i N\\",
                    on="o N\\",ong="o N\\",un="M N\\",ung="o N\\",oeng="o N\\",eon="o N\\",yun="j M N\\",
                    aap="a p",aat="a t",aak="a k",ap="a p",at="a t",ak="a k",
                    ep="e p",et="e t",ek="e k",ip="i p",it="i t",ik="i k",
                    ot="o t",ok="o k",ut="M t",uk="o k",oek="o k",eot="o t",yut="j M t"
                })[fn] or fn

                if c == "" then
                    out[#out + 1] = v
                else
                    local fv = v:sub(1, 1)
                    if fv == "i" or fv == "j" then
                        c = ({ s="S", dz="dZ", ts="tS", t="tS", h="C" })[c] or (c:match("[kpnm4]") and c .. "'" or c)
                        if fv == "j" and (c == "dZ" or c == "tS" or c == "S" or c == "j") then v = v:sub(3) end
                    end
                    if (c == "h" or c == "p\\") and fv == "M" then c = "p\\"
                    elseif c == "t" and fv == "M" then c = "ts" end
                    out[#out + 1] = c .. " " .. v
                end
            end
        else
            -- Mandarin Pinyin
            local bz = { zhi="dZ M", chi="tS M", shi="S M", ri="4 M", zi="dz M", ci="ts M", si="s M" }
            if bz[w] then
                out[#out + 1] = bz[w] .. (hasErhua and " 4" or "")
            else
                local it, fn = "", w
                local head2 = w:sub(1, 2)
                if head2 == "zh" or head2 == "ch" or head2 == "sh" then
                    it = head2; fn = w:sub(3)
                elseif w:sub(1, 1):match("[bpmfdtnlgkhjqxrzcsyw]") then
                    it = w:sub(1, 1); fn = w:sub(2)
                end

                -- Standard Pinyin spelling rules (ju/qu/xu/yu -> v, y/w glides, iu/ui/un)
                if (it == "j" or it == "q" or it == "x" or it == "y") and fn:sub(1, 1) == "u" then
                    fn = "v" .. fn:sub(2)
                end
                if it == "y" then
                    if fn == "i" or fn == "in" or fn == "ing" or fn:sub(1, 1) == "v" then
                        it = ""
                    else
                        fn = "i" .. fn; it = ""
                    end
                elseif it == "w" then
                    if fn == "u" then
                        it = ""
                    else
                        fn = "u" .. fn; it = ""
                    end
                end
                if fn == "iu" then fn = "iou"
                elseif fn == "ui" then fn = "uei"
                elseif fn == "un" then fn = "uen" end

                local c = ({
                    b="p",p="p",m="m",f="p\\",d="t",t="t",n="n",l="4",g="k",k="k",h="h",
                    j="dZ",q="tS",x="S",zh="dZ",ch="tS",sh="S",r="4",z="dz",c="ts",s="s",[""]=""
                })[it] or ""

                local v = ({
                    a="a", o="o", e="o", er="a 4",
                    ai="a i", ei="e i", ao="a o", ou="o M",
                    an="a N\\", en="e N\\", ang="a N\\", eng="o N\\", ong="o N\\",
                    i="i", ia="j a", ie="j e", iao="j a o", iou="j o M",
                    ian="j e N\\", ["in"]="i N\\", iang="j a N\\", ing="i N\\", iong="j o N\\",
                    u="M", ua="w a", uo="w o", uai="w a i", uei="w e i",
                    uan="w a N\\", uen="w e N\\", uang="w a N\\", ueng="w o N\\",
                    v="j M", ve="j e", van="j e N\\", vn="j M N\\"
                })[fn] or fn

                if c == "" then
                    out[#out + 1] = v .. (hasErhua and " 4" or "")
                else
                    local fv = v:sub(1, 1)
                    if fv == "i" or fv == "j" then
                        c = ({ s="S", dz="dZ", ts="tS", t="tS", h="C" })[c] or (c:match("[kpmn4]") and c .. "'" or c)
                        if fv == "j" and (c == "dZ" or c == "tS" or c == "S") then v = v:sub(3) end
                    end
                    if c == "h" and fv == "M" then c = "p\\"
                    elseif c == "t" and fv == "M" then c = "ts" end
                    out[#out + 1] = c .. " " .. v .. (hasErhua and " 4" or "")
                end
            end
        end
    end
    return out
end
-- ============================================================================
-- 8. THAI ENGINE (RTGS / PHONETIC ROMANIZATION)
-- ============================================================================
-- 8. THAI (NATIVE + ROMANIZED)
function thaiToJpn(word)
    local tM = {
        ["ก"]="k",["ข"]="kh",["ฃ"]="kh",["ค"]="kh",["ฅ"]="kh",["ฆ"]="kh",["ง"]="ng",["จ"]="j",["ฉ"]="ch",["ช"]="ch",
        ["ซ"]="s",["ฌ"]="ch",["ญ"]="y",["ฎ"]="d",["ฏ"]="t",["ฐ"]="th",["ฑ"]="th",["ฒ"]="th",["ณ"]="n",["ด"]="d",
        ["ต"]="t",["ถ"]="th",["ท"]="th",["ธ"]="th",["น"]="n",["บ"]="b",["ป"]="p",["ผ"]="ph",["ฝ"]="f",["พ"]="ph",
        ["ฟ"]="f",["ภ"]="ph",["ม"]="m",["ย"]="y",["ร"]="r",["ล"]="l",["ว"]="w",["ศ"]="s",["ษ"]="s",["ส"]="s",
        ["ห"]="h",["ฬ"]="l",["อ"]="",["ฮ"]="h",["ะ"]="a",["ั"]="a",["า"]="a",["ำ"]="am",["ิ"]="i",["ี"]="i",
        ["ึ"]="ue",["ื"]="ue",["ุ"]="u",["ู"]="u",["เ"]="E",["แ"]="AE",["โ"]="O",["ใ"]="AI",["ไ"]="AI",["ฤ"]="ri"
    }
    local w = u8(word, tM, "[%a']"):gsub("([EAOI]+)([kngjchsydtnbpfmrlwh]+)", "%2%1"):lower()
    if w == "" then return {} end
    w = rep(w, {
        "khr","KR","khl","KL","khw","KW","phr","PR","phl","PL","thr","S","kh","K","ph","P","th","T","ch","CH","ng","NG","ny","NY",
        "uea","M a","ia","j a","ua","w a","ue","M","ae","e","oe","o","ao","a o","ai","a i","ay","a i","oi","o i","ui","M i","iu","i M","eo","e o"
    })
    local cM = { b="b",p="p",P="p",d="d",t="t",T="t",g="g",k="k",K="k",m="m",n="n",NG="g",f="p\\",s="s",S="s",h="h",j="dZ",CH="tS",r="4",l="4",w="w",y="j",NY="J" }
    local vM = { a="a",e="e",i="i",o="o",u="M",M="M" }
    local syls, p = {}, 1
    while p <= #w do
        local m = w:sub(p):match("^([bpPdtTgkKmnfsShjrlwy]?[GNRYHLW]?[aeiouM]+[aeiouM]?[ptkmnlwyNG]?)")
        if m and #m > 0 then syls[#syls + 1] = m; p = p + #m else syls[#syls + 1] = w:sub(p, p); p = p + 1 end
    end
    local out = {}
    for _, s in ipairs(syls) do
        local init, rest, c2 = "", s, s:sub(1, 2)
        if ({KR=true,KL=true,KW=true,PR=true,PL=true,CH=true,NG=true,NY=true})[c2] then init = c2; rest = s:sub(3)
        elseif cM[s:sub(1, 1)] then init = s:sub(1, 1); rest = s:sub(2) end
        local coda = ""
        if rest:sub(-2) == "NG" then coda = "N\\"; rest = rest:sub(1, -3)
        elseif #rest > 1 and rest:sub(-1):match("[ptkbdgmnl]") then
            coda = ({ p="p",b="p",t="t",d="t",k="k",g="k",m="m",n="N\\",l="N\\" })[rest:sub(-1)] or ""; rest = rest:sub(1, -2)
        end
        local v = vM[rest] or rest:gsub("[aeiouM]", function(x) return (vM[x] or x) .. " " end):gsub("%s+$", "")
        if v == "" then v = "a" end
        local c = (init == "KR" or init == "KL") and "k 4" or (init == "KW" and "k w") or ((init == "PR" or init == "PL") and "p 4") or (cM[init] or "")
        local fv = v:sub(1, 1)
        if c ~= "" and (fv == "i" or fv == "j") then c = ({ s="S", d="dZ", t="tS", h="C" })[c] or (c:match("^[kpmn4]$") and c .. "'" or c)
        elseif c == "h" and fv == "M" then c = "p\\" elseif c == "t" and fv == "M" then c = "ts" end
        out[#out + 1] = ((c ~= "") and (c .. " " .. v) or v) .. (coda ~= "" and (" " .. coda) or "")
    end
    return out
end
-- 9. ARABIC (NATIVE + ROMANIZED)
function araToJpn(word)
    local aM = {
        ["ا"]="a",["أ"]="a",["إ"]="i",["آ"]="a",["ب"]="b",["ت"]="t",["ث"]="th",["ج"]="j",["ح"]="H",["خ"]="kh",
        ["د"]="d",["ذ"]="dh",["ر"]="r",["ز"]="z",["س"]="s",["ش"]="sh",["ص"]="S",["ض"]="d",["ط"]="T",["ظ"]="Z",
        ["ع"]="a",["غ"]="gh",["ف"]="f",["ق"]="q",["ك"]="k",["ل"]="l",["م"]="m",["ن"]="n",["ه"]="h",["ة"]="a",
        ["و"]="w",["ي"]="y",["ى"]="a",["َ"]="a",["ِ"]="i",["ُ"]="u",["ً"]="an",["ٍ"]="in",["ٌ"]="un"
    }
    local w = u8(word, aM, "[%a'372589]"):lower(); if w == "" then return {} end
    w = rep(w, { "3'","G","gh","G","kh","H","7","H","5","H","sh","SH","th","S","dh","Z","3","A","2","","'","","q","K","9","S","6","T","8","K" })
    w = rep(w, { "aa","a","ee","i","ii","i","oo","o","uu","u","ay","a i","ai","a i","aw","a o","au","a o" })
    local cM = { b="b",t="t",T="t",j="dZ",H="h",G="g",d="d",r="4",z="z",Z="z",s="s",S="S",SH="S",f="p\\",K="k",k="k",l="4",m="m",n="n",h="h",w="w",y="j" }
    local vM = { a="a",e="e",i="i",o="o",u="M",A="a" }
    local tk, i = {}, 1
    while i <= #w do if w:sub(i, i + 1) == "SH" then tk[#tk + 1] = "SH"; i = i + 2 else tk[#tk + 1] = w:sub(i, i); i = i + 1 end end
    local out, idx = {}, 1
    while idx <= #tk do
        local c, n, n2 = tk[idx], tk[idx + 1], tk[idx + 2]
        if vM[c] then out[#out + 1] = vM[c]; idx = idx + 1
        elseif c == "n" and (not n or not vM[n]) then if #out > 0 then out[#out] = out[#out] .. " N\\" else out = { "N\\" } end; idx = idx + 1
        elseif cM[c] then
            local jc = cM[c]
            if n and vM[n] then
                local jv = vM[n]
                if jv == "i" then jc = ({ s="S", t="tS", d="dZ", h="C" })[jc] or (jc:match("^[kgpbm4]$") and jc .. "'" or jc)
                elseif jv == "M" then jc = ({ h="p\\", t="ts" })[jc] or jc end
                out[#out + 1] = jc .. " " .. jv; idx = idx + 2
            elseif not (n2 and vM[n2]) and #out > 0 then out[#out] = out[#out] .. " " .. jc; idx = idx + 1
            else out[#out + 1] = jc .. " " .. ((jc == "t" or jc == "d") and "o" or "M"); idx = idx + 1 end
        else idx = idx + 1 end
    end
    return out
end
-- 10. VIETNAMESE ENGINE
function vieToJpn(word, isSouth)
    local map = {
        ["À"]="a",["Á"]="a",["Ả"]="a",["Ã"]="a",["Ạ"]="a",["à"]="a",["á"]="a",["ả"]="a",["ã"]="a",["ạ"]="a",
        ["Ă"]="a",["Ằ"]="a",["Ắ"]="a",["Ẳ"]="a",["Ẵ"]="a",["Ặ"]="a",["ă"]="a",["ằ"]="a",["ắ"]="a",["ẳ"]="a",["ẵ"]="a",["ặ"]="a",
        ["Â"]="a",["Ầ"]="a",["Ấ"]="a",["Ẩ"]="a",["Ẫ"]="a",["Ậ"]="a",["â"]="a",["ầ"]="a",["ấ"]="a",["ẩ"]="a",["ẫ"]="a",["ậ"]="a",
        ["Đ"]="d",["đ"]="d",["È"]="e",["É"]="e",["Ẻ"]="e",["Ẽ"]="e",["Ẹ"]="e",["è"]="e",["é"]="e",["ẻ"]="e",["ẽ"]="e",["ẹ"]="e",
        ["Ê"]="e",["Ề"]="e",["Ế"]="e",["Ể"]="e",["Ễ"]="e",["Ệ"]="e",["ê"]="e",["ề"]="e",["ế"]="e",["ể"]="e",["ễ"]="e",["ệ"]="e",
        ["Ì"]="i",["Í"]="i",["Ỉ"]="i",["Ĩ"]="i",["Ị"]="i",["ì"]="i",["í"]="i",["ỉ"]="i",["ĩ"]="i",["ị"]="i",
        ["Ò"]="o",["Ó"]="o",["Ỏ"]="o",["Õ"]="o",["Ọ"]="o",["ò"]="o",["ó"]="o",["ỏ"]="o",["õ"]="o",["ọ"]="o",
        ["Ô"]="o",["Ồ"]="o",["Ố"]="o",["Ổ"]="o",["Ỗ"]="o",["Ộ"]="o",["ô"]="o",["ồ"]="o",["ố"]="o",["ổ"]="o",["ỗ"]="o",["ộ"]="o",
        ["Ơ"]="o",["Ờ"]="o",["Ớ"]="o",["Ở"]="o",["Ỡ"]="o",["Ợ"]="o",["ơ"]="o",["ờ"]="o",["ớ"]="o",["ở"]="o",["ỡ"]="o",["ợ"]="o",
        ["Ù"]="u",["Ú"]="u",["Ủ"]="u",["Ũ"]="u",["Ụ"]="u",["ù"]="u",["ú"]="u",["ủ"]="u",["ũ"]="u",["ụ"]="u",
        ["Ư"]="M",["Ừ"]="M",["Ứ"]="M",["Ử"]="M",["Ữ"]="M",["Ự"]="M",["ư"]="M",["ừ"]="M",["ứ"]="M",["ử"]="M",["ữ"]="M",["ự"]="M",
        ["Ỳ"]="i",["Ý"]="i",["Ỷ"]="i",["Ỹ"]="i",["Ỵ"]="i",["ỳ"]="i",["ý"]="i",["ỷ"]="i",["ỹ"]="i",["ỵ"]="i"
    }
    local w = u8(word, map, "%a")
    if w == "" then return {} end
    local init, rest = "", w
    if w:sub(1, 3) == "ngh" then init = "ng"; rest = w:sub(4)
    elseif ({ng=true,nh=true,ch=true,gh=true,gi=true,kh=true,ph=true,qu=true,th=true,tr=true})[w:sub(1, 2)] then init = w:sub(1, 2); rest = w:sub(3)
    elseif w:sub(1, 1):match("[bcdghklmnpqrstvx]") then init = w:sub(1, 1); rest = w:sub(2) end
    local iM = {
        b="b",c="k",k="k",q="k",qu="k w",d=isSouth and "j" or "z",gi=isSouth and "j" or "z",r=isSouth and "4" or "z",
        v=isSouth and "j" or "b",g="g",gh="g",h="h",kh="h",l="4",m="m",n="n",ng="g",nh="J",p="p",ph="p\\",
        s=isSouth and "S" or "s",x="s",t="t",th="t",tr="tS",ch="tS",[""]=""
    }
    local coda = ""
    if rest:sub(-2) == "nh" or rest:sub(-2) == "ng" then coda = "N\\"; rest = rest:sub(1, -3)
    elseif rest:sub(-2) == "ch" then coda = "k"; rest = rest:sub(1, -3)
    elseif #rest > 1 and rest:sub(-1):match("[ptcmn]") then
        coda = ({ p="p", t="t", c="k", m="m", n="N\\" })[rest:sub(-1)] or ""; rest = rest:sub(1, -2)
    end
    local vM = {
        a="a",e="e",i="i",y="i",o="o",u="M",M="M",ia="j a",ie="j e",ye="j e",ua="w a",uo="w o",Ma="M a",Mo="M o",
        ai="a i",ay="a i",ao="a o",au="a o",eo="e o",eu="e o",iu="i M",oi="o i",ui="M i",Mi="M i",
        oa="w a",oe="w e",ue="w e",uy="w i",ieu="j o M",yeu="j o M",uoi="w o i",Moi="M o i",oai="w a i",uya="w i a"
    }
    local v = vM[rest] or rest:gsub("[aeiouM]", function(x) return (vM[x] or x) .. " " end):gsub("%s+$", "")
    if v == "" then v = "a" end
    local c = iM[init] or ""
    if c == "" then return { v .. (coda ~= "" and (" " .. coda) or "") } end
    local fv = v:sub(1, 1)
    if fv == "i" or fv == "j" then
        c = ({ s="S", z="dZ", t="tS", h="C" })[c] or (c:match("^[kgpbm4]$") and c .. "'" or c)
        if fv == "j" and (c == "J" or c == "tS" or c == "dZ" or c == "S" or c == "j") then v = v:sub(3) end
    elseif c == "h" and fv == "M" then c = "p\\"
    elseif c == "t" and fv == "M" then c = "ts" end
    return { c .. " " .. v .. (coda ~= "" and (" " .. coda) or "") }
end
-- 11. HEBREW (NATIVE + ROMANIZED)
function hebToJpn(word)
    local hM = {
        ["א"]="a",["ב"]="v",["ג"]="g",["ד"]="d",["ה"]="h",["ו"]="o",["ז"]="z",["ח"]="kh",["ט"]="t",["י"]="i",
        ["כ"]="kh",["ך"]="kh",["ל"]="l",["מ"]="m",["ם"]="m",["נ"]="n",["ן"]="n",["ס"]="s",["ע"]="a",["פ"]="f",
        ["ף"]="f",["צ"]="ts",["ץ"]="ts",["ק"]="k",["ר"]="r",["ש"]="sh",["ת"]="t",
        ["ַ"]="a",["ָ"]="a",["ֶ"]="e",["ֵ"]="e",["ִ"]="i",["ֹ"]="o",["ֻ"]="u"
    }
    local w = u8(word, hM, "[%a']"):lower(); if w == "" then return {} end
    w = rep(w, {
        "'","", "sh","SH", "ch","H", "kh","H", "tz","TS", "ts","TS", "ph","F", "qu","K", "q","K", "c([ei])","S%1", "c","K",
        "([aeiou])h$","%1", "ei","EI", "ey","EI", "ai","AI", "ay","AI", "oi","OI", "oy","OI", "au","AO", "ou","OU", "oo","UU", "ee","II"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",y="Y",z="Z"}), "heb")
end

-- 12. HINDI (DEVANAGARI + ROMANIZED)
function hinToJpn(word)
    local dM = {
        ["अ"]="a",["आ"]="aa",["इ"]="i",["ई"]="ii",["उ"]="u",["ऊ"]="uu",["ऋ"]="ri",["ए"]="e",["ऐ"]="ai",["ओ"]="o",["औ"]="au",
        ["क"]="ka",["ख"]="kha",["ग"]="ga",["घ"]="gha",["ङ"]="nga",["च"]="cha",["छ"]="chha",["ज"]="ja",["झ"]="jha",["ञ"]="nya",
        ["ट"]="ta",["ठ"]="tha",["ड"]="da",["ढ"]="dha",["ण"]="na",["त"]="ta",["थ"]="tha",["द"]="da",["ध"]="dha",["न"]="na",
        ["प"]="pa",["फ"]="pha",["ब"]="ba",["भ"]="bha",["म"]="ma",["य"]="ya",["र"]="ra",["ल"]="la",["व"]="va",["श"]="sha",
        ["ष"]="sha",["स"]="sa",["ह"]="ha",["ा"]="A",["ि"]="I",["ी"]="II",["ु"]="U",["ू"]="UU",["े"]="E",["ै"]="AI",
        ["ो"]="O",["ौ"]="AO",["्"]="*",["ं"]="n",["ँ"]="n",["ः"]="h"
    }
    local w = u8(word, dM, "%a"):gsub("a([AIUEO*]+)", "%1"):gsub("%*", ""):lower(); if w == "" then return {} end
    w = rep(w, {
        "chh","CH", "ch","CH", "sh","SH", "kh","K", "gh","G", "jh","J", "th","T", "dh","D", "ph","F", "bh","B",
        "aa","AA", "ee","II", "ii","II", "oo","UU", "uu","UU", "ai","EI", "au","AO", "ri","RI", "q","K", "x","KS", "c","K"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",y="Y",z="Z"}), "hin")
end
-- 13. URDU (PERSO-ARABIC + ROMANIZED)
function urdToJpn(word)
    local uM = {
        ["ا"]="a",["آ"]="aa",["ب"]="b",["پ"]="p",["ت"]="t",["ٹ"]="t",["ث"]="s",["ج"]="j",["چ"]="ch",["ح"]="h",["خ"]="kh",
        ["د"]="d",["ڈ"]="d",["ذ"]="z",["ر"]="r",["ڑ"]="r",["ز"]="z",["ژ"]="zh",["س"]="s",["ش"]="sh",["ص"]="s",["ض"]="z",
        ["ط"]="t",["ظ"]="z",["ع"]="a",["غ"]="gh",["ف"]="f",["ق"]="k",["ک"]="k",["گ"]="g",["ل"]="l",["م"]="m",["ن"]="n",
        ["ں"]="n",["و"]="o",["ہ"]="h",["ھ"]="h",["ۃ"]="a",["ی"]="i",["ے"]="e",["َ"]="a",["ِ"]="i",["ُ"]="u",["ّ"]=""
    }
    local w = u8(word, uM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "chh","CH","ch","CH","sh","SH","zh","Z","kh","H","gh","G","ph","F","bh","B","th","T","dh","D","jh","J",
        "aa","AA","ee","II","ii","II","oo","UU","uu","UU","ai","EI","au","AO","q","K","c","K"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",y="Y",z="Z"}), "urd")
end

-- 14. MONGOLIAN (CYRILLIC + ROMANIZED)
function monToJpn(word)
    local mM = {
        ["А"]="a",["а"]="a",["Б"]="b",["б"]="b",["В"]="w",["в"]="w",["Г"]="g",["г"]="g",["Д"]="d",["д"]="d",["Е"]="ye",["е"]="ye",
        ["Ё"]="yo",["ё"]="yo",["Ж"]="j",["ж"]="j",["З"]="dz",["з"]="dz",["И"]="i",["и"]="i",["Й"]="i",["й"]="i",["К"]="k",["к"]="k",
        ["Л"]="l",["л"]="l",["М"]="m",["м"]="m",["Н"]="n",["н"]="n",["О"]="o",["о"]="o",["Ө"]="o",["ө"]="o",["П"]="p",["п"]="p",
        ["Р"]="r",["р"]="r",["С"]="s",["с"]="s",["Т"]="t",["т"]="t",["У"]="u",["у"]="u",["Ү"]="u",["ү"]="u",["Ф"]="f",["ф"]="f",
        ["Х"]="h",["х"]="h",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",["Ш"]="sh",["ш"]="sh",["Щ"]="sh",["щ"]="sh",
        ["Ъ"]="",["ъ"]="",["Ы"]="i",["ы"]="i",["Ь"]="'",["ь"]="'",["Э"]="e",["э"]="e",["Ю"]="yu",["ю"]="yu",["Я"]="ya",["я"]="ya"
    }
    local w = u8(word, mM, "[%a']"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ts","TS","ch","CH","sh","SH","dz","DZ","kh","H","yu","YUU","ya","YA","yo","YO","ye","YE",
        "aa","AA","ee","EE","ii","II","oo","OO","uu","UU","ai","AI","oi","OI","ui","UI","'",""
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="W",w="W",y="Y",z="Z"}), "mon")
end

-- 15. FINNISH
function finToJpn(word)
    local w = u8(word, {["Ä"]="a",["ä"]="a",["Ö"]="o",["ö"]="o",["Å"]="o",["å"]="o",["Š"]="sh",["š"]="sh",["Ž"]="zh",["ž"]="zh"}, "%a"):lower()
    if w == "" then return {} end
    w = rep(w, {
        "ng","N","nk","NK","sh","SH","zh","Z","aa","AA","ee","EE","ii","II","oo","OO","uu","UU","yy","II",
        "ai","AI","ei","EI","oi","OI","ui","UI","yi","II","au","AO","eu","EU","ou","OU","iu","IU","ie","IE","uo","UO","yo","YO",
        "qu","KV","q","K","c([ei])","S%1","c","K","x","KS","z","TS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="I",b="B",d="D",f="F",g="G",h="H",j="Y",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="B"}), "fin")
end

-- 16 & 17. SWEDISH & NORWEGIAN
function scandToJpn(word, isNo)
    local w = u8(word, {["Å"]="o",["å"]="o",["Ä"]="e",["ä"]="e",["Æ"]="e",["æ"]="e",["Ö"]="o",["ö"]="o",["Ø"]="o",["ø"]="o"}, "%a"):lower()
    if w == "" then return {} end
    w = rep(w, {
        "skj","SH","stj","SH","sch","SH","sj","SH","rs","SH","kj","C","tj","C",
        "sk([eiy])","SH%1","k([eiy])","C%1","g([eiy])","Y%1","dj","Y","gj","Y","hj","Y","lj","Y",
        "ng","N","nk","NK","ei","EI","ai","AI","au","AO","oi","OI","oy","OI","qu","KV","q","K","c([ei])","S%1","c","K","x","KS","z","S"
    })
    if not isNo then w = w:gsub("([aeo])g$", "%1I") end
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="I",b="B",d="D",f="F",g="G",h="H",j="Y",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="B"}), isNo and "nor" or "swe")
end
-- 18. BENGALI (NATIVE SCRIPT + ROMANIZED)
function benToJpn(word)
    local bM = {
        ["অ"]="o",["আ"]="aa",["ই"]="i",["ঈ"]="ii",["উ"]="u",["ঊ"]="uu",["ঋ"]="ri",["এ"]="e",["ঐ"]="oi",["ও"]="o",["ঔ"]="ou",
        ["ক"]="k",["খ"]="kh",["গ"]="g",["ঘ"]="gh",["ঙ"]="ng",["চ"]="ch",["ছ"]="chh",["জ"]="j",["ঝ"]="jh",["ঞ"]="n",
        ["ট"]="t",["ঠ"]="th",["ড"]="d",["ঢ"]="dh",["ণ"]="n",["ত"]="t",["থ"]="th",["দ"]="d",["ধ"]="dh",["ন"]="n",
        ["প"]="p",["ফ"]="f",["ব"]="b",["ভ"]="bh",["ম"]="m",["য"]="j",["র"]="r",["ল"]="l",["শ"]="sh",["ষ"]="sh",
        ["স"]="s",["হ"]="h",["ড়"]="r",["ঢ়"]="rh",["য়"]="y",["া"]="A",["ি"]="I",["ী"]="II",["ু"]="U",["ূ"]="UU",
        ["ৃ"]="RI",["ে"]="E",["ৈ"]="OI",["ো"]="O",["ৌ"]="OU",["্"]="*",["ং"]="ng",["ঃ"]="h",["ঁ"]="n"
    }
    local w = u8(word, bM, "%a"):gsub("([kgcjtdnpbmyrlsh])([AIUEO*]+)", "%1%2"):gsub("([kgcjtdnpbmyrlsh])([^AIUEO*aiueo])", "%1o%2"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "chh","CH","ch","CH","sh","SH","kh","K","gh","G","jh","J","th","T","dh","D","bh","B","ng","N",
        "aa","AA","ee","II","ii","II","oo","UU","uu","UU","oi","OI","ou","OU","ri","RI","q","K","c","K"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",y="Y",z="Z"}), "ben")
end

-- 19. DUTCH
function dutToJpn(word)
    local w = u8(word, {["Ä"]="e",["ä"]="e",["Ë"]="e",["ë"]="e",["Ï"]="i",["ï"]="i",["Ö"]="o",["ö"]="o",["Ü"]="u",["ü"]="u"}, "%a"):lower()
    if w == "" then return {} end
    w = rep(w, {
        "sch","SH","ch","H","ng","N","nk","NK","sj","SH","tj","CH","ei","EI","ij","EI","ui","OI","ou","AO","au","AO",
        "eu","E","oe","UU","ie","II","aa","AA","ee","EE","oo","OO","uu","UU","qu","KV","q","K","c([ei])","S%1","c","K","x","KS","z","Z"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="I",b="B",d="D",f="F",g="H",h="H",j="Y",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="F",w="W",z="Z"}), "dut")
end
-- 20. KAZAKH (CYRILLIC + ROMANIZED)
function kazToJpn(word)
    local kM = {
        ["А"]="a",["а"]="a",["Ә"]="e",["ә"]="e",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",["Г"]="g",["г"]="g",["Ғ"]="g",["ғ"]="g",
        ["Д"]="d",["д"]="d",["Е"]="ye",["е"]="ye",["Ё"]="yo",["ё"]="yo",["Ж"]="zh",["ж"]="zh",["З"]="z",["з"]="z",["И"]="i",["и"]="i",
        ["Й"]="y",["й"]="y",["К"]="k",["к"]="k",["Қ"]="k",["қ"]="k",["Л"]="l",["л"]="l",["М"]="m",["м"]="m",["Н"]="n",["н"]="n",
        ["Ң"]="ng",["ң"]="ng",["О"]="o",["о"]="o",["Ө"]="o",["ө"]="o",["П"]="p",["п"]="p",["Р"]="r",["р"]="r",["С"]="s",["с"]="s",
        ["Т"]="t",["т"]="t",["У"]="u",["у"]="u",["Ұ"]="u",["ұ"]="u",["Ү"]="u",["ү"]="u",["Ф"]="f",["ф"]="f",["Х"]="h",["х"]="h",
        ["Һ"]="h",["һ"]="h",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",["Ш"]="sh",["ш"]="sh",["Щ"]="sh",["щ"]="sh",
        ["Ъ"]="",["ъ"]="",["Ы"]="u",["ы"]="u",["І"]="i",["і"]="i",["Ь"]="'",["ь"]="'",["Э"]="e",["э"]="e",["Ю"]="yu",["ю"]="yu",["Я"]="ya",["я"]="ya"
    }
    local w = u8(word, kM, "[%a']"):lower(); if w == "" then return {} end
    w = rep(w, { "ts","TS","ch","CH","sh","SH","zh","Z","ng","N","kh","H","gh","G","yu","YUU","ya","YA","yo","YO","ye","YE","q","K","'","" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",y="Y",z="Z"}), "kaz")
end

-- 21. LATIN (ECCLESIASTICAL / CLASSICAL)
function latToJpn(word)
    local w = u8(word, {["Ā"]="a",["ā"]="a",["Ē"]="e",["ē"]="e",["Ī"]="i",["ī"]="i",["Ō"]="o",["ō"]="o",["Ū"]="u",["ū"]="u",["Æ"]="e",["æ"]="e",["Œ"]="e",["œ"]="e"}, "%a"):lower()
    if w == "" then return {} end
    w = rep(w, { "ae","E","oe","E","au","AO","eu","EU","qu","KW","gn","NY","sc([ei])","SH%1","c([ei])","CH%1","ti([aeiou])","TSI%1","ch","K","ph","F","th","T","c","K","x","KS" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="I",b="B",d="D",f="F",g="G",h="H",j="Y",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",z="Z"}), "lat")
end

-- 22. SWAHILI
function swaToJpn(word)
    local w = word:gsub("[^%a]", ""):lower(); if w == "" then return {} end
    w = rep(w, { "ch","CH","sh","SH","th","TH","dh","Z","gh","G","kh","H","ng","N","ny","NY","^m([bcdfghjklmnpqrstvwxyz])","MU%1","^n([bcdfgjklmpqrstvwxz])","NU%1","c","K","q","K","x","KS" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="Y",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",z="Z"}), "swa")
end
-- 23. ZULU
function zulToJpn(word)
    local w = word:gsub("[^%a]", ""):lower(); if w == "" then return {} end
    w = rep(w, {
        "tsh","CH","sh","SH","th","T","ph","P","kh","K","bh","B","dl","Z","hl","S","kl","K",
        "ng","N","ny","NY","^m([bcdfghjklmnpqrstvwxyz])","MU%1","^n([bcdfgjklmpqrstvwxz])","NU%1",
        "c","K","q","K","x","K"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="Y",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",z="Z"}), "zul")
end

-- 24. ESTONIAN
function estToJpn(word)
    local w = u8(word, {["Ä"]="a",["ä"]="a",["Ö"]="o",["ö"]="o",["Ü"]="u",["ü"]="u",["Õ"]="o",["õ"]="o",["Š"]="sh",["š"]="sh",["Ž"]="zh",["ž"]="zh"}, "%a"):lower()
    if w == "" then return {} end
    w = rep(w, {
        "ng","N","nk","NK","sh","SH","zh","Z","aa","AA","ee","EE","ii","II","oo","OO","uu","UU","yy","II",
        "ai","AI","ei","EI","oi","OI","ui","UI","au","AO","eu","EU","ou","OU","iu","IU","ae","AE","oe","OE",
        "qu","KV","q","K","c([ei])","S%1","c","K","x","KS","z","TS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="I",b="B",d="D",f="F",g="G",h="H",j="Y",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="B"}), "est")
end

-- 25. POLISH
function polToJpn(word)
    local pM = {
        ["Ą"]="on",["ą"]="on",["Ć"]="ch",["ć"]="ch",["Ę"]="en",["ę"]="en",["Ł"]="w",["ł"]="w",
        ["Ń"]="ny",["ń"]="ny",["Ó"]="u",["ó"]="u",["Ś"]="sh",["ś"]="sh",["Ź"]="zh",["ź"]="zh",["Ż"]="zh",["ż"]="zh"
    }
    local w = u8(word, pM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "szcz","SHCH","dz([i])","J%1","dż","J","dź","J","dz","DZ","cz","CH","sz","SH","rz","Z","ch","H",
        "ci","CHi","si","SHi","zi","Zi","ni","NYi","c([aeou])","TS%1","c","TS","j","Y","w","B","y","I","q","K","x","KS"
    }):gsub("([bdgvwz])([ptkfs]?)$", function(c, e) return ({b="p",d="t",g="k",v="f",w="f",z="s"})[c] .. e end)
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "pol")
end
-- 26. PERSIAN / FARSI (PERSO-ARABIC + ROMANIZED)
function perToJpn(word)
    local pM = {
        ["ا"]="a",["آ"]="aa",["ب"]="b",["پ"]="p",["ت"]="t",["ث"]="s",["ج"]="j",["چ"]="ch",["ح"]="h",["خ"]="kh",
        ["د"]="d",["ذ"]="z",["ر"]="r",["ز"]="z",["ژ"]="zh",["س"]="s",["ش"]="sh",["ص"]="s",["ض"]="z",["ط"]="t",
        ["ظ"]="z",["ع"]="a",["غ"]="gh",["ف"]="f",["ق"]="gh",["ک"]="k",["گ"]="g",["ل"]="l",["م"]="m",["ن"]="n",
        ["و"]="u",["ه"]="e",["ی"]="i",["َ"]="a",["ِ"]="e",["ُ"]="o",["ّ"]=""
    }
    local w = u8(word, pM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, { "ch","CH","sh","SH","zh","Z","kh","H","gh","G","aa","AA","ee","II","ii","II","oo","UU","uu","UU","ou","OU","ow","OU","ei","EI","ey","EI","q","G","c","K" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="B",y="Y",z="Z"}), "per")
end

-- 27. TIBETAN (TIBETAN SCRIPT + WYLIE/ROMANIZED)
function tibToJpn(word)
    local tM = {
        ["ཀ"]="ka",["ཁ"]="kha",["ག"]="ga",["ང"]="nga",["ཅ"]="cha",["ཆ"]="chha",["ཇ"]="ja",["ཉ"]="nya",["ཏ"]="ta",["ཐ"]="tha",
        ["ད"]="da",["ན"]="na",["པ"]="pa",["ཕ"]="pha",["བ"]="ba",["མ"]="ma",["ཙ"]="tsa",["ཚ"]="tsha",["ཛ"]="dza",["ཝ"]="wa",
        ["ཞ"]="zha",["ཟ"]="za",["འ"]="a",["ཡ"]="ya",["ར"]="ra",["ལ"]="la",["ཤ"]="sha",["ས"]="sa",["ཧ"]="ha",["ཨ"]="a",
        ["ི"]="I",["ུ"]="U",["ེ"]="E",["ོ"]="O",["ྐ"]="ka",["ྒ"]="ga",["ྕ"]="cha",["ྗ"]="ja",["ྟ"]="ta",["ྡ"]="da",
        ["ྤ"]="pa",["ྦ"]="ba",["ྩ"]="tsa",["ྫ"]="dza",["ྱ"]="ya",["ྲ"]="ra",["ླ"]="la",["་"]=" ",["།"]=""
    }
    local w = u8(word, tM, "%a"):gsub("a([IUEO]+)", "%1"):lower(); if w == "" then return {} end
    w = rep(w, { "tsh","TS","ts","TS","dz","DZ","chh","CH","ch","CH","sh","SH","zh","Z","kh","K","th","T","ph","P","ng","N","ny","NY","c","K","q","K" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",y="Y",z="Z"}), "tib")
end

-- 28. TURKISH
function turToJpn(word)
    local tM = {["Ç"]="ch",["ç"]="ch",["Ğ"]="",["ğ"]="",["İ"]="i",["I"]="u",["ı"]="u",["Ö"]="o",["ö"]="o",["Ş"]="sh",["ş"]="sh",["Ü"]="u",["ü"]="u"}
    local w = u8(word, tM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, { "ch","CH","sh","SH","zh","Z","ng","N","c","J","j","Z","q","K","w","B","x","KS" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="Y",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",z="Z"}), "tur")
end

-- 29. UYGHUR (ARABIC SCRIPT + ULY ROMANIZED)
function uygToJpn(word)
    local uM = {
        ["ا"]="a",["ئ"]="a",["ە"]="e",["ب"]="b",["پ"]="p",["ت"]="t",["ج"]="j",["چ"]="ch",["خ"]="kh",["د"]="d",
        ["ر"]="r",["ز"]="z",["ژ"]="zh",["س"]="s",["ش"]="sh",["غ"]="gh",["ف"]="f",["ق"]="k",["ك"]="k",["گ"]="g",
        ["ڭ"]="ng",["ل"]="l",["م"]="m",["ن"]="n",["ھ"]="h",["و"]="o",["ۇ"]="u",["ۆ"]="o",["ۈ"]="u",["ۋ"]="w",
        ["ې"]="e",["ى"]="i",["ي"]="y"
    }
    local w = u8(word, uM, "[%a']"):lower(); if w == "" then return {} end
    w = rep(w, { "ch","CH","sh","SH","zh","Z","kh","H","gh","G","ng","N","q","K","'","" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="W",w="W",y="Y",z="Z"}), "uyg")
end
-- 9. ARABIC (5 DIALECTS: MSA / EGYPTIAN / LEVANTINE / GULF / MAGHREBI - NATIVE + ARABIZI)
function araToJpn(word, dia)
    local aM = {
        ["ا"]="a",["أ"]="a",["إ"]="i",["آ"]="a",["ب"]="b",["ت"]="t",["ث"]="th",["ج"]="j",["ح"]="H",["خ"]="kh",
        ["د"]="d",["ذ"]="dh",["ر"]="r",["ز"]="z",["س"]="s",["ش"]="sh",["ص"]="S",["ض"]="d",["ط"]="T",["ظ"]="Z",
        ["ع"]="a",["غ"]="gh",["ف"]="f",["ق"]="q",["ك"]="k",["ل"]="l",["م"]="m",["ن"]="n",["ه"]="h",["ة"]="a",
        ["و"]="w",["ي"]="y",["ى"]="a",["َ"]="a",["ِ"]="i",["ُ"]="u",["ً"]="an",["ٍ"]="in",["ٌ"]="un",["چ"]="ch",["گ"]="g",["ڤ"]="v"
    }
    local w = u8(word, aM, "[%a'372589]"):lower(); if w == "" then return {} end

    -- Dialect-specific consonant shifts (qaf, jeem, tha, dhal, kaf)
    if dia == "Egyptian" then
        w = rep(w, { "q","A", "2","", "j","g", "th","s", "dh","z" })
    elseif dia == "Levantine" then
        w = rep(w, { "q","A", "2","", "j","Z", "th","t", "dh","d" })
    elseif dia == "Gulf" then
        w = rep(w, { "q","g", "j","y", "k([ei])","CH%1" })
    elseif dia == "Maghrebi" then
        w = rep(w, { "q","g", "j","Z", "th","t", "dh","d" })
    else -- MSA (Modern Standard)
        w = rep(w, { "q","K", "th","S", "dh","Z" })
    end

    w = rep(w, { "3'","G","gh","G","kh","H","7","H","5","H","sh","SH","ch","CH","3","A","2","","'","","9","S","6","T","8","K","v","B" })
    w = rep(w, { "aa","a","ee","i","ii","i","oo","o","uu","u","ay","a i","ai","a i","aw","a o","au","a o" })
    local cM = { b="b",t="t",T="t",j="dZ",Z="z",H="h",G="g",g="g",d="d",r="4",z="z",s="s",S="S",SH="S",CH="tS",f="p\\",K="k",k="k",l="4",m="m",n="n",h="h",w="w",y="j",B="b" }
    local vM = { a="a",e="e",i="i",o="o",u="M",A="a" }
    local tk, i = {}, 1
    while i <= #w do
        local s2 = w:sub(i, i + 1)
        if s2 == "SH" or s2 == "CH" then tk[#tk + 1] = s2; i = i + 2 else tk[#tk + 1] = w:sub(i, i); i = i + 1 end
    end
    local out, idx = {}, 1
    while idx <= #tk do
        local c, n, n2 = tk[idx], tk[idx + 1], tk[idx + 2]
        if vM[c] then out[#out + 1] = vM[c]; idx = idx + 1
        elseif c == "n" and (not n or not vM[n]) then if #out > 0 then out[#out] = out[#out] .. " N\\" else out = { "N\\" } end; idx = idx + 1
        elseif cM[c] then
            local jc = cM[c]
            if n and vM[n] then
                local jv = vM[n]
                if jv == "i" then jc = ({ s="S", t="tS", d="dZ", h="C" })[jc] or (jc:match("^[kgpbm4]$") and jc .. "'" or jc)
                elseif jv == "M" then jc = ({ h="p\\", t="ts" })[jc] or jc end
                out[#out + 1] = jc .. " " .. jv; idx = idx + 2
            elseif not (n2 and vM[n2]) and #out > 0 then out[#out] = out[#out] .. " " .. jc; idx = idx + 1
            else out[#out + 1] = jc .. " " .. ((jc == "t" or jc == "d") and "o" or "M"); idx = idx + 1 end
        else idx = idx + 1 end
    end
    return out
end

-- 30. PORTUGUESE (BRAZILIAN & EUROPEAN)
function porToJpn(word, isBr)
    local pM = {
        ["Á"]="a",["á"]="a",["À"]="a",["à"]="a",["Â"]="a",["â"]="a",["Ã"]="an",["ã"]="an",
        ["É"]="e",["é"]="e",["Ê"]="e",["ê"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",
        ["Ô"]="o",["ô"]="o",["Õ"]="on",["õ"]="on",["Ú"]="u",["ú"]="u",["Ü"]="u",["ü"]="u",["Ç"]="s",["ç"]="s"
    }
    local w = u8(word, pM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "nh","NY", "lh","LY", "ch","SH", "qu([ei])","K%1", "gu([ei])","G%1",
        "([aeiou])s([aeiou])","%1Z%2", "ss","S", "c([ei])","S%1", "g([ei])","Z%1",
        "ão","AON", "õe","OIN", "ãe","AIN", "([aeiou])[mn]([^aeiou])","%1N%2", "([aeiou])[mn]$","%1N",
        "^rr","H", "rr","H", "^r","H", "h","", "j","Z", "v","B", "x","SH", "c","K", "q","K"
    })
    if isBr then
        -- Brazilian palatalization (ti/di -> tchi/dji) & vocalic final L -> W
        w = rep(w, { "t([ie])$","CHi", "ti","CHi", "d([ie])$","Ji", "di","Ji", "l([^aeiou])","W%1", "l$","W", "e$","I", "o$","U" })
    else
        -- European palatalization of final/pre-consonantal S -> SH
        w = rep(w, { "s([^aeiou])","SH%1", "s$","SH", "e$","U", "o$","U" })
    end
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y",z="Z"}), "por")
end

-- 31. INDONESIAN (BAHASA INDONESIA)
function indToJpn(word)
    local w = word:gsub("[^%a]", ""):lower(); if w == "" then return {} end
    w = rep(w, {
        "ngg","NG", "ng","N", "ny","NY", "sy","SH", "kh","H", "dj","J", "tj","CH",
        "ai","AI", "au","AO", "oi","OI", "c","CH", "j","J", "y","Y", "v","F", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), "ind")
end

-- 32. FILIPINO / TAGALOG (LATIN + BAYBAYIN SCRIPT)
function filToJpn(word)
    local bM = {
        ["ᜀ"]="a",["ᜁ"]="i",["ᜂ"]="u",
        ["ᜃ"]="ka",["ᜄ"]="ga",["ᜅ"]="nga",["ᜆ"]="ta",["ᜇ"]="da",["ᜈ"]="na",["ᜉ"]="pa",["ᜊ"]="ba",
        ["ᜋ"]="ma",["ᜌ"]="ya",["ᜍ"]="ra",["ᜎ"]="la",["ᜏ"]="wa",["ᜐ"]="sa",["ᜑ"]="ha",
        ["ᜒ"]="I",["ᜓ"]="U",["᜔"]="*"
    }
    local w = u8(word, bM, "%a"):gsub("a([IU*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    local irr = { ng={"n a N\\"}, mga={"m a","N a"} }
    if irr[w] then return irr[w] end
    w = rep(w, {
        "ngg","NG", "ng","N", "ny","NY", "ts","TS", "ty","CH", "sy","SH", "dy","J",
        "ai","AI", "ay","AI", "aw","AO", "ao","AO", "oy","OI", "oi","OI", "iw","IU",
        "c([ei])","S%1", "c","K", "qu","K", "q","K", "v","B", "f","P", "z","S", "x","KS", "j","J", "y","Y"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W"}), "fil")
end
-- 33. ITALIAN
function itaToJpn(word)
    local iM = {
        ["À"]="a",["à"]="a",["È"]="e",["è"]="e",["É"]="e",["é"]="e",
        ["Ì"]="i",["ì"]="i",["Í"]="i",["í"]="i",["Ò"]="o",["ò"]="o",
        ["Ó"]="o",["ó"]="o",["Ù"]="u",["ù"]="u",["Ú"]="u",["ú"]="u"
    }
    local w = u8(word, iM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "gli([aeou])","LY%1", "gli","LYi", "gn","NY", "qu","KW",
        "sc([ei])","SH%1", "sch","SK", "gh","G", "ch","K",
        "c([ei])","CH%1", "g([ei])","J%1",
        "([aeiou])s([aeiou])","%1Z%2", "zz","TS", "z","DZ",
        "h","", "c","K", "q","K", "v","B", "j","Y", "w","W", "x","KS", "y","I"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "ita")
end

-- 34. AFRIKAANS
function afrToJpn(word)
    local aM = {
        ["Ä"]="e",["ä"]="e",["Ë"]="e",["ë"]="e",["Ï"]="i",["ï"]="i",
        ["Ö"]="e",["ö"]="e",["Ü"]="i",["ü"]="i",["Ê"]="e",["ê"]="e",
        ["Î"]="i",["î"]="i",["Ô"]="o",["ô"]="o",["Û"]="u",["û"]="u"
    }
    local w = u8(word, aM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "sch","SH", "ch","H", "ng","N", "nk","NK", "sj","SH", "tj","CH",
        "oe","UU", "eu","E", "ie","II", "ee","EE", "aa","AA", "oo","OO", "uu","UU",
        "ui","OI", "ei","EI", "y","EI", "ou","AO", "au","AO", "ai","AI", "oi","OI",
        "qu","KV", "q","K", "c([ei])","S%1", "c","K", "x","KS", "z","S"
    }):gsub("([bdg])$", function(c) return ({b="p",d="t",g="k"})[c] end)
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="H",h="H",j="Y",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="F",w="B"}), "afr")
end

-- 35. AINU (AINU KATAKANA + ROMANIZED)
function ainToJpn(word)
    local aM = {
        ["ア"]="a",["イ"]="i",["ウ"]="u",["エ"]="e",["オ"]="o",
        ["カ"]="ka",["キ"]="ki",["ク"]="ku",["ケ"]="ke",["コ"]="ko",
        ["サ"]="sa",["シ"]="si",["ス"]="su",["セ"]="se",["ソ"]="so",
        ["タ"]="ta",["チ"]="ci",["ツ"]="tu",["テ"]="te",["ト"]="to",
        ["ナ"]="na",["ニ"]="ni",["ヌ"]="nu",["ネ"]="ne",["ノ"]="no",
        ["ハ"]="ha",["ヒ"]="hi",["フ"]="hu",["ヘ"]="he",["ホ"]="ho",
        ["マ"]="ma",["ミ"]="mi",["ム"]="mu",["メ"]="me",["モ"]="mo",
        ["ヤ"]="ya",["ユ"]="yu",["ヨ"]="yo",
        ["ラ"]="ra",["リ"]="ri",["ル"]="ru",["レ"]="re",["ロ"]="ro",
        ["ワ"]="wa",["ヲ"]="wo",["ン"]="n",
        -- Ainu Katakana Extensions (final consonants & special syllables)
        ["ㇰ"]="k",["ㇱ"]="s",["ㇲ"]="s",["ㇳ"]="t",["ㇴ"]="n",
        ["ㇵ"]="h",["ㇶ"]="h",["ㇷ"]="p",["ㇸ"]="h",["ㇹ"]="h",
        ["ㇺ"]="m",["ㇻ"]="r",["ㇼ"]="r",["ㇽ"]="r",["ㇾ"]="r",["ㇿ"]="r",
        ["セ゚"]="ce",["ツ゚"]="tu",["ト゚"]="tu",
        ["ァ"]="a",["ィ"]="i",["ゥ"]="u",["ェ"]="e",["ォ"]="o",["ッ"]="t",["ー"]=""
    }
    local w = word:gsub("ㇷ゚", "p"):gsub("プ", "pu")
    w = u8(w, aM, "[%a']"):lower(); if w == "" then return {} end
    w = rep(w, {
        "'","", "ch","CH", "c","CH", "sh","SH", "s([i])","SH%1",
        "y","Y", "w","W", "r","R", "p","P", "t","T", "k","K", "m","M", "n","N", "s","S", "h","H"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U"}), "ain")
end
-- 36. GREEK (NATIVE GREEK SCRIPT + ROMANIZED / GREEKLISH)
function greToJpn(word)
    local gM = {
        ["Α"]="a",["Ά"]="a",["α"]="a",["ά"]="a",["Β"]="v",["β"]="v",["Γ"]="g",["γ"]="g",
        ["Δ"]="dh",["δ"]="dh",["Ε"]="e",["Έ"]="e",["ε"]="e",["έ"]="e",["Ζ"]="z",["ζ"]="z",
        ["Η"]="i",["Ή"]="i",["η"]="i",["ή"]="i",["Θ"]="th",["θ"]="th",["Ι"]="i",["Ί"]="i",["Ϊ"]="i",["ι"]="i",["ί"]="i",["ϊ"]="i",["ΐ"]="i",
        ["Κ"]="k",["κ"]="k",["Λ"]="l",["λ"]="l",["Μ"]="m",["μ"]="m",["Ν"]="n",["ν"]="n",
        ["Ξ"]="ks",["ξ"]="ks",["Ο"]="o",["Ό"]="o",["ο"]="o",["ό"]="o",["Π"]="p",["π"]="p",
        ["Ρ"]="r",["ρ"]="r",["Σ"]="s",["σ"]="s",["ς"]="s",["Τ"]="t",["τ"]="t",
        ["Υ"]="i",["Ύ"]="i",["Ϋ"]="i",["υ"]="i",["ύ"]="i",["ϋ"]="i",["ΰ"]="i",
        ["Φ"]="f",["φ"]="f",["Χ"]="kh",["χ"]="kh",["Ψ"]="ps",["ψ"]="ps",["Ω"]="o",["Ώ"]="o",["ω"]="o",["ώ"]="o"
    }
    -- Handle Greek consonant digraphs before single-character mapping
    local w = word:gsub("[Μμ][Ππ]", "b"):gsub("[Νν][Ττ]", "d"):gsub("[Γγ][Κκ]", "g"):gsub("[Γγ][Γγ]", "ng"):gsub("[Ττ][Σσς]", "ts"):gsub("[Ττ][Ζζ]", "dz")
    w = u8(w, gM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ou","UU", "ai","E", "ei","II", "oi","II", "ui","II",
        "av([bdgvlrmnzaeiou])","AB%1", "af([bdgvlrmnzaeiou])","AB%1", "av","AF", "af","AF",
        "ev([bdgvlrmnzaeiou])","EB%1", "ef([bdgvlrmnzaeiou])","EB%1", "ev","EF", "ef","EF",
        "mp","B", "nt","D", "gk","G", "ng","N", "ts","TS", "dz","DZ",
        "th","S", "dh","Z", "kh","H", "ch","H", "ph","F", "ps","PS", "ks","KS",
        "g([ei])","Y%1", "c([ei])","S%1", "c","K", "q","K", "x","H"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="O",y="Y",z="Z"}), "gre")
end

-- 37. HUNGARIAN
function hunToJpn(word)
    local hM = {
        ["Á"]="aa",["á"]="aa",["É"]="ee",["é"]="ee",["Í"]="ii",["í"]="ii",
        ["Ó"]="oo",["ó"]="oo",["Ö"]="o",["ö"]="o",["Ő"]="oo",["ő"]="oo",
        ["Ú"]="uu",["ú"]="uu",["Ü"]="u",["ü"]="u",["Ű"]="uu",["ű"]="uu"
    }
    local w = u8(word, hM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "dzs","J", "dz","DZ", "cs","CH", "sz","S", "zs","Z", "s","SH",
        "gy","J", "ny","NY", "ty","CH", "ly","Y",
        "qu","KV", "q","K", "c([ei])","TS%1", "c","TS", "x","KS", "w","B"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="I",b="B",d="D",f="F",g="G",h="H",j="Y",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",z="Z"}), "hun")
end
-- 38. ARMENIAN (EASTERN ARMENIAN SCRIPT + ROMANIZED)
function armToJpn(word)
    local aM = {
        ["Ա"]="a",["ա"]="a",["Բ"]="b",["բ"]="b",["Գ"]="g",["գ"]="g",["Դ"]="d",["դ"]="d",
        ["Ե"]="e",["ե"]="e",["Զ"]="z",["զ"]="z",["Է"]="e",["է"]="e",["Ը"]="u",["ը"]="u",
        ["Թ"]="t",["թ"]="t",["Ժ"]="zh",["ժ"]="zh",["Ի"]="i",["ի"]="i",["Լ"]="l",["լ"]="l",
        ["Խ"]="kh",["խ"]="kh",["Ծ"]="ts",["ծ"]="ts",["Կ"]="k",["կ"]="k",["Հ"]="h",["հ"]="h",
        ["Ձ"]="dz",["ձ"]="dz",["Ղ"]="gh",["ղ"]="gh",["Ճ"]="ch",["ճ"]="ch",["Մ"]="m",["մ"]="m",
        ["Յ"]="y",["յ"]="y",["Ն"]="n",["ն"]="n",["Շ"]="sh",["շ"]="sh",["Ո"]="o",["ո"]="o",
        ["Չ"]="ch",["չ"]="ch",["Պ"]="p",["պ"]="p",["Ջ"]="j",["ջ"]="j",["Ռ"]="r",["ռ"]="r",
        ["Ս"]="s",["ս"]="s",["Վ"]="v",["վ"]="v",["Տ"]="t",["տ"]="t",["Ր"]="r",["ր"]="r",
        ["Ց"]="ts",["ց"]="ts",["Ւ"]="v",["ւ"]="v",["Փ"]="p",["փ"]="p",["Ք"]="k",["ք"]="k",
        ["Օ"]="o",["օ"]="o",["Ֆ"]="f",["ֆ"]="f",["և"]="yev"
    }
    -- Handle word-initial Ե (ye), Ո (vo), and digraph ու (u)
    local w = word:gsub("^[Եե]", "ye"):gsub("^[Ոո]", "vo"):gsub("[Ոո][Ււ]", "u")
    w = u8(w, aM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","CH", "sh","SH", "zh","Z", "ts","TS", "dz","DZ", "kh","H", "gh","G",
        "ye","YE", "vo","BO", "ou","UU", "oo","UU", "ee","II", "q","K", "c","K", "x","H"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="B",y="Y",z="Z"}), "arm")
end

-- 39. AZERBAIJANI
function azeToJpn(word)
    local zM = {
        ["Ə"]="e",["ə"]="e",["Ç"]="ch",["ç"]="ch",["Ğ"]="",["ğ"]="",
        ["İ"]="i",["I"]="u",["ı"]="u",["Ö"]="o",["ö"]="o",
        ["Ş"]="sh",["ş"]="sh",["Ü"]="u",["ü"]="u"
    }
    local w = u8(word, zM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, { "ch","CH", "sh","SH", "zh","Z", "kh","H", "gh","G", "ng","N", "c","J", "j","Z", "x","H", "q","G", "w","B" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="Y",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",z="Z"}), "aze")
end
-- 40 & 41. BOSNIAN / SERBIAN (CYRILLIC + LATIN)
function bcsToJpn(word)
    local bM = {
        ["А"]="a",["а"]="a",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",["Г"]="g",["г"]="g",["Д"]="d",["д"]="d",
        ["Ђ"]="dj",["ђ"]="dj",["Е"]="e",["е"]="e",["Ж"]="zh",["ж"]="zh",["З"]="z",["з"]="z",["И"]="i",["и"]="i",
        ["Ј"]="j",["ј"]="j",["К"]="k",["к"]="k",["Л"]="l",["л"]="l",["Љ"]="lj",["љ"]="lj",["М"]="m",["м"]="m",
        ["Н"]="n",["н"]="n",["Њ"]="nj",["њ"]="nj",["О"]="o",["о"]="o",["П"]="p",["п"]="p",["Р"]="r",["р"]="r",
        ["С"]="s",["с"]="s",["Т"]="t",["т"]="t",["Ћ"]="ch",["ћ"]="ch",["У"]="u",["у"]="u",["Ф"]="f",["ф"]="f",
        ["Х"]="h",["х"]="h",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",["Џ"]="dzh",["џ"]="dzh",["Ш"]="sh",["ш"]="sh",
        ["Č"]="ch",["č"]="ch",["Ć"]="ch",["ć"]="ch",["Đ"]="dj",["đ"]="dj",["Š"]="sh",["š"]="sh",["Ž"]="zh",["ž"]="zh"
    }
    local w = u8(word, bM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "dzh","J", "dž","J", "lj","LY", "nj","NY", "dj","J",
        "ch","CH", "sh","SH", "zh","Z", "ts","TS", "c","TS", "j","Y", "v","B", "q","K", "x","KS", "w","B"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "bcs")
end

-- 42. BURMESE / MYANMAR (NATIVE SCRIPT + ROMANIZED)
function burToJpn(word)
    local mM = {
        ["က"]="ka",["ခ"]="kha",["ဂ"]="ga",["ဃ"]="ga",["င"]="nga",
        ["စ"]="sa",["ဆ"]="hsa",["ဇ"]="za",["ဈ"]="za",["ည"]="nya",["ဉ"]="nya",
        ["ဋ"]="ta",["ဌ"]="hta",["ဍ"]="da",["ဎ"]="da",["ဏ"]="na",
        ["တ"]="ta",["ထ"]="hta",["ဒ"]="da",["ဓ"]="da",["န"]="na",
        ["ပ"]="pa",["ဖ"]="pha",["ဗ"]="ba",["ဘ"]="ba",["မ"]="ma",
        ["ယ"]="ya",["ရ"]="ya",["လ"]="la",["ဝ"]="wa",["သ"]="tha",["ဟ"]="ha",["ဠ"]="la",["အ"]="a",
        ["ဣ"]="I",["ဤ"]="II",["ဥ"]="U",["ဦ"]="UU",["ဧ"]="E",["ဩ"]="AO",["ဪ"]="AO",
        ["ျ"]="Y",["ြ"]="Y",["ွ"]="W",["ှ"]="H",
        ["ာ"]="A",["ါ"]="A",["ိ"]="I",["ီ"]="II",["ု"]="U",["ူ"]="UU",["ေ"]="E",["ဲ"]="AI",["ော"]="AO",["ေါ"]="AO",["ို"]="O",
        ["ံ"]="n",["့"]="",["း"]="",["်"]="*"
    }
    local w = u8(word, mM, "%a"):gsub("a([YWH]+)", "%1a"):gsub("a([AIUEO*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "ny","NY", "ng","N", "th","S", "sh","SH", "ch","CH", "zh","Z", "kh","K", "ph","P", "ht","T", "hs","S",
        "ky","CH", "gy","J", "py","PY", "by","BY", "my","MY", "kw","KW", "gw","GW", "pw","PW", "bw","BW", "mw","MW",
        "hm","M", "hn","N", "hl","R", "hw","W", "hy","SH",
        "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU", "ai","AI", "ao","AO", "au","AO", "ei","EI", "ou","OU",
        "q","K", "c","K", "v","B", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y",z="Z"}), "bur")
end
-- 43. CATALAN
function catToJpn(word)
    local cM = {
        ["À"]="a",["à"]="a",["Á"]="a",["á"]="a",["È"]="e",["è"]="e",["É"]="e",["é"]="e",
        ["Í"]="i",["í"]="i",["Ï"]="i",["ï"]="i",["Ò"]="o",["ò"]="o",["Ó"]="o",["ó"]="o",
        ["Ú"]="u",["ú"]="u",["Ü"]="u",["ü"]="u",["Ç"]="s",["ç"]="s",["·"]=""
    }
    local w = u8(word, cM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ny","NY", "ll","LY", "tx","CH", "ig$","CH", "tj","J", "tg","J",
        "ix","SH", "x","SH", "qu([ei])","K%1", "gu([ei])","G%1",
        "([aeiou])s([aeiou])","%1Z%2", "ss","S", "c([ei])","S%1", "g([ei])","Z%1",
        "j","Z", "h","", "v","B", "c","K", "q","K", "z","Z"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y"}), "cat")
end

-- 44. CZECH
function czeToJpn(word)
    local zM = {
        ["Á"]="aa",["á"]="aa",["Č"]="ch",["č"]="ch",["Ď"]="d'",["ď"]="d'",
        ["É"]="ee",["é"]="ee",["Ě"]="je",["ě"]="je",["Í"]="ii",["í"]="ii",
        ["Ň"]="ny",["ň"]="ny",["Ó"]="oo",["ó"]="oo",["Ř"]="rzh",["ř"]="rzh",
        ["Š"]="sh",["š"]="sh",["Ť"]="t'",["ť"]="t'",["Ú"]="uu",["ú"]="uu",
        ["Ů"]="uu",["ů"]="uu",["Ý"]="ii",["ý"]="ii",["Ž"]="zh",["ž"]="zh"
    }
    local w = u8(word, zM, "[%a']"):lower(); if w == "" then return {} end
    w = rep(w, {
        "rzh","Z", "ch","H", "sh","SH", "zh","Z", "ny","NY", "je","YE",
        "d'([aeiou])","J%1", "t'([aeiou])","CH%1", "d'","J", "t'","CH",
        "d([ei])","J%1", "t([ei])","CH%1", "n([ei])","NY%1",
        "ou","AO", "au","AO", "eu","EO", "qu","KV", "q","K", "c","TS", "j","Y", "w","B", "v","B", "x","KS"
    }):gsub("([bdgvz])([ptkfs]?)$", function(c, e) return ({b="p",d="t",g="k",v="f",z="s"})[c] .. e end)
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="I",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "cze")
end

-- 45. ESPERANTO (UNICODE + X-SYSTEM)
function espToJpn(word)
    local eM = {
        ["Ĉ"]="ch",["ĉ"]="ch",["Ĝ"]="j",["ĝ"]="j",["Ĥ"]="h",["ĥ"]="h",
        ["Ĵ"]="zh",["ĵ"]="zh",["Ŝ"]="sh",["ŝ"]="sh",["Ŭ"]="w",["ŭ"]="w"
    }
    local w = u8(word, eM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "cx","CH", "gx","J", "hx","H", "jx","Z", "sx","SH", "ux","W",
        "ch","CH", "sh","SH", "zh","Z", "aj","AI", "oj","OI", "ej","EI", "uj","UI",
        "au","AO", "eu","EO", "c","TS", "j","Y", "v","B", "q","K", "x","KS", "y","I"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), "esp")
end
-- 46. HMONG (RPA - ROMANIZED POPULAR ALPHABET)
function hmnToJpn(word)
    local w = word:gsub("[^%a]", ""):lower(); if w == "" then return {} end
    -- Strip RPA trailing tone markers (b, j, v, s, g, m, d) when preceded by a vowel
    w = w:gsub("([aeiouw])[bjvsgmd]$", "%1")
    w = rep(w, {
        "ntsh","CH", "nts","TS", "txh","TS", "tx","TS", "nph","P", "np","B", "nth","T", "nt","D",
        "nkh","K", "nk","G", "nqh","K", "nq","G", "nrh","J", "nr","J", "ny","NY", "nc","CH",
        "ph","P", "th","T", "kh","K", "qh","K", "rh","J", "ch","CH", "ts","TS", "xy","S", "hl","R",
        "hm","M", "hn","N", "hny","NY", "plh","PR", "pl","PR", "ml","MR", "hml","MR",
        "ee","EN", "oo","ON", "aw","A", "ia","YA", "ua","WA", "ai","AI", "au","AO",
        "c","CH", "j","J", "r","J", "v","B", "x","S", "y","Y", "z","Z", "q","K"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",s="S",t="T",w="W"}), "hmn")
end

-- 47. HAUSA (BOKO LATIN + HOOKED LETTERS)
function hauToJpn(word)
    local hM = {
        ["Ɓ"]="b",["ɓ"]="b",["Ɗ"]="d",["ɗ"]="d",["Ƙ"]="k",["ƙ"]="k",["Ƴ"]="y",["ƴ"]="y"
    }
    local w = u8(word, hM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "sh","SH", "ts","TS", "ky","KY", "gy","GY", "kw","KW", "gw","GW", "fy","FY",
        "ai","AI", "au","AO", "c","CH", "j","J", "y","Y", "w","W", "r","R", "q","K", "v","B", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",s="S",t="T",z="Z"}), "hau")
end

-- 48. HAKKA CHINESE (PHA̍K-FA-SṲ / HAKKA PINYIN)
function hakToJpn(word)
    local hM = {
        ["Á"]="a",["á"]="a",["À"]="a",["à"]="a",["Â"]="a",["â"]="a",["Ā"]="a",["ā"]="a",["A̍"]="a",["a̍"]="a",
        ["É"]="e",["é"]="e",["È"]="e",["è"]="e",["Ê"]="e",["ê"]="e",["Ē"]="e",["ē"]="e",["E̍"]="e",["e̍"]="e",
        ["Í"]="i",["í"]="i",["Ì"]="i",["ì"]="i",["Î"]="i",["î"]="i",["Ī"]="i",["ī"]="i",["I̍"]="i",["i̍"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ô"]="o",["ô"]="o",["Ō"]="o",["ō"]="o",["O̍"]="o",["o̍"]="o",
        ["Ú"]="u",["ú"]="u",["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u",["Ū"]="u",["ū"]="u",["U̍"]="u",["u̍"]="u",
        ["Ṳ"]="i",["ṳ"]="i",["Ń"]="n",["ń"]="n",["Ǹ"]="n",["ǹ"]="n",["M̂"]="m",["m̂"]="m"
    }
    local w = u8(word, hM, "[%a1-9]"):gsub("[1-9]", ""):lower(); if w == "" then return {} end
    if w == "ng" then return { "N\\" } elseif w == "m" then return { "m" } end
    w = rep(w, {
        "^ng","G", "ng$","N", "ny","NY", "chh","CH", "ch","CH", "zh","CH", "sh","SH", "rh","Y",
        "kw","KW", "kh","K", "ph","P", "th","T", "ts","TS", "eu","EO", "iu","IU", "oi","OI", "ui","UI",
        "ai","AI", "au","AO", "ia","YA", "ie","YE", "io","YO", "ua","WA", "ue","WE", "uo","WO",
        "v","B", "y","Y", "j","Z", "x","S", "q","CH", "c","TS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), "hak")
end
-- 49. ICELANDIC
function iceToJpn(word)
    local iM = {
        ["Á"]="ao",["á"]="ao",["É"]="ye",["é"]="ye",["Í"]="ii",["í"]="ii",
        ["Ó"]="ou",["ó"]="ou",["Ú"]="uu",["ú"]="uu",["Ý"]="ii",["ý"]="ii",
        ["Æ"]="ai",["æ"]="ai",["Ö"]="o",["ö"]="o",["Þ"]="th",["þ"]="th",["Ð"]="dh",["ð"]="dh"
    }
    local w = u8(word, iM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "hv","KV", "ll","TL", "rl","TL", "rn","TN", "nn","TN",
        "th","S", "dh","Z", "au","OI", "ei","EI", "ey","EI",
        "gj","Y", "kj","CH", "g([ei])","Y%1", "k([ei])","CH%1",
        "j","Y", "v","B", "f","P", "c","K", "q","K", "x","KS", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="B"}), "ice")
end

-- 50. IRISH (GAEILGE)
function iriToJpn(word)
    local gM = {
        ["Á"]="aa",["á"]="aa",["É"]="ee",["é"]="ee",["Í"]="ii",["í"]="ii",
        ["Ó"]="oo",["ó"]="oo",["Ú"]="uu",["ú"]="uu"
    }
    local w = u8(word, gM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        -- Eclipsis & Lenition digraphs
        "^bhf","W", "^mb","M", "^gc","G", "^nd","N", "^ng","N", "^bp","B", "^dt","D",
        "fh","", "sh","H", "th","H", "ph","F", "ch","H", "bh","W", "mh","W", "dh","Y", "gh","Y",
        -- Slender consonant palatalization (before e, i)
        "s([ei])","SH%1", "([ei])s$","%1SH", "t([ei])","CH%1", "d([ei])","J%1",
        -- Vowel digraphs & single letters
        "ea","A", "io","I", "ui","I", "ai","A", "oi","O", "ei","E", "ao","II", "ae","EE",
        "c","K", "q","K", "j","Y", "v","W", "z","S", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y"}), "iri")
end

-- 51. INUKTITUT (SYLLABICS + ROMANIZED)
function inuToJpn(word)
    local sM = {
        ["ᐃ"]="i",["ᐄ"]="ii",["ᐅ"]="u",["ᐆ"]="uu",["ᐊ"]="a",["ᐋ"]="aa",
        ["ᐱ"]="pi",["ᐲ"]="pii",["ᐳ"]="pu",["ᐴ"]="puu",["ᐸ"]="pa",["ᐹ"]="paa",["ᑉ"]="p",
        ["ᑎ"]="ti",["ᑏ"]="tii",["ᑐ"]="tu",["ᑑ"]="tuu",["ᑕ"]="ta",["ᑖ"]="taa",["ᑦ"]="t",
        ["ᑭ"]="ki",["ᑮ"]="kii",["ᑯ"]="ku",["ᑰ"]="kuu",["ᑲ"]="ka",["ᑳ"]="kaa",["ᒃ"]="k",
        ["ᒋ"]="gi",["ᒌ"]="gii",["ᒍ"]="gu",["ᒎ"]="guu",["ᒐ"]="ga",["ᒑ"]="gaa",["ᒡ"]="g",
        ["ᒥ"]="mi",["ᒦ"]="mii",["ᒧ"]="mu",["ᒨ"]="muu",["ᒪ"]="ma",["ᒫ"]="maa",["ᒻ"]="m",
        ["ᓂ"]="ni",["ᓃ"]="nii",["ᓄ"]="nu",["ᓅ"]="nuu",["ᓇ"]="na",["ᓈ"]="naa",["ᓐ"]="n",
        ["ᓯ"]="si",["ᓰ"]="sii",["ᓱ"]="su",["ᓲ"]="suu",["ᓴ"]="sa",["ᓵ"]="saa",["ᔅ"]="s",
        ["ᓕ"]="li",["ᓖ"]="lii",["ᓗ"]="lu",["ᓘ"]="luu",["ᓚ"]="la",["ᓛ"]="laa",["ᓪ"]="l",
        ["ᔨ"]="yi",["ᔩ"]="yii",["ᔪ"]="yu",["ᔫ"]="yuu",["ᔭ"]="ya",["ᔮ"]="yaa",["ᔾ"]="y",
        ["ᕕ"]="vi",["ᕖ"]="vii",["ᕗ"]="vu",["ᕘ"]="vuu",["ᕙ"]="va",["ᕚ"]="vaa",["ᕝ"]="v",
        ["ᕆ"]="ri",["ᕇ"]="rii",["ᕈ"]="ru",["ᕉ"]="ruu",["ᕋ"]="ra",["ᕌ"]="raa",["ᕐ"]="r",
        ["ᕿ"]="qi",["ᖀ"]="qii",["ᖁ"]="qu",["ᖂ"]="quu",["ᖃ"]="qa",["ᖄ"]="qaa",["ᖅ"]="q",
        ["ᖏ"]="ngi",["ᖐ"]="ngii",["ᖑ"]="ngu",["ᖒ"]="nguu",["ᖓ"]="nga",["ᖔ"]="ngaa",["ᖕ"]="ng",
        ["ᙱ"]="nngi",["ᙲ"]="nngii",["ᙳ"]="nngu",["ᙴ"]="nnguu",["ᙵ"]="nnga",["ᙶ"]="nngaa",["ᖖ"]="nng",
        ["ᖠ"]="li",["ᖡ"]="lii",["ᖢ"]="lu",["ᖣ"]="luu",["ᖤ"]="la",["ᖥ"]="laa",["ᖦ"]="l",
        ["Ł"]="l",["ł"]="l",["ɬ"]="l"
    }
    local w = u8(word, sM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "nng","N", "ng","N", "rng","N", "jj","J", "ll","R", "ts","TS",
        "ai","AI", "au","AO", "ii","II", "uu","UU", "aa","AA",
        "q","K", "v","B", "j","Y", "y","Y", "c","K", "x","KS", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W"}), "inu")
end
-- 52. JAVANESE (LATIN / CARAKAN ROMANIZATION)
function javToJpn(word)
    local jM = {
        ["É"]="e",["é"]="e",["È"]="e",["è"]="e",["Ê"]="u",["ê"]="u"
    }
    local w = u8(word, jM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ngg","NG", "ng","N", "ny","NY", "dh","D", "th","T", "sy","SH", "kh","H",
        "ai","AI", "au","AO", "oi","OI", "c","CH", "j","J", "y","Y", "v","B", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), "jav")
end

-- 53. MALAY (BAHASA MELAYU - RUMI)
function msaToJpn(word)
    local mM = { ["É"]="e",["é"]="e",["È"]="e",["è"]="e" }
    local w = u8(word, mM, "%a"):lower(); if w == "" then return {} end
    -- Standard Johor-Riau open-final 'a' reduction (e.g., saya -> saye/sayo)
    if #w > 2 then w = w:gsub("a$", "O") end
    w = rep(w, {
        "ngg","NG", "ng","N", "ny","NY", "sy","SH", "kh","H", "gh","G",
        "ai","AI", "au","AO", "oi","OI", "c","CH", "j","J", "y","Y", "v","B", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), "msa")
end

-- 54. MĀORI (TE REO MĀORI)
function maoToJpn(word)
    local mM = {
        ["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",
        ["Ō"]="oo",["ō"]="oo",["Ū"]="uu",["ū"]="uu"
    }
    local w = u8(word, mM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "wh","F", "ng","N", "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU",
        "ae","AE", "ai","AI", "ao","AO", "au","AO", "ei","EI", "oe","OE", "oi","OI", "ou","OU"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",f="F",h="H",k="K",m="M",n="N",p="P",r="R",t="T",w="W"}), "mao")
end
-- 55. NAVAJO (DINÉ BIZAAD)
function navToJpn(word)
    local nM = {
        ["Á"]="a",["á"]="a",["Ą"]="an",["ą"]="an",["Ą́"]="an",["ą́"]="an",
        ["É"]="e",["é"]="e",["Ę"]="en",["ę"]="en",["Ę́"]="en",["ę́"]="en",
        ["Í"]="i",["í"]="i",["Į"]="in",["į"]="in",["Į́"]="in",["į́"]="in",
        ["Ó"]="o",["ó"]="o",["Ǫ"]="on",["ǫ"]="on",["Ǫ́"]="on",["ǫ́"]="on",
        ["Ł"]="s",["ł"]="s",["Ń"]="n",["ń"]="n",["ʼ"]="",["'"]=""
    }
    local w = u8(word, nM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "tł","TR", "tl","TR", "dl","DR", "dz","DZ", "ts","TS", "ch","CH", "zh","Z", "sh","SH",
        "gh","G", "hw","W", "kw","KW", "y","Y", "w","W", "j","J", "x","H"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",s="S",t="T",z="Z"}), "nav")
end

-- 56. NEPALI (DEVANAGARI + ROMANIZED)
function nepToJpn(word)
    local dM = {
        ["अ"]="a",["आ"]="aa",["इ"]="i",["ई"]="ii",["उ"]="u",["ऊ"]="uu",["ऋ"]="ri",["ए"]="e",["ऐ"]="ai",["ओ"]="o",["औ"]="au",
        ["क"]="ka",["ख"]="kha",["ग"]="ga",["घ"]="gha",["ङ"]="nga",["च"]="cha",["छ"]="chha",["ज"]="ja",["झ"]="jha",["ञ"]="nya",
        ["ट"]="ta",["ठ"]="tha",["ड"]="da",["ढ"]="dha",["ण"]="na",["त"]="ta",["थ"]="tha",["द"]="da",["ध"]="dha",["न"]="na",
        ["प"]="pa",["फ"]="pha",["ब"]="ba",["भ"]="bha",["म"]="ma",["य"]="ya",["र"]="ra",["ल"]="la",["व"]="wa",["श"]="sa",
        ["ष"]="sa",["स"]="sa",["ह"]="ha",["ा"]="A",["ि"]="I",["ी"]="II",["ु"]="U",["ू"]="UU",["े"]="E",["ै"]="AI",
        ["ो"]="O",["ौ"]="AO",["्"]="*",["ं"]="n",["ँ"]="n",["ः"]="h"
    }
    local w = u8(word, dM, "%a"):gsub("a([AIUEO*]+)", "%1"):gsub("%*", ""):lower(); if w == "" then return {} end
    w = rep(w, {
        "chh","CH", "ch","CH", "sh","SH", "kh","K", "gh","G", "jh","J", "th","T", "dh","D", "ph","P", "bh","B",
        "ng","N", "ny","NY", "aa","AA", "ee","II", "ii","II", "oo","UU", "uu","UU", "ai","AI", "au","AO",
        "q","K", "x","KS", "c","K", "v","B"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y",z="Z"}), "nep")
end

-- 57. OKINAWAN / UCHINAAGUCHI (KANA + ROMANIZED)
function okiToJpn(word)
    local kM = {
        ["あ"]="a",["い"]="i",["う"]="u",["え"]="e",["お"]="o",["ア"]="a",["イ"]="i",["ウ"]="u",["エ"]="e",["オ"]="o",
        ["か"]="ka",["き"]="ki",["く"]="ku",["け"]="ke",["こ"]="ko",["カ"]="ka",["キ"]="ki",["ク"]="ku",["ケ"]="ke",["コ"]="ko",
        ["が"]="ga",["ぎ"]="gi",["ぐ"]="gu",["げ"]="ge",["ご"]="go",["ガ"]="ga",["ギ"]="gi",["グ"]="gu",["ゲ"]="ge",["ゴ"]="go",
        ["さ"]="sa",["し"]="shi",["す"]="su",["せ"]="se",["そ"]="so",["サ"]="sa",["シ"]="shi",["ス"]="su",["セ"]="se",["ソ"]="so",
        ["ざ"]="za",["じ"]="ji",["ず"]="zu",["ぜ"]="ze",["ぞ"]="zo",["ザ"]="za",["ジ"]="ji",["ズ"]="zu",["ゼ"]="ze",["ゾ"]="zo",
        ["た"]="ta",["ち"]="chi",["つ"]="tsu",["て"]="te",["と"]="to",["タ"]="ta",["チ"]="chi",["ツ"]="tsu",["テ"]="te",["ト"]="to",
        ["だ"]="da",["ぢ"]="ji",["づ"]="zu",["で"]="de",["ど"]="do",["ダ"]="da",["ヂ"]="ji",["ヅ"]="zu",["デ"]="de",["ド"]="do",
        ["な"]="na",["に"]="ni",["ぬ"]="nu",["ね"]="ne",["の"]="no",["ナ"]="na",["ニ"]="ni",["ヌ"]="nu",["ネ"]="ne",["ノ"]="no",
        ["は"]="ha",["ひ"]="hi",["ふ"]="hu",["へ"]="he",["ほ"]="ho",["ハ"]="ha",["ヒ"]="hi",["フ"]="hu",["ヘ"]="he",["ホ"]="ho",
        ["ば"]="ba",["び"]="bi",["ぶ"]="bu",["べ"]="be",["ぼ"]="bo",["バ"]="ba",["ビ"]="bi",["ブ"]="bu",["ベ"]="be",["ボ"]="bo",
        ["ぱ"]="pa",["ぴ"]="pi",["ぷ"]="pu",["ぺ"]="pe",["ぽ"]="po",["パ"]="pa",["ピ"]="pi",["プ"]="pu",["ペ"]="pe",["ポ"]="po",
        ["ま"]="ma",["み"]="mi",["む"]="mu",["め"]="me",["も"]="mo",["マ"]="ma",["ミ"]="mi",["ム"]="mu",["メ"]="me",["モ"]="mo",
        ["や"]="ya",["ゆ"]="yu",["よ"]="yo",["ヤ"]="ya",["ユ"]="yu",["ヨ"]="yo",
        ["ら"]="ra",["り"]="ri",["る"]="ru",["れ"]="re",["ろ"]="ro",["ラ"]="ra",["リ"]="ri",["ル"]="ru",["レ"]="re",["ロ"]="ro",
        ["わ"]="wa",["を"]="wo",["ん"]="n",["ワ"]="wa",["ヲ"]="wo",["ン"]="n",
        ["ゃ"]="ya",["ゅ"]="yu",["ょ"]="yo",["ャ"]="ya",["ュ"]="yu",["ョ"]="yo",
        ["ぁ"]="a",["ぃ"]="i",["ぅ"]="u",["ぇ"]="e",["ぉ"]="o",["ァ"]="a",["ィ"]="i",["ゥ"]="u",["ェ"]="e",["ォ"]="o",
        ["っ"]="t",["ッ"]="t",["ー"]=""
    }
    -- Handle Okinawan Kana digraphs before single-character mapping
    local w = word:gsub("[くク][ゎわヮワ]", "kwa"):gsub("[ぐグ][ゎわヮワ]", "gwa")
                  :gsub("[ふフ][ぁァ]", "fa"):gsub("[ふフ][ぃィ]", "fi"):gsub("[ふフ][ぇェ]", "fe"):gsub("[ふフ][ぉォ]", "fo")
                  :gsub("[てテ][ぃィ]", "ti"):gsub("[でデ][ぃィ]", "di"):gsub("[とト][ぅゥ]", "tu"):gsub("[どド][ぅゥ]", "du")
                  :gsub("[ちチ][ぇェ]", "che"):gsub("[じジ][ぇェ]", "je"):gsub("[しシ][ぇェ]", "she")
                  :gsub("[きキぎギしシじジちチにニひヒびビぴピみミリリ][ゃゅょャュョ]", function(s)
                      local head = s:sub(1, 3)
                      local tail = s:sub(4)
                      local c = ({["き"]="k'",["キ"]="k'",["ぎ"]="g'",["ギ"]="g'",["し"]="sh",["シ"]="sh",["じ"]="j",["ジ"]="j",["ち"]="ch",["チ"]="ch",["に"]="ny",["ニ"]="ny",["ひ"]="h'",["ヒ"]="h'",["び"]="b'",["ビ"]="b'",["ぴ"]="p'",["ピ"]="p'",["み"]="m'",["ミ"]="m'",["り"]="r'",["リ"]="r'"})[head] or ""
                      local v = ({["ゃ"]="a",["ャ"]="a",["ゅ"]="u",["ュ"]="u",["ょ"]="o",["ョ"]="o"})[tail] or ""
                      return c .. v
                  end)
    w = u8(w, kM, "[%a']"):lower(); if w == "" then return {} end
    w = rep(w, {
        "'","", "kwa","KWA", "gwa","GWA", "kw","KW", "gw","GW", "hw","F",
        "ch","CH", "sh","SH", "ts","TS", "ny","NY", "aa","AA", "ii","II", "uu","UU", "ee","EE", "oo","OO",
        "y","Y", "w","W", "j","J", "z","Z", "f","F", "c","CH", "q","K"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "oki")
end
-- 58. QUECHUA (RUNASIMI)
function queToJpn(word)
    local qM = {
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",
        ["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",["Ñ"]="NY",["ñ"]="NY",["ʼ"]="",["'"]=""
    }
    local w = u8(word, qM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "chh","CH", "ch","CH", "sh","SH", "ll","LY", "kh","K", "ph","P", "qh","K", "th","T",
        "hu","W", "q","K", "y","Y", "w","W", "r","R", "c","K", "v","B", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",s="S",t="T"}), "que")
end

-- 59. ROMANIAN (ROMÂNĂ)
function ronToJpn(word)
    local rM = {
        ["Ă"]="u",["ă"]="u",["Â"]="u",["â"]="u",["Î"]="u",["î"]="u",
        ["Ș"]="sh",["ș"]="sh",["Ş"]="sh",["ş"]="sh",
        ["Ț"]="ts",["ț"]="ts",["Ţ"]="ts",["ţ"]="ts"
    }
    local w = u8(word, rM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "sh","SH", "ts","TS", "che","KE", "chi","KI", "ghe","GE", "ghi","GI",
        "ce","CHE", "ci","CHI", "ge","JE", "gi","JI",
        "ea","YA", "oa","WA", "qu","K", "c","K", "j","Z", "v","B", "y","I", "w","B", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "ron")
end

-- 60. SAMOAN (GAGANA SĀMOA)
function smoToJpn(word)
    local sM = {
        ["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",
        ["Ō"]="oo",["ō"]="oo",["Ū"]="uu",["ū"]="uu",["ʻ"]="",["'"]=""
    }
    local w = u8(word, sM, "%a"):lower(); if w == "" then return {} end
    -- In Samoan orthography, 'g' represents the velar nasal 'ng'
    w = rep(w, {
        "ng","N", "g","N", "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU",
        "ae","AE", "ai","AI", "ao","AO", "au","AO", "ei","EI", "ou","OU"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",f="F",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B"}), "smo")
end
-- 61. TAMIL (NATIVE TAMIL SCRIPT + ROMANIZED)
function tamToJpn(word)
    -- Handle multi-part Tamil vowel signs before single-character mapping
    local w = word:gsub("ொ", "o"):gsub("ோ", "oo"):gsub("ௌ", "au")
    local tM = {
        ["அ"]="a",["ஆ"]="aa",["இ"]="i",["ஈ"]="ii",["உ"]="u",["ஊ"]="uu",
        ["எ"]="e",["ஏ"]="ee",["ஐ"]="ai",["ஒ"]="o",["ஓ"]="oo",["ஔ"]="au",
        ["க"]="ka",["ங"]="nga",["ச"]="cha",["ஞ"]="nya",["ட"]="ta",["ண"]="na",
        ["த"]="ta",["ந"]="na",["ன"]="na",["ப"]="pa",["ம"]="ma",["ய"]="ya",
        ["ர"]="ra",["ற"]="ra",["ல"]="la",["ள"]="la",["ழ"]="ra",["வ"]="va",
        ["ஜ"]="ja",["ஷ"]="sha",["ஸ"]="sa",["ஹ"]="ha",["ஃ"]="h",
        ["ா"]="A",["ி"]="I",["ீ"]="II",["ு"]="U",["ூ"]="UU",
        ["ெ"]="E",["ே"]="EE",["ை"]="AI",["ொ"]="O",["ோ"]="OO",["ௌ"]="AO",["்"]="*"
    }
    w = u8(w, tM, "%a"):gsub("a([AIUEO*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "nk","NG", "ng","N", "ny","NY", "nj","J", "nt","ND", "nd","ND", "mp","MB", "mb","MB",
        "ch","CH", "sh","SH", "zh","R", "th","T", "dh","D", "ph","P", "bh","B",
        "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU", "ai","AI", "au","AO",
        "([aeiou])k([aeiou])","%1g%2", "([aeiou])p([aeiou])","%1b%2", "([aeiou])t([aeiou])","%1d%2",
        "v","B", "q","K", "c","CH", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="B",y="Y",z="Z"}), "tam")
end

-- 62. TELUGU (NATIVE TELUGU SCRIPT + ROMANIZED)
function telToJpn(word)
    local tM = {
        ["అ"]="a",["ఆ"]="aa",["ఇ"]="i",["ఈ"]="ii",["ఉ"]="u",["ఊ"]="uu",["ఋ"]="ri",
        ["ఎ"]="e",["ఏ"]="ee",["ఐ"]="ai",["ఒ"]="o",["ఓ"]="oo",["ఔ"]="au",
        ["క"]="ka",["ఖ"]="kha",["గ"]="ga",["ఘ"]="gha",["ఙ"]="nga",
        ["చ"]="cha",["ఛ"]="chha",["జ"]="ja",["ఝ"]="jha",["ఞ"]="nya",
        ["ట"]="ta",["ఠ"]="tha",["డ"]="da",["ఢ"]="dha",["ణ"]="na",
        ["త"]="ta",["థ"]="tha",["ద"]="da",["ధ"]="dha",["న"]="na",
        ["ప"]="pa",["ఫ"]="pha",["బ"]="ba",["భ"]="bha",["మ"]="ma",
        ["య"]="ya",["ర"]="ra",["ఱ"]="ra",["ల"]="la",["ళ"]="la",["వ"]="va",
        ["శ"]="sha",["ష"]="sha",["స"]="sa",["హ"]="ha",
        ["ా"]="A",["ి"]="I",["ీ"]="II",["ు"]="U",["ూ"]="UU",["ృ"]="RI",
        ["ె"]="E",["ే"]="EE",["ై"]="AI",["ొ"]="O",["ో"]="OO",["ౌ"]="AO",
        ["్"]="*",["ం"]="n",["ః"]="h"
    }
    local w = u8(word, tM, "%a"):gsub("a([AIUEOR*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "chh","CH", "ch","CH", "sh","SH", "kh","K", "gh","G", "jh","J", "th","T", "dh","D", "ph","P", "bh","B",
        "ng","N", "ny","NY", "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU", "ai","AI", "au","AO",
        "v","B", "q","K", "c","CH", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="B",y="Y",z="Z"}), "tel")
end

-- 63. GUJARATI (NATIVE GUJARATI SCRIPT + ROMANIZED)
function gujToJpn(word)
    local gM = {
        ["અ"]="a",["આ"]="aa",["ઇ"]="i",["ઈ"]="ii",["ઉ"]="u",["ઊ"]="uu",["ઋ"]="ri",
        ["એ"]="e",["ઐ"]="ai",["ઓ"]="o",["ઔ"]="au",
        ["ક"]="ka",["ખ"]="kha",["ગ"]="ga",["ઘ"]="gha",["ઙ"]="nga",
        ["ચ"]="cha",["છ"]="chha",["જ"]="ja",["ઝ"]="jha",["ઞ"]="nya",
        ["ટ"]="ta",["ઠ"]="tha",["ડ"]="da",["ઢ"]="dha",["ણ"]="na",
        ["ત"]="ta",["થ"]="tha",["દ"]="da",["ધ"]="dha",["ન"]="na",
        ["પ"]="pa",["ફ"]="fa",["બ"]="ba",["ભ"]="bha",["મ"]="ma",
        ["ય"]="ya",["ર"]="ra",["લ"]="la",["ળ"]="la",["વ"]="va",
        ["શ"]="sha",["ષ"]="sha",["સ"]="sa",["હ"]="ha",
        ["ા"]="A",["િ"]="I",["ી"]="II",["ુ"]="U",["ૂ"]="UU",["ૃ"]="RI",
        ["ે"]="E",["ૈ"]="AI",["ો"]="O",["ૌ"]="AO",
        ["્"]="*",["ં"]="n",["ઁ"]="n",["ઃ"]="h"
    }
    local w = u8(word, gM, "%a"):gsub("a([AIUEOR*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "chh","CH", "ch","CH", "sh","SH", "kh","K", "gh","G", "jh","J", "th","T", "dh","D", "ph","F", "bh","B",
        "ng","N", "ny","NY", "aa","AA", "ee","II", "ii","II", "oo","UU", "uu","UU", "ai","AI", "au","AO",
        "v","B", "q","K", "c","CH", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="B",y="Y",z="Z"}), "guj")
end
-- 64. KANNADA (NATIVE KANNADA SCRIPT + ROMANIZED)
function kanToJpn(word)
    local kM = {
        ["ಅ"]="a",["ಆ"]="aa",["ಇ"]="i",["ಈ"]="ii",["ಉ"]="u",["ಊ"]="uu",["ಋ"]="ri",
        ["ಎ"]="e",["ಏ"]="ee",["ಐ"]="ai",["ಒ"]="o",["ಓ"]="oo",["ಔ"]="au",
        ["ಕ"]="ka",["ಖ"]="kha",["ಗ"]="ga",["ಘ"]="gha",["ಙ"]="nga",
        ["ಚ"]="cha",["ಛ"]="chha",["ಜ"]="ja",["ಝ"]="jha",["ಞ"]="nya",
        ["ಟ"]="ta",["ಠ"]="tha",["ಡ"]="da",["ಢ"]="dha",["ಣ"]="na",
        ["ತ"]="ta",["ಥ"]="tha",["ದ"]="da",["ಧ"]="dha",["ನ"]="na",
        ["ಪ"]="pa",["ಫ"]="pha",["ಬ"]="ba",["ಭ"]="bha",["ಮ"]="ma",
        ["ಯ"]="ya",["ರ"]="ra",["ಱ"]="ra",["ಲ"]="la",["ಳ"]="la",["ವ"]="va",
        ["ಶ"]="sha",["ಷ"]="sha",["ಸ"]="sa",["ಹ"]="ha",
        ["ಾ"]="A",["ಿ"]="I",["ೀ"]="II",["ು"]="U",["ೂ"]="UU",["ೃ"]="RI",
        ["ೆ"]="E",["ೇ"]="EE",["ೈ"]="AI",["ೊ"]="O",["ೋ"]="OO",["ೌ"]="AO",
        ["್"]="*",["ಂ"]="n",["ಃ"]="h"
    }
    local w = u8(word, kM, "%a"):gsub("a([AIUEOR*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "chh","CH", "ch","CH", "sh","SH", "kh","K", "gh","G", "jh","J", "th","T", "dh","D", "ph","P", "bh","B",
        "ng","N", "ny","NY", "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU", "ai","AI", "au","AO",
        "v","B", "q","K", "c","CH", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="B",y="Y",z="Z"}), "kan")
end

-- 65. WU CHINESE / SHANGHAINESE (WUGNIU / WU PINYIN)
function wuToJpn(word)
    local w = word:gsub("[^%a1-9]", ""):gsub("[1-9]", ""):lower(); if w == "" then return {} end
    if w == "ng" then return { "N\\" } elseif w == "m" then return { "m" } end
    -- Strip final glottal stop markers (-h, -q, -k) after a vowel
    w = w:gsub("([aeiouy])[hqk]$", "%1")
    w = rep(w, {
        "^ng","G", "ny","NY", "gh","G", "zh","Z", "sh","SH", "ch","CH", "dz","DZ", "ts","TS",
        "j","J", "q","CH", "x","SH", "v","B", "y","Y", "w","W",
        "aon","ON", "an","EN", "en","EN", "in","IN", "on","ON", "un","UN", "yn","IN",
        "ae","E", "au","AO", "eu","EO", "oe","O", "ou","OU", "ia","YA", "ie","YE", "io","YO", "iu","YU",
        "ua","WA", "ue","WE", "uo","WO", "c","TS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="I",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "wu")
end

-- 66. YAEYAMA / YAIMAMUNI (KANA + ROMANIZED)
function yaeToJpn(word)
    local yM = {
        ["Ï"]="i",["ï"]="i",["Ë"]="e",["ë"]="e",["Ü"]="u",["ü"]="u",
        ["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",["Ō"]="oo",["ō"]="oo",["Ū"]="uu",["ū"]="uu",
        ["あ"]="a",["い"]="i",["う"]="u",["え"]="e",["お"]="o",["ア"]="a",["イ"]="i",["ウ"]="u",["エ"]="e",["オ"]="o",
        ["か"]="ka",["き"]="ki",["く"]="ku",["け"]="ke",["こ"]="ko",["カ"]="ka",["キ"]="ki",["ク"]="ku",["ケ"]="ke",["コ"]="ko",
        ["が"]="ga",["ぎ"]="gi",["ぐ"]="gu",["げ"]="ge",["ご"]="go",["ガ"]="ga",["ギ"]="gi",["グ"]="gu",["ゲ"]="ge",["ゴ"]="go",
        ["さ"]="sa",["し"]="shi",["す"]="su",["せ"]="se",["そ"]="so",["サ"]="sa",["シ"]="shi",["ス"]="su",["セ"]="se",["ソ"]="so",
        ["ざ"]="za",["じ"]="ji",["ず"]="zu",["ぜ"]="ze",["ぞ"]="zo",["ザ"]="za",["ジ"]="ji",["ズ"]="zu",["ゼ"]="ze",["ゾ"]="zo",
        ["た"]="ta",["ち"]="chi",["つ"]="tsu",["て"]="te",["と"]="to",["タ"]="ta",["チ"]="chi",["ツ"]="tsu",["テ"]="te",["ト"]="to",
        ["だ"]="da",["ぢ"]="ji",["づ"]="zu",["で"]="de",["ど"]="do",["ダ"]="da",["ヂ"]="ji",["ヅ"]="zu",["デ"]="de",["ド"]="do",
        ["な"]="na",["に"]="ni",["ぬ"]="nu",["ね"]="ne",["の"]="no",["ナ"]="na",["ニ"]="ni",["ヌ"]="nu",["ネ"]="ne",["ノ"]="no",
        ["は"]="ha",["ひ"]="hi",["ふ"]="hu",["へ"]="he",["ほ"]="ho",["ハ"]="ha",["ヒ"]="hi",["フ"]="hu",["ヘ"]="he",["ホ"]="ho",
        ["ば"]="ba",["び"]="bi",["ぶ"]="bu",["べ"]="be",["ぼ"]="bo",["バ"]="ba",["ビ"]="bi",["ブ"]="bu",["ベ"]="be",["ボ"]="bo",
        ["ぱ"]="pa",["ぴ"]="pi",["ぷ"]="pu",["ぺ"]="pe",["ぽ"]="po",["パ"]="pa",["ピ"]="pi",["プ"]="pu",["ペ"]="pe",["ポ"]="po",
        ["ま"]="ma",["み"]="mi",["む"]="mu",["め"]="me",["も"]="mo",["マ"]="ma",["ミ"]="mi",["ム"]="mu",["メ"]="me",["モ"]="mo",
        ["や"]="ya",["ゆ"]="yu",["よ"]="yo",["ヤ"]="ya",["ユ"]="yu",["ヨ"]="yo",
        ["ら"]="ra",["り"]="ri",["る"]="ru",["れ"]="re",["ろ"]="ro",["ラ"]="ra",["リ"]="ri",["ル"]="ru",["レ"]="re",["ロ"]="ro",
        ["わ"]="wa",["を"]="wo",["ん"]="n",["ワ"]="wa",["ヲ"]="wo",["ン"]="n",
        ["ゃ"]="ya",["ゅ"]="yu",["ょ"]="yo",["ャ"]="ya",["ュ"]="yu",["ョ"]="yo",
        ["ぁ"]="a",["ぃ"]="i",["ぅ"]="u",["ぇ"]="e",["ぉ"]="o",["ァ"]="a",["ィ"]="i",["ゥ"]="u",["ェ"]="e",["ォ"]="o",
        ["っ"]="t",["ッ"]="t",["ー"]=""
    }
    local w = word:gsub("[くク][ゎわヮワ]", "kwa"):gsub("[ぐグ][ゎわヮワ]", "gwa")
                  :gsub("[ふフ][ぁァ]", "fa"):gsub("[ふフ][ぃィ]", "fi"):gsub("[ふフ][ぇェ]", "fe"):gsub("[ふフ][ぉォ]", "fo")
                  :gsub("[てテ][ぃィ]", "ti"):gsub("[でデ][ぃィ]", "di"):gsub("[とト][ぅゥ]", "tu"):gsub("[どド][ぅゥ]", "du")
                  :gsub("[ちチ][ぇェ]", "che"):gsub("[じジ][ぇェ]", "je"):gsub("[しシ][ぇェ]", "she")
                  :gsub("[きキぎギしシじジちチにニひヒびビぴピみミリリ][ゃゅょャュョ]", function(s)
                      local head = s:sub(1, 3)
                      local tail = s:sub(4)
                      local c = ({["き"]="k'",["キ"]="k'",["ぎ"]="g'",["ギ"]="g'",["し"]="sh",["シ"]="sh",["じ"]="j",["ジ"]="j",["ち"]="ch",["チ"]="ch",["に"]="ny",["ニ"]="ny",["ひ"]="h'",["ヒ"]="h'",["び"]="b'",["ビ"]="b'",["ぴ"]="p'",["ピ"]="p'",["み"]="m'",["ミ"]="m'",["り"]="r'",["リ"]="r'"})[head] or ""
                      local v = ({["ゃ"]="a",["ャ"]="a",["ゅ"]="u",["ュ"]="u",["ょ"]="o",["ョ"]="o"})[tail] or ""
                      return c .. v
                  end)
    w = u8(w, yM, "[%a']"):lower(); if w == "" then return {} end
    w = rep(w, {
        "'","", "kwa","KWA", "gwa","GWA", "kw","KW", "gw","GW", "hw","F",
        "ch","CH", "sh","SH", "ts","TS", "ny","NY", "aa","AA", "ii","II", "uu","UU", "ee","EE", "oo","OO",
        "y","Y", "w","W", "j","J", "z","Z", "f","F", "c","CH", "q","K"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "yae")
end
-- 67. MALAYALAM (NATIVE SCRIPT + ROMANIZED)
function malToJpn(word)
    local w = word:gsub("ൊ", "o"):gsub("ോ", "oo"):gsub("ൌ", "au"):gsub("ൌ", "au")
    local mM = {
        ["അ"]="a",["ആ"]="aa",["ഇ"]="i",["ഈ"]="ii",["ഉ"]="u",["ഊ"]="uu",["ഋ"]="ri",
        ["എ"]="e",["ഏ"]="ee",["ഐ"]="ai",["ഒ"]="o",["ഓ"]="oo",["ഔ"]="au",
        ["ക"]="ka",["ഖ"]="kha",["ഗ"]="ga",["ഘ"]="gha",["ങ"]="nga",
        ["ച"]="cha",["ഛ"]="chha",["ജ"]="ja",["ഝ"]="jha",["ഞ"]="nya",
        ["ട"]="ta",["ഠ"]="tha",["ഡ"]="da",["ഢ"]="dha",["ണ"]="na",
        ["ത"]="ta",["ഥ"]="tha",["ദ"]="da",["ധ"]="dha",["ന"]="na",["ഩ"]="na",
        ["പ"]="pa",["ഫ"]="fa",["ബ"]="ba",["ഭ"]="bha",["മ"]="ma",
        ["യ"]="ya",["ര"]="ra",["റ"]="ra",["ല"]="la",["ള"]="la",["ഴ"]="ra",["വ"]="va",
        ["ശ"]="sha",["ഷ"]="sha",["സ"]="sa",["ഹ"]="ha",
        ["ാ"]="A",["ി"]="I",["ീ"]="II",["ു"]="U",["ൂ"]="UU",["ൃ"]="RI",
        ["െ"]="E",["േ"]="EE",["ൈ"]="AI",["ൊ"]="O",["ോ"]="OO",
        ["്"]="*",["ം"]="m",["ഃ"]="h",["ൺ"]="n",["ൻ"]="n",["ർ"]="r",["ൽ"]="l",["ൾ"]="l",["ൿ"]="k"
    }
    w = u8(w, mM, "%a"):gsub("a([AIUEOR*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "chh","CH","ch","CH","sh","SH","zh","R","kh","K","gh","G","jh","J","th","T","dh","D","ph","F","bh","B",
        "ng","N","ny","NY","aa","AA","ee","EE","ii","II","oo","OO","uu","UU","ai","AI","au","AO",
        "v","B","q","K","c","CH","x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="B",y="Y",z="Z"}), "mal")
end

-- 68. KHMER (NATIVE SCRIPT + ROMANIZED)
function khmToJpn(word)
    local kM = {
        ["ក"]="ka",["ខ"]="kha",["គ"]="ko",["ឃ"]="kho",["ង"]="ngo",
        ["ច"]="cha",["ឆ"]="chha",["ជ"]="cho",["ឈ"]="chho",["ញ"]="nyo",
        ["ដ"]="da",["ឋ"]="tha",["ឌ"]="do",["ឍ"]="tho",["ណ"]="na",
        ["ត"]="ta",["ថ"]="tha",["ទ"]="to",["ធ"]="tho",["ន"]="no",
        ["ប"]="ba",["ផ"]="pha",["ព"]="po",["ភ"]="pho",["ម"]="mo",
        ["យ"]="yo",["រ"]="ro",["ល"]="lo",["វ"]="vo",["ស"]="sa",["ហ"]="ha",["ឡ"]="la",["អ"]="a",
        ["ា"]="A",["ិ"]="I",["ី"]="II",["ឹ"]="U",["ឺ"]="UU",["ុ"]="U",["ូ"]="UU",["ួ"]="UA",
        ["ើ"]="AE",["ឿ"]="UA",["ៀ"]="IA",["េ"]="E",["ែ"]="AE",["ៃ"]="AI",["ោ"]="O",["ៅ"]="AO",
        ["ុំ"]="UM",["ំ"]="AM",["ាំ"]="AM",["ះ"]="AH",["្"]="*"
    }
    local w = u8(word, kM, "%a"):gsub("[ao]([AIUEO*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "chh","CH","ch","CH","sh","SH","kh","K","th","T","ph","P","ng","N","ny","NY",
        "ua","WA","ia","YA","aa","AA","ee","EE","ii","II","oo","OO","uu","UU","ai","AI","ao","AO","ae","E",
        "v","B","q","K","c","CH","x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y",z="Z"}), "khm")
end

-- 69. GEORGIAN (MKHEDRULI SCRIPT + ROMANIZED)
function geoToJpn(word)
    local gM = {
        ["ა"]="a",["ბ"]="b",["გ"]="g",["დ"]="d",["ე"]="e",["ვ"]="v",["ზ"]="z",["თ"]="t",["ი"]="i",["კ"]="k",
        ["ლ"]="l",["მ"]="m",["ნ"]="n",["ო"]="o",["პ"]="p",["ჟ"]="zh",["რ"]="r",["ს"]="s",["ტ"]="t",["უ"]="u",
        ["ფ"]="p",["ქ"]="k",["ღ"]="gh",["ყ"]="k",["შ"]="sh",["ჩ"]="ch",["ც"]="ts",["ძ"]="dz",["წ"]="ts",["ჭ"]="ch",
        ["ხ"]="kh",["ჯ"]="j",["ჰ"]="h"
    }
    local w = u8(word, gM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, { "ch","CH","sh","SH","zh","Z","ts","TS","dz","DZ","kh","H","gh","G","q","K","c","TS","v","B","w","B","y","Y","x","H" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "geo")
end
-- 70. AMHARIC (GE'EZ SCRIPT + ROMANIZED)
function amhToJpn(word)
    local aM = {
        ["ሀ"]="ha",["ሁ"]="hu",["ሂ"]="hi",["ሃ"]="ha",["ሄ"]="he",["ህ"]="h",["ሆ"]="ho",
        ["ለ"]="le",["ሉ"]="lu",["ሊ"]="li",["ላ"]="la",["ሌ"]="le",["ል"]="l",["ሎ"]="lo",
        ["ሐ"]="ha",["ሑ"]="hu",["ሒ"]="hi",["ሓ"]="ha",["ሔ"]="he",["ሕ"]="h",["ሖ"]="ho",
        ["መ"]="me",["ሙ"]="mu",["ሚ"]="mi",["ማ"]="ma",["ሜ"]="me",["ም"]="m",["ሞ"]="mo",
        ["ሠ"]="se",["ሡ"]="su",["ሢ"]="si",["ሣ"]="sa",["ሤ"]="se",["ሥ"]="s",["ሦ"]="so",
        ["ረ"]="re",["ሩ"]="ru",["ሪ"]="ri",["ራ"]="ra",["ሬ"]="re",["ር"]="r",["ሮ"]="ro",
        ["ሰ"]="se",["ሱ"]="su",["ሲ"]="si",["ሳ"]="sa",["ሴ"]="se",["ስ"]="s",["ሶ"]="so",
        ["ሸ"]="she",["ሹ"]="shu",["ሺ"]="shi",["ሻ"]="sha",["ሼ"]="she",["ሽ"]="sh",["ሾ"]="sho",
        ["ቀ"]="ke",["ቁ"]="ku",["ቂ"]="ki",["ቃ"]="ka",["ቄ"]="ke",["ቅ"]="k",["ቆ"]="ko",
        ["በ"]="be",["ቡ"]="bu",["ቢ"]="bi",["ባ"]="ba",["ቤ"]="be",["ብ"]="b",["ቦ"]="bo",
        ["ቨ"]="ve",["ቩ"]="vu",["ቪ"]="vi",["ቫ"]="va",["ቬ"]="ve",["ቭ"]="v",["ቮ"]="vo",
        ["ተ"]="te",["ቱ"]="tu",["ቲ"]="ti",["ታ"]="ta",["ቴ"]="te",["ት"]="t",["ቶ"]="to",
        ["ቸ"]="che",["ቹ"]="chu",["ቺ"]="chi",["ቻ"]="cha",["ቼ"]="che",["ች"]="ch",["ቾ"]="cho",
        ["ኀ"]="ha",["ኁ"]="hu",["ኂ"]="hi",["ኃ"]="ha",["ኄ"]="he",["ኅ"]="h",["ኆ"]="ho",
        ["ነ"]="ne",["ኑ"]="nu",["ኒ"]="ni",["ና"]="na",["ኔ"]="ne",["ን"]="n",["ኖ"]="no",
        ["ኘ"]="nye",["ኙ"]="nyu",["ኚ"]="nyi",["ኛ"]="nya",["ኜ"]="nye",["ኝ"]="ny",["ኞ"]="nyo",
        ["አ"]="a",["ኡ"]="u",["ኢ"]="i",["ኣ"]="a",["ኤ"]="e",["እ"]="u",["ኦ"]="o",
        ["ከ"]="ke",["ኩ"]="ku",["ኪ"]="ki",["ካ"]="ka",["ኬ"]="ke",["ክ"]="k",["ኮ"]="ko",
        ["ኸ"]="he",["ኹ"]="hu",["ኺ"]="hi",["ኻ"]="ha",["ኼ"]="he",["ኽ"]="h",["ኾ"]="ho",
        ["ወ"]="we",["ዉ"]="wu",["ዊ"]="wi",["ዋ"]="wa",["ዌ"]="we",["ው"]="w",["ዎ"]="wo",
        ["ዐ"]="a",["ዑ"]="u",["ዒ"]="i",["ዓ"]="a",["ዔ"]="e",["ዕ"]="u",["ዖ"]="o",
        ["ዘ"]="ze",["ዙ"]="zu",["ዚ"]="zi",["ዛ"]="za",["ዜ"]="ze",["ዝ"]="z",["ዞ"]="zo",
        ["ዠ"]="zhe",["ዡ"]="zhu",["ዢ"]="zhi",["ዣ"]="zha",["ዤ"]="zhe",["ዥ"]="zh",["ዦ"]="zho",
        ["የ"]="ye",["ዩ"]="yu",["ዪ"]="yi",["ያ"]="ya",["ዬ"]="ye",["ይ"]="y",["ዮ"]="yo",
        ["ደ"]="de",["ዱ"]="du",["ዲ"]="di",["ዳ"]="da",["ዴ"]="de",["ድ"]="d",["ዶ"]="do",
        ["ጀ"]="je",["ጁ"]="ju",["ጂ"]="ji",["ጃ"]="ja",["ጄ"]="je",["ጅ"]="j",["ጆ"]="jo",
        ["ገ"]="ge",["ጉ"]="gu",["ጊ"]="gi",["ጋ"]="ga",["ጌ"]="ge",["ግ"]="g",["ጎ"]="go",
        ["ጠ"]="te",["ጡ"]="tu",["ጢ"]="ti",["ጣ"]="ta",["ጤ"]="te",["ጥ"]="t",["ጦ"]="to",
        ["ጨ"]="che",["ጩ"]="chu",["ጪ"]="chi",["ጫ"]="cha",["ጬ"]="che",["ጭ"]="ch",["ጮ"]="cho",
        ["ጰ"]="pe",["ጱ"]="pu",["ጲ"]="pi",["ጳ"]="pa",["ጴ"]="pe",["ጵ"]="p",["ጶ"]="po",
        ["ጸ"]="tse",["ጹ"]="tsu",["ጺ"]="tsi",["ጻ"]="tsa",["ጼ"]="tse",["ጽ"]="ts",["ጾ"]="tso",
        ["ፀ"]="tse",["ፁ"]="tsu",["ፂ"]="tsi",["ፃ"]="tsa",["ፄ"]="tse",["ፅ"]="ts",["ፆ"]="tso",
        ["ፈ"]="fe",["ፉ"]="fu",["ፊ"]="fi",["ፋ"]="fa",["ፌ"]="fe",["ፍ"]="f",["ፎ"]="fo",
        ["ፐ"]="pe",["ፑ"]="pu",["ፒ"]="pi",["ፓ"]="pa",["ፔ"]="pe",["ፕ"]="p",["ፖ"]="po"
    }
    local w = u8(word, aM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, { "ch","CH","sh","SH","zh","Z","ts","TS","ny","NY","q","K","c","CH","v","B","x","H" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y",z="Z"}), "amh")
end

-- 71. ALBANIAN (SHQIP)
function sqiToJpn(word)
    local sM = { ["Ç"]="ch",["ç"]="ch",["Ë"]="u",["ë"]="u" }
    local w = u8(word, sM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "gj","J", "nj","NY", "lj","LY", "ll","R", "rr","R", "sh","SH", "zh","Z", "th","TH", "dh","Z",
        "xh","J", "ch","CH", "c","TS", "q","CH", "j","Y", "v","B", "y","I", "w","B", "x","DZ"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "sqi")
end

-- 72. LITHUANIAN (LIETUVIŲ)
function litToJpn(word)
    local lM = {
        ["Ą"]="aa",["ą"]="aa",["Č"]="ch",["č"]="ch",["Ę"]="ee",["ę"]="ee",["Ė"]="ee",["ė"]="ee",
        ["Į"]="ii",["į"]="ii",["Š"]="sh",["š"]="sh",["Ų"]="uu",["ų"]="uu",["Ū"]="uu",["ū"]="uu",["Ž"]="zh",["ž"]="zh"
    }
    local w = u8(word, lM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","H", "sh","SH", "zh","Z", "dz","DZ", "ts","TS", "ie","YE", "uo","WO",
        "aa","AA", "ee","EE", "ii","II", "uu","UU", "ai","AI", "ei","EI", "au","AO", "ui","UI",
        "c","TS", "j","Y", "v","B", "w","B", "y","I", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "lit")
end

-- 73. LATVIAN (LATVIEŠU)
function lavToJpn(word)
    local lM = {
        ["Ā"]="aa",["ā"]="aa",["Č"]="ch",["č"]="ch",["Ē"]="ee",["ē"]="ee",["Ģ"]="j",["ģ"]="j",
        ["Ī"]="ii",["ī"]="ii",["Ķ"]="ch",["ķ"]="ch",["Ļ"]="ly",["ļ"]="ly",["Ņ"]="ny",["ņ"]="ny",
        ["Š"]="sh",["š"]="sh",["Ū"]="uu",["ū"]="uu",["Ž"]="zh",["ž"]="zh"
    }
    local w = u8(word, lM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","CH", "sh","SH", "zh","Z", "dz","DZ", "ts","TS", "ly","LY", "ny","NY", "ie","YE",
        "aa","AA", "ee","EE", "ii","II", "uu","UU", "ai","AI", "ei","EI", "au","AO", "ui","UI",
        "c","TS", "j","Y", "v","B", "w","B", "y","I", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "lav")
end
-- 74. IGBO (LATIN + NDEBE SCRIPT)
function igbToJpn(word)
    local iM = {
        -- Standard Igbo Latin diacritics (subdots & tone marks)
        ["Ị"]="i",["ị"]="i",["Ọ"]="o",["ọ"]="o",["Ụ"]="u",["ụ"]="u",["Ṅ"]="n",["ṅ"]="n",
        ["Á"]="a",["á"]="a",["À"]="a",["à"]="a",["Ā"]="a",["ā"]="a",
        ["É"]="e",["é"]="e",["È"]="e",["è"]="e",["Ē"]="e",["ē"]="e",
        ["Í"]="i",["í"]="i",["Ì"]="i",["ì"]="i",["Ī"]="i",["ī"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ō"]="o",["ō"]="o",
        ["Ú"]="u",["ú"]="u",["Ù"]="u",["ù"]="u",["Ū"]="u",["ū"]="u",
        
    }
    local w = u8(word, iM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "nkw","KW", "ngw","GW", "nw","W", "ny","NY", "ch","CH", "sh","SH", "zh","Z", "gh","G",
        "kp","P", "gb","B", "kw","KW", "gw","GW", "ng","N",
        "y","Y", "w","W", "j","J", "v","B", "c","CH", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "igb")
end

-- 75. SHONA (CHISHONA)
function snaToJpn(word)
    local sM = {
        ["Ɓ"]="b",["ɓ"]="b",["Ɗ"]="d",["ɗ"]="d",["Ŋ"]="ng",["ŋ"]="ng",
        ["Ṱ"]="t",["ṱ"]="t",["Ḓ"]="d",["ḓ"]="d",["Ḽ"]="l",["ḽ"]="l",["Ṋ"]="ny",["ṋ"]="ny",
        ["SV"]="s",["sv"]="s",["ZV"]="z",["zv"]="z",["VH"]="b",["vh"]="b"
    }
    local w = u8(word, sM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "tsw","TSW", "dzw","DZW", "tsv","TS", "dzv","DZ", "tsh","CH", "dzh","J",
        "ch","CH", "sh","SH", "zh","Z", "sv","S", "zv","Z", "ts","TS", "dz","DZ",
        "ny","NY", "ng","N", "mb","MB", "nd","ND", "nz","NZ", "nj","NJ", "vh","B",
        "v","B", "y","Y", "w","W", "j","J", "c","CH", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "sna")
end

-- 76. MALAGASY (LATIN + SORABE ARABIC SCRIPT)
function mlgToJpn(word)
    local mM = {
        -- Malagasy Latin diacritics
        ["À"]="a",["à"]="a",["Â"]="a",["â"]="a",["È"]="e",["è"]="e",["É"]="e",["é"]="e",["Ê"]="e",["ê"]="e",
        ["Ì"]="i",["ì"]="i",["Î"]="i",["î"]="i",["Ò"]="o",["ò"]="o",["Ô"]="o",["ô"]="o",["Ù"]="u",["ù"]="u",["Ñ"]="ny",["ñ"]="ny",
        -- Sorabe (Malagasy Arabic-based traditional script)
        ["ا"]="a",["ب"]="b",["ت"]="t",["ج"]="j",["د"]="d",["ر"]="r",["ز"]="z",["س"]="s",["ف"]="f",
        ["ك"]="k",["ل"]="l",["م"]="m",["ن"]="n",["ه"]="h",["و"]="o",["ي"]="i",["ࢨ"]="y",["پ"]="p",["ڤ"]="v",["چ"]="ts",["ڠ"]="ng"
    }
    local w = u8(word, mM, "%a"):lower(); if w == "" then return {} end
    -- Malagasy orthographic 'o' is pronounced /u/, and final -ka/-tra/-na are lightly devoiced/elided
    w = w:gsub("o", "u")
    if #w > 3 then
        w = w:gsub("tra$", "TS"):gsub("ka$", "K"):gsub("na$", "N")
    end
    w = rep(w, {
        "ntr","TS", "ndr","DR", "hts","TS", "ts","TS", "dz","DZ", "tr","TS", "dr","DR",
        "mp","MP", "mb","MB", "nt","NT", "nd","ND", "nk","NK", "ng","NG", "ny","NY",
        "ao","AO", "oa","WA", "ai","AI", "ay","AI", "eo","EO", "io","YO", "ia","YA",
        "j","DZ", "v","B", "y","I", "w","W", "c","K", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "mlg")
end
-- 77. HAITIAN CREOLE (KREYÒL AYISYEN)
function hatToJpn(word)
    local hM = {
        ["À"]="a",["à"]="a",["È"]="e",["è"]="e",["É"]="e",["é"]="e",
        ["Ò"]="o",["ò"]="o",["Ó"]="o",["ó"]="o",["Ù"]="u",["ù"]="u"
    }
    local w = u8(word, hM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "tch","CH", "dj","J", "ch","SH", "sh","SH", "gn","NY", "ny","NY", "ng","N",
        "oun","UUN", "an","AN", "en","EN", "on","ON", "ou","UU", "ui","WI", "oi","WA",
        "ay","AI", "ey","EI", "oy","OI", "j","Z", "v","B", "r","W", "y","Y", "c","K", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",s="S",t="T",w="W",z="Z"}), "hat")
end

-- 78. NAHUATL (NĀHUATL)
function nahToJpn(word)
    local nM = {
        ["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",["Ō"]="oo",["ō"]="oo",
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["ʼ"]="",["'"]=""
    }
    local w = u8(word, nM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "tl","TR", "tz","TS", "ch","CH", "hu","W", "uh","W", "cu","KW", "uc","KW",
        "qu([ei])","K%1", "c([ei])","S%1", "c","K", "z","S", "x","SH", "ll","R", "y","Y", "v","B"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W"}), "nah")
end

-- 79. GUARANI (AVAÑE'Ẽ)
function grnToJpn(word)
    local gM = {
        ["Ã"]="an",["ã"]="an",["Ẽ"]="en",["ẽ"]="en",["Ĩ"]="in",["ĩ"]="in",
        ["Õ"]="on",["õ"]="on",["Ũ"]="un",["ũ"]="un",["Ỹ"]="un",["ỹ"]="un",["Ñ"]="NY",["ñ"]="NY",
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",["Ý"]="u",["ý"]="u",
        ["G̃"]="ng",["g̃"]="ng",["ʼ"]="",["'"]=""
    }
    local w = u8(word, gM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","SH", "mb","MB", "nd","ND", "ng","NG", "nt","NT",
        "rr","R", "ll","LY", "j","J", "v","B", "y","U", "c","K", "qu","K", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), "grn")
end

-- 80. CHEROKEE (ᏣᎳᎩ - SYLLABARY + ROMANIZED)
function chrToJpn(word)
    local cM = {
        ["Ꭰ"]="a",["Ꭱ"]="e",["Ꭲ"]="i",["Ꭳ"]="o",["Ꭴ"]="u",["Ꭵ"]="u",
        ["Ꭶ"]="ga",["Ꭷ"]="ka",["Ꭸ"]="ge",["Ꭹ"]="gi",["Ꭺ"]="go",["Ꭻ"]="gu",["Ꭼ"]="gu",
        ["Ꭽ"]="ha",["Ꭾ"]="he",["Ꭿ"]="hi",["Ꮀ"]="ho",["Ꮁ"]="hu",["Ꮂ"]="hu",
        ["Ꮃ"]="la",["Ꮄ"]="le",["Ꮅ"]="li",["Ꮆ"]="lo",["Ꮇ"]="lu",["Ꮈ"]="lu",
        ["Ꮉ"]="ma",["Ꮊ"]="me",["Ꮋ"]="mi",["Ꮌ"]="mo",["Ꮍ"]="mu",
        ["Ꮎ"]="na",["Ꮏ"]="hna",["Ꮐ"]="nah",["Ꮑ"]="ne",["Ꮒ"]="ni",["Ꮓ"]="no",["Ꮔ"]="nu",["Ꮕ"]="nu",
        ["Ꮖ"]="kwa",["Ꮗ"]="kwe",["Ꮘ"]="kwi",["Ꮙ"]="kwo",["Ꮚ"]="kwu",["Ꮛ"]="kwu",
        ["Ꮜ"]="sa",["Ꮝ"]="s",["Ꮞ"]="se",["Ꮟ"]="si",["Ꮠ"]="so",["Ꮡ"]="su",["Ꮢ"]="su",
        ["Ꮣ"]="da",["Ꮤ"]="ta",["Ꮥ"]="de",["Ꮦ"]="te",["Ꮧ"]="di",["ទី"]="ti",["Ꮩ"]="do",["Ꮪ"]="du",["Ꮫ"]="du",
        ["Ꮬ"]="dla",["Ꮭ"]="tla",["Ꮮ"]="tle",["Ꮯ"]="tli",["Ꮰ"]="tlo",["Ꮱ"]="tlu",["Ꮲ"]="tlu",
        ["Ꮳ"]="tsa",["Ꮴ"]="tse",["Ꮵ"]="tsi",["Ꮶ"]="tso",["Ꮷ"]="tsu",["Ꮸ"]="tsu",
        ["Ꮹ"]="wa",["Ꮺ"]="we",["Ꮻ"]="wi",["Ꮼ"]="wo",["Ꮽ"]="wu",["Ꮾ"]="wu",
        ["Ꮿ"]="ya",["Ᏸ"]="ye",["Ᏹ"]="yi",["Ᏺ"]="yo",["Ᏻ"]="yu",["Ᏼ"]="yu",["ʼ"]="",["'"]=""
    }
    local w = u8(word, cM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "tla","TRA", "tle","TRE", "tli","TRI", "tlo","TRO", "tlu","TRU", "dla","DRA",
        "ts","TS", "ch","CH", "sh","SH", "kw","KW", "qu","KW", "hl","R", "hn","N",
        "y","Y", "w","W", "v","U", "j","TS", "c","TS", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "chr")
end

-- 81. OJIBWE (ᐊᓂᔑᓈᐯᒧウィン - SYLLABICS + DOUBLE VOWEL ROMANIZED)
function ojiToJpn(word)
    local oM = {
        ["ᐊ"]="a",["ᐋ"]="aa",["ᐃ"]="i",["ᐄ"]="ii",["ᐅ"]="o",["ᐆ"]="oo",["ᐁ"]="e",
        ["ᐸ"]="pa",["ᐹ"]="paa",["ᐱ"]="pi",["ᐲ"]="pii",["ᐳ"]="po",["ᐴ"]="poo",["ᐯ"]="pe",["ᑉ"]="p",
        ["ᑕ"]="ta",["ᑖ"]="taa",["ᑎ"]="ti",["ᑏ"]="tii",["ᑐ"]="to",["ᑑ"]="too",["ᑌ"]="te",["ᑦ"]="t",
        ["ᑲ"]="ka",["ᑳ"]="kaa",["ᑭ"]="ki",["ᑮ"]="kii",["ᑯ"]="ko",["ᑰ"]="koo",["ᑫ"]="ke",["ᒃ"]="k",
        ["ᓴ"]="sa",["ᓵ"]="saa",["ᓯ"]="si",["ᓰ"]="sii",["ᓱ"]="so",["ᓲ"]="soo",["ᓭ"]="se",["ᔅ"]="s",
        ["ᔕ"]="sha",["ᔖ"]="shaa",["ᔑ"]="shi",["ᔒ"]="shii",["ᔓ"]="sho",["ᔔ"]="shoo",["ᔐ"]="she",["ᔥ"]="sh",
        ["ᔭ"]="ya",["ᔮ"]="yaa",["ᔨ"]="yi",["ᔩ"]="yii",["ᔪ"]="yo",["ᔫ"]="yoo",["ᔦ"]="ye",["ᔾ"]="y",
        ["ᒪ"]="ma",["ᒫ"]="maa",["ᒥ"]="mi",["ᒦ"]="mii",["ᒧ"]="mo",["ᒨ"]="moo",["ᒣ"]="me",["ᒻ"]="m",
        ["ᓇ"]="na",["ᓈ"]="naa",["ᓂ"]="ni",["ᓃ"]="nii",["ᓄ"]="no",["ᓅ"]="noo",["ᓀ"]="ne",["ᓐ"]="n",
        ["ᐘ"]="wa",["ᐚ"]="waa",["ᐎ"]="wi",["ᐐ"]="wii",["ᐒ"]="wo",["ᐔ"]="woo",["ᐌ"]="we",["ᐤ"]="w",
        ["ᒐ"]="cha",["ᒑ"]="chaa",["ᒋ"]="chi",["ᒌ"]="chii",["ᒍ"]="cho",["ᒎ"]="choo",["ᒉ"]="che",["ᒡ"]="ch",
        ["ᐦ"]="h",["ʼ"]="",["'"]=""
    }
    local w = u8(word, oM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "zh","Z", "sh","SH", "ch","CH", "ng","N", "ny","NY",
        "aa","AA", "ii","II", "oo","OO", "ee","EE", "aw","AO", "ay","AI", "ew","EO", "ey","EI", "iw","IU", "ow","OU",
        "j","J", "y","Y", "w","W", "c","CH", "v","B", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "oji")
end

-- 82. CREE (ᓀᐦᐃᔭᐍᐏᐣ - SYLLABICS + SRO ROMANIZED)
function creToJpn(word)
    local cM = {
        ["ᐊ"]="a",["ᐋ"]="aa",["ᐃ"]="i",["ᐄ"]="ii",["ᐅ"]="o",["ᐆ"]="oo",["ᐁ"]="e",
        ["ᐸ"]="pa",["ᐹ"]="paa",["ᐱ"]="pi",["ᐲ"]="pii",["ᐳ"]="po",["ᐴ"]="poo",["ᐯ"]="pe",["ᑉ"]="p",
        ["ᑕ"]="ta",["ᑖ"]="taa",["ᑎ"]="ti",["ᑏ"]="tii",["ᑐ"]="to",["ᑑ"]="too",["ᑌ"]="te",["ᑦ"]="t",
        ["ᑲ"]="ka",["ᑳ"]="kaa",["ᑭ"]="ki",["ᑮ"]="kii",["ᑯ"]="ko",["ᑰ"]="koo",["ᑫ"]="ke",["ᒃ"]="k",
        ["ᓴ"]="sa",["ᓵ"]="saa",["ᓯ"]="si",["ᓰ"]="sii",["ᓱ"]="so",["ᓲ"]="soo",["ᓭ"]="se",["ᔅ"]="s",
        ["ᔭ"]="ya",["ᔮ"]="yaa",["ᔨ"]="yi",["ᔩ"]="yii",["ᔪ"]="yo",["ᔫ"]="yoo",["ᔦ"]="ye",["ᔾ"]="y",
        ["ᒪ"]="ma",["ᒫ"]="maa",["ᒥ"]="mi",["ᒦ"]="mii",["ᒧ"]="mo",["ᒨ"]="moo",["ᒣ"]="me",["ᒻ"]="m",
        ["ᓇ"]="na",["ᓈ"]="naa",["ᓂ"]="ni",["ᓃ"]="nii",["ᓄ"]="no",["ᓅ"]="noo",["ᓀ"]="ne",["ᓐ"]="n",
        ["ᐘ"]="wa",["ᐚ"]="waa",["ᐎ"]="wi",["ᐐ"]="wii",["ᐒ"]="wo",["ᐔ"]="woo",["ᐌ"]="we",["ᐤ"]="w",
        ["ᒐ"]="cha",["ᒑ"]="chaa",["ᒋ"]="chi",["ᒌ"]="chii",["ᒍ"]="cho",["ᒎ"]="choo",["ᒉ"]="che",["ᒡ"]="ch",
        ["ᖬ"]="tha",["ᖭ"]="thaa",["ᖨ"]="thi",["ᖩ"]="thii",["ᖪ"]="tho",["ᖫ"]="thoo",["ᖧ"]="the",["ᖮ"]="th",
        ["ᐦ"]="h",["Ā"]="aa",["ā"]="aa",["Ī"]="ii",["ī"]="ii",["Ō"]="oo",["ō"]="oo",["Ē"]="ee",["ē"]="ee",["Â"]="aa",["â"]="aa",["Î"]="ii",["î"]="ii",["Ô"]="oo",["ô"]="oo",["Ê"]="ee",["ê"]="ee"
    }
    local w = u8(word, cM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "th","TH", "sh","SH", "ch","CH", "ts","TS", "ng","N",
        "aa","AA", "ii","II", "oo","OO", "ee","EE", "aw","AO", "ay","AI", "ew","EO", "ey","EI", "iw","IU", "ow","OU",
        "c","TS", "j","TS", "y","Y", "w","W", "v","B", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "cre")
end
-- 83. WELSH (CYMRAEG)
function cymToJpn(word)
    local cM = {
        ["Â"]="a",["â"]="a",["Ê"]="e",["ê"]="e",["Î"]="i",["î"]="i",
        ["Ô"]="o",["ô"]="o",["Û"]="i",["û"]="i",["Ŵ"]="u",["ŵ"]="u",["Ŷ"]="i",["ŷ"]="i",
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="i",["ú"]="i",["Ẃ"]="u",["ẃ"]="u",["Ý"]="i",["ý"]="i",
        ["À"]="a",["à"]="a",["È"]="e",["è"]="e",["Ì"]="i",["ì"]="i",["Ò"]="o",["ò"]="o",["Ù"]="i",["ù"]="i",["Ẁ"]="u",["ẁ"]="u",["Ỳ"]="i",["ỳ"]="i",
        ["Ä"]="a",["ä"]="a",["Ë"]="e",["ë"]="e",["Ï"]="i",["ï"]="i",["Ö"]="o",["ö"]="o",["Ü"]="i",["ü"]="i",["Ẅ"]="u",["ẅ"]="u",["Ÿ"]="i",["ÿ"]="i"
    }
    local w = u8(word, cM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ngh","N", "mh","M", "nh","N", "rh","R", "ph","F", "th","TH", "dd","Z", "ch","H", "ll","R",
        "ff","F", "si([aeou])","SH%1", "ts","TS", "ae","AI", "ai","AI", "au","AI", "aw","AO",
        "ei","EI", "eu","EI", "ew","EO", "iw","IU", "oe","OI", "oi","OI", "ow","OU", "uw","IU", "wy","UI",
        "f","B", "u","I", "y","I", "w","U", "c","K", "j","J", "q","K", "v","B", "x","KS", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "cym")
end

-- 84. SCOTTISH GAELIC (GÀIDHLIG)
function glaToJpn(word)
    local gM = {
        ["À"]="aa",["à"]="aa",["È"]="ee",["è"]="ee",["Ì"]="ii",["ì"]="ii",
        ["Ò"]="oo",["ò"]="oo",["Ù"]="uu",["ù"]="uu",
        ["Á"]="aa",["á"]="aa",["É"]="ee",["é"]="ee",["Í"]="ii",["í"]="ii",["Ó"]="oo",["ó"]="oo",["Ú"]="uu",["ú"]="uu"
    }
    local w = u8(word, gM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "^bhf","W", "^mb","M", "^gc","G", "^nd","N", "^ng","N", "^bp","B", "^dt","D",
        "fh","", "sh","H", "th","H", "ph","F", "ch","H", "bh","W", "mh","W", "dh","Y", "gh","Y",
        "s([ei])","SH%1", "([ei])s$","%1SH", "t([ei])","CH%1", "d([ei])","J%1",
        "ao","UU", "eu","IA", "ia","IA", "ua","UA", "ea","A", "io","I", "ui","I", "ai","A", "oi","O", "ei","E",
        "c","K", "q","K", "j","Y", "v","W", "z","S", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y"}), "gla")
end

-- 85. BASQUE (EUSKARA)
function eusToJpn(word)
    local bM = { ["Ñ"]="NY",["ñ"]="NY",["Ü"]="u",["ü"]="u" }
    local w = u8(word, bM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "tx","CH", "tz","TS", "ts","TS", "dd","J", "tt","CH", "ll","LY", "rr","R",
        "x","SH", "j","H", "z","S", "h","", "v","B", "c","K", "qu","K", "q","K", "w","W", "y","Y"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "eus")
end

-- 86. GALICIAN (GALEGO)
function glgToJpn(word)
    local gM = {
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",
        ["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",["Ü"]="u",["ü"]="u",["Ñ"]="NY",["ñ"]="NY"
    }
    local w = u8(word, gM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "nh","NY", "ll","LY", "ch","CH", "qu([ei])","K%1", "gu([ei])","G%1",
        "c([ei])","TH%1", "z","TH", "g([ei])","H%1", "j","H", "x","SH",
        "rr","R", "h","", "v","B", "c","K", "q","K", "y","Y", "w","W"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "glg")
end

-- 87. SLOVAK (SLOVENČINA)
function slkToJpn(word)
    local sM = {
        ["Á"]="aa",["á"]="aa",["Ä"]="e",["ä"]="e",["Č"]="ch",["č"]="ch",["Ď"]="d'",["ď"]="d'",
        ["É"]="ee",["é"]="ee",["Í"]="ii",["í"]="ii",["Ĺ"]="l",["ĺ"]="l",["Ľ"]="ly",["ľ"]="ly",
        ["Ň"]="ny",["ň"]="ny",["Ó"]="oo",["ó"]="oo",["Ô"]="wo",["ô"]="wo",["Ŕ"]="r",["ŕ"]="r",
        ["Š"]="sh",["š"]="sh",["Ť"]="t'",["ť"]="t'",["Ú"]="uu",["ú"]="uu",["Ý"]="ii",["ý"]="ii",["Ž"]="zh",["ž"]="zh"
    }
    local w = u8(word, sM, "[%a']"):lower(); if w == "" then return {} end
    w = rep(w, {
        "dz","DZ", "dž","J", "ch","H", "sh","SH", "zh","Z", "ly","LY", "ny","NY",
        "d'([aeiou])","J%1", "t'([aeiou])","CH%1", "d'","J", "t'","CH",
        "d([ei])","J%1", "t([ei])","CH%1", "n([ei])","NY%1", "l([ei])","LY%1",
        "ia","YA", "ie","YE", "iu","YU", "ou","AO", "au","AO", "eu","EO",
        "qu","KV", "q","K", "c","TS", "j","Y", "w","B", "v","B", "x","KS"
    }):gsub("([bdgvz])([ptkfs]?)$", function(c, e) return ({b="p",d="t",g="k",v="f",z="s"})[c] .. e end)
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="I",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "slk")
end

-- 88. BULGARIAN (БЪЛГАРСКИ - CYRILLIC + ROMANIZED)
function bulToJpn(word)
    local bM = {
        ["А"]="a",["а"]="a",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",["Г"]="g",["г"]="g",
        ["Д"]="d",["д"]="d",["Е"]="e",["е"]="e",["Ж"]="zh",["ж"]="zh",["З"]="z",["з"]="z",
        ["И"]="i",["и"]="i",["Й"]="y",["й"]="y",["К"]="k",["к"]="k",["Л"]="l",["л"]="l",
        ["М"]="m",["м"]="m",["Н"]="n",["н"]="n",["О"]="o",["о"]="o",["П"]="p",["п"]="p",
        ["Р"]="r",["р"]="r",["С"]="s",["с"]="s",["Т"]="t",["т"]="t",["У"]="u",["у"]="u",
        ["Ф"]="f",["ф"]="f",["Х"]="h",["х"]="h",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",
        ["Ш"]="sh",["ш"]="sh",["Щ"]="sht",["щ"]="sht",["Ъ"]="u",["ъ"]="u",["Ь"]="",["ь"]="",
        ["Ю"]="yu",["ю"]="yu",["Я"]="ya",["я"]="ya"
    }
    local w = u8(word, bM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "sht","SHT", "dzh","J", "dz","DZ", "ts","TS", "ch","CH", "sh","SH", "zh","Z",
        "yu","YUU", "ya","YA", "yo","YO", "v","B", "y","Y", "j","Y", "c","TS", "q","K", "x","KS", "w","B"
    }):gsub("([bdgvz])$", function(c) return ({b="p",d="t",g="k",v="f",z="s"})[c] end)
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "bul")
end
-- 89. PUNJABI (GURMUKHI + SHAHMUKHI + ROMANIZED)
function panToJpn(word)
    local pM = {
        -- Gurmukhi Script
        ["ਅ"]="a",["ਆ"]="aa",["ਇ"]="i",["ਈ"]="ii",["ਉ"]="u",["ਊ"]="uu",["ਏ"]="e",["ਐ"]="ai",["ਓ"]="o",["ਔ"]="au",
        ["ਕ"]="ka",["ਖ"]="kha",["ਗ"]="ga",["ਘ"]="gha",["ਙ"]="nga",["ਚ"]="cha",["ਛ"]="chha",["ਜ"]="ja",["ਝ"]="jha",["ਞ"]="nya",
        ["ਟ"]="ta",["ਠ"]="tha",["ਡ"]="da",["ਢ"]="dha",["ਣ"]="na",["ਤ"]="ta",["ਥ"]="tha",["ਦ"]="da",["ਧ"]="dha",["ਨ"]="na",
        ["ਪ"]="pa",["ਫ"]="pha",["ਬ"]="ba",["ਭ"]="bha",["ਮ"]="ma",["ਯ"]="ya",["ਰ"]="ra",["ਲ"]="la",["ਲ਼"]="la",["ਵ"]="va",
        ["ਸ਼"]="sha",["ਸ"]="sa",["ਹ"]="ha",["ਖ਼"]="kha",["ਗ਼"]="gha",["ਜ਼"]="za",["ਫ਼"]="fa",
        ["ਾ"]="A",["ਿ"]="I",["ੀ"]="II",["ੁ"]="U",["ੂ"]="UU",["ੇ"]="E",["ੈ"]="AI",["ੋ"]="O",["ੌ"]="AO",
        ["੍"]="*",["ਂ"]="n",["ੰ"]="n",["ੱ"]="",
        -- Shahmukhi (Perso-Arabic) extensions
        ["ا"]="a",["آ"]="aa",["ب"]="b",["پ"]="p",["ت"]="t",["ٹ"]="t",["ث"]="s",["ج"]="j",["چ"]="ch",["ح"]="h",["خ"]="kh",
        ["د"]="d",["ڈ"]="d",["ذ"]="z",["ر"]="r",["ڑ"]="r",["ز"]="z",["ژ"]="zh",["س"]="s",["ش"]="sh",["ص"]="s",["ض"]="z",
        ["ط"]="t",["ظ"]="z",["ع"]="a",["غ"]="gh",["ف"]="f",["ق"]="k",["ک"]="k",["گ"]="g",["ل"]="l",["م"]="m",["ن"]="n",
        ["ں"]="n",["و"]="o",["ہ"]="h",["ھ"]="h",["ی"]="i",["ے"]="e"
    }
    local w = u8(word, pM, "%a"):gsub("a([AIUEO*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "chh","CH", "ch","CH", "sh","SH", "zh","Z", "kh","K", "gh","G", "jh","J", "th","T", "dh","D", "ph","P", "bh","B",
        "ng","N", "ny","NY", "aa","AA", "ee","II", "ii","II", "oo","UU", "uu","UU", "ai","AI", "au","AO",
        "v","B", "q","K", "c","CH", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="B",y="Y",z="Z"}), "pan")
end

-- 90. MARATHI (DEVANAGARI + ROMANIZED)
function marToJpn(word)
    local dM = {
        ["अ"]="a",["आ"]="aa",["इ"]="i",["ई"]="ii",["उ"]="u",["ऊ"]="uu",["ऋ"]="ri",["ए"]="e",["ॲ"]="e",["ऐ"]="ai",["ओ"]="o",["ऑ"]="o",["औ"]="au",
        ["क"]="ka",["ख"]="kha",["ग"]="ga",["घ"]="gha",["ङ"]="nga",["च"]="cha",["छ"]="chha",["ज"]="ja",["झ"]="jha",["ञ"]="nya",
        ["ट"]="ta",["ठ"]="tha",["ड"]="da",["ढ"]="dha",["ण"]="na",["त"]="ta",["थ"]="tha",["द"]="da",["ध"]="dha",["न"]="na",
        ["प"]="pa",["फ"]="pha",["ब"]="ba",["भ"]="bha",["म"]="ma",["य"]="ya",["र"]="ra",["ल"]="la",["ळ"]="la",["व"]="va",
        ["श"]="sha",["ष"]="sha",["स"]="sa",["ह"]="ha",["ा"]="A",["ि"]="I",["ी"]="II",["ु"]="U",["ू"]="UU",["े"]="E",["ॅ"]="E",["ै"]="AI",
        ["ो"]="O",["ॉ"]="O",["ौ"]="AO",["्"]="*",["ं"]="n",["ँ"]="n",["ः"]="h"
    }
    local w = u8(word, dM, "%a"):gsub("a([AIUEO*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "chh","CH", "ch","CH", "sh","SH", "kh","K", "gh","G", "jh","J", "th","T", "dh","D", "ph","P", "bh","B",
        "ng","N", "ny","NY", "aa","AA", "ee","II", "ii","II", "oo","UU", "uu","UU", "ai","AI", "au","AO",
        "ri","RI", "v","B", "q","K", "x","KS", "c","CH"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="B",y="Y",z="Z"}), "mar")
end

-- 91. SINHALA (සිංහල - NATIVE SCRIPT + ROMANIZED)
function sinToJpn(word)
    local sM = {
        ["අ"]="a",["ආ"]="aa",["ඇ"]="e",["ඈ"]="ee",["ඉ"]="i",["ඊ"]="ii",["උ"]="u",["ඌ"]="uu",["එ"]="e",["ඒ"]="ee",["ඓ"]="ai",["ඔ"]="o",["ඕ"]="oo",["ඖ"]="au",
        ["ක"]="ka",["ඛ"]="kha",["ග"]="ga",["ඝ"]="gha",["ඞ"]="nga",["ඟ"]="nga",
        ["ච"]="cha",["ඡ"]="chha",["ජ"]="ja",["ඣ"]="jha",["ඤ"]="nya",["ඦ"]="nja",
        ["ට"]="ta",["ඨ"]="tha",["ඩ"]="da",["ඪ"]="dha",["ණ"]="na",["ඬ"]="nda",
        ["ත"]="ta",["ථ"]="tha",["ද"]="da",["ධ"]="dha",["න"]="na",["ඳ"]="nda",
        ["ප"]="pa",["ඵ"]="pha",["බ"]="ba",["භ"]="bha",["ම"]="ma",["ඹ"]="mba",
        ["ය"]="ya",["ර"]="ra",["ල"]="la",["ළ"]="la",["ව"]="va",["ශ"]="sha",["ෂ"]="sha",["ස"]="sa",["හ"]="ha",["ෆ"]="fa",
        ["ා"]="A",["ැ"]="E",["ෑ"]="EE",["ි"]="I",["ී"]="II",["ු"]="U",["ූ"]="UU",
        ["ෙ"]="E",["ේ"]="EE",["ෛ"]="AI",["ො"]="O",["ෝ"]="OO",["ෞ"]="AO",["්"]="*",["ං"]="n",["ඃ"]="h"
    }
    local w = u8(word, sM, "%a"):gsub("a([AIUEO*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "chh","CH", "ch","CH", "sh","SH", "kh","K", "gh","G", "jh","J", "th","T", "dh","D", "ph","P", "bh","B",
        "ng","N", "ny","NY", "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU", "ai","AI", "au","AO",
        "v","B", "q","K", "c","CH", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="B",y="Y",z="Z"}), "sin")
end

-- 92. LAO (ພາສາລາວ - NATIVE SCRIPT + ROMANIZED)
function laoToJpn(word)
    local lM = {
        ["ກ"]="k",["ຂ"]="kh",["ຄ"]="kh",["ງ"]="ng",["ຈ"]="j",["ສ"]="s",["ຊ"]="s",["ຍ"]="ny",
        ["ດ"]="d",["ຕ"]="t",["ຖ"]="th",["ທ"]="th",["ນ"]="n",["ບ"]="b",["ປ"]="p",["ຜ"]="ph",["ຝ"]="f",["ພ"]="ph",["ຟ"]="f",
        ["ມ"]="m",["ຢ"]="y",["ຣ"]="r",["ລ"]="l",["ວ"]="w",["ຫ"]="h",["ອ"]="",["ຮ"]="h",["ໜ"]="n",["ໝ"]="m",["ຫຼ"]="l",
        ["ະ"]="a",["ັ"]="a",["າ"]="a",["ຳ"]="am",["ິ"]="i",["ີ"]="i",["ຶ"]="ue",["ື"]="ue",["ຸ"]="u",["ູ"]="u",
        ["ເ"]="E",["ແ"]="AE",["ໂ"]="O",["ໃ"]="AI",["ໄ"]="AI",["ົ"]="o",["ຽ"]="ia"
    }
    local w = u8(word, lM, "[%a']"):gsub("([EAOI]+)([kngjsdtnbpfmrlwh]+)", "%2%1"):lower()
    if w == "" then return {} end
    w = rep(w, {
        "kh","K", "ph","P", "th","T", "ch","CH", "sh","SH", "ng","N", "ny","NY",
        "uea","M a", "ia","YA", "ua","WA", "ue","M", "ae","E", "oe","O", "ao","AO", "ai","AI", "ay","AI", "oi","OI", "ui","UI",
        "v","W", "c","CH", "q","K", "x","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y",z="Z"}), "lao")
end

-- 93. HAWAIIAN (ʻŌLELO HAWAIʻI)
function hawToJpn(word)
    local hM = {
        ["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",
        ["Ō"]="oo",["ō"]="oo",["Ū"]="uu",["ū"]="uu",["ʻ"]="",["'"]=""
    }
    local w = u8(word, hM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU",
        "ae","AE", "ai","AI", "ao","AO", "au","AO", "ei","EI", "eu","EO", "iu","IU", "oe","OE", "oi","OI", "ou","OU", "ui","UI"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",h="H",k="K",l="R",m="M",n="N",p="P",w="W"}), "haw")
end

-- 94. TONGAN (LEA FAKA-TONGA)
function tonToJpn(word)
    local tM = {
        ["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",
        ["Ō"]="oo",["ō"]="oo",["Ū"]="uu",["ū"]="uu",["ʻ"]="",["'"]=""
    }
    local w = u8(word, tM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ng","N", "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU",
        "ae","AE", "ai","AI", "ao","AO", "au","AO", "ei","EI", "oe","OE", "oi","OI", "ou","OU"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",f="F",h="H",k="K",l="R",m="M",n="N",p="P",s="S",t="T",v="B"}), "ton")
end

-- 95. CEBUANO / BISAYA (SINUGBOANON + BADLIT SCRIPT)
function cebToJpn(word)
    local bM = {
        ["ᜀ"]="a",["ᜁ"]="i",["ᜂ"]="u",
        ["ᜃ"]="ka",["ᜄ"]="ga",["ᜅ"]="nga",["ᜆ"]="ta",["ᜇ"]="da",["ᜈ"]="na",["ᜉ"]="pa",["ᜊ"]="ba",
        ["ᜋ"]="ma",["ᜌ"]="ya",["ᜍ"]="ra",["ᜎ"]="la",["ᜏ"]="wa",["ᜐ"]="sa",["ᜑ"]="ha",
        ["ᜒ"]="I",["ᜓ"]="U",["᜔"]="*"
    }
    local w = u8(word, bM, "%a"):gsub("a([IU*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    local irr = { ng={"n a N\\"}, mga={"m a","N a"} }
    if irr[w] then return irr[w] end
    w = rep(w, {
        "ngg","NG", "ng","N", "ny","NY", "ts","TS", "ty","CH", "sy","SH", "dy","J",
        "ai","AI", "ay","AI", "aw","AO", "ao","AO", "oy","OI", "oi","OI", "iw","IU",
        "c([ei])","S%1", "c","K", "qu","K", "q","K", "v","B", "f","P", "z","S", "x","KS", "j","J", "y","Y"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W"}), "ceb")
end
-- 96. YORUBA (ÈDÈ YORÙBÁ)
function yorToJpn(word)
    local yM = {
        ["Ẹ"]="e",["ẹ"]="e",["Ọ"]="o",["ọ"]="o",["Ṣ"]="sh",["ṣ"]="sh",
        ["Á"]="a",["á"]="a",["À"]="a",["à"]="a",["Ā"]="a",["ā"]="a",
        ["É"]="e",["é"]="e",["È"]="e",["è"]="e",["Ē"]="e",["ē"]="e",
        ["Ẹ́"]="e",["ẹ́"]="e",["Ẹ̀"]="e",["ẹ̀"]="e",
        ["Í"]="i",["í"]="i",["Ì"]="i",["ì"]="i",["Ī"]="i",["ī"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ō"]="o",["ō"]="o",
        ["Ọ́"]="o",["ọ́"]="o",["Ọ̀"]="o",["ọ̀"]="o",
        ["Ú"]="u",["ú"]="u",["Ù"]="u",["ù"]="u",["Ū"]="u",["ū"]="u",
        ["Ń"]="n",["ń"]="n",["Ǹ"]="n",["ǹ"]="n",["Ḿ"]="m",["M̀"]="m"
    }
    local w = u8(word, yM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "gb","B", "kp","P", "sh","SH", "an","AN", "en","EN", "in","IN", "on","ON", "un","UN",
        "j","J", "y","Y", "w","W", "p","P", "r","R", "c","CH", "q","K", "v","B", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",s="S",t="T",z="Z"}), "yor")
end

-- 97. SOMALI (AF-SOOMAALI - LATIN + OSMANYA SCRIPT)
function somToJpn(word)
    local sM = {
        -- Osmanya Script
        ["𐒀"]="a",["𐒁"]="b",["𐒂"]="t",["𐒃"]="j",["𐒄"]="kh",["𐒅"]="kh",["𐒆"]="d",["𐒇"]="r",["𐒈"]="s",["𐒉"]="sh",
        ["𐒊"]="dh",["𐒋"]="a",["𐒌"]="g",["𐒍"]="f",["𐒎"]="q",["𐒏"]="k",["𐒐"]="l",["𐒑"]="m",["𐒒"]="n",["𐒓"]="w",
        ["𐒔"]="h",["𐒕"]="y",["𐒖"]="a",["𐒗"]="e",["𐒘"]="i",["𐒙"]="o",["𐒚"]="u",["𐒛"]="aa",["𐒜"]="ee",["𐒝"]="oo",
        ["ʼ"]="",["'"]=""
    }
    local w = u8(word, sM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "kh","H", "sh","SH", "dh","D", "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU",
        "c","A", "x","H", "q","K", "j","J", "y","Y", "w","W", "v","B", "p","B", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",r="R",s="S",t="T"}), "som")
end

-- 98. TIGRINYA (ትግርኛ - GE'EZ SCRIPT + ROMANIZED)
function tirToJpn(word)
    local tM = {
        ["ሀ"]="ha",["ሁ"]="hu",["ሂ"]="hi",["ሃ"]="ha",["ሄ"]="he",["ህ"]="h",["ሆ"]="ho",
        ["ለ"]="le",["ሉ"]="lu",["ሊ"]="li",["ላ"]="la",["ሌ"]="le",["ል"]="l",["ሎ"]="lo",
        ["ሐ"]="ha",["ሑ"]="hu",["ሒ"]="hi",["ሓ"]="ha",["ሔ"]="he",["ሕ"]="h",["ሖ"]="ho",
        ["መ"]="me",["ሙ"]="mu",["ሚ"]="mi",["ማ"]="ma",["ሜ"]="me",["ም"]="m",["ሞ"]="mo",
        ["ረ"]="re",["ሩ"]="ru",["ሪ"]="ri",["ራ"]="ra",["ሬ"]="re",["ር"]="r",["ሮ"]="ro",
        ["ሰ"]="se",["ሱ"]="su",["ሲ"]="si",["ሳ"]="sa",["ሴ"]="se",["ስ"]="s",["ሶ"]="so",
        ["ሸ"]="she",["ሹ"]="shu",["ሺ"]="shi",["ሻ"]="sha",["ሼ"]="she",["ሽ"]="sh",["ሾ"]="sho",
        ["ቀ"]="ke",["ቁ"]="ku",["ቂ"]="ki",["ቃ"]="ka",["ቄ"]="ke",["ቅ"]="k",["ቆ"]="ko",
        ["ቐ"]="he",["ቑ"]="hu",["ቒ"]="hi",["ቓ"]="ha",["ቔ"]="he",["ቕ"]="h",["ቖ"]="ho",
        ["በ"]="be",["ቡ"]="bu",["ቢ"]="bi",["ባ"]="ba",["ቤ"]="be",["ብ"]="b",["ቦ"]="bo",
        ["ቨ"]="ve",["ቩ"]="vu",["ቪ"]="vi",["ቫ"]="va",["ቬ"]="ve",["ቭ"]="v",["ቮ"]="vo",
        ["ተ"]="te",["ቱ"]="tu",["ቲ"]="ti",["ታ"]="ta",["ቴ"]="te",["ት"]="t",["ቶ"]="to",
        ["ቸ"]="che",["ቹ"]="chu",["ቺ"]="chi",["ቻ"]="cha",["ቼ"]="che",["ች"]="ch",["ቾ"]="cho",
        ["ነ"]="ne",["ኑ"]="nu",["ኒ"]="ni",["ና"]="na",["ኔ"]="ne",["ን"]="n",["ኖ"]="no",
        ["ኘ"]="nye",["ኙ"]="nyu",["ኚ"]="nyi",["ኛ"]="nya",["ኜ"]="nye",["ኝ"]="ny",["ኞ"]="nyo",
        ["አ"]="a",["ኡ"]="u",["ኢ"]="i",["ኣ"]="a",["ኤ"]="e",["እ"]="u",["ኦ"]="o",
        ["ከ"]="ke",["ኩ"]="ku",["ኪ"]="ki",["ካ"]="ka",["ኬ"]="ke",["ክ"]="k",["ኮ"]="ko",
        ["ኸ"]="he",["ኹ"]="hu",["ኺ"]="hi",["ኻ"]="ha",["ኼ"]="he",["ኽ"]="h",["ኾ"]="ho",
        ["ወ"]="we",["ዉ"]="wu",["ዊ"]="wi",["ዋ"]="wa",["ዌ"]="we",["ው"]="w",["ዎ"]="wo",
        ["ዐ"]="a",["ዑ"]="u",["ዒ"]="i",["ዓ"]="a",["ዔ"]="e",["ዕ"]="u",["ዖ"]="o",
        ["ዘ"]="ze",["ዙ"]="zu",["ዚ"]="zi",["ዛ"]="za",["ዜ"]="ze",["ዝ"]="z",["ዞ"]="zo",
        ["ዠ"]="zhe",["ዡ"]="zhu",["ዢ"]="zhi",["ዣ"]="zha",["ዤ"]="zhe",["ዥ"]="zh",["ዦ"]="zho",
        ["የ"]="ye",["ዩ"]="yu",["ዪ"]="yi",["ያ"]="ya",["ዬ"]="ye",["ይ"]="y",["ዮ"]="yo",
        ["ደ"]="de",["ዱ"]="du",["ዲ"]="di",["ዳ"]="da",["ዴ"]="de",["ድ"]="d",["ዶ"]="do",
        ["ጀ"]="je",["ጁ"]="ju",["ጂ"]="ji",["ጃ"]="ja",["ጄ"]="je",["ጅ"]="j",["ጆ"]="jo",
        ["ገ"]="ge",["ጉ"]="gu",["ጊ"]="gi",["ጋ"]="ga",["ጌ"]="ge",["ግ"]="g",["ጎ"]="go",
        ["ጠ"]="te",["ጡ"]="tu",["ጢ"]="ti",["ጣ"]="ta",["ጤ"]="te",["ጥ"]="t",["ጦ"]="to",
        ["ጨ"]="che",["ጩ"]="chu",["ጪ"]="chi",["ጫ"]="cha",["ጬ"]="che",["ጭ"]="ch",["ጮ"]="cho",
        ["ጰ"]="pe",["ጱ"]="pu",["ጲ"]="pi",["ጳ"]="pa",["ጴ"]="pe",["ጵ"]="p",["ጶ"]="po",
        ["ጸ"]="tse",["ጹ"]="tsu",["ጺ"]="tsi",["ጻ"]="tsa",["ጼ"]="tse",["ጽ"]="ts",["ጾ"]="tso",
        ["ፈ"]="fe",["ፉ"]="fu",["ፊ"]="fi",["ፋ"]="fa",["ፌ"]="fe",["ፍ"]="f",["ፎ"]="fo",
        ["ፐ"]="pe",["ፑ"]="pu",["ፒ"]="pi",["ፓ"]="pa",["ፔ"]="pe",["ፕ"]="p",["ፖ"]="po"
    }
    local w = u8(word, tM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, { "ch","CH","sh","SH","zh","Z","ts","TS","ny","NY","kh","H","q","K","c","CH","v","B","x","H" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y",z="Z"}), "tir")
end

-- 99. KURDISH (KURMANJI LATIN + SORANI ARABIC SCRIPT)
function kurToJpn(word)
    local kM = {
        -- Kurmanji Latin
        ["Ç"]="ch",["ç"]="ch",["Ê"]="ee",["ê"]="ee",["Î"]="ii",["î"]="ii",["Ş"]="sh",["ş"]="sh",["Û"]="uu",["û"]="uu",
        -- Sorani Perso-Arabic
        ["ا"]="a",["ئ"]="a",["ە"]="e",["ب"]="b",["پ"]="p",["ت"]="t",["ج"]="j",["چ"]="ch",["ح"]="h",["خ"]="kh",
        ["د"]="d",["ر"]="r",["ڕ"]="r",["ز"]="z",["ژ"]="zh",["س"]="s",["ش"]="sh",["ع"]="a",["غ"]="gh",["ف"]="f",
        ["ڤ"]="v",["ق"]="k",["ک"]="k",["گ"]="g",["ل"]="l",["ڵ"]="l",["م"]="m",["ن"]="n",["و"]="u",["ۆ"]="o",
        ["وو"]="uu",["ه"]="h",["ی"]="i",["ێ"]="ee"
    }
    local w = u8(word, kM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","CH", "sh","SH", "zh","Z", "kh","H", "gh","G",
        "ee","EE", "ii","II", "uu","UU", "c","J", "j","Z", "v","B", "w","W", "y","Y", "q","K", "x","H"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "kur")
end
-- 100. MALDIVIAN / DHIVEHI (ދިވެހި - THAANA SCRIPT + ROMANIZED)
function divToJpn(word)
    local dM = {
        -- Thaana Consonants
        ["ހ"]="h",["ށ"]="sh",["ނ"]="n",["ރ"]="r",["ބ"]="b",["ޅ"]="l",["ކ"]="k",["އ"]="",["ވ"]="v",["މ"]="m",
        ["ފ"]="f",["ދ"]="dh",["ތ"]="th",["ލ"]="l",["ގ"]="g",["ޏ"]="ny",["ސ"]="s",["ޑ"]="d",["ޒ"]="z",["ޓ"]="t",
        ["ޔ"]="y",["ޕ"]="p",["ޖ"]="j",["ޗ"]="ch",["ޘ"]="th",["ޙ"]="h",["ޚ"]="kh",["ޛ"]="dh",["ޜ"]="zh",
        ["ޝ"]="sh",["ޞ"]="s",["ޟ"]="d",["ޠ"]="t",["ޡ"]="z",["ޢ"]="a",["ޣ"]="gh",["ޤ"]="q",["ޥ"]="w",
        -- Thaana Vowel Diacritics (Fili)
        ["ަ"]="a",["ާ"]="aa",["ި"]="i",["ީ"]="ii",["ު"]="u",["ޫ"]="uu",["ެ"]="e",["ޭ"]="ee",["ޮ"]="o",["ޯ"]="oo",["ް"]=""
    }
    local w = u8(word, dM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","CH", "sh","SH", "zh","Z", "ny","NY", "th","T", "dh","D", "kh","H", "gh","G",
        "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU", "ai","AI", "au","AO",
        "v","B", "j","J", "y","Y", "w","W", "q","K", "c","CH", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "div")
end
-- 101. HOKKIEN / TAIWANESE (TÂI-LÔ / POJ ROMANIZATION)
function nanToJpn(word)
    local hM = {
        ["Á"]="a",["á"]="a",["À"]="a",["à"]="a",["Â"]="a",["â"]="a",["Ā"]="a",["ā"]="a",["A̍"]="a",["a̍"]="a",
        ["É"]="e",["é"]="e",["È"]="e",["è"]="e",["Ê"]="e",["ê"]="e",["Ē"]="e",["ē"]="e",["E̍"]="e",["e̍"]="e",
        ["Í"]="i",["í"]="i",["Ì"]="i",["ì"]="i",["Î"]="i",["î"]="i",["Ī"]="i",["ī"]="i",["I̍"]="i",["i̍"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ô"]="o",["ô"]="o",["Ō"]="o",["ō"]="o",["O̍"]="o",["o̍"]="o",
        ["Ú"]="u",["ú"]="u",["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u",["Ū"]="u",["ū"]="u",["U̍"]="u",["u̍"]="u",
        ["O͘"]="o",["o͘"]="o",["Ń"]="n",["ń"]="n",["Ǹ"]="n",["ǹ"]="n",["M̂"]="m",["m̂"]="m"
    }
    local w = u8(word, hM, "[%a1-9]"):gsub("[1-9]", ""):lower(); if w == "" then return {} end
    if w == "ng" then return { "N\\" } elseif w == "m" then return { "m" } end
    -- Strip glottal stop -h after vowels
    w = w:gsub("([aeiou])h$", "%1")
    w = rep(w, {
        "^ng","G", "ng$","N", "chh","CH", "ch","TS", "ts","TS", "ph","P", "th","T", "kh","K",
        "ann","AN", "enn","EN", "inn","IN", "onn","ON", "unn","UN",
        "iau","YAO", "uai","WAI", "ai","AI", "au","AO", "ia","YA", "io","YO", "iu","YU", "oa","WA", "oe","WE", "ui","WI",
        "j","DZ", "y","Y", "w","W", "v","B", "q","K", "c","TS", "x","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "nan")
end

-- 102. TEOCHEW (PENG'IM ROMANIZATION)
function teoToJpn(word)
    local w = word:gsub("[^%a1-9]", ""):gsub("[1-9]", ""):lower(); if w == "" then return {} end
    if w == "ng" then return { "N\\" } elseif w == "m" then return { "m" } end
    w = w:gsub("([aeiou])h$", "%1")
    w = rep(w, {
        "bh","B", "gh","G", "^ng","G", "ng$","N", "chh","CH", "ch","TS", "ts","TS", "ph","P", "th","T", "kh","K",
        "reu","RO", "eu","EO", "ou","OU", "iau","YAO", "uai","WAI", "ai","AI", "au","AO", "ia","YA", "io","YO", "iu","YU", "ua","WA", "ue","WE", "ui","WI",
        "r","DZ", "j","DZ", "y","Y", "w","W", "v","B", "q","K", "c","TS", "x","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",s="S",t="T",z="Z"}), "teo")
end

-- 103. GAN CHINESE (GAN PINYIN)
function ganToJpn(word)
    local w = word:gsub("[^%a1-9]", ""):gsub("[1-9]", ""):lower(); if w == "" then return {} end
    if w == "ng" then return { "N\\" } elseif w == "m" then return { "m" } end
    w = rep(w, {
        "^ng","G", "ng$","N", "ny","NY", "zh","CH", "ch","CH", "sh","SH", "ts","TS",
        "ph","P", "th","T", "kh","K", "j","J", "q","CH", "x","SH",
        "ai","AI", "au","AO", "ao","AO", "eu","EO", "iu","IU", "oi","OI", "ui","UI",
        "ia","YA", "ie","YE", "io","YO", "ua","WA", "ue","WE", "uo","WO",
        "y","Y", "w","W", "v","B", "c","TS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "gan")
end

-- 104. XIANG / HUNANESE (XIANG PINYIN)
function hsnToJpn(word)
    local w = word:gsub("[^%a1-9]", ""):gsub("[1-9]", ""):lower(); if w == "" then return {} end
    if w == "ng" then return { "N\\" } elseif w == "m" then return { "m" } end
    w = rep(w, {
        "^ng","G", "ng$","N", "ny","NY", "zh","CH", "ch","CH", "sh","SH", "dz","DZ", "ts","TS",
        "j","J", "q","CH", "x","SH", "z","DZ", "c","TS",
        "ai","AI", "au","AO", "ao","AO", "ei","EI", "ou","OU",
        "ia","YA", "ie","YE", "io","YO", "iu","YU", "ua","WA", "ue","WE", "uo","WO",
        "y","Y", "w","W", "v","B"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "hsn")
end
-- 105. AYMARA (AYMAR ARU)
function aymToJpn(word)
    local aM = {
        ["Ä"]="aa",["ä"]="aa",["Ï"]="ii",["ï"]="ii",["Ü"]="uu",["ü"]="uu",
        ["Á"]="a",["á"]="a",["Í"]="i",["í"]="i",["Ú"]="u",["ú"]="u",
        ["Ñ"]="NY",["ñ"]="NY",["ʼ"]="",["'"]=""
    }
    local w = u8(word, aM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "chh","CH", "ch","CH", "kh","K", "ph","P", "qh","K", "th","T", "ll","LY",
        "aa","AA", "ii","II", "uu","UU", "q","K", "j","H", "y","Y", "w","W", "r","R", "c","K", "v","B", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",s="S",t="T"}), "aym")
end

-- 106. MAPUDUNGUN (MAPUZUGUN)
function arnToJpn(word)
    local mM = {
        ["Ü"]="u",["ü"]="u",["Ñ"]="NY",["ñ"]="NY",["Ḻ"]="l",["ḻ"]="l",
        ["Ṉ"]="n",["ṉ"]="n",["Ṯ"]="t",["ṯ"]="t",["ʼ"]="",["'"]=""
    }
    local w = u8(word, mM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "tr","TR", "ch","CH", "sh","SH", "ll","LY", "ng","N",
        "z","S", "q","G", "y","Y", "w","W", "r","R", "c","CH", "v","B", "j","J", "x","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",s="S",t="T"}), "arn")
end

-- 107. MI'KMAQ (MÍKMAWÍSIMK)
function micToJpn(word)
    local mM = {
        ["Á"]="aa",["á"]="aa",["É"]="ee",["é"]="ee",["Í"]="ii",["í"]="ii",
        ["Ó"]="oo",["ó"]="oo",["Ú"]="uu",["ú"]="uu",["Ɨ"]="u",["ɨ"]="u",["Ə"]="u",["ə"]="u",["ʼ"]="",["'"]=""
    }
    local w = u8(word, mM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "kw","KW", "gw","GW", "kj","CH", "ch","CH", "sh","SH", "ng","N",
        "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU", "ay","AI", "ey","EI", "oy","OI", "aw","AO", "ew","EO", "ow","OU",
        "j","CH", "q","H", "y","Y", "w","W", "l","R", "r","R", "c","CH", "v","B", "x","H", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",m="M",n="N",p="P",s="S",t="T"}), "mic")
end

-- 108. LAKOTA (LAKȟÓTIYAPI)
function lktToJpn(word)
    local lM = {
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",
        ["AŊ"]="an",["aŋ"]="an",["IŊ"]="in",["iŋ"]="in",["UŊ"]="un",["uŋ"]="un",
        ["Č"]="ch",["č"]="ch",["Ǧ"]="g",["ǧ"]="g",["Ȟ"]="h",["ȟ"]="h",["Š"]="sh",["š"]="sh",["Ž"]="zh",["ž"]="zh",
        ["ʼ"]="",["'"]=""
    }
    local w = u8(word, lM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","CH", "sh","SH", "zh","Z", "kh","K", "ph","P", "th","T",
        "an","AN", "in","IN", "un","UN", "y","Y", "w","W", "l","R", "r","R", "c","CH", "j","J", "q","K", "v","B", "x","H"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",m="M",n="N",p="P",s="S",t="T",z="Z"}), "lkt")
end

-- 109. JAMAICAN PATOIS (PATWA)
function jamToJpn(word)
    local w = word:gsub("[^%a']", ""):gsub("'", ""):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","CH", "sh","SH", "zh","Z", "th","T", "dh","D", "ng","N", "ny","NY",
        "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU", "ai","AI", "au","AO", "ou","AO", "ie","YE", "uo","WO",
        "j","J", "y","Y", "w","W", "v","B", "c","K", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "jam")
end
-- 110. CROATIAN (HRVATSKI)
function hrvToJpn(word)
    local cM = {
        ["Č"]="ch",["č"]="ch",["Ć"]="ch",["ć"]="ch",["Đ"]="dj",["đ"]="dj",
        ["Š"]="sh",["š"]="sh",["Ž"]="zh",["ž"]="zh"
    }
    local w = u8(word, cM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "dž","J", "lj","LY", "nj","NY", "dj","J",
        "ch","CH", "sh","SH", "zh","Z", "c","TS", "j","Y", "v","B", "q","K", "x","KS", "w","B"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "hrv")
end

-- 111. SLOVENIAN (SLOVENŠČINA)
function slvToJpn(word)
    local sM = {
        ["Č"]="ch",["č"]="ch",["Š"]="sh",["š"]="sh",["Ž"]="zh",["ž"]="zh",
        ["É"]="e",["é"]="e",["Ê"]="e",["ê"]="e",["Ó"]="o",["ó"]="o",["Ô"]="o",["ô"]="o"
    }
    local w = u8(word, sM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "dž","J", "lj","LY", "nj","NY", "ch","CH", "sh","SH", "zh","Z",
        "c","TS", "j","Y", "v","B", "q","K", "x","KS", "w","B"
    }):gsub("([bdgvz])([ptkfs]?)$", function(c, e) return ({b="p",d="t",g="k",v="f",z="s"})[c] .. e end)
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "slv")
end

-- 112. MACEDONIAN (МАКЕДОНСКИ - CYRILLIC + ROMANIZED)
function mkdToJpn(word)
    local mM = {
        ["А"]="a",["а"]="a",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",["Г"]="g",["г"]="g",["Д"]="d",["д"]="d",
        ["Ѓ"]="j",["ѓ"]="j",["Е"]="e",["е"]="e",["Ж"]="zh",["ж"]="zh",["З"]="z",["з"]="z",["Ѕ"]="dz",["ѕ"]="dz",
        ["И"]="i",["и"]="i",["Ј"]="y",["ј"]="y",["К"]="k",["к"]="k",["Л"]="l",["л"]="l",["Љ"]="ly",["љ"]="ly",
        ["М"]="m",["м"]="m",["Н"]="n",["н"]="n",["Њ"]="ny",["њ"]="ny",["О"]="o",["о"]="o",["П"]="p",["п"]="p",
        ["Р"]="r",["р"]="r",["С"]="s",["с"]="s",["Т"]="t",["т"]="t",["Ќ"]="ch",["ќ"]="ch",["У"]="u",["у"]="u",
        ["Ф"]="f",["ф"]="f",["Х"]="h",["х"]="h",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",["Џ"]="j",["џ"]="j",
        ["Ш"]="sh",["ш"]="sh",["Č"]="ch",["č"]="ch",["Š"]="sh",["š"]="sh",["Ž"]="zh",["ž"]="zh",["Ѓ"]="j",["Ќ"]="ch"
    }
    local w = u8(word, mM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "dzh","J", "dz","DZ", "ts","TS", "ch","CH", "sh","SH", "zh","Z", "ly","LY", "ny","NY",
        "gj","J", "kj","CH", "c","TS", "j","J", "y","Y", "v","B", "q","K", "x","KS", "w","B"
    }):gsub("([bdgvz])$", function(c) return ({b="p",d="t",g="k",v="f",z="s"})[c] end)
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "mkd")
end

-- 113. BRETON (BREZHONEG)
function breToJpn(word)
    local bM = {
        ["Â"]="a",["â"]="a",["Ê"]="e",["ê"]="e",["Î"]="i",["î"]="i",["Ô"]="o",["ô"]="o",["Û"]="u",["û"]="u",
        ["Ù"]="u",["ù"]="u",["Ü"]="i",["ü"]="i",["Ñ"]="n",["ñ"]="n",["ʼ"]="",["'"]=""
    }
    local w = u8(word, bM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "c'h","H", "ch","SH", "zh","Z", "gn","NY", "ilh","LY", "ou","UU", "eu","E", "ae","E", "ao","O",
        "qu","K", "gu([ei])","G%1", "g([ei])","Z%1", "c([ei])","S%1", "c","K", "j","Z", "v","B", "w","W", "y","Y", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "bre")
end

-- 114. MALTESE (MALTI)
function mltToJpn(word)
    local mM = {
        ["Ċ"]="ch",["ċ"]="ch",["Ġ"]="j",["ġ"]="j",["Ħ"]="h",["ħ"]="h",["Ż"]="z",["ż"]="z",
        ["À"]="a",["à"]="a",["È"]="e",["è"]="e",["Ì"]="i",["ì"]="i",["Ò"]="o",["ò"]="o",["Ù"]="u",["ù"]="u",
        ["Â"]="a",["â"]="a",["Ê"]="e",["ê"]="e",["Î"]="i",["î"]="i",["Ô"]="o",["ô"]="o",["Û"]="u",["û"]="u"
    }
    local w = u8(word, mM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "għ","AA", "ie","II", "ch","CH", "sh","SH", "z","TS", "j","Y", "v","B", "w","W", "q","A", "c","K", "x","SH"
    }):gsub("([bdgvz])$", function(c) return ({b="p",d="t",g="k",v="f",z="s"})[c] end)
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "mlt")
end

-- 115. LUXEMBOURGISH (LËTZEBUERGESCH)
function ltzToJpn(word)
    local lM = {
        ["Ä"]="e",["ä"]="e",["Ë"]="e",["ë"]="e",["É"]="ee",["é"]="ee",
        ["Ö"]="e",["ö"]="e",["Ü"]="i",["ü"]="i",["ß"]="ss"
    }
    local w = u8(word, lM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "sch","SH", "tsch","CH", "ch","H", "ng","N", "nk","NK", "qu","KW", "ck","K", "tz","TS",
        "ie","II", "ee","EE", "aa","AA", "oo","OO", "uu","UU", "ei","AI", "ai","AI", "au","AO", "eu","OI", "ou","OU",
        "v","F", "w","B", "z","TS", "j","Y", "c","K", "x","KS"
    }):gsub("([bdg])$", function(c) return ({b="p",d="t",g="k"})[c] end)
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "ltz")
end

-- 116. FAROESE (FØROYSKT)
function faoToJpn(word)
    local fM = {
        ["Á"]="ao",["á"]="ao",["Ð"]="",["ð"]="",["Í"]="ui",["í"]="ui",
        ["Ó"]="ou",["ó"]="ou",["Ú"]="uu",["ú"]="uu",["Ý"]="ui",["ý"]="ui",
        ["Æ"]="ea",["æ"]="ea",["Ø"]="o",["ø"]="o"
    }
    local w = u8(word, fM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "hv","KV", "ll","TL", "rl","TL", "rn","TN", "nn","TN", "sj","SH", "skj","SH", "stj","SH",
        "gj","J", "kj","CH", "sk([eiy])","SH%1", "g([eiy])","J%1", "k([eiy])","CH%1",
        "ey","EI", "ei","AI", "oy","OI", "j","Y", "v","B", "c","K", "q","K", "x","KS", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="B"}), "fao")
end
-- 117. ODIA / ORIYA (ଓଡ଼ିଆ - NATIVE SCRIPT + ROMANIZED)
function oriToJpn(word)
    local oM = {
        ["ଅ"]="o",["ଆ"]="aa",["ଇ"]="i",["ଈ"]="ii",["ଉ"]="u",["ଊ"]="uu",["ଋ"]="ri",
        ["ଏ"]="e",["ଐ"]="ai",["ଓ"]="o",["ଔ"]="au",
        ["କ"]="ka",["ଖ"]="kha",["ଗ"]="ga",["ଘ"]="gha",["ଙ"]="nga",
        ["ଚ"]="cha",["ଛ"]="chha",["ଜ"]="ja",["ଝ"]="jha",["ଞ"]="nya",
        ["ଟ"]="ta",["ଠ"]="tha",["ଡ"]="da",["ଢ"]="dha",["ଣ"]="na",
        ["ତ"]="ta",["ଥ"]="tha",["ଦ"]="da",["ଧ"]="dha",["ନ"]="na",
        ["ପ"]="pa",["ଫ"]="fa",["ବ"]="ba",["ଭ"]="bha",["ମ"]="ma",
        ["ଯ"]="ja",["ୟ"]="ya",["ର"]="ra",["ଲ"]="la",["ଳ"]="la",["ୱ"]="wa",["ଵ"]="va",
        ["ଶ"]="sha",["ଷ"]="sha",["ସ"]="sa",["ହ"]="ha",
        ["ା"]="A",["ି"]="I",["ୀ"]="II",["ୁ"]="U",["ୂ"]="UU",["ୃ"]="RI",
        ["େ"]="E",["ୈ"]="AI",["ୋ"]="O",["ୌ"]="AO",
        ["୍"]="*",["ଂ"]="n",["ଁ"]="n",["ଃ"]="h"
    }
    local w = u8(word, oM, "%a"):gsub("a([AIUEOR*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "chh","CH", "ch","CH", "sh","SH", "kh","K", "gh","G", "jh","J", "th","T", "dh","D", "ph","F", "bh","B",
        "ng","N", "ny","NY", "aa","AA", "ee","II", "ii","II", "oo","UU", "uu","UU", "ai","AI", "au","AO",
        "v","B", "q","K", "c","CH", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y",z="Z"}), "ori")
end

-- 118. ASSAMESE (অসমীয়া - NATIVE SCRIPT + ROMANIZED)
function asmToJpn(word)
    local aM = {
        ["অ"]="o",["আ"]="aa",["ই"]="i",["ঈ"]="ii",["উ"]="u",["ঊ"]="uu",["ঋ"]="ri",["এ"]="e",["ঐ"]="oi",["ও"]="o",["ঔ"]="ou",
        ["ক"]="k",["খ"]="kh",["গ"]="g",["ঘ"]="gh",["ঙ"]="ng",["চ"]="s",["ছ"]="s",["জ"]="z",["ঝ"]="zh",["ঞ"]="n",
        ["ট"]="t",["ঠ"]="th",["ড"]="d",["ঢ"]="dh",["ণ"]="n",["ত"]="t",["থ"]="th",["দ"]="d",["ধ"]="dh",["ন"]="n",
        ["প"]="p",["ফ"]="f",["ব"]="b",["ভ"]="bh",["ম"]="m",["য"]="z",["ৰ"]="r",["ল"]="l",
        ["শ"]="x",["ষ"]="x",["স"]="x",["হ"]="h",["ড়"]="r",["ঢ়"]="rh",["য়"]="y",["ৱ"]="w",
        ["া"]="A",["ি"]="I",["ী"]="II",["ু"]="U",["ূ"]="UU",["ৃ"]="RI",["ে"]="E",["ৈ"]="OI",["ো"]="O",["ৌ"]="OU",
        ["্"]="*",["ং"]="ng",["ঃ"]="h",["ঁ"]="n"
    }
    local w = u8(word, aM, "%a"):gsub("([kgztdnpbmyrlxhw])([AIUEO*]+)", "%1%2"):gsub("([kgztdnpbmyrlxhw])([^AIUEO*aiueo])", "%1o%2"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "chh","S", "ch","S", "sh","H", "kh","K", "gh","G", "jh","Z", "th","T", "dh","D", "bh","B", "ng","N",
        "aa","AA", "ee","II", "ii","II", "oo","UU", "uu","UU", "oi","OI", "ou","OU", "x","H", "v","B", "q","K", "c","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="Z",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y",z="Z"}), "asm")
end

-- 119. SUNDANESE (BASA SUNDA - NATIVE SCRIPT + ROMANIZED)
function sunToJpn(word)
    local sM = {
        ["ᮃ"]="a",["ᮄ"]="i",["ᮅ"]="u",["ᮆ"]="e",["ᮇ"]="o",["ᮈ"]="u",["ᮉ"]="u",
        ["ᮊ"]="ka",["ᮌ"]="ga",["ᮍ"]="nga",["ᮎ"]="cha",["ᮏ"]="ja",["ᮑ"]="nya",
        ["ᮒ"]="ta",["ᮓ"]="da",["ᮔ"]="na",["ᮕ"]="pa",["ᮘ"]="ba",["ᮙ"]="ma",
        ["ᮚ"]="ya",["ᮛ"]="ra",["ᮜ"]="la",["ᮝ"]="wa",["ᮞ"]="sa",["ᮠ"]="ha",
        ["ᮖ"]="fa",["ᮋ"]="ka",["ᮗ"]="va",["ᮟ"]="ksa",["ᮐ"]="za",["ᮮ"]="kha",["ᮯ"]="sha",
        ["ᮤ"]="I",["ᮥ"]="U",["ᮦ"]="E",["ᮧ"]="O",["ᮨ"]="U",["ᮩ"]="U",
        ["ᮀ"]="ng",["ᮁ"]="r",["ᮂ"]="h",["᮪"]="*",["É"]="e",["é"]="e"
    }
    local w = u8(word, sM, "%a"):gsub("a([IUEO*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "ngg","NG", "ng","N", "ny","NY", "sy","SH", "kh","H", "eu","U",
        "ai","AI", "au","AO", "oi","OI", "c","CH", "j","J", "y","Y", "v","F", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), "sun")
end

-- 120. BALINESE (BASA BALI - NATIVE SCRIPT + ROMANIZED)
function banToJpn(word)
    local bM = {
        ["ᬅ"]="a",["ᬆ"]="aa",["ᬇ"]="i",["ᬈ"]="ii",["ᬉ"]="u",["ᬊ"]="uu",["ᬏ"]="e",["ᬑ"]="o",
        ["ᬓ"]="ka",["ᬔ"]="kha",["ᬕ"]="ga",["ᬖ"]="gha",["ᬗ"]="nga",
        ["ᬘ"]="cha",["ᬙ"]="chha",["ᬚ"]="ja",["ᬛ"]="jha",["ᬜ"]="nya",
        ["ᬝ"]="ta",["ᬞ"]="tha",["ᬟ"]="da",["ᬠ"]="dha",["ᬡ"]="na",
        ["ᬢ"]="ta",["ᬣ"]="tha",["ᬤ"]="da",["ᬥ"]="dha",["ᬦ"]="na",
        ["ᬧ"]="pa",["ᬨ"]="pha",["ᬩ"]="ba",["ᬪ"]="bha",["ᬫ"]="ma",
        ["ᬬ"]="ya",["ᬭ"]="ra",["ᬮ"]="la",["ᬯ"]="wa",["ᬰ"]="sha",["ᬱ"]="sha",["ᬲ"]="sa",["ᬳ"]="ha",
        ["ᬵ"]="A",["ᬶ"]="I",["ᬷ"]="II",["ᬸ"]="U",["ᬹ"]="UU",["ᬾ"]="E",["ᬿ"]="AI",["ᭀ"]="O",["ᭁ"]="AO",["ᭂ"]="U",
        ["ᬂ"]="ng",["ᬃ"]="r",["ᬄ"]="h",["᭄"]="*",["É"]="e",["é"]="e"
    }
    local w = u8(word, bM, "%a"):gsub("a([AIUEO*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "ngg","NG", "ng","N", "ny","NY", "sy","SH", "kh","H",
        "ai","AI", "au","AO", "oi","OI", "c","CH", "j","J", "y","Y", "v","B", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), "ban")
end

-- 121. ILOCANO (ILOKANO - LATIN + KUR-ITAN SCRIPT)
function iloToJpn(word)
    local kM = {
        ["ᜠ"]="a",["ᜡ"]="i",["ᜢ"]="u",
        ["ᜣ"]="ka",["ᜤ"]="ga",["ᜥ"]="nga",["ᜦ"]="ta",["ᜧ"]="da",["ᜨ"]="na",["ᜩ"]="pa",["ᜪ"]="ba",
        ["ᜫ"]="ma",["ᜬ"]="ya",["ᜭ"]="ra",["ᜮ"]="la",["ᜯ"]="wa",["ᜰ"]="sa",["ᜱ"]="ha",
        ["ᜲ"]="I",["ᜳ"]="U",["᜴"]="*"
    }
    local w = u8(word, kM, "%a"):gsub("a([IU*]+)", "%1"):gsub("%*", ""):lower()
    if w == "" then return {} end
    w = rep(w, {
        "ngg","NG", "ng","N", "ny","NY", "ts","TS", "ty","CH", "sy","SH", "dy","J",
        "ai","AI", "ay","AI", "aw","AO", "ao","AO", "oy","OI", "oi","OI", "iw","IU",
        "c([ei])","S%1", "c","K", "qu","K", "q","K", "v","B", "f","P", "z","S", "x","KS", "j","J", "y","Y"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W"}), "ilo")
end

-- 122. FIJIAN (NA VOSA VAKAVITI)
function fijToJpn(word)
    local fM = {
        ["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",
        ["Ō"]="oo",["ō"]="oo",["Ū"]="uu",["ū"]="uu"
    }
    local w = u8(word, fM, "%a"):lower(); if w == "" then return {} end
    -- Standard Fijian orthography: b=mb, d=nd, q=ngg, g=ng, c=th/dh, dr=ndr
    w = rep(w, {
        "dr","NDR", "b","MB", "d","ND", "q","NG", "g","N", "c","Z",
        "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU",
        "ai","AI", "au","AO", "ei","EI", "eu","EO", "oi","OI", "ou","OU", "iu","IU",
        "j","CH", "v","B", "y","Y", "w","W", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",f="F",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "fij")
end

-- 123. TAHITIAN (REO TAHITI)
function tahToJpn(word)
    local tM = {
        ["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",
        ["Ō"]="oo",["ō"]="oo",["Ū"]="uu",["ū"]="uu",["ʻ"]="",["'"]=""
    }
    local w = u8(word, tM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU",
        "ae","AE", "ai","AI", "ao","AO", "au","AO", "ei","EI", "eu","EO", "oi","OI", "ou","OU", "ui","UI"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",f="F",h="H",m="M",n="N",p="P",r="R",t="T",v="B"}), "tah")
end

-- 124. CHAMORRO (FINU' CHAMORU)
function chaToJpn(word)
    local cM = {
        ["Å"]="o",["å"]="o",["Ñ"]="NY",["ñ"]="NY",["ʼ"]="",["'"]=""
    }
    local w = u8(word, cM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","TS", "ng","N", "gu","GW", "qu","K", "ll","LY",
        "ai","AI", "ao","AO", "au","AO", "oi","OI", "ui","UI",
        "y","DZ", "j","H", "v","B", "c","K", "q","K", "x","KS", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W"}), "cha")
end
-- 125. KINYARWANDA (IKINYARWANDA)
function kinToJpn(word)
    local kM = {
        ["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",
        ["Ō"]="oo",["ō"]="oo",["Ū"]="uu",["ū"]="uu",["ʼ"]="",["'"]=""
    }
    local w = u8(word, kM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "nshy","SH", "shy","SH", "nsh","SH", "sh","SH", "nch","CH", "ch","CH",
        "ny","NY", "ng","N", "ts","TS", "pf","PF", "bv","B", "jy","J", "cy","CH",
        "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU",
        "j","Z", "v","B", "y","Y", "w","W", "c","CH", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "kin")
end

-- 126. LINGALA (LINGÁLA)
function linToJpn(word)
    local lM = {
        ["Á"]="a",["á"]="a",["À"]="a",["à"]="a",["Â"]="a",["â"]="a",["Ǎ"]="a",["ǎ"]="a",
        ["É"]="e",["é"]="e",["È"]="e",["è"]="e",["Ê"]="e",["ê"]="e",["Ě"]="e",["ě"]="e",
        ["Ɛ"]="e",["ɛ"]="e",["Ɛ́"]="e",["ɛ́"]="e",["Ɛ̀"]="e",["ɛ̀"]="e",["Ɛ̂"]="e",["ɛ̂"]="e",
        ["Í"]="i",["í"]="i",["Ì"]="i",["ì"]="i",["Î"]="i",["î"]="i",["Ǐ"]="i",["ǐ"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ô"]="o",["ô"]="o",["Ǒ"]="o",["ǒ"]="o",
        ["Ɔ"]="o",["ɔ"]="o",["Ɔ́"]="o",["ɔ́"]="o",["Ɔ̀"]="o",["ɔ̀"]="o",["Ɔ̂"]="o",["ɔ̂"]="o",
        ["Ú"]="u",["ú"]="u",["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u",["Ǔ"]="u",["ǔ"]="u"
    }
    local w = u8(word, lM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ngb","B", "gb","B", "kp","P", "ny","NY", "ng","N", "sh","SH", "ch","CH",
        "mb","MB", "mp","MP", "nd","ND", "nt","NT", "nz","NZ", "ns","NS",
        "y","Y", "w","W", "v","B", "j","Z", "c","K", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "lin")
end

-- 127. WOLOF
function wolToJpn(word)
    local wM = {
        ["À"]="aa",["à"]="aa",["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Ë"]="u",["ë"]="u",
        ["Í"]="i",["í"]="i",["Ñ"]="NY",["ñ"]="NY",["Ŋ"]="ng",["ŋ"]="ng",
        ["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",["ʼ"]="",["'"]=""
    }
    local w = u8(word, wM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ng","N", "nj","J", "nd","ND", "mb","MB", "nc","CH", "nk","NK", "nq","K",
        "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU",
        "x","H", "q","K", "c","CH", "j","J", "y","Y", "w","W", "v","B", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "wol")
end

-- 128. OROMO (AFAAN OROMOO)
function ormToJpn(word)
    local w = word:gsub("[^%a']", ""):gsub("'", ""):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","CH", "sh","SH", "dh","D", "ph","P", "ny","NY", "ts","TS", "zy","Z",
        "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU",
        "j","J", "y","Y", "w","W", "q","K", "x","T", "c","CH", "v","B", "z","Z"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "orm")
end

-- 129. TAMAZIGHT (TIFINAGH SCRIPT + BERBER LATIN)
function tzmToJpn(word)
    local tM = {
        -- Tifinagh Script
        ["ⴰ"]="a",["ⴱ"]="b",["ⴲ"]="b",["ⴳ"]="g",["ⴴ"]="g",["ⴵ"]="j",["ⴶ"]="j",["ⴷ"]="d",["ⴸ"]="d",["ⴹ"]="d",["ⴺ"]="d",
        ["ⴻ"]="u",["ⴼ"]="f",["ⴽ"]="k",["ⴾ"]="k",["ⴿ"]="k",["ⵀ"]="h",["ⵁ"]="h",["ⵂ"]="h",["ⵃ"]="h",["ⵄ"]="a",["ⵅ"]="kh",
        ["ⵇ"]="q",["ⵈ"]="q",["ⵉ"]="i",["ⵊ"]="zh",["ⵋ"]="zh",["ⵌ"]="zh",["ⵍ"]="l",["ⵎ"]="m",["ⵏ"]="n",["ⵐ"]="ny",["ⵑ"]="ng",
        ["ⵒ"]="p",["ⵓ"]="u",["ⵔ"]="r",["ⵕ"]="r",["ⵖ"]="gh",["ⵗ"]="gh",["ⵘ"]="gh",["ⵙ"]="s",["ⵚ"]="s",["ⵛ"]="sh",["ⵜ"]="t",
        ["ⵝ"]="t",["ⵞ"]="ch",["ⵟ"]="t",["ⵠ"]="v",["ⵡ"]="w",["ⵢ"]="y",["ⵣ"]="z",["ⵤ"]="z",["ⵥ"]="z",["ⵯ"]="w",
        -- Berber Latin Diacritics
        ["Č"]="ch",["č"]="ch",["Ḍ"]="d",["ḍ"]="d",["Ɛ"]="a",["ɛ"]="a",["Ǧ"]="j",["ǧ"]="j",["Ɣ"]="gh",["ɣ"]="gh",
        ["Ḥ"]="h",["ḥ"]="h",["Ṛ"]="r",["ṛ"]="r",["Ṣ"]="s",["ṣ"]="s",["Š"]="sh",["š"]="sh",["Ṭ"]="t",["ṭ"]="t",
        ["Ẓ"]="z",["ẓ"]="z",["Ž"]="zh",["ž"]="zh"
    }
    local w = u8(word, tM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "tch","CH", "ch","CH", "sh","SH", "zh","Z", "kh","H", "gh","G", "ts","TS", "dz","DZ",
        "j","Z", "y","Y", "w","W", "q","K", "x","H", "c","CH", "v","B"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "tzm")
end

-- 130. SYRIAC / ARAMAIC (ܣܘܪܝܝܐ - SYRIAC SCRIPT + ROMANIZED)
function syrToJpn(word)
    local sM = {
        ["ܐ"]="a",["ܒ"]="b",["ܓ"]="g",["ܕ"]="d",["ܗ"]="h",["ܘ"]="o",["ܙ"]="z",["ܚ"]="kh",["ܛ"]="t",["ܝ"]="i",
        ["ܟ"]="k",["ܠ"]="l",["ܡ"]="m",["ܢ"]="n",["ܣ"]="s",["ܤ"]="s",["ܥ"]="a",["ܦ"]="p",["ܨ"]="ts",["ܩ"]="q",
        ["ܪ"]="r",["ܫ"]="sh",["ܬ"]="t",
        -- Syriac Vowel Diacritics
        ["ܰ"]="a",["ܱ"]="a",["ܲ"]="a",["ܳ"]="o",["ܴ"]="o",["ܵ"]="o",["ܶ"]="e",["ܷ"]="e",["ܸ"]="e",["ܹ"]="e",
        ["ܺ"]="i",["ܻ"]="i",["ܼ"]="u",["ܽ"]="u",["ܾ"]="u",["ّ"]="",["ʼ"]="",["'"]=""
    }
    local w = u8(word, sM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "sh","SH", "ch","CH", "kh","H", "gh","G", "th","T", "dh","D", "ts","TS", "ph","F",
        "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU",
        "q","K", "y","Y", "w","W", "v","B", "j","J", "c","K", "x","H"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "syr")
end
    -- 131. JAPANESE (HIRAGANA / KATAKANA / ROMAJI - UTF-8 SAFE & ACCURATE)
function jpnToJpn(word)
    if word == "は" then return {"w a"}
    elseif word == "へ" then return {"e"}
    elseif word == "を" then return {"o"} end

    local kM = {
        ["あ"]="a",["い"]="i",["う"]="u",["え"]="e",["お"]="o",["ア"]="a",["イ"]="i",["ウ"]="u",["エ"]="e",["オ"]="o",
        ["か"]="ka",["き"]="ki",["く"]="ku",["け"]="ke",["こ"]="ko",["カ"]="ka",["キ"]="ki",["ク"]="ku",["ケ"]="ke",["コ"]="ko",
        ["が"]="ga",["ぎ"]="gi",["ぐ"]="gu",["げ"]="ge",["ご"]="go",["ガ"]="ga",["ギ"]="gi",["グ"]="gu",["ゲ"]="ge",["ゴ"]="go",
        ["さ"]="sa",["し"]="shi",["す"]="su",["せ"]="se",["そ"]="so",["サ"]="sa",["シ"]="shi",["ス"]="su",["セ"]="se",["ソ"]="so",
        ["ざ"]="za",["じ"]="ji",["ず"]="zu",["ぜ"]="ze",["ぞ"]="zo",["ザ"]="za",["ジ"]="ji",["ズ"]="zu",["ゼ"]="ze",["ゾ"]="zo",
        ["た"]="ta",["ち"]="chi",["つ"]="tsu",["て"]="te",["と"]="to",["タ"]="ta",["チ"]="chi",["ツ"]="tsu",["テ"]="te",["ト"]="to",
        ["だ"]="da",["ぢ"]="ji",["づ"]="zu",["で"]="de",["ど"]="do",["ダ"]="da",["ヂ"]="ji",["ヅ"]="zu",["デ"]="de",["ド"]="do",
        ["な"]="na",["に"]="ni",["ぬ"]="nu",["ね"]="ne",["の"]="no",["ナ"]="na",["ニ"]="ni",["ヌ"]="nu",["ネ"]="ne",["ノ"]="no",
        ["は"]="ha",["ひ"]="hi",["ふ"]="fu",["へ"]="he",["ほ"]="ho",["ハ"]="ha",["ヒ"]="hi",["フ"]="fu",["ヘ"]="he",["ホ"]="ho",
        ["ば"]="ba",["び"]="bi",["ぶ"]="bu",["べ"]="be",["ぼ"]="bo",["バ"]="ba",["ビ"]="bi",["ブ"]="bu",["ベ"]="be",["ボ"]="bo",
        ["ヴァ"]="va",["ヴィ"]="vi",["ヴ"]="vu",["ヴェ"]="ve",["ヴォ"]="vo",
        ["ぱ"]="pa",["ぴ"]="pi",["ぷ"]="pu",["ぺ"]="pe",["ぽ"]="po",["パ"]="pa",["ピ"]="pi",["プ"]="pu",["ペ"]="pe",["ポ"]="po",
        ["ま"]="ma",["み"]="mi",["む"]="mu",["め"]="me",["も"]="mo",["マ"]="ma",["ミ"]="mi",["ム"]="mu",["メ"]="me",["モ"]="mo",
        ["や"]="ya",["ゆ"]="yu",["よ"]="yo",["ヤ"]="ya",["ユ"]="yu",["ヨ"]="yo",
        ["ら"]="ra",["り"]="ri",["る"]="ru",["れ"]="re",["ろ"]="ro",["ラ"]="ra",["リ"]="ri",["ル"]="ru",["レ"]="re",["ロ"]="ro",
        ["わ"]="wa",["を"]="o",["ん"]="n",["ワ"]="wa",["ヲ"]="o",["ン"]="n",
        ["ぁ"]="a",["ぃ"]="i",["ぅ"]="u",["ぇ"]="e",["ぉ"]="o",["ァ"]="a",["ィ"]="i",["ゥ"]="u",["ェ"]="e",["ォ"]="o",
        ["っ"]="Q",["ッ"]="Q",["ー"]=":"
    }
    -- Exact UTF-8 digraph replacements (no byte-level [...] brackets!)
    local digraphs = {
        ["きゃ"]="k'a",["きゅ"]="k'u",["きょ"]="k'o",["キャ"]="k'a",["キュ"]="k'u",["キョ"]="k'o",
        ["ぎゃ"]="g'a",["ぎゅ"]="g'u",["ぎょ"]="g'o",["ギャ"]="g'a",["ギュ"]="g'u",["ギョ"]="g'o",
        ["しゃ"]="sha",["しゅ"]="shu",["しょ"]="sho",["シャ"]="sha",["シュ"]="shu",["ショ"]="sho",
        ["じゃ"]="ja", ["じゅ"]="ju", ["じょ"]="jo", ["ジャ"]="ja", ["ジュ"]="ju", ["ジョ"]="jo",
        ["ちゃ"]="cha",["ちゅ"]="chu",["ちょ"]="cho",["チャ"]="cha",["チュ"]="chu",["チョ"]="cho",
        ["にゃ"]="nya",["にゅ"]="nyu",["にょ"]="nyo",["ニャ"]="nya",["ニュ"]="nyu",["ニョ"]="nyo",
        ["ひゃ"]="h'a",["ひゅ"]="h'u",["ひょ"]="h'o",["ヒャ"]="h'a",["ヒュ"]="h'u",["ヒョ"]="h'o",
        ["びゃ"]="b'a",["びゅ"]="b'u",["びょ"]="b'o",["ビャ"]="b'a",["ビュ"]="b'u",["ビョ"]="b'o",
        ["ぴゃ"]="p'a",["ぴゅ"]="p'u",["ぴょ"]="p'o",["ピャ"]="p'a",["ピュ"]="p'u",["ピョ"]="p'o",
        ["みゃ"]="m'a",["みゅ"]="m'u",["みょ"]="m'o",["ミャ"]="m'a",["ミュ"]="m'u",["ミョ"]="m'o",
        ["りゃ"]="r'a",["りゅ"]="r'u",["りょ"]="r'o",["リャ"]="r'a",["リュ"]="r'u",["リョ"]="r'o",
        ["てぃ"]="ti", ["ティ"]="ti", ["でぃ"]="di", ["ディ"]="di",
        ["ふぁ"]="fa", ["ファ"]="fa", ["ふぃ"]="fi", ["フィ"]="fi", ["ふぇ"]="fe", ["フェ"]="fe", ["ふぉ"]="fo", ["フォ"]="fo",
        ["うぃ"]="wi", ["ウィ"]="wi", ["うぇ"]="we", ["ウェ"]="we", ["うぉ"]="wo", ["ウォ"]="wo",
        ["ちぇ"]="che",["チェ"]="che",["じぇ"]="je", ["ジェ"]="je", ["しぇ"]="she",["シェ"]="she"
    }
    local w = word
    for k, v in pairs(digraphs) do w = w:gsub(k, v) end
    w = u8(w, kM, "[%a':]"); if w == "" then return {} end
    w = w:gsub("([aiueo]):", "%1%1")
    w = w:lower()
    w = rep(w, {
        "'","", "n([bmp])","m%1", "n([kg])","N%1",
        "tsu","TSU", "shi","SHI", "chi","CHI", "fu","FU", "ch","CH", "sh","SH", "ts","TS",
        "ky","k'Y", "gy","g'Y", "ny","NY", "hy","h'Y", "by","b'Y", "py","p'Y", "my","m'Y", "ry","r'Y",
        "j","J", "y","Y", "w","W", "f","F", "v","B", "z","Z", "c","TS", "q","Q"
    })    
	local syls = assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "jpn")
    local merged = {}
    for _, s in ipairs(syls) do
        if s == "Q" and #merged > 0 then
            merged[#merged] = merged[#merged] .. " Q"
        else
            merged[#merged+1] = s
        end
    end
    return merged
end


-- 132. DANISH (DANSK)
function danToJpn(word)
    local dM = { ["Å"]="o",["å"]="o",["Æ"]="e",["æ"]="e",["Ø"]="o",["ø"]="o" }
    local w = u8(word, dM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "sj","SH", "skj","SH", "stj","SH", "hj","Y", "hv","B", "gj","Y", "kj","K",
        "ng","N", "nk","NK", "ej","AI", "aj","AI", "eg","AI", "ø","O", "au","AO", "ou","AO",
        "([aeiou])d$","%1", "([aeiou])g$","%1I", "qu","KV", "q","K", "c([ei])","S%1", "c","K", "x","KS", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="I",b="B",d="D",f="F",g="G",h="H",j="Y",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="B"}), "dan")
end

-- 133. CORNISH (KERNEWEK)
function corToJpn(word)
    local cM = { ["Ë"]="e",["ë"]="e",["Ü"]="i",["ü"]="i",["Ÿ"]="i",["ÿ"]="i" }
    local w = u8(word, cM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "gh","H", "ch","CH", "sh","SH", "th","TH", "dh","Z", "wh","W", "qw","KW", "qu","KW",
        "eu","E", "ou","UU", "ow","OU", "aw","AO", "ay","AI", "ey","EI", "oy","OI",
        "c([ei])","S%1", "c","K", "j","J", "v","B", "y","I", "z","S", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W"}), "cor")
end

-- 134. OCCITAN
function ociToJpn(word)
    local oM = {
        ["À"]="a",["à"]="a",["Á"]="a",["á"]="a",["È"]="e",["è"]="e",["É"]="e",["é"]="e",
        ["Í"]="i",["í"]="i",["Ï"]="i",["ï"]="i",["Ò"]="o",["ò"]="o",["Ó"]="o",["ó"]="o",
        ["Ú"]="u",["ú"]="u",["Ü"]="u",["ü"]="u",["Ç"]="s",["ç"]="s",["·"]=""
    }
    local w = u8(word, oM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "nh","NY", "lh","LY", "ch","CH", "tg","CH", "tj","CH", "sh","SH",
        "qu([ei])","K%1", "gu([ei])","G%1", "ou","UU", "au","AO", "eu","EO", "iu","IU",
        "([aeiou])s([aeiou])","%1Z%2", "ss","S", "c([ei])","S%1", "g([ei])","Z%1",
        "j","Z", "h","", "v","B", "c","K", "q","K", "x","KS", "z","Z"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y"}), "oci")
end

-- 135. VENETIAN (VÈNETO)
function vecToJpn(word)
    local vM = {
        ["À"]="a",["à"]="a",["È"]="e",["è"]="e",["É"]="e",["é"]="e",
        ["Ì"]="i",["ì"]="i",["Ò"]="o",["ò"]="o",["Ó"]="o",["ó"]="o",["Ù"]="u",["ù"]="u",["Ł"]="",["ł"]=""
    }
    local w = u8(word, vM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "gn","NY", "qu","KW", "ch","K", "gh","G", "ci","CHi", "ce","CHe", "gi","Ji", "ge","Je",
        "([aeiou])s([aeiou])","%1Z%2", "ss","S", "zh","Z", "x","Z", "z","TS",
        "h","", "c","K", "q","K", "v","B", "j","Y", "w","W", "y","I"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "vec")
end

-- 136. YIDDISH (ייִדיש - HEBREW SCRIPT + YIVO ROMANIZED)
function yidToJpn(word)
    local yM = {
        ["א"]="a",["אַ"]="a",["אָ"]="o",["ב"]="b",["בֿ"]="v",["ג"]="g",["ד"]="d",["ה"]="h",["ו"]="u",["וּ"]="u",
        ["ז"]="z",["ח"]="kh",["ט"]="t",["י"]="i",["יִ"]="i",["כ"]="kh",["ך"]="kh",["כּ"]="k",["ל"]="l",
        ["מ"]="m",["ם"]="m",["נ"]="n",["ן"]="n",["ס"]="s",["ע"]="e",["פ"]="p",["פּ"]="p",["פֿ"]="f",["ף"]="f",
        ["צ"]="ts",["ץ"]="ts",["ק"]="k",["ר"]="r",["ש"]="sh",["שׂ"]="s",["ת"]="t",["תּ"]="t",["׳"]=""
    }
    local w = word:gsub("וו", "v"):gsub("וי", "oi"):gsub("יי", "ei"):gsub("ײַ", "ai"):gsub("זש", "zh"):gsub("טש", "ch"):gsub("דזש", "j")
    w = u8(w, yM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "dzh","J", "tsh","CH", "ch","CH", "sh","SH", "zh","Z", "kh","H", "ts","TS",
        "ey","EI", "ei","EI", "ay","AI", "ai","AI", "oy","OI", "oi","OI", "ou","AO",
        "v","B", "y","Y", "w","B", "j","Y", "q","K", "c","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "yid")
end

-- 137. SARDINIAN (SARDU)
function srdToJpn(word)
    local sM = {
        ["À"]="a",["à"]="a",["È"]="e",["è"]="e",["É"]="e",["é"]="e",
        ["Ì"]="i",["ì"]="i",["Ò"]="o",["ò"]="o",["Ó"]="o",["ó"]="o",["Ù"]="u",["ù"]="u"
    }
    local w = u8(word, sM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "tz","TS", "gh","G", "ch","K", "qu","KW", "c([ei])","CH%1", "g([ei])","J%1",
        "sc([ei])","SH%1", "x","Z", "j","Z", "h","", "c","K", "q","K", "v","B", "y","I", "w","W"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "srd")
end

-- 138. SICILIAN (SICILIANU)
function scnToJpn(word)
    local sM = {
        ["À"]="a",["à"]="a",["È"]="e",["è"]="e",["É"]="e",["é"]="e",
        ["Ì"]="i",["ì"]="i",["Î"]="i",["î"]="i",["Ò"]="o",["ò"]="o",["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u"
    }
    local w = u8(word, sM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "gn","NY", "gli","LY", "cchi","K", "ch","K", "gh","G", "qu","KW",
        "sc([ei])","SH%1", "c([ei])","CH%1", "g([ei])","J%1", "zz","TS", "z","DZ",
        "h","", "c","K", "q","K", "v","B", "j","Y", "y","I", "w","W", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "scn")
end
-- 139. TUVAN (ТЫВА ДЫЛ - CYRILLIC + ROMANIZED)
function tyvToJpn(word)
    local tM = {
        ["А"]="a",["а"]="a",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",["Г"]="g",["г"]="g",["Д"]="d",["д"]="d",
        ["Е"]="ye",["е"]="ye",["Ё"]="yo",["ё"]="yo",["Ж"]="zh",["ж"]="zh",["З"]="z",["з"]="z",["И"]="i",["и"]="i",
        ["Й"]="y",["й"]="y",["К"]="k",["к"]="k",["Л"]="l",["л"]="l",["М"]="m",["м"]="m",["Н"]="n",["н"]="n",
        ["Ң"]="ng",["ң"]="ng",["О"]="o",["о"]="o",["Ө"]="o",["ө"]="o",["П"]="p",["п"]="p",["Р"]="r",["р"]="r",
        ["С"]="s",["с"]="s",["Т"]="t",["т"]="t",["У"]="u",["у"]="u",["Ү"]="u",["ү"]="u",["Ф"]="f",["ф"]="f",
        ["Х"]="h",["х"]="h",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",["Ш"]="sh",["ш"]="sh",["Щ"]="sh",["щ"]="sh",
        ["Ъ"]="",["ъ"]="",["Ы"]="u",["ы"]="u",["Ь"]="",["ь"]="",["Э"]="e",["э"]="e",["Ю"]="yu",["ю"]="yu",["Я"]="ya",["я"]="ya"
    }
    local w = u8(word, tM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, { "ts","TS","ch","CH","sh","SH","zh","Z","ng","N","kh","H","yu","YUU","ya","YA","yo","YO","ye","YE","q","K" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",y="Y",z="Z"}), "tyv")
end

-- 140. TATAR (ТАТАРЧА - CYRILLIC + ROMANIZED)
function tatToJpn(word)
    local tM = {
        ["А"]="a",["а"]="a",["Ә"]="e",["ә"]="e",["Б"]="b",["б"]="b",["В"]="w",["в"]="w",["Г"]="g",["г"]="g",
        ["Д"]="d",["д"]="d",["Е"]="ye",["е"]="ye",["Ё"]="yo",["ё"]="yo",["Ж"]="zh",["ж"]="zh",["Җ"]="j",["җ"]="j",
        ["З"]="z",["з"]="z",["И"]="i",["и"]="i",["Й"]="y",["й"]="y",["К"]="k",["к"]="k",["Л"]="l",["л"]="l",
        ["М"]="m",["м"]="m",["Н"]="n",["н"]="n",["Ң"]="ng",["ң"]="ng",["О"]="o",["о"]="o",["Ө"]="o",["ө"]="o",
        ["П"]="p",["п"]="p",["Р"]="r",["р"]="r",["С"]="s",["с"]="s",["Т"]="t",["т"]="t",["У"]="u",["у"]="u",
        ["Ү"]="u",["ү"]="u",["Ф"]="f",["ф"]="f",["Х"]="h",["х"]="h",["Һ"]="h",["һ"]="h",["Ц"]="ts",["ц"]="ts",
        ["Ч"]="ch",["ч"]="ch",["Ш"]="sh",["ш"]="sh",["Щ"]="sh",["щ"]="sh",["Ъ"]="",["ъ"]="",["Ы"]="u",["ы"]="u",
        ["Ь"]="",["ь"]="",["Э"]="e",["э"]="e",["Ю"]="yu",["ю"]="yu",["Я"]="ya",["я"]="ya"
    }
    local w = u8(word, tM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, { "ts","TS","ch","CH","sh","SH","zh","Z","ng","N","kh","H","gh","G","yu","YUU","ya","YA","yo","YO","ye","YE","q","K" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="W",w="W",y="Y",z="Z"}), "tat")
end

-- 141. TOK PISIN
function tpiToJpn(word)
    local w = word:gsub("[^%a']", ""):gsub("'", ""):lower(); if w == "" then return {} end
    w = rep(w, { "ng","N","sh","SH","ch","CH","ai","AI","au","AO","oi","OI","j","J","y","Y","w","W","v","B","c","K","q","K","x","KS" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "tpi")
end

-- 142. BISLAMA
function bisToJpn(word)
    local w = word:gsub("[^%a']", ""):gsub("'", ""):lower(); if w == "" then return {} end
    w = rep(w, { "ng","N","sh","SH","ch","CH","ae","AI","ai","AI","ao","AO","au","AO","oe","OI","oi","OI","j","J","y","Y","w","W","v","B","c","K","q","K","x","KS" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "bis")
end

-- 143. HILIGAYNON / ILONGGO
function hilToJpn(word)
    local w = word:gsub("[^%a']", ""):gsub("'", ""):lower(); if w == "" then return {} end
    local irr = { ng={"n a N\\"}, mga={"m a","N a"} }
    if irr[w] then return irr[w] end
    w = rep(w, {
        "ngg","NG","ng","N","ny","NY","ts","TS","ty","CH","sy","SH","dy","J",
        "ai","AI","ay","AI","aw","AO","ao","AO","oy","OI","oi","OI","iw","IU",
        "c([ei])","S%1","c","K","qu","K","q","K","v","B","f","P","z","S","x","KS","j","J","y","Y"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W"}), "hil")
end

-- 144. CHUUKESE (FOOSUN CHUUK)
function chkToJpn(word)
    local cM = {
        ["Á"]="e",["á"]="e",["É"]="u",["é"]="u",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",
        ["Pw"]="p",["pw"]="p",["Mw"]="m",["mw"]="m",["Ng"]="ng",["ng"]="ng"
    }
    local w = u8(word, cM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, { "ng","N","ch","CH","sh","SH","pw","P","mw","M","y","Y","w","W","r","R","c","CH","v","B","q","K","x","KS" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",s="S",t="T",z="Z"}), "chk")
end

-- 145. KYRGYZ (КЫРГЫЗЧА - CYRILLIC + ROMANIZED)
function kirToJpn(word)
    local kM = {
        ["А"]="a",["а"]="a",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",["Г"]="g",["г"]="g",["Д"]="d",["д"]="d",
        ["Е"]="ye",["е"]="ye",["Ё"]="yo",["ё"]="yo",["Ж"]="j",["ж"]="j",["З"]="z",["з"]="z",["И"]="i",["и"]="i",
        ["Й"]="y",["й"]="y",["К"]="k",["к"]="k",["Л"]="l",["л"]="l",["М"]="m",["м"]="m",["Н"]="n",["н"]="n",
        ["Ң"]="ng",["ң"]="ng",["О"]="o",["о"]="o",["Ө"]="o",["ө"]="o",["П"]="p",["п"]="p",["Р"]="r",["р"]="r",
        ["С"]="s",["с"]="s",["Т"]="t",["т"]="t",["У"]="u",["у"]="u",["Ү"]="u",["ү"]="u",["Ф"]="f",["ф"]="f",
        ["Х"]="h",["х"]="h",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",["Ш"]="sh",["ш"]="sh",["Щ"]="sh",["щ"]="sh",
        ["Ъ"]="",["ъ"]="",["Ы"]="u",["ы"]="u",["Ь"]="",["ь"]="",["Э"]="e",["э"]="e",["Ю"]="yu",["ю"]="yu",["Я"]="ya",["я"]="ya"
    }
    local w = u8(word, kM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, { "ts","TS","ch","CH","sh","SH","zh","Z","ng","N","kh","H","yu","YUU","ya","YA","yo","YO","ye","YE","q","K" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",y="Y",z="Z"}), "kir")
end
-- 146. XHOSA (ISIXHOSA)
function xhoToJpn(word)
    local w = word:gsub("[^%a']", ""):gsub("'", ""):lower(); if w == "" then return {} end
    w = rep(w, {
        "tsh","CH","sh","SH","th","T","ph","P","kh","K","bh","B","dl","Z","hl","S","kl","K",
        "ng","N","ny","NY","^m([bcdfghjklmnpqrstvwxyz])","MU%1","^n([bcdfgjklmpqrstvwxz])","NU%1",
        "c","K","q","K","x","K"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="Y",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",z="Z"}), "xho")
end

-- 147. SESOTHO
function sotToJpn(word)
    local w = word:gsub("[^%a']", ""):gsub("'", ""):lower(); if w == "" then return {} end
    w = rep(w, {
        "tsh","CH","sh","SH","th","T","ph","P","kh","K","hl","S","tl","TR","ny","NY","ng","N",
        "j","J","y","Y","w","W","v","B","c","K","q","K","x","K"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "sot")
end

-- 148. CHICHEWA / NYANJA
function nyaToJpn(word)
    local w = word:gsub("[^%a']", ""):gsub("'", ""):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","CH","sh","SH","th","T","ph","P","kh","K","ny","NY","ng","N","dz","DZ","ts","TS",
        "j","J","y","Y","w","W","v","B","c","CH","q","K","x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "nya")
end

-- 149. AKAN / TWI
function akaToJpn(word)
    local aM = { ["Ɛ"]="e",["ɛ"]="e",["Ɔ"]="o",["ɔ"]="o" }
    local w = u8(word, aM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ky","CH","gy","J","hy","SH","tw","CHW","dw","JW","kw","KW","gw","GW","ny","NY","ng","N",
        "y","Y","w","W","j","J","v","B","c","CH","q","K","x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "aka")
end

-- 150. PASHTO (پښتو - PERSO-ARABIC + ROMANIZED)
function pusToJpn(word)
    local pM = {
        ["ا"]="a",["آ"]="aa",["ب"]="b",["پ"]="p",["ت"]="t",["ټ"]="t",["ث"]="s",["ج"]="j",["چ"]="ch",["ځ"]="dz",["څ"]="ts",
        ["ح"]="h",["خ"]="kh",["د"]="d",["ډ"]="d",["ذ"]="z",["ر"]="r",["ړ"]="r",["ز"]="z",["ژ"]="zh",["ږ"]="zh",
        ["س"]="s",["ش"]="sh",["ښ"]="sh",["ص"]="s",["ض"]="z",["ط"]="t",["ظ"]="z",["ع"]="a",["غ"]="gh",["ف"]="f",
        ["ق"]="k",["ک"]="k",["ګ"]="g",["گ"]="g",["ل"]="l",["م"]="m",["ن"]="n",["ڼ"]="n",["و"]="o",["ه"]="a",
        ["ۀ"]="a",["ی"]="i",["ې"]="e",["ۍ"]="ai",["ئ"]="ai",["َ"]="a",["ِ"]="i",["ُ"]="u",["ّ"]=""
    }
    local w = u8(word, pM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","CH","sh","SH","zh","Z","ts","TS","dz","DZ","kh","H","gh","G",
        "aa","AA","ee","II","ii","II","oo","UU","uu","UU","ai","AI","au","AO","q","K","c","K"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",y="Y",z="Z"}), "pus")
end

-- 151. YUCATEC MAYA (MAYA T'AAN)
function yuaToJpn(word)
    local yM = {
        ["Á"]="aa",["á"]="aa",["É"]="ee",["é"]="ee",["Í"]="ii",["í"]="ii",["Ó"]="oo",["ó"]="oo",["Ú"]="uu",["ú"]="uu",
        ["À"]="a",["à"]="a",["È"]="e",["è"]="e",["Ì"]="i",["ì"]="i",["Ò"]="o",["ò"]="o",["Ù"]="u",["ù"]="u",["ʼ"]="",["'"]=""
    }
    local w = u8(word, yM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","CH", "ts","TS", "tz","TS", "sh","SH", "x","SH", "aa","AA", "ee","EE", "ii","II", "oo","OO", "uu","UU",
        "y","Y", "w","W", "j","H", "c","K", "q","K", "v","B", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "yua")
end

-- 152. K'ICHE' (Q'EQCHI' / K'ICHE' MAYAN)
function qucToJpn(word)
    local qM = {
        ["Ä"]="u",["ä"]="u",["Ë"]="e",["ë"]="e",["Ï"]="i",["ï"]="i",["Ö"]="o",["ö"]="o",["Ü"]="u",["ü"]="u",["ʼ"]="",["'"]=""
    }
    local w = u8(word, qM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ch","CH", "tz","TS", "ts","TS", "x","SH", "j","H", "q","K", "y","Y", "w","W", "c","K", "v","B", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "quc")
end

-- 153. MIXTEC (TU'UN SAVI)
function mixToJpn(word)
    local mM = {
        ["Á"]="a",["á"]="a",["À"]="a",["à"]="a",["Ā"]="a",["ā"]="a",["É"]="e",["é"]="e",["È"]="e",["è"]="e",["Ē"]="e",["ē"]="e",
        ["Í"]="i",["í"]="i",["Ì"]="i",["ì"]="i",["Ī"]="i",["ī"]="i",["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ō"]="o",["ō"]="o",
        ["Ú"]="u",["ú"]="u",["Ù"]="u",["ù"]="u",["Ū"]="u",["ū"]="u",["Ɨ"]="u",["ɨ"]="u",["Ñ"]="NY",["ñ"]="NY",["ʼ"]="",["'"]=""
    }
    local w = u8(word, mM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "nd","ND", "nt","NT", "ng","NG", "nk","NK", "mb","MB", "mp","MP", "ch","CH", "sh","SH", "x","SH",
        "ku","KW", "qu([ei])","K%1", "gu([ei])","G%1", "j","H", "y","Y", "w","W", "v","B", "c","K", "z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "mix")
end

-- 154. ZAPOTEC (DIIDXAZÁ)
function zapToJpn(word)
    local zM = {
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",["Ñ"]="NY",["ñ"]="NY",["ʼ"]="",["'"]=""
    }
    local w = u8(word, zM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "dx","J", "xh","SH", "ch","CH", "zh","Z", "qu([ei])","K%1", "gu([ei])","G%1",
        "x","SH", "j","H", "y","Y", "w","W", "v","B", "c","K", "z","Z"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "zap")
end

-- 155. TUPI / NHEENGATU (ÑE'ENGATÚ)
function tpnToJpn(word)
    local tM = {
        ["Ã"]="an",["ã"]="an",["Ẽ"]="en",["ẽ"]="en",["Ĩ"]="in",["ĩ"]="in",["Õ"]="on",["õ"]="on",["Ũ"]="un",["ũ"]="un",
        ["Ỹ"]="un",["ỹ"]="un",["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",
        ["Ý"]="u",["ý"]="u",["Ñ"]="NY",["ñ"]="NY",["ʼ"]="",["'"]=""
    }
    local w = u8(word, tM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "nh","NY", "mb","MB", "nd","ND", "ng","NG", "nt","NT", "ch","SH", "x","SH", "y","U", "j","Y", "v","B", "c","K", "qu","K"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), "tpn")
end

-- 156. PAPIAMENTO (PAPIAMENTU)
function papToJpn(word)
    local pM = {
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["È"]="e",["è"]="e",["Í"]="i",["í"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ú"]="u",["ú"]="u",["Ü"]="u",["ü"]="u",["Ñ"]="NY",["ñ"]="NY"
    }
    local w = u8(word, pM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "sh","SH", "ch","CH", "dj","J", "zj","Z", "ng","N", "qu","K", "c([ei])","S%1", "c","K",
        "j","Y", "v","B", "w","W", "y","Y", "z","Z", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "pap")
end

-- 157. SRANAN TONGO
function srnToJpn(word)
    local w = word:gsub("[^%a']", ""):gsub("'", ""):lower(); if w == "" then return {} end
    w = rep(w, {
        "ty","CH", "dy","J", "ny","NY", "sy","SH", "ng","N", "ai","AI", "au","AO", "ei","EI", "oi","OI", "ou","AO",
        "j","Y", "y","Y", "w","W", "v","B", "c","K", "q","K", "x","KS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "srn")
end

-- 158. BLACKFOOT (SIKSIKÁ)
function blaToJpn(word)
    local bM = { ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",["ʼ"]="",["'"]="" }
    local w = u8(word, bM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ks","KS", "ts","TS", "ht","T", "hk","K", "hp","P", "hs","S",
        "aa","AA", "ii","II", "oo","OO", "ai","AI", "ao","AO", "oi","OI", "y","Y", "w","W", "h","H"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",k="K",m="M",n="N",p="P",s="S",t="T"}), "bla")
end

-- 159. CHEYENNE (TSĖHÉSENĖSTSESTŌTSE)
function chyToJpn(word)
    local cM = {
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Ó"]="o",["ó"]="o",["Ė"]="e",["ė"]="e",
        ["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ō"]="oo",["ō"]="oo",["Š"]="sh",["š"]="sh",["ʼ"]="",["'"]=""
    }
    local w = u8(word, cM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, { "ts","TS", "sh","SH", "v","B", "x","H", "h","H", "y","Y", "w","W" })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",k="K",m="M",n="N",p="P",s="S",t="T"}), "chy")
end

-- 160. LUSHOOTSEED (DXʷLƏŠUCID)
function lutToJpn(word)
    local lM = {
        ["Ə"]="u",["ə"]="u",["Š"]="sh",["š"]="sh",["Č"]="ch",["č"]="ch",["ƛ"]="tr",["Ł"]="s",["ł"]="s",
        ["X̌"]="h",["x̌"]="h",["Q"]="k",["q"]="k",["ʔ"]="",["ʼ"]="",["'"]=""
    }
    local w = u8(word, lM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "dxw","J", "txw","CH", "kw","KW", "gw","GW", "qw","KW", "xw","H",
        "ch","CH", "sh","SH", "ts","TS", "dz","DZ", "tl","TR", "dl","DR",
        "y","Y", "w","W", "j","J", "x","H", "q","K", "c","TS"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",p="P",s="S",t="T"}), "lut")
end

-- 161. TLINGIT (LINGÍT)
function tliToJpn(word)
    local tM = {
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ú"]="u",["ú"]="u",
        ["À"]="a",["à"]="a",["È"]="e",["è"]="e",["Ì"]="i",["ì"]="i",["Ù"]="u",["ù"]="u",
        ["Ł"]="s",["ł"]="s",["X̌"]="h",["x̌"]="h",["ʼ"]="",["'"]=""
    }
    local w = u8(word, tM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "tl","TR", "dl","DR", "ts","TS", "dz","DZ", "ch","CH", "sh","SH",
        "kw","KW", "gw","GW", "qw","KW", "xw","H", "gh","G", "kh","H",
        "aa","AA", "ee","EE", "ii","II", "uu","UU", "y","Y", "w","W", "j","J", "q","K", "x","H"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",d="D",g="G",h="H",k="K",l="R",n="N",s="S",t="T"}), "tli")
end

-- 162. YUPIK (YUGTUN)
function esuToJpn(word)
    local yM = { ["Ł"]="s",["ł"]="s",["Ń"]="n",["ń"]="n",["Ḿ"]="m",["ḿ"]="m",["Ŋ"]="ng",["ŋ"]="ng",["ʼ"]="",["'"]="" }
    local w = u8(word, yM, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "ng","N", "ll","S", "rr","H", "vv","F", "gg","H", "gh","G", "ch","CH", "sh","SH",
        "aa","AA", "ii","II", "uu","UU", "ai","AI", "au","AO", "ia","YA", "ua","WA",
        "y","Y", "w","W", "v","B", "q","K", "r","R", "c","CH", "x","H"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",s="S",t="T"}), "esu")
end
-- 163 & 164. ASTURIAN & ARAGONESE
function iberoMinToJpn(word, isArg)
    local m = {["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",["Ü"]="u",["ü"]="u",["Ñ"]="NY",["ñ"]="NY",["Ḥ"]="h",["ḥ"]="h",["Ḷ"]="ly",["ḷ"]="ly"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"qu([ei])","K%1","gu([ei])","G%1","c([ei])","TH%1","z","TH","ch","CH","ll","LY","ny","NY","x","SH","h","","j","H","v","B","c","K","q","K","y","Y","w","W"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), isArg and "arg" or "ast")
end
function astToJpn(w) return iberoMinToJpn(w, false) end
function argToJpn(w) return iberoMinToJpn(w, true) end

-- 165, 166, 167 & 168. NEAPOLITAN, LOMBARD, PIEDMONTESE & FRIULIAN
function italoMinToJpn(word, md)
    local m = {["À"]="a",["à"]="a",["Â"]="a",["â"]="a",["È"]="e",["è"]="e",["É"]="e",["é"]="e",["Ê"]="e",["ê"]="e",["Ë"]="u",["ë"]="u",["Ì"]="i",["ì"]="i",["Î"]="i",["î"]="i",["Ò"]="o",["ò"]="o",["Ó"]="o",["ó"]="o",["Ô"]="o",["ô"]="o",["Ö"]="o",["ö"]="o",["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u",["Ü"]="u",["ü"]="u",["Ç"]="ch",["ç"]="ch"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"gli([aeou])","LY%1","gli","LYi","gn","NY","gl","LY","cj","CH","gj","J","sc([ei])","SH%1","ch","K","gh","G","qu","KW","c([ei])","CH%1","g([ei])","J%1","c$","CH","g$","J","eu","E","ou","UU","zz","TS","z","DZ","h","","c","K","q","K","v","B","j","Y","w","W","y","I"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), md)
end
function napToJpn(w) return italoMinToJpn(w, "nap") end
function lmoToJpn(w) return italoMinToJpn(w, "lmo") end
function pmsToJpn(w) return italoMinToJpn(w, "pms") end
function furToJpn(w) return italoMinToJpn(w, "fur") end

-- 169. ROMANSH
function rohToJpn(word)
    local m = {["À"]="a",["à"]="a",["Á"]="a",["á"]="a",["È"]="e",["è"]="e",["É"]="e",["é"]="e",["Ì"]="i",["ì"]="i",["Í"]="i",["í"]="i",["Ò"]="o",["ò"]="o",["Ó"]="o",["ó"]="o",["Ö"]="o",["ö"]="o",["Ù"]="u",["ù"]="u",["Ú"]="u",["ú"]="u",["Ü"]="u",["ü"]="u"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"tsch","CH","sch","SH","tg","CH","gn","NY","gl","LY","qu","KW","ch","K","gh","G","c([ei])","TS%1","g([ei])","J%1","c","K","j","Y","v","B","w","B","z","TS","x","KS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "roh")
end

-- 170. MANX
function glvToJpn(word)
    local w = u8(word, {["Ç"]="ch",["ç"]="ch",["ʼ"]="",["'"]=""}, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ch","CH","sh","SH","gh","H","th","T","dh","D","qu","KW","ng","N","ny","NY","ee","II","oo","UU","aa","AA","ai","AI","ei","EI","oi","OI","c","K","j","J","v","B","y","Y","w","W","z","S","x","KS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "glv")
end

-- 171. FRISIAN
function fryToJpn(word)
    local m = {["Â"]="aa",["â"]="aa",["Ê"]="ee",["ê"]="ee",["Î"]="ii",["î"]="ii",["Ô"]="oo",["ô"]="oo",["Û"]="uu",["û"]="uu",["Ú"]="uu",["ú"]="uu"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"sch","SK","ch","H","sj","SH","tj","CH","ng","N","nk","NK","ei","AI","ij","AI","au","AO","ou","AO","eu","E","oe","UU","ie","II","aa","AA","ee","EE","oo","OO","uu","UU","qu","KV","q","K","c([ei])","S%1","c","K","j","Y","v","F","w","B","x","KS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="I",b="B",d="D",f="F",g="H",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "fry")
end

-- 172 & 173. SILESIAN & KASHUBIAN
function lechToJpn(word, md)
    local m = {["Ą"]="on",["ą"]="on",["Ã"]="an",["ã"]="an",["Ć"]="ch",["ć"]="ch",["É"]="ee",["é"]="ee",["Ę"]="en",["ę"]="en",["Ë"]="u",["ë"]="u",["Ł"]="w",["ł"]="w",["Ń"]="ny",["ń"]="ny",["Ò"]="wo",["ò"]="wo",["Ó"]="u",["ó"]="u",["Ô"]="o",["ô"]="o",["Õ"]="on",["õ"]="on",["Ś"]="sh",["ś"]="sh",["Ù"]="wu",["ù"]="wu",["Ů"]="o",["ů"]="o",["Ź"]="zh",["ź"]="zh",["Ż"]="zh",["ż"]="zh"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"szcz","SHCH","dz([i])","J%1","dż","J","dź","J","dz","DZ","cz","CH","sz","SH","rz","Z","ch","H","ci","CHi","si","SHi","zi","Zi","ni","NYi","c([aeou])","TS%1","c","TS","j","Y","w","B","y","I","q","K","x","KS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), md)
end
function szlToJpn(w) return lechToJpn(w, "szl") end
function csbToJpn(w) return lechToJpn(w, "csb") end

-- 174. RUSYN
function rueToJpn(word)
    local m = {["А"]="a",["а"]="a",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",["Г"]="h",["г"]="h",["Ґ"]="g",["ґ"]="g",["Д"]="d",["д"]="d",["Е"]="e",["е"]="e",["Є"]="ye",["є"]="ye",["Ё"]="yo",["ё"]="yo",["Ж"]="zh",["ж"]="zh",["З"]="z",["з"]="z",["И"]="u",["и"]="u",["І"]="i",["і"]="i",["Ї"]="yi",["ї"]="yi",["Й"]="y",["й"]="y",["К"]="k",["к"]="k",["Л"]="l",["л"]="l",["М"]="m",["м"]="m",["Н"]="n",["н"]="n",["О"]="o",["о"]="o",["П"]="p",["п"]="p",["Р"]="r",["р"]="r",["С"]="s",["с"]="s",["Т"]="t",["т"]="t",["У"]="u",["у"]="u",["Ф"]="f",["ф"]="f",["Х"]="kh",["х"]="kh",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",["Ш"]="sh",["ш"]="sh",["Щ"]="shch",["щ"]="shch",["Ъ"]="",["ъ"]="",["Ы"]="u",["ы"]="u",["Ь"]="",["ь"]="",["Ю"]="yu",["ю"]="yu",["Я"]="ya",["я"]="ya"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"shch","SHCH","ts","TS","ch","CH","sh","SH","zh","Z","kh","H","yu","YUU","ya","YA","yo","YO","ye","YE","yi","YI","v","B","y","Y","j","Y"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "rue")
end

-- 175. KARELIAN
function krlToJpn(word)
    local m = {["Ä"]="a",["ä"]="a",["Ö"]="o",["ö"]="o",["Ü"]="u",["ü"]="u",["Č"]="ch",["č"]="ch",["Š"]="sh",["š"]="sh",["Ž"]="zh",["ž"]="zh",["ʼ"]="",["'"]=""}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ch","CH","sh","SH","zh","Z","ng","N","nk","NK","aa","AA","ee","EE","ii","II","oo","OO","uu","UU","ie","YE","uo","WO","yo","YO","ai","AI","ei","EI","oi","OI","ui","UI","au","AO","eu","EO","ou","OU","j","Y","v","B","w","B","c","TS","z","TS","q","K","x","KS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",y="I",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "krl")
end
-- 176 & 177. BHOJPURI & MAITHILI (DEVANAGARI + ROMANIZED)
function bihariToJpn(word, md)
    local m = {
        ["अ"]="a",["आ"]="aa",["इ"]="i",["ई"]="ii",["उ"]="u",["ऊ"]="uu",["ऋ"]="ri",["ए"]="e",["ऐ"]="ai",["ओ"]="o",["औ"]="au",
        ["क"]="ka",["ख"]="kha",["ग"]="ga",["घ"]="gha",["ङ"]="nga",["च"]="cha",["छ"]="chha",["ज"]="ja",["झ"]="jha",["ञ"]="nya",
        ["ट"]="ta",["ठ"]="tha",["ड"]="da",["ढ"]="dha",["ण"]="na",["त"]="ta",["थ"]="tha",["द"]="da",["ध"]="dha",["न"]="na",
        ["प"]="pa",["फ"]="pha",["ब"]="ba",["भ"]="bha",["म"]="ma",["य"]="ya",["र"]="ra",["ल"]="la",["व"]="ba",["श"]="sa",
        ["ष"]="sa",["स"]="sa",["ह"]="ha",["ा"]="A",["ि"]="I",["ी"]="II",["ु"]="U",["ू"]="UU",["े"]="E",["ै"]="AI",
        ["ो"]="O",["ौ"]="AO",["्"]="*",["ं"]="n",["ँ"]="n",["ः"]="h"
    }
    local w = u8(word, m, "%a"):gsub("a([AIUEO*]+)", "%1"):gsub("%*", ""):lower(); if w == "" then return {} end
    w = rep(w, {"chh","CH","ch","CH","sh","SH","kh","K","gh","G","jh","J","th","T","dh","D","ph","P","bh","B","ng","N","ny","NY","aa","AA","ee","II","ii","II","oo","UU","uu","UU","ai","AI","au","AO","v","B","q","K","c","CH","x","KS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="B",y="Y",z="Z"}), md)
end
function bhoToJpn(w) return bihariToJpn(w, "bho") end
function maiToJpn(w) return bihariToJpn(w, "mai") end

-- 178. SANTALI (OL CHIKI SCRIPT + ROMANIZED)
function satToJpn(word)
    local m = {
        ["ᱚ"]="o",["ᱛ"]="t",["ᱜ"]="g",["ᱝ"]="ng",["ᱞ"]="l",["ᱟ"]="a",["ᱠ"]="k",["ᱡ"]="j",["ᱢ"]="m",["ᱣ"]="w",
        ["ᱤ"]="i",["ᱥ"]="s",["ᱦ"]="h",["ᱧ"]="ny",["ᱨ"]="r",["ᱩ"]="u",["ᱪ"]="ch",["ᱫ"]="d",["ᱬ"]="n",["ᱭ"]="y",
        ["ᱮ"]="e",["ᱯ"]="p",["ᱰ"]="d",["ᱱ"]="n",["ᱲ"]="r",["ᱳ"]="o",["ᱴ"]="t",["ᱵ"]="b",["ᱶ"]="w",["ᱷ"]="h",["ᱸ"]="n",["ᱹ"]=""
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ch","CH","sh","SH","ng","N","ny","NY","j","J","y","Y","w","W","v","B","c","CH","q","K","x","KS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "sat")
end

-- 179. DZONGKHA (TIBETAN SCRIPT + ROMANIZED)
function dzoToJpn(word)
    local m = {
        ["ཀ"]="ka",["ཁ"]="kha",["ག"]="ga",["ང"]="nga",["ཅ"]="cha",["ཆ"]="chha",["ཇ"]="ja",["ཉ"]="nya",["ཏ"]="ta",["ཐ"]="tha",
        ["ད"]="da",["ན"]="na",["པ"]="pa",["ཕ"]="pha",["བ"]="ba",["མ"]="ma",["ཙ"]="tsa",["ཚ"]="tsha",["ཛ"]="dza",["ཝ"]="wa",
        ["ཞ"]="zha",["ཟ"]="za",["འ"]="a",["ཡ"]="ya",["ར"]="ra",["ལ"]="la",["ཤ"]="sha",["ས"]="sa",["ཧ"]="ha",["ཨ"]="a",
        ["ི"]="I",["ུ"]="U",["ེ"]="E",["ོ"]="O",["་"]=" ",["།"]=""
    }
    local w = u8(word, m, "%a"):gsub("a([IUEO]+)", "%1"):lower(); if w == "" then return {} end
    w = rep(w, {"tsh","TS","ts","TS","dz","DZ","chh","CH","ch","CH","sh","SH","zh","Z","kh","K","th","T","ph","P","ng","N","ny","NY","c","K","q","K"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",v="B",w="W",y="Y",z="Z"}), "dzo")
end

-- 180. SHAN (လိၵ်ႈတႆး - SHAN SCRIPT + ROMANIZED)
function shnToJpn(word)
    local m = {
        ["ၵ"]="k",["ၶ"]="kh",["င"]="ng",["ၸ"]="ts",["သ"]="s",["ၺ"]="ny",["တ"]="t",["ထ"]="th",["ၼ"]="n",
        ["ป"]="p",["ပ"]="p",["ၽ"]="ph",["ၾ"]="f",["မ"]="m",["ယ"]="y",["ရ"]="r",["လ"]="l",["ဝ"]="w",["ႁ"]="h",["ဢ"]="a",
        ["ႃ"]="aa",["ၢ"]="aa",["ိ"]="i",["ီ"]="ii",["ึ"]="ue",["ื"]="ue",["ု"]="u",["ူ"]="uu",["ေ"]="e",["ႄ"]="ae",["ေႃ"]="o",["ို"]="oe",["ႆ"]="ai",["ဝ်"]="ao"
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"kh","K","ph","P","th","T","ts","TS","ch","CH","sh","SH","ng","N","ny","NY","ue","M","oe","O","ae","E","aa","AA","ii","II","uu","UU","ai","AI","ao","AO","v","W","c","TS","q","K"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y",z="Z"}), "shn")
end

-- 181. S'GAW KAREN (ကညီကျိာ် - KAREN SCRIPT + ROMANIZED)
function kswToJpn(word)
    local m = {
        ["က"]="ka",["ခ"]="kha",["ဂ"]="ga",["ဃ"]="gha",["င"]="nga",["စ"]="sa",["ဆ"]="hsa",["ၡ"]="sha",["ည"]="nya",
        ["တ"]="ta",["ထ"]="tha",["ဒ"]="da",["န"]="na",["ပ"]="pa",["ဖ"]="pha",["ဘ"]="ba",["မ"]="ma",["ယ"]="ya",
        ["ရ"]="ra",["လ"]="la",["ဝ"]="wa",["သ"]="tha",["ဟ"]="ha",["အ"]="a",["ဧ"]="e",
        ["ျ"]="Y",["ြ"]="R",["ွ"]="W",["ၠ"]="L",["ါ"]="A",["ံ"]="I",["ၢ"]="U",["ု"]="U",["ူ"]="UU",["့"]="E",["ဲ"]="AI",["ိ"]="O",["ီ"]="AO",["်"]="*"
    }
    local w = u8(word, m, "%a"):gsub("a([YRWLAUIEO*]+)", "%1"):gsub("%*", ""):lower(); if w == "" then return {} end
    w = rep(w, {"sh","SH","ch","CH","kh","K","gh","G","th","T","ph","P","hs","S","ng","N","ny","NY","aa","AA","ee","EE","ii","II","oo","OO","uu","UU","ai","AI","ao","AO","v","B","c","S","q","K"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",j="J",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",y="Y",z="Z"}), "ksw")
end

-- 182 & 183. ACEHNESE & MINANGKABAU
function sumatraToJpn(word, md)
    local m = {["É"]="e",["é"]="e",["È"]="e",["è"]="e",["Ë"]="u",["ë"]="u",["Ö"]="o",["ö"]="o",["Ô"]="o",["ô"]="o",["Û"]="u",["û"]="u"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ngg","NG","ng","N","ny","NY","sy","SH","kh","H","eu","U","ai","AI","au","AO","oi","OI","c","CH","j","J","y","Y","v","B","q","K","x","KS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), md)
end
function aceToJpn(w) return sumatraToJpn(w, "ace") end
function minToJpn(w) return sumatraToJpn(w, "min") end

-- 184. BUGINESE (LONTARA SCRIPT + ROMANIZED)
function bugToJpn(word)
    local m = {
        ["ᨀ"]="ka",["ᨁ"]="ga",["ᨂ"]="nga",["ᨃ"]="ngka",["ᨄ"]="pa",["ᨅ"]="ba",["ᨆ"]="ma",["ᨇ"]="mpa",
        ["ᨈ"]="ta",["ᨉ"]="da",["ᨊ"]="na",["ᨋ"]="nra",["ᨌ"]="ca",["ᨍ"]="ja",["ᨎ"]="nya",["ᨏ"]="nca",
        ["ᨐ"]="ya",["ᨑ"]="ra",["ᨒ"]="la",["ᨓ"]="wa",["ᨔ"]="sa",["ᨕ"]="a",["ᨖ"]="ha",
        ["ᨗ"]="I",["ᨘ"]="U",["ᨙ"]="E",["ᨚ"]="O",["ᨛ"]="U"
    }
    local w = u8(word, m, "%a"):gsub("a([IUEO]+)", "%1"):lower(); if w == "" then return {} end
    w = rep(w, {"ngk","NG","ng","N","ny","NY","nc","CH","nr","NR","mp","MP","c","CH","j","J","y","Y","v","B","q","K","x","KS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), "bug")
end

-- 185, 186 & 187. KAPAMPANGAN, PANGASINAN & BIKOL
function phLuzToJpn(word, md)
    local m = {["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Ë"]="u",["ë"]="u",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ngg","NG","ng","N","ny","NY","ts","TS","ty","CH","sy","SH","dy","J","ai","AI","ay","AI","aw","AO","ao","AO","oy","OI","oi","OI","c([ei])","S%1","c","K","qu","K","q","K","v","B","f","P","z","S","x","KS","j","J","y","Y"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W"}), md)
end
function pamToJpn(w) return phLuzToJpn(w, "pam") end
function pagToJpn(w) return phLuzToJpn(w, "pag") end
function bikToJpn(w) return phLuzToJpn(w, "bik") end

-- 188. TETUM
function tetToJpn(word)
    local m = {["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",["Ñ"]="NY",["ñ"]="NY",["ʼ"]="",["'"]=""}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"nh","NY","lh","LY","ch","CH","sh","SH","ai","AI","au","AO","ei","EI","oi","OI","ou","OU","j","Z","v","B","c","K","qu","K","q","K","y","Y","w","W","x","SH"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "tet")
end

-- 189. MARSHALLESE
function mahToJpn(word)
    local m = {["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",["Ō"]="oo",["ō"]="oo",["Ū"]="uu",["ū"]="uu",["Ļ"]="l",["ļ"]="l",["M̧"]="m",["m̧"]="m",["Ņ"]="n",["ņ"]="n",["N̄"]="ng",["n̄"]="ng",["O̧"]="o",["o̧"]="o",["Ŗ"]="r",["ŗ"]="r"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ng","N","bw","B","mw","M","kw","KW","aa","AA","ee","EE","ii","II","oo","OO","uu","UU","j","CH","y","Y","w","W","v","B","c","CH","q","K","x","KS","z","S"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), "mah")
end
-- 190. CHECHEN (НОХЧИЙН МОТТ - CYRILLIC + LATIN)
function cheToJpn(word)
    local m = {
        ["А"]="a",["а"]="a",["Ә"]="e",["ә"]="e",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",["Г"]="g",["г"]="g",
        ["Д"]="d",["д"]="d",["Е"]="ye",["е"]="ye",["Ё"]="yo",["ё"]="yo",["Ж"]="zh",["ж"]="zh",["З"]="z",["з"]="z",
        ["И"]="i",["и"]="i",["Й"]="y",["й"]="y",["К"]="k",["к"]="k",["Л"]="l",["л"]="l",["М"]="m",["м"]="m",
        ["Н"]="n",["н"]="n",["О"]="o",["о"]="o",["Ө"]="o",["ө"]="o",["П"]="p",["п"]="p",["Р"]="r",["р"]="r",
        ["С"]="s",["с"]="s",["Т"]="t",["т"]="t",["У"]="u",["у"]="u",["Ү"]="u",["ү"]="u",["Ф"]="f",["ф"]="f",
        ["Х"]="kh",["х"]="kh",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",["Ш"]="sh",["ш"]="sh",["Щ"]="sh",["щ"]="sh",
        ["Ъ"]="",["ъ"]="",["Ы"]="u",["ы"]="u",["Ь"]="",["ь"]="",["Э"]="e",["э"]="e",["Ю"]="yu",["ю"]="yu",["Я"]="ya",["я"]="ya",["Ӏ"]=""
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ts","TS","ch","CH","sh","SH","zh","Z","kh","H","gh","G","yu","YUU","ya","YA","yo","YO","ye","YE","q","K","v","B","y","Y","j","J"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), "che")
end

-- 191, 192 & 193. BASHKIR, CHUVASH & SAKHA / YAKUT (CYRILLIC + ROMANIZED)
function turkCaucToJpn(word, md)
    local m = {
        ["А"]="a",["а"]="a",["Ә"]="e",["ә"]="e",["Ӑ"]="a",["ӑ"]="a",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",
        ["Г"]="g",["г"]="g",["Ғ"]="gh",["ғ"]="gh",["Ҕ"]="gh",["ҕ"]="gh",["Д"]="d",["д"]="d",["Е"]="ye",["е"]="ye",
        ["Ё"]="yo",["ё"]="yo",["Ӗ"]="e",["ӗ"]="e",["Ж"]="zh",["ж"]="zh",["З"]="z",["з"]="z",["Ҙ"]="z",["ҙ"]="z",
        ["И"]="i",["и"]="i",["Й"]="y",["й"]="y",["К"]="k",["к"]="k",["Ҡ"]="k",["ҡ"]="k",["Л"]="l",["л"]="l",
        ["М"]="m",["м"]="m",["Н"]="n",["н"]="n",["Ң"]="ng",["ң"]="ng",["Ҥ"]="ng",["ҥ"]="ng",["О"]="o",["о"]="o",
        ["Ө"]="o",["ө"]="o",["П"]="p",["п"]="p",["Р"]="r",["р"]="r",["С"]="s",["с"]="s",["Ҫ"]="s",["ҫ"]="s",
        ["Т"]="t",["т"]="t",["У"]="u",["у"]="u",["Ү"]="u",["ү"]="u",["Ӳ"]="u",["ӳ"]="u",["Ф"]="f",["ф"]="f",
        ["Х"]="h",["х"]="h",["Һ"]="h",["һ"]="h",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",["Ш"]="sh",["ш"]="sh",
        ["Щ"]="sh",["щ"]="sh",["Ъ"]="",["ъ"]="",["Ы"]="u",["ы"]="u",["Ь"]="",["ь"]="",["Э"]="e",["э"]="e",
        ["Ю"]="yu",["ю"]="yu",["Я"]="ya",["я"]="ya"
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ts","TS","ch","CH","sh","SH","zh","Z","ng","N","kh","H","gh","G","yu","YUU","ya","YA","yo","YO","ye","YE","q","K","v","B","y","Y","j","J"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W",z="Z"}), md)
end
function bakToJpn(w) return turkCaucToJpn(w, "bak") end
function chvToJpn(w) return turkCaucToJpn(w, "chv") end
function sahToJpn(w) return turkCaucToJpn(w, "sah") end

-- 194. KABYLE (TAQBAYLIT)
function kabToJpn(word)
    local m = {["Č"]="ch",["č"]="ch",["Ḍ"]="d",["ḍ"]="d",["Ɛ"]="a",["ɛ"]="a",["Ǧ"]="j",["ǧ"]="j",["Ɣ"]="gh",["ɣ"]="gh",["Ḥ"]="h",["ḥ"]="h",["Ṛ"]="r",["ṛ"]="r",["Ṣ"]="s",["ṣ"]="s",["Š"]="sh",["š"]="sh",["Ṭ"]="t",["ṭ"]="t",["Ẓ"]="z",["ẓ"]="z",["Ž"]="zh",["ž"]="zh"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"tch","CH","ch","CH","sh","SH","zh","Z","kh","H","gh","G","ts","TS","dz","DZ","j","Z","y","Y","w","W","q","K","x","H","c","CH","v","B"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), "kab")
end

-- 195, 196 & 197. EWE, FON & BAMBARA
function wAfrToJpn(word, md)
    local m = {["Ɛ"]="e",["ɛ"]="e",["Ɔ"]="o",["ɔ"]="o",["Ɖ"]="d",["ɖ"]="d",["Ƒ"]="f",["ƒ"]="f",["Ɣ"]="g",["ɣ"]="g",["Ɲ"]="NY",["ɲ"]="NY",["Ŋ"]="ng",["ŋ"]="ng",["Ʋ"]="w",["ʋ"]="w"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"gb","B","kp","P","ny","NY","ng","N","sh","SH","ch","CH","ts","TS","dz","DZ","j","J","y","Y","w","W","v","B","c","CH","q","K","x","H"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), md)
end
function eweToJpn(w) return wAfrToJpn(w, "ewe") end
function fonToJpn(w) return wAfrToJpn(w, "fon") end
function bamToJpn(w) return wAfrToJpn(w, "bam") end

-- 198, 199 & 200. LUGANDA, KIRUNDI & TSWANA
function bantu2ToJpn(word, md)
    local m = {["Ê"]="e",["ê"]="e",["Ô"]="o",["ô"]="o",["Š"]="sh",["š"]="sh",["Ŋ"]="ng",["ŋ"]="ng"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"nshy","SH","shy","SH","nsh","SH","sh","SH","nch","CH","tsh","CH","ch","CH","th","T","ph","P","kh","K","tlh","TR","tl","TR","ny","NY","ng","N","ts","TS","pf","PF","bv","B","jy","J","cy","CH","kg","K","j","J","v","B","y","Y","w","W","c","CH","q","K","x","KS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), md)
end
function lugToJpn(w) return bantu2ToJpn(w, "lug") end
function runToJpn(w) return bantu2ToJpn(w, "run") end
function tsnToJpn(w) return bantu2ToJpn(w, "tsn") end
-- ============================================================================
-- 35 NEW LANGUAGES EXPANSION PACK (216 - 250)
-- ============================================================================

-- 216 & 217. BRITISH & AUSTRALIAN ENGLISH (NON-RHOTIC + VOWEL SHIFTS)
function engVarToJpn(word, dia)
    local raw = word:lower():gsub("[^a-z']", "")
    if raw == "" then return {} end
    local w = raw
    if dia == "AU" then
        w = rep(w, { "ai","AI", "ay","AI", "a([bcdfghjklmnpqrstvwxyz])e$","AI%1" })
    end
    w = rep(w, {
        "([aeiou])r([bcdfghjklmnpqrstvwxyz])","%1%2",
        "ear$","IA", "eer$","IA", "air$","EA", "are$","EA", "oor$","OA", "ore$","OA",
        "([aeou])r$","%1", "ir$","A", "er$","A", "ur$","A"
    })
    return engToJpn(w)
end
function engUkToJpn(w) return engVarToJpn(w, "UK") end
function engAuToJpn(w) return engVarToJpn(w, "AU") end

-- 218. NORTH KOREAN (PYONGYANG / MUNHWAŎ - PRESERVES INITIAL R & N BEFORE I/Y)
function korKpToJpn(word)
    local w = word:gsub("[^%a]", ""):lower(); if w == "" then return {} end
    w = rep(w, { "^l","r", "kw","KW", "gw","GW", "hw","HW" })
    return korToJpn(w)
end

-- 219 - 225. AMERICAS INDIGENOUS BATCH (ALGONQUIN, CHOCTAW, COMANCHE, MOHAWK, MUSCOGEE, ONEIDA, SENECA)
function naIndToJpn(word, md)
    local m = {["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",["Ą"]="an",["ą"]="an",["Ę"]="en",["ę"]="en",["Į"]="in",["į"]="in",["Ǫ"]="on",["ǫ"]="on",["Ł"]="s",["ł"]="s",["ʼ"]="",["'"]="",["ˀ"]="",["ː"]=""}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ts","TS","ch","CH","sh","SH","kw","KW","gw","GW","kh","H","th","T","ny","NY","ng","N","c","CH","j","J","y","Y","w","W","v","B","r","R","l","R","q","K","x","H"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",m="M",n="N",p="P",s="S",t="T",z="Z"}), md)
end
function alqToJpn(w) return naIndToJpn(w, "alq") end
function choToJpn(w) return naIndToJpn(w, "cho") end
function comToJpn(w) return naIndToJpn(w, "com") end
function mohToJpn(w) return naIndToJpn(w, "moh") end
function musToJpn(w) return naIndToJpn(w, "mus") end
function oneToJpn(w) return naIndToJpn(w, "one") end
function seeToJpn(w) return naIndToJpn(w, "see") end

-- 226 - 234. EUROPE BATCH (TARAŠKIEVICA, CANTABRIAN, EXTREMADURAN, GAGAUZ, KALMYK, KOMI, LATGALIAN, MIRANDESE, VÕRO)
function euBatchToJpn(word, md)
    local m = {
        ["А"]="a",["а"]="a",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",["Г"]="g",["г"]="g",["Ґ"]="g",["ґ"]="g",["Д"]="d",["д"]="d",
        ["Е"]="ye",["е"]="ye",["Ё"]="yo",["ё"]="yo",["Ж"]="zh",["ж"]="zh",["З"]="z",["з"]="z",["И"]="i",["и"]="i",["І"]="i",["і"]="i",
        ["Й"]="y",["й"]="y",["К"]="k",["к"]="k",["Л"]="l",["л"]="l",["М"]="m",["м"]="m",["Н"]="n",["н"]="n",["О"]="o",["о"]="o",
        ["Ө"]="o",["ө"]="o",["П"]="p",["п"]="p",["Р"]="r",["р"]="r",["С"]="s",["с"]="s",["Т"]="t",["т"]="t",["У"]="u",["у"]="u",
        ["Ү"]="u",["ү"]="u",["Ў"]="w",["ў"]="w",["Ф"]="f",["ф"]="f",["Х"]="kh",["х"]="kh",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",
        ["Ш"]="sh",["ш"]="sh",["Щ"]="shch",["щ"]="shch",["Ъ"]="",["ъ"]="",["Ы"]="u",["ы"]="u",["Ь"]="",["ь"]="",["Э"]="e",["э"]="e",
        ["Ю"]="yu",["ю"]="yu",["Я"]="ya",["я"]="ya",["Ә"]="e",["ә"]="e",["Җ"]="j",["җ"]="j",["Ң"]="ng",["ң"]="ng",["Һ"]="h",["һ"]="h",
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",["Ü"]="u",["ü"]="u",
        ["Ñ"]="NY",["ñ"]="NY",["Ä"]="a",["ä"]="a",["Ö"]="o",["ö"]="o",["Õ"]="o",["õ"]="o",["Ç"]="ch",["ç"]="ch",["Ğ"]="",["ğ"]="",
        ["İ"]="i",["I"]="u",["ı"]="u",["Ş"]="sh",["ş"]="sh",["Ā"]="aa",["ā"]="aa",["Č"]="ch",["č"]="ch",["Ē"]="ee",["ē"]="ee",
        ["Ģ"]="j",["ģ"]="j",["Ī"]="ii",["ī"]="ii",["Ķ"]="ch",["ķ"]="ch",["Ļ"]="ly",["ļ"]="ly",["Ņ"]="ny",["ņ"]="ny",["Š"]="sh",["š"]="sh",["Ū"]="uu",["ū"]="uu",["Ž"]="zh",["ž"]="zh"
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"shch","SHCH","ts","TS","ch","CH","sh","SH","zh","Z","kh","H","ng","N","ny","NY","ly","LY","ll","LY","yu","YUU","ya","YA","yo","YO","ye","YE","j","Y","v","B","w","B","y","Y","c","K","q","K","x","KS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), md)
end
function beTarToJpn(w) return euBatchToJpn(w, "betar") end
function cntToJpn(w) return euBatchToJpn(w, "cnt") end
function extToJpn(w) return euBatchToJpn(w, "ext") end
function gagToJpn(w) return euBatchToJpn(w, "gag") end
function xalToJpn(w) return euBatchToJpn(w, "xal") end
function komToJpn(w) return euBatchToJpn(w, "kom") end
function ltgToJpn(w) return euBatchToJpn(w, "ltg") end
function mwlToJpn(w) return euBatchToJpn(w, "mwl") end
function vroToJpn(w) return euBatchToJpn(w, "vro") end

-- 235 - 242. ASIA & PACIFIC BATCH (CHAVACANO, GILBERTESE, HIRI MOTU, NIUEAN, PALAUAN, ROTUMAN, TULU, WARAY)
function apacBatchToJpn(word, md)
    local m = {["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",["Ō"]="oo",["ō"]="oo",["Ū"]="uu",["ū"]="uu",["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",["Ñ"]="NY",["ñ"]="NY",["ʻ"]="",["'"]=""}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ng","N","ny","NY","ch","CH","sh","SH","ll","LY","aa","AA","ee","EE","ii","II","oo","OO","uu","UU","ai","AI","au","AO","ei","EI","oi","OI","ou","OU","j","J","y","Y","w","W","v","B","c","K","qu","K","q","K","x","KS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), md)
end
function cbkToJpn(w) return apacBatchToJpn(w, "cbk") end
function gilToJpn(w) return apacBatchToJpn(w, "gil") end
function hmoToJpn(w) return apacBatchToJpn(w, "hmo") end
function niuToJpn(w) return apacBatchToJpn(w, "niu") end
function pauToJpn(w) return apacBatchToJpn(w, "pau") end
function rtmToJpn(w) return apacBatchToJpn(w, "rtm") end
function tcyToJpn(w) return apacBatchToJpn(w, "tcy") end
function warToJpn(w) return apacBatchToJpn(w, "war") end

-- 243 - 250. AFRICA & MIDDLE EAST BATCH (BEMBA, DINKA, GIKUYU, KAMBA, LUGBARA, NDEBELE, SANGO, ZAZA)
function afMeBatchToJpn(word, md)
    local m = {["Ɛ"]="e",["ɛ"]="e",["Ɔ"]="o",["ɔ"]="o",["Ŋ"]="ng",["ŋ"]="ng",["Ĩ"]="i",["ĩ"]="i",["Ũ"]="u",["ũ"]="u",["Ä"]="a",["ä"]="a",["Ë"]="u",["ë"]="u",["Ö"]="o",["ö"]="o",["Ü"]="u",["ü"]="u",["Ç"]="ch",["ç"]="ch",["Ğ"]="",["ğ"]="",["İ"]="i",["I"]="u",["ı"]="u",["Ş"]="sh",["ş"]="sh"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"tsh","CH","sh","SH","ch","CH","th","T","dh","D","ph","P","kh","K","ny","NY","ng","N","mb","MB","nd","ND","nj","NJ","nz","NZ","hl","S","dl","Z","c","K","q","K","x","K","j","J","y","Y","w","W","v","B"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), md)
end
function bemToJpn(w) return afMeBatchToJpn(w, "bem") end
function dinToJpn(w) return afMeBatchToJpn(w, "din") end
function kikToJpn(w) return afMeBatchToJpn(w, "kik") end
function kamToJpn(w) return afMeBatchToJpn(w, "kam") end
function lggToJpn(w) return afMeBatchToJpn(w, "lgg") end
function ndeToJpn(w) return afMeBatchToJpn(w, "nde") end
function sagToJpn(w) return afMeBatchToJpn(w, "sag") end
function zzaToJpn(w) return afMeBatchToJpn(w, "zza") end
-- ============================================================================
-- CHARACTERISTIC-GROUPED PHONEMIZERS (251 - 350)
-- ============================================================================

-- 1. CREOLE & ROMANCE-INFLUENCED (15)
function creoleToJpn(word, md)
    local m = {
        ["Á"]="a",["á"]="a",["À"]="a",["à"]="a",["Â"]="a",["â"]="a",["Ã"]="an",["ã"]="an",
        ["É"]="e",["é"]="e",["È"]="e",["è"]="e",["Ê"]="e",["ê"]="e",["Ë"]="e",["ë"]="e",
        ["Í"]="i",["í"]="i",["Ì"]="i",["ì"]="i",["Î"]="i",["î"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ô"]="o",["ô"]="o",["Õ"]="on",["õ"]="on",
        ["Ú"]="u",["ú"]="u",["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u",
        ["Ñ"]="NY",["ñ"]="NY",["Ç"]="s",["ç"]="s",["Ə"]="u",["ə"]="u",["'"]="",["ʼ"]=""
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "tch","CH","sh","SH","ch","CH","zh","Z","ny","NY","ll","LY","gn","NY","ou","OU","au","AO","oi","OI","ai","AI",
        "j","J","y","Y","w","W","v","B","c","K","q","K","x","KS","z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), md)
end
function gcfToJpn(w) return creoleToJpn(w, "gcf") end
function gcrToJpn(w) return creoleToJpn(w, "gcr") end
function mfeToJpn(w) return creoleToJpn(w, "mfe") end
function crsToJpn(w) return creoleToJpn(w, "crs") end
function cabToJpn(w) return creoleToJpn(w, "cab") end
function ladToJpn(w) return creoleToJpn(w, "lad") end
function rupToJpn(w) return creoleToJpn(w, "rup") end
function emlToJpn(w) return creoleToJpn(w, "eml") end
function lijToJpn(w) return creoleToJpn(w, "lij") end
function coToJpn(w)  return creoleToJpn(w, "co")  end
function mwl2ToJpn(w) return creoleToJpn(w, "mwl2") end
function pcdToJpn(w) return creoleToJpn(w, "pcd") end
function wlnToJpn(w) return creoleToJpn(w, "wln") end
function nrmToJpn(w) return creoleToJpn(w, "nrm") end
function frpToJpn(w) return creoleToJpn(w, "frp") end

-- 2. MAYAN & INDIGENOUS AMERICAS (10)
function amerIndToJpn(word, md)
    local m = {
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",
        ["Ä"]="e",["ä"]="e",["ʼ"]="",["'"]=""
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "tsh","CH","ch","CH","sh","SH","tz","TS","kw","KW","gw","GW","aa","AA","ee","EE","ii","II","oo","OO","uu","UU",
        "x","SH","j","H","y","Y","w","W","c","K","q","K","z","S"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), md)
end
function kekToJpn(w) return amerIndToJpn(w, "kek") end
function mamToJpn(w) return amerIndToJpn(w, "mam") end
function tzjToJpn(w) return amerIndToJpn(w, "tzj") end
function cakToJpn(w) return amerIndToJpn(w, "cak") end
function tzoToJpn(w) return amerIndToJpn(w, "tzo") end
function tzhToJpn(w) return amerIndToJpn(w, "tzh") end
function cnhToJpn(w) return amerIndToJpn(w, "cnh") end
function hopToJpn(w) return amerIndToJpn(w, "hop") end
function ciwToJpn(w) return amerIndToJpn(w, "ciw") end
function potToJpn(w) return amerIndToJpn(w, "pot") end

-- 3. SLAVIC & FINAL-DEVOICING EURASIAN (10)
function slavicDevoiceToJpn(word, md)
    local m = {
        ["А"]="a",["а"]="a",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",["Г"]="g",["г"]="g",["Д"]="d",["д"]="d",
        ["Е"]="ye",["е"]="ye",["Ё"]="yo",["ё"]="yo",["Ж"]="zh",["ж"]="zh",["З"]="z",["з"]="z",["И"]="i",["и"]="i",
        ["Й"]="y",["й"]="y",["К"]="k",["к"]="k",["Л"]="l",["л"]="l",["М"]="m",["м"]="m",["Н"]="n",["н"]="n",
        ["О"]="o",["о"]="o",["П"]="p",["п"]="p",["Р"]="r",["р"]="r",["С"]="s",["с"]="s",["Т"]="t",["т"]="t",
        ["У"]="u",["у"]="u",["Ф"]="f",["ф"]="f",["Х"]="kh",["х"]="kh",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",
        ["Ш"]="sh",["ш"]="sh",["Щ"]="shch",["щ"]="shch",["Ъ"]="",["ъ"]="",["Ы"]="u",["ы"]="u",["Ь"]="",["ь"]="",
        ["Э"]="e",["э"]="e",["Ю"]="yu",["ю"]="yu",["Я"]="ya",["я"]="ya",["Ӏ"]="",
        ["Č"]="ch",["č"]="ch",["Ć"]="ch",["ć"]="ch",["Đ"]="dj",["đ"]="dj",["É"]="e",["é"]="e",
        ["Ó"]="o",["ó"]="o",["Ś"]="sh",["ś"]="sh",["Š"]="sh",["š"]="sh",["Ź"]="zh",["ź"]="zh",["Ż"]="zh",["ż"]="zh",["Ž"]="zh",["ž"]="zh"
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "shch","SHCH","szcz","SHCH","dzh","J","dz","DZ","ts","TS","ch","CH","sh","SH","zh","Z","kh","H",
        "yu","YUU","ya","YA","yo","YO","ye","YE","j","Y","v","B","y","I","c","TS"
    }):gsub("([bdgvz])$", function(c) return ({b="p",d="t",g="k",v="f",z="s"})[c] end)
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), md)
end
function dsbToJpn(w) return slavicDevoiceToJpn(w, "dsb") end
function hsbToJpn(w) return slavicDevoiceToJpn(w, "hsb") end
function udmToJpn(w) return slavicDevoiceToJpn(w, "udm") end
function mhrToJpn(w) return slavicDevoiceToJpn(w, "mhr") end
function mrjToJpn(w) return slavicDevoiceToJpn(w, "mrj") end
function myvToJpn(w) return slavicDevoiceToJpn(w, "myv") end
function mdfToJpn(w) return slavicDevoiceToJpn(w, "mdf") end
function sgsToJpn(w) return slavicDevoiceToJpn(w, "sgs") end
function ossToJpn(w) return slavicDevoiceToJpn(w, "oss") end
function abkToJpn(w) return slavicDevoiceToJpn(w, "abk") end
function avaToJpn(w) return slavicDevoiceToJpn(w, "ava") end

-- 4. SAMI & FINNO-BALTIC (4)
function finnicSamiToJpn(word, md)
    local m = {
        ["Á"]="a",["á"]="a",["Ä"]="a",["ä"]="a",["Â"]="a",["â"]="a",["Č"]="ch",["č"]="ch",["Đ"]="d",["đ"]="d",
        ["Ŋ"]="ng",["ŋ"]="ng",["Š"]="sh",["š"]="sh",["Ŧ"]="t",["ŧ"]="t",["Ž"]="zh",["ž"]="zh",
        ["Ō"]="oo",["ō"]="oo",["Ē"]="ee",["ē"]="ee",["Ā"]="aa",["ā"]="aa",["Ī"]="ii",["ī"]="ii",["Ū"]="uu",["ū"]="uu",
        ["'"]="",["ʹ"]=""
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ch","CH","sh","SH","zh","Z","ng","N","aa","AA","ee","EE","ii","II","oo","OO","uu","UU","j","Y","v","B","c","TS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",z="Z"}), md)
end
function seToJpn(w)  return finnicSamiToJpn(w, "se")  end
function smnToJpn(w) return finnicSamiToJpn(w, "smn") end
function smsToJpn(w) return finnicSamiToJpn(w, "sms") end
function livToJpn(w) return finnicSamiToJpn(w, "liv") end

-- 5. GERMANIC DIALECTAL (5)
function germanicDiaToJpn(word, md)
    local m = {
        ["Ä"]="e",["ä"]="e",["Ö"]="o",["ö"]="o",["Ü"]="u",["ü"]="u",["ß"]="ss",
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u"
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"sch","SH","ch","H","ei","AI","ie","II","au","AO","eu","OI","äu","OI","aa","AA","oo","OO","uu","UU","v","F","w","B","j","Y","z","TS"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), md)
end
function barToJpn(w) return germanicDiaToJpn(w, "bar") end
function gswToJpn(w) return germanicDiaToJpn(w, "gsw") end
function pdcToJpn(w) return germanicDiaToJpn(w, "pdc") end
function stqToJpn(w) return germanicDiaToJpn(w, "stq") end
function ndsToJpn(w) return germanicDiaToJpn(w, "nds") end

-- 6. TURKIC, MONGOLIC & CENTRAL ASIAN (7)
function altaicCAtoJpn(word, md)
    local m = {
        ["А"]="a",["а"]="a",["Ә"]="e",["ә"]="e",["Б"]="b",["б"]="b",["В"]="v",["в"]="v",["Г"]="g",["г"]="g",["Ғ"]="gh",["ғ"]="gh",
        ["Д"]="d",["д"]="d",["Е"]="ye",["е"]="ye",["Ё"]="yo",["ё"]="yo",["Ж"]="zh",["ж"]="zh",["З"]="z",["з"]="z",["И"]="i",["и"]="i",
        ["Й"]="y",["й"]="y",["К"]="k",["к"]="k",["Қ"]="k",["қ"]="k",["Л"]="l",["л"]="l",["М"]="m",["м"]="m",["Н"]="n",["н"]="n",
        ["Ң"]="ng",["ң"]="ng",["О"]="o",["о"]="o",["Ө"]="o",["ө"]="o",["П"]="p",["п"]="p",["Р"]="r",["р"]="r",["С"]="s",["с"]="s",
        ["Т"]="t",["т"]="t",["У"]="u",["у"]="u",["Ү"]="u",["ү"]="u",["Ұ"]="u",["ұ"]="u",["Ф"]="f",["ф"]="f",["Х"]="kh",["х"]="kh",
        ["Ҳ"]="h",["ҳ"]="h",["Ц"]="ts",["ц"]="ts",["Ч"]="ch",["ч"]="ch",["Ш"]="sh",["ш"]="sh",["Щ"]="sh",["щ"]="sh",
        ["Ъ"]="",["ъ"]="",["Ы"]="u",["ы"]="u",["Ь"]="",["ь"]="",["Э"]="e",["э"]="e",["Ю"]="yu",["ю"]="yu",["Я"]="ya",["я"]="ya",
        ["Oʻ"]="o",["oʻ"]="o",["Gʻ"]="gh",["gʻ"]="gh",["ʻ"]="",["'"]=""
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ch","CH","sh","SH","zh","Z","kh","H","gh","G","ng","N","ts","TS","yu","YUU","ya","YA","yo","YO","ye","YE","v","B","j","J","y","Y","c","CH","q","K","x","H"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), md)
end
function uzbToJpn(w) return altaicCAtoJpn(w, "uzb") end
function tgkToJpn(w) return altaicCAtoJpn(w, "tgk") end
function tukToJpn(w) return altaicCAtoJpn(w, "tuk") end
function kaaToJpn(w) return altaicCAtoJpn(w, "kaa") end
function altToJpn(w) return altaicCAtoJpn(w, "alt") end
function khkToJpn(w) return altaicCAtoJpn(w, "khk") end
function bxrToJpn(w) return altaicCAtoJpn(w, "bxr") end

-- 7. BRAHMIC & MAINLAND SOUTHEAST ASIAN (9)
function brahmicMseaToJpn(word, md)
    local m = {
        ["अ"]="a",["आ"]="aa",["इ"]="i",["ई"]="ii",["उ"]="u",["ऊ"]="uu",["ए"]="e",["ऐ"]="ai",["ओ"]="o",["औ"]="au",
        ["क"]="ka",["ख"]="kha",["ग"]="ga",["घ"]="gha",["ङ"]="nga",["च"]="cha",["छ"]="chha",["ज"]="ja",["झ"]="jha",["ञ"]="nya",
        ["ट"]="ta",["ठ"]="tha",["ड"]="da",["ढ"]="dha",["ण"]="na",["त"]="ta",["थ"]="tha",["द"]="da",["ध"]="dha",["न"]="na",
        ["प"]="pa",["फ"]="pha",["ब"]="ba",["भ"]="bha",["म"]="ma",["य"]="ya",["र"]="ra",["ल"]="la",["ळ"]="la",["व"]="va",
        ["श"]="sha",["ष"]="sha",["स"]="sa",["ह"]="ha",["ा"]="A",["ि"]="I",["ी"]="II",["ु"]="U",["ू"]="UU",["े"]="E",["ै"]="AI",
        ["ो"]="O",["ौ"]="AO",["्"]="*",["ं"]="n",["ँ"]="n",["ः"]="h",["'"]=""
    }
    local w = u8(word, m, "%a"):gsub("a([AIUEOR*]+)", "%1"):gsub("%*", ""):lower(); if w == "" then return {} end
    w = rep(w, {"chh","CH","ch","CH","sh","SH","kh","H","gh","G","jh","J","th","T","dh","D","ph","P","bh","B","ng","N","ny","NY","v","B","j","J","y","Y","w","W"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), md)
end
function newToJpn(w)  return brahmicMseaToJpn(w, "new")  end
function mai2ToJpn(w) return brahmicMseaToJpn(w, "mai2") end
function kxmToJpn(w)  return brahmicMseaToJpn(w, "kxm")  end
function nodToJpn(w)  return brahmicMseaToJpn(w, "nod")  end
function souToJpn(w)  return brahmicMseaToJpn(w, "sou")  end
function ttsToJpn(w)  return brahmicMseaToJpn(w, "tts")  end
function mnwToJpn(w)  return brahmicMseaToJpn(w, "mnw")  end
function rkiToJpn(w)  return brahmicMseaToJpn(w, "rki")  end
function kacToJpn(w)  return brahmicMseaToJpn(w, "kac")  end

-- 8. FORMOSAN & INSULAR AUSTRONESIAN/POLYNESIAN (12)
function austronesianToJpn(word, md)
    local m = {
        ["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",["Ō"]="oo",["ō"]="oo",["Ū"]="uu",["ū"]="uu",
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="i",["í"]="i",["Ó"]="o",["ó"]="o",["Ú"]="u",["ú"]="u",
        ["Ñ"]="NY",["ñ"]="NY",["ʻ"]="",["'"]=""
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ng","N","ny","NY","sy","SH","aa","AA","ee","EE","ii","II","oo","OO","uu","UU","ai","AI","au","AO","oi","OI","j","J","y","Y","w","W","v","B","c","CH","q","K"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), md)
end
function bfpToJpn(w) return austronesianToJpn(w, "bfp") end
function amiToJpn(w) return austronesianToJpn(w, "ami") end
function tayToJpn(w) return austronesianToJpn(w, "tay") end
function pwnToJpn(w) return austronesianToJpn(w, "pwn") end
function trvToJpn(w) return austronesianToJpn(w, "trv") end
function madToJpn(w) return austronesianToJpn(w, "mad") end
function bjnToJpn(w) return austronesianToJpn(w, "bjn") end
function makToJpn(w) return austronesianToJpn(w, "mak") end
function gorToJpn(w) return austronesianToJpn(w, "gor") end
function rarToJpn(w) return austronesianToJpn(w, "rar") end
function wlsToJpn(w) return austronesianToJpn(w, "wls") end
function tvlToJpn(w) return austronesianToJpn(w, "tvl") end

-- 9. SINITIC & HMONG-MIEN (7)
function siniticHmongToJpn(word, md)
    local m = {
        ["Á"]="a",["á"]="a",["À"]="a",["à"]="a",["Â"]="a",["â"]="a",["É"]="e",["é"]="e",["È"]="e",["è"]="e",
        ["Ê"]="e",["ê"]="e",["Í"]="i",["í"]="i",["Ì"]="i",["ì"]="i",["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",
        ["Ô"]="o",["ô"]="o",["Ú"]="u",["ú"]="u",["Ù"]="u",["ù"]="u",["Ü"]="u",["ü"]="u",["'"]=""
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"tsh","CH","ch","CH","sh","SH","zh","Z","kh","H","ph","P","th","T","ng","N","ny","NY","yu","YUU","ya","YA","yo","YO","j","J","y","Y","w","W","v","B","c","CH","q","K","x","SH","z","Z"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), md)
end
function min2ToJpn(w) return siniticHmongToJpn(w, "min2") end
function cdoToJpn(w)  return siniticHmongToJpn(w, "cdo")  end
function czhToJpn(w)  return siniticHmongToJpn(w, "czh")  end
function lzhToJpn(w)  return siniticHmongToJpn(w, "lzh")  end
function mnpToJpn(w)  return siniticHmongToJpn(w, "mnp")  end
function zhaToJpn(w)  return siniticHmongToJpn(w, "zha")  end
function mwwToJpn(w)  return siniticHmongToJpn(w, "mww")  end

-- 10. BANTU, WEST/EAST AFRICAN & AFROASIATIC (20)
function africanToJpn(word, md)
    local m = {
        ["ا"]="a",["أ"]="a",["إ"]="i",["آ"]="a",["ب"]="b",["پ"]="p",["ت"]="t",["ث"]="th",["ج"]="j",["چ"]="ch",
        ["ح"]="h",["خ"]="kh",["د"]="d",["ذ"]="dh",["ر"]="r",["ز"]="z",["ژ"]="zh",["س"]="s",["ش"]="sh",["ص"]="s",
        ["ض"]="d",["ط"]="t",["ظ"]="z",["ع"]="a",["غ"]="gh",["ف"]="f",["ق"]="k",["ک"]="k",["ك"]="k",["گ"]="g",
        ["ل"]="l",["م"]="m",["ن"]="n",["ه"]="h",["ة"]="a",["و"]="u",["ي"]="i",["ى"]="a",
        ["Ɛ"]="e",["ɛ"]="e",["Ɔ"]="o",["ɔ"]="o",["Ŋ"]="ng",["ŋ"]="ng",["Ɓ"]="b",["ɓ"]="b",["Ɗ"]="d",["ɗ"]="d",
        ["Ƙ"]="k",["ƙ"]="k",["Ƴ"]="y",["ƴ"]="y",["Ɖ"]="d",["ɖ"]="d",["Ƒ"]="f",["ƒ"]="f",["Ɣ"]="g",["ɣ"]="g",
        ["Á"]="a",["á"]="a",["À"]="a",["à"]="a",["É"]="e",["é"]="e",["È"]="e",["è"]="e",
        ["Í"]="i",["í"]="i",["Ì"]="i",["ì"]="i",["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",
        ["Ú"]="u",["ú"]="u",["Ù"]="u",["ù"]="u",["Ñ"]="NY",["ñ"]="NY",["'"]="",["ʼ"]=""
    }
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {
        "gb","B","kp","P","mb","MB","nd","ND","nj","NJ","nz","NZ","tsh","CH","sh","SH","ch","CH","zh","Z",
        "kh","H","gh","G","th","T","dh","D","ph","P","ny","NY","ng","N","hl","S","dl","Z",
        "j","J","y","Y","w","W","v","B","c","CH","q","K","x","H","z","Z"
    })
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), md)
end
function fuvToJpn(w) return africanToJpn(w, "fuv") end
function ffToJpn(w)  return africanToJpn(w, "ff")  end
function krToJpn(w)  return africanToJpn(w, "kr")  end
function tivToJpn(w) return africanToJpn(w, "tiv") end
function binToJpn(w) return africanToJpn(w, "bin") end
function efiToJpn(w) return africanToJpn(w, "efi") end
function luoToJpn(w) return africanToJpn(w, "luo") end
function klnToJpn(w) return africanToJpn(w, "kln") end
function merToJpn(w) return africanToJpn(w, "mer") end
function nykToJpn(w) return africanToJpn(w, "nyk") end
function sukToJpn(w) return africanToJpn(w, "suk") end
function vmwToJpn(w) return africanToJpn(w, "vmw") end
function tsoToJpn(w) return africanToJpn(w, "tso") end
function veToJpn(w)  return africanToJpn(w, "ve")  end
function ssToJpn(w)  return africanToJpn(w, "ss")  end
function kjToJpn(w)  return africanToJpn(w, "kj")  end
function hzToJpn(w)  return africanToJpn(w, "hz")  end
function naqToJpn(w) return africanToJpn(w, "naq") end
function tiToJpn(w)  return africanToJpn(w, "ti")  end
function arjToJpn(w) return africanToJpn(w, "arj") end

-- ============================================================================
-- 50-LANGUAGE EXPANSION (251 - 300)
-- These use the same family-based conversion helpers as the surrounding code.
-- Their output is practical orthographic approximation, not a claim of full
-- dialect-specific phonological coverage.
-- ============================================================================
-- Americas (10)
function kek2ToJpn(w) return amerIndToJpn(w, "kek") end
function mam2ToJpn(w) return amerIndToJpn(w, "mam") end
function tzj2ToJpn(w) return amerIndToJpn(w, "tzj") end
function cak2ToJpn(w) return amerIndToJpn(w, "cak") end
function tzo2ToJpn(w) return amerIndToJpn(w, "tzo") end
function tzh2ToJpn(w) return amerIndToJpn(w, "tzh") end
function cnh2ToJpn(w) return amerIndToJpn(w, "cnh") end
function hop2ToJpn(w) return amerIndToJpn(w, "hop") end
function ciw2ToJpn(w) return amerIndToJpn(w, "ciw") end
function pot2ToJpn(w) return amerIndToJpn(w, "pot") end
-- Europe & North Eurasia (20)
function dsb2ToJpn(w) return slavicDevoiceToJpn(w, "dsb") end
function hsb2ToJpn(w) return slavicDevoiceToJpn(w, "hsb") end
function udm2ToJpn(w) return slavicDevoiceToJpn(w, "udm") end
function mhr2ToJpn(w) return slavicDevoiceToJpn(w, "mhr") end
function mrj2ToJpn(w) return slavicDevoiceToJpn(w, "mrj") end
function myv2ToJpn(w) return slavicDevoiceToJpn(w, "myv") end
function mdf2ToJpn(w) return slavicDevoiceToJpn(w, "mdf") end
function sgs2ToJpn(w) return slavicDevoiceToJpn(w, "sgs") end
function oss2ToJpn(w) return slavicDevoiceToJpn(w, "oss") end
function abk2ToJpn(w) return slavicDevoiceToJpn(w, "abk") end
function ava2ToJpn(w) return slavicDevoiceToJpn(w, "ava") end
function se2ToJpn(w) return finnicSamiToJpn(w, "se") end
function smn2ToJpn(w) return finnicSamiToJpn(w, "smn") end
function sms2ToJpn(w) return finnicSamiToJpn(w, "sms") end
function liv2ToJpn(w) return finnicSamiToJpn(w, "liv") end
function bar2ToJpn(w) return germanicDiaToJpn(w, "bar") end
function gsw2ToJpn(w) return germanicDiaToJpn(w, "gsw") end
function pdc2ToJpn(w) return germanicDiaToJpn(w, "pdc") end
function stq2ToJpn(w) return germanicDiaToJpn(w, "stq") end
function nds2ToJpn(w) return germanicDiaToJpn(w, "nds") end
-- Asia-Pacific (10)
function uzb2ToJpn(w) return altaicCAtoJpn(w, "uzb") end
function tgk2ToJpn(w) return altaicCAtoJpn(w, "tgk") end
function tuk2ToJpn(w) return altaicCAtoJpn(w, "tuk") end
function kaa2ToJpn(w) return altaicCAtoJpn(w, "kaa") end
function alt2ToJpn(w) return altaicCAtoJpn(w, "alt") end
function bxr2ToJpn(w) return altaicCAtoJpn(w, "bxr") end
function new2ToJpn(w) return brahmicMseaToJpn(w, "new") end
function kxm2ToJpn(w) return brahmicMseaToJpn(w, "kxm") end
function nod2ToJpn(w) return brahmicMseaToJpn(w, "nod") end
function sou2ToJpn(w) return brahmicMseaToJpn(w, "sou") end
-- Africa (10)
function fuv2ToJpn(w) return africanToJpn(w, "fuv") end
function ff2ToJpn(w) return africanToJpn(w, "ff") end
function kr2ToJpn(w) return africanToJpn(w, "kr") end
function tiv2ToJpn(w) return africanToJpn(w, "tiv") end
function bin2ToJpn(w) return africanToJpn(w, "bin") end
function efi2ToJpn(w) return africanToJpn(w, "efi") end
function luo2ToJpn(w) return africanToJpn(w, "luo") end
function kln2ToJpn(w) return africanToJpn(w, "kln") end
function mer2ToJpn(w) return africanToJpn(w, "mer") end
function nyk2ToJpn(w) return africanToJpn(w, "nyk") end


-- ============================================================================
-- 46-LANGUAGE EXPANSION (305 - 350)
-- These additions follow the existing family-helper architecture. The
-- converters provide practical orthographic approximations, not complete
-- language-specific phonological analyses.
-- ============================================================================
-- Americas (10)
function iku2ToJpn(w) return amerIndToJpn(w, "iku") end
function ipk2ToJpn(w) return amerIndToJpn(w, "ipk") end
function pua2ToJpn(w) return amerIndToJpn(w, "pua") end
function otm2ToJpn(w) return amerIndToJpn(w, "otm") end
function mco2ToJpn(w) return amerIndToJpn(w, "mco") end
function tqt2ToJpn(w) return amerIndToJpn(w, "tqt") end
function hus2ToJpn(w) return amerIndToJpn(w, "hus") end
function hch2ToJpn(w) return amerIndToJpn(w, "hch") end
function mzn2ToJpn(w) return amerIndToJpn(w, "mzn") end
-- Europe (10)
function rom2ToJpn(w) return slavicDevoiceToJpn(w, "rom") end
function cos2ToJpn(w) return germanicDiaToJpn(w, "cos") end
function rup2ToJpn(w) return germanicDiaToJpn(w, "rup") end
function wln2ToJpn(w) return germanicDiaToJpn(w, "wln") end
function pcd2ToJpn(w) return germanicDiaToJpn(w, "pcd") end
function lld2ToJpn(w) return germanicDiaToJpn(w, "lld") end
function frp2ToJpn(w) return germanicDiaToJpn(w, "frp") end
function lij2ToJpn(w) return germanicDiaToJpn(w, "lij") end
function eml2ToJpn(w) return germanicDiaToJpn(w, "eml") end
-- Asia-Pacific (15)
function kok2ToJpn(w) return brahmicMseaToJpn(w, "kok") end
function kas2ToJpn(w) return brahmicMseaToJpn(w, "kas") end
function snd2ToJpn(w) return brahmicMseaToJpn(w, "snd") end
function doi2ToJpn(w) return brahmicMseaToJpn(w, "doi") end
function mni2ToJpn(w) return brahmicMseaToJpn(w, "mni") end
function lus2ToJpn(w) return brahmicMseaToJpn(w, "lus") end
function kha2ToJpn(w) return brahmicMseaToJpn(w, "kha") end
function grt2ToJpn(w) return brahmicMseaToJpn(w, "grt") end
function trp2ToJpn(w) return brahmicMseaToJpn(w, "trp") end
function bal2ToJpn(w) return altaicCAtoJpn(w, "bal") end
function brh2ToJpn(w) return altaicCAtoJpn(w, "brh") end
function evn2ToJpn(w) return altaicCAtoJpn(w, "evn") end
function gld2ToJpn(w) return altaicCAtoJpn(w, "gld") end
function ckt2ToJpn(w) return altaicCAtoJpn(w, "ckt") end
-- Africa (15)
function kon2ToJpn(w) return africanToJpn(w, "kon") end
function tso2ToJpn(w) return africanToJpn(w, "tso") end
function ven2ToJpn(w) return africanToJpn(w, "ven") end
function ssw2ToJpn(w) return africanToJpn(w, "ssw") end
function her2ToJpn(w) return africanToJpn(w, "her") end
function kua2ToJpn(w) return africanToJpn(w, "kua") end
function kmb2ToJpn(w) return africanToJpn(w, "kmb") end
function cjk2ToJpn(w) return africanToJpn(w, "cjk") end
function vmw2ToJpn(w) return africanToJpn(w, "vmw") end
function lub2ToJpn(w) return africanToJpn(w, "lub") end
function nus2ToJpn(w) return africanToJpn(w, "nus") end
function ach2ToJpn(w) return africanToJpn(w, "ach") end
function laj2ToJpn(w) return africanToJpn(w, "laj") end
function ndo2ToJpn(w) return africanToJpn(w, "ndo") end

-- Shared Latin-script expansion adapter for imported expansion entries.
-- This is a practical spelling approximation, not a language-specific phonology engine.
local function expansionLatinToJpn(word)
    local w = u8((word or ""):lower(), {
        ["á"]="a",["à"]="a",["â"]="a",["ä"]="a",["ã"]="a",["å"]="a",["ā"]="a",["ă"]="a",
        ["é"]="e",["è"]="e",["ê"]="e",["ë"]="e",["ē"]="e",["ě"]="e",
        ["í"]="i",["ì"]="i",["î"]="i",["ï"]="i",["ī"]="i",
        ["ó"]="o",["ò"]="o",["ô"]="o",["ö"]="o",["õ"]="o",["ō"]="o",
        ["ú"]="u",["ù"]="u",["û"]="u",["ü"]="u",["ū"]="u",
        ["ñ"]="n",["ń"]="n",["ň"]="n",["ç"]="s",["š"]="sh",["ś"]="s",["ž"]="zh",["ź"]="z",["ż"]="z",
        ["č"]="ch",["ć"]="ch",["đ"]="d",["ð"]="d",["þ"]="th",["ł"]="w",["ŋ"]="n",
        ["ə"]="a",["ɛ"]="e",["ɔ"]="o",["ɨ"]="i",["ʉ"]="u",["’"]="'",["ʼ"]="'",["‘"]="'"
    }, "[a-z']")
    w = w:upper()
    w = rep(w, {"PH","F", "QU","KW", "Q","K", "X","KS", "V","B", "L","R"})
    return assemble(w, "expansion")
end

--MAIN ROUTER AND UI

local tagMap = {
    EN="English", NV="Navajo", IU="Inuktitut", QU="Quechua", ES="ES: LatAm", ES_AR="ES: Rioplatense", ES_CB="ES: Caribbean", QC="FR: Canadian", QC_SG="FR: Can. Sung",
    PT="PT: Brazil", PT_EU="PT: Portugal", PT_PT="PT: Portugal", ES_EU="ES: Castilian", CA="Catalan", IT="Italian", RO="Romanian", EL="Greek",
    FR="FR: Spoken", FR_SG="FR: Sung", DE="DE: Standard", DE_AT="DE: Austrian", DE_CH="DE: Swiss", NL="Dutch", IS="Icelandic", GA="Irish",
    SV="Swedish", NO="Norwegian", FI="Finnish", ET="Estonian", LV="Latvian", LT="Lithuanian", SQ="Albanian", HU="Hungarian", CS="Czech", PL="Polish", BS="Bosnian", SR="Serbian",
    LA="Latin", EO="Esperanto", SL="Slavic: Auto", RU="Russian", UK="Ukrainian", BE="Belarusian", KA="Georgian", JA="Japanese",
    AIN="Ainu", RYU="Okinawan", RYS="Yaeyama", ZH="Mandarin", YUE="Cantonese", WUU="Wu", HAK="Hakka", HMN="Hmong", KO="Korean", TH="Thai", MY="Burmese", KM="Khmer",
    VI="VI: Hanoi", VI_S="VI: Saigon", ID="Indonesian", MS="Malay", JV="Javanese", TL="Filipino", MI="Maori", SM="Samoan",
    HI="Hindi", GU="Gujarati", NE="Nepali", BN="Bengali", UR="Urdu", TA="Tamil", TE="Telugu", KN="Kannada", ML="Malayalam", BO="Tibetan", MN="Mongolian", KK="Kazakh", UG="Uyghur",
    AF="Afrikaans", AM="Amharic", HA="Hausa", SW="Swahili", ZU="Zulu", AR="AR: MSA", AR_EG="AR: Egyptian", AR_LV="AR: Levantine", AR_GF="AR: Gulf", AR_MA="AR: Maghrebi",
    HY="Armenian", AZ="Azerbaijani", HE="Hebrew", FA="Persian", TR="Turkish", IG="Igbo", SN="Shona", MG="Malagasy", HT="Haitian Creole", NAH="Nahuatl", GN="Guarani", CHR="Cherokee", OJ="Ojibwe", CR="Cree", CY="Welsh", GD="Scottish Gaelic", EU="Basque", GL="Galician", SK="Slovak", BG="Bulgarian", PA="Punjabi", MR="Marathi", SI="Sinhala", LO="Lao", HAW="Hawaiian", TO="Tongan", CEB="Cebuano", YO="Yoruba", SO="Somali", TI="Tigrinya", KU="Kurdish", DV="Maldivian", NAN="Hokkien", NAN_TC="Teochew", GAN="Gan", HSN="Xiang", AY="Aymara", ARN="Mapudungun", MIC="Mi'kmaq", LKT="Lakota", JAM="Jamaican Patois", HR="Croatian", SLV="Slovenian", MK="Macedonian", BR="Breton", MT="Maltese", LB="Luxembourgish", FO="Faroese", OR="Odia", AS="Assamese", SU="Sundanese", BAN="Balinese", ILO="Ilocano", FJ="Fijian", TY="Tahitian", CH="Chamorro", RW="Kinyarwanda", LN="Lingala", WO="Wolof", OM="Oromo", TZM="Tamazight", SYR="Syriac", DA="Danish", KW="Cornish", OC="Occitan", VEC="Venetian", YI="Yiddish", SC="Sardinian", SCN="Sicilian",
    TYV="Tuvan", TT="Tatar", TPI="Tok Pisin", BI="Bislama", HIL="Hiligaynon", CHK="Chuukese", KY="Kyrgyz",
    XH="Xhosa", ST="Sesotho", NY="Chichewa", AK="Akan", PS="Pashto", YUA="Yucatec Maya", QUC="K'iche'", MIX="Mixtec", ZAP="Zapotec", TPN="Tupi", PAP="Papiamento", SRN="Sranan Tongo", BLA="Blackfoot", CHY="Cheyenne", LUT="Lushootseed", TLI="Tlingit", ESU="Yupik", AST="Asturian", ARG="Aragonese", NAP="Neapolitan", LMO="Lombard", PMS="Piedmontese", FUR="Friulian", RM="Romansh", GV="Manx", FY="Frisian", SZL="Silesian", CSB="Kashubian", RUE="Rusyn", KRL="Karelian", BHO="Bhojpuri", MAI="Maithili", SAT="Santali", DZ="Dzongkha", SHN="Shan", KSW="Karen", ACE="Acehnese", MIN="Minangkabau", BUG="Buginese", PAM="Kapampangan", PAG="Pangasinan", BIK="Bikol", TET="Tetum", MH="Marshallese", CE="Chechen", BA="Bashkir", CV="Chuvash", SAH="Sakha", KAB="Kabyle", EE="Ewe", FON="Fon", BM="Bambara", LG="Luganda", RN="Kirundi", TN="Tswana",
    EN_GB="EN: British", EN_AU="EN: Australian", KO_KP="KO: North Korean",
    ALQ="Algonquin", CHO="Choctaw", COM="Comanche", MOH="Mohawk", MUS="Muscogee", ONE="Oneida", SEE="Seneca",
    BE_TAR="BE: Taraskievica", CNT="Cantabrian", EXT="Extremaduran", GAG="Gagauz", XAL="Kalmyk", KOM="Komi", LTG="Latgalian", MWL="Mirandese", VRO="Voro",
    CBK="Chavacano", GIL="Gilbertese", HMO="Hiri Motu", NIU="Niuean", PAU="Palauan", RTM="Rotuman", TCY="Tulu", WAR="Waray",
    BEM="Bemba", DIN="Dinka", KIK="Gikuyu", KAM="Kamba", LGG="Lugbara", ND="Ndebele", SG="Sango", ZZA="Zaza",

}

local fnMap = {
    English=engToJpn, Navajo=navToJpn, Inuktitut=inuToJpn, Quechua=queToJpn, Catalan=catToJpn, Italian=itaToJpn, Romanian=ronToJpn,
    Greek=greToJpn, Dutch=dutToJpn, Icelandic=iceToJpn, Irish=iriToJpn, Finnish=finToJpn, Estonian=estToJpn, Latvian=lavToJpn,
    Lithuanian=litToJpn, Albanian=sqiToJpn, Hungarian=hunToJpn, Czech=czeToJpn, Polish=polToJpn, Bosnian=bcsToJpn, Serbian=bcsToJpn,
    Latin=latToJpn, Esperanto=espToJpn, Georgian=geoToJpn, Japanese=jpnToJpn, Ainu=ainToJpn, Okinawan=okiToJpn, Yaeyama=yaeToJpn, Korean=korToJpn,
    Wu=wuToJpn, Hakka=hakToJpn, Hmong=hmnToJpn, Thai=thaiToJpn, Burmese=burToJpn, Khmer=khmToJpn, Indonesian=indToJpn, Malay=msaToJpn,
    Javanese=javToJpn, Filipino=filToJpn, Maori=maoToJpn, Samoan=smoToJpn, Armenian=armToJpn, Azerbaijani=azeToJpn, Persian=perToJpn,
    Turkish=turToJpn, Hebrew=hebToJpn, Hindi=hinToJpn, Gujarati=gujToJpn, Nepali=nepToJpn, Bengali=benToJpn, Urdu=urdToJpn,
    Tamil=tamToJpn, Telugu=telToJpn, Kannada=kanToJpn, Malayalam=malToJpn, Tibetan=tibToJpn, Mongolian=monToJpn, Kazakh=kazToJpn,
    Uyghur=uygToJpn, Afrikaans=afrToJpn, Amharic=amhToJpn, Hausa=hauToJpn, Swahili=swaToJpn, Zulu=zulToJpn, Igbo=igbToJpn, Shona=snaToJpn, Malagasy=mlgToJpn, ["Haitian Creole"]=hatToJpn, Nahuatl=nahToJpn, Guarani=grnToJpn, Cherokee=chrToJpn, Ojibwe=ojiToJpn, Cree=creToJpn, Welsh=cymToJpn, ["Scottish Gaelic"]=glaToJpn, Basque=eusToJpn, Galician=glgToJpn, Slovak=slkToJpn, Bulgarian=bulToJpn, Punjabi=panToJpn, Marathi=marToJpn, Sinhala=sinToJpn, Lao=laoToJpn, Hawaiian=hawToJpn, Tongan=tonToJpn, Cebuano=cebToJpn, Yoruba=yorToJpn, Somali=somToJpn, Tigrinya=tirToJpn, Kurdish=kurToJpn, Maldivian=divToJpn, Hokkien=nanToJpn, Teochew=teoToJpn, Gan=ganToJpn, Xiang=hsnToJpn, Aymara=aymToJpn, Mapudungun=arnToJpn, ["Mi'kmaq"]=micToJpn, Lakota=lktToJpn, ["Jamaican Patois"]=jamToJpn, Croatian=hrvToJpn, Slovenian=slvToJpn, Macedonian=mkdToJpn, Breton=breToJpn, Maltese=mltToJpn, Luxembourgish=ltzToJpn, Faroese=faoToJpn, Odia=oriToJpn, Assamese=asmToJpn, Sundanese=sunToJpn, Balinese=banToJpn, Ilocano=iloToJpn, Fijian=fijToJpn, Tahitian=tahToJpn, Chamorro=chaToJpn, Kinyarwanda=kinToJpn, Lingala=linToJpn, Wolof=wolToJpn, Oromo=ormToJpn, Tamazight=tzmToJpn, Syriac=syrToJpn, Danish=danToJpn, Cornish=corToJpn, Occitan=ociToJpn, Venetian=vecToJpn, Yiddish=yidToJpn, Sardinian=srdToJpn, Sicilian=scnToJpn,
    Tuvan=tyvToJpn, Tatar=tatToJpn, ["Tok Pisin"]=tpiToJpn, Bislama=bisToJpn, Hiligaynon=hilToJpn, Chuukese=chkToJpn, Kyrgyz=kirToJpn,
    Xhosa=xhoToJpn, Sesotho=sotToJpn, Chichewa=nyaToJpn, Akan=akaToJpn, Pashto=pusToJpn, ["Yucatec Maya"]=yuaToJpn, ["K'iche'"]=qucToJpn, Mixtec=mixToJpn, Zapotec=zapToJpn, Tupi=tpnToJpn, Papiamento=papToJpn, ["Sranan Tongo"]=srnToJpn, Blackfoot=blaToJpn, Cheyenne=chyToJpn, Lushootseed=lutToJpn, Tlingit=tliToJpn, Yupik=esuToJpn, Asturian=astToJpn, Aragonese=argToJpn, Neapolitan=napToJpn, Lombard=lmoToJpn, Piedmontese=pmsToJpn, Friulian=furToJpn, Romansh=rohToJpn, Manx=glvToJpn, Frisian=fryToJpn, Silesian=szlToJpn, Kashubian=csbToJpn, Rusyn=rueToJpn, Karelian=krlToJpn, Bhojpuri=bhoToJpn, Maithili=maiToJpn, Santali=satToJpn, Dzongkha=dzoToJpn, Shan=shnToJpn, Karen=kswToJpn, Acehnese=aceToJpn, Minangkabau=minToJpn, Buginese=bugToJpn, Kapampangan=pamToJpn, Pangasinan=pagToJpn, Bikol=bikToJpn, Tetum=tetToJpn, Marshallese=mahToJpn, Chechen=cheToJpn, Bashkir=bakToJpn, Chuvash=chvToJpn, Sakha=sahToJpn, Kabyle=kabToJpn, Ewe=eweToJpn, Fon=fonToJpn, Bambara=bamToJpn, Luganda=lugToJpn, Kirundi=runToJpn, Tswana=tsnToJpn,
    ["EN: British"]=engUkToJpn, ["EN: Australian"]=engAuToJpn, ["KO: North Korean"]=korKpToJpn,
    Algonquin=alqToJpn, Choctaw=choToJpn, Comanche=comToJpn, Mohawk=mohToJpn, Muscogee=musToJpn, Oneida=oneToJpn, Seneca=seeToJpn,
    ["BE: Taraskievica"]=beTarToJpn, Cantabrian=cntToJpn, Extremaduran=extToJpn, Gagauz=gagToJpn, Kalmyk=xalToJpn, Komi=komToJpn, Latgalian=ltgToJpn, Mirandese=mwlToJpn, Voro=vroToJpn,
    Chavacano=cbkToJpn, Gilbertese=gilToJpn, ["Hiri Motu"]=hmoToJpn, Niuean=niuToJpn, Palauan=pauToJpn, Rotuman=rtmToJpn, Tulu=tcyToJpn, Waray=warToJpn,
    Fula=ffToJpn, Bemba=bemToJpn, Dinka=dinToJpn, Gikuyu=kikToJpn, Kamba=kamToJpn, Lugbara=lggToJpn, Ndebele=ndeToJpn, Sango=sagToJpn, Zaza=zzaToJpn,


    -- 50-language expansion pack (251-300)
    ["Kekchi"]=kek2ToJpn, ["Mam"]=mam2ToJpn, ["Tz'utujil"]=tzj2ToJpn, ["Kaqchikel"]=cak2ToJpn, ["Tzotzil"]=tzo2ToJpn,
    ["Tzeltal"]=tzh2ToJpn, ["Chinantec"]=cnh2ToJpn, ["Hopi"]=hop2ToJpn, ["Chippewa"]=ciw2ToJpn, ["Potawatomi"]=pot2ToJpn,
    ["Lower Sorbian"]=dsb2ToJpn, ["Upper Sorbian"]=hsb2ToJpn, ["Udmurt"]=udm2ToJpn, ["Meadow Mari"]=mhr2ToJpn, ["Hill Mari"]=mrj2ToJpn,
    ["Erzya"]=myv2ToJpn, ["Moksha"]=mdf2ToJpn, ["Samogitian"]=sgs2ToJpn, ["Ossetian"]=oss2ToJpn, ["Abkhaz"]=abk2ToJpn,
    ["Avar"]=ava2ToJpn, ["Northern Sami"]=se2ToJpn, ["Inari Sami"]=smn2ToJpn, ["Skolt Sami"]=sms2ToJpn, ["Livonian"]=liv2ToJpn,
    ["Bavarian"]=bar2ToJpn, ["Swiss German"]=gsw2ToJpn, ["Pennsylvania Dutch"]=pdc2ToJpn, ["Saterland Frisian"]=stq2ToJpn, ["Low German"]=nds2ToJpn,
    ["Uzbek"]=uzb2ToJpn, ["Tajik"]=tgk2ToJpn, ["Turkmen"]=tuk2ToJpn, ["Karakalpak"]=kaa2ToJpn, ["Altai"]=alt2ToJpn,
    ["Buryat"]=bxr2ToJpn, ["Newar"]=new2ToJpn, ["Khamti"]=kxm2ToJpn, ["Northern Thai"]=nod2ToJpn, ["Southern Thai"]=sou2ToJpn,
    ["Nigerian Fulfulde"]=fuv2ToJpn, ["Fulfulde"]=ff2ToJpn, ["Kanuri"]=kr2ToJpn, ["Tiv"]=tiv2ToJpn, ["Edo"]=bin2ToJpn,
    ["Efik"]=efi2ToJpn, ["Dholuo"]=luo2ToJpn, ["Kalenjin"]=kln2ToJpn, ["Kimeru"]=mer2ToJpn, ["Nyakyusa"]=nyk2ToJpn,

    -- 46-language expansion pack (305-350)
    ["Inuvialuktun"]=iku2ToJpn, ["Inupiaq"]=ipk2ToJpn, ["Purépecha"]=pua2ToJpn, ["Otomi"]=otm2ToJpn, ["Mixe"]=mco2ToJpn,
    ["Totonac"]=tqt2ToJpn, ["Huastec"]=hus2ToJpn, ["Huichol"]=hch2ToJpn, ["Mazatec"]=mzn2ToJpn,
    ["Romani"]=rom2ToJpn, ["Corsican"]=cos2ToJpn, ["Aromanian"]=rup2ToJpn, ["Walloon"]=wln2ToJpn, ["Picard"]=pcd2ToJpn,
    ["Ladin"]=lld2ToJpn, ["Arpitan"]=frp2ToJpn, ["Ligurian"]=lij2ToJpn, ["Emilian-Romagnol"]=eml2ToJpn,
    ["Konkani"]=kok2ToJpn, ["Kashmiri"]=kas2ToJpn, ["Sindhi"]=snd2ToJpn, ["Dogri"]=doi2ToJpn, ["Meitei"]=mni2ToJpn,
    ["Mizo"]=lus2ToJpn, ["Khasi"]=kha2ToJpn, ["Garo"]=grt2ToJpn, ["Kokborok"]=trp2ToJpn, ["Balochi"]=bal2ToJpn,
    ["Brahui"]=brh2ToJpn, ["Evenki"]=evn2ToJpn, ["Nanai"]=gld2ToJpn, ["Chukchi"]=ckt2ToJpn,
    ["Kongo"]=kon2ToJpn, ["Tsonga"]=tso2ToJpn, ["Venda"]=ven2ToJpn, ["Swati"]=ssw2ToJpn,
    ["Herero"]=her2ToJpn, ["Oshiwambo"]=kua2ToJpn, ["Kimbundu"]=kmb2ToJpn, ["Chokwe"]=cjk2ToJpn, ["Makhuwa"]=vmw2ToJpn,
    ["Luba-Kasai"]=lub2ToJpn, ["Nuer"]=nus2ToJpn, ["Acholi"]=ach2ToJpn,     ["Lango"]=laj2ToJpn, ["Ndonga"]=ndo2ToJpn,
    -- 50-language expansion from the 500-language VOCALOID build; shared approximation adapter.
    ["Achumawi"]=expansionLatinToJpn,
    ["Ahtna"]=expansionLatinToJpn,
    ["Arikara"]=expansionLatinToJpn,
    ["Atakapa"]=expansionLatinToJpn,
    ["Cahuilla"]=expansionLatinToJpn,
    ["Cocopa"]=expansionLatinToJpn,
    ["Karuk"]=expansionLatinToJpn,
    ["Klamath-Modoc"]=expansionLatinToJpn,
    ["Mohave"]=expansionLatinToJpn,
    ["Quechan"]=expansionLatinToJpn,
    ["Wappo"]=expansionLatinToJpn,
    ["Yavapai"]=expansionLatinToJpn,
    ["Arbëresh"]=expansionLatinToJpn,
    ["Burgenland Croatian"]=expansionLatinToJpn,
    ["Gheg Albanian"]=expansionLatinToJpn,
    ["Ingrian"]=expansionLatinToJpn,
    ["Kven"]=expansionLatinToJpn,
    ["Megleno-Romanian"]=expansionLatinToJpn,
    ["Pannonian Rusyn"]=expansionLatinToJpn,
    ["Saterfriesisch"]=expansionLatinToJpn,
    ["Silesian German"]=expansionLatinToJpn,
    ["Tosk Albanian"]=expansionLatinToJpn,
    ["Veps"]=expansionLatinToJpn,
    ["Võro"]=expansionLatinToJpn,
    ["Adang"]=expansionLatinToJpn,
    ["Aklanon"]=expansionLatinToJpn,
    ["Babuza"]=expansionLatinToJpn,
    ["Dusun"]=expansionLatinToJpn,
    ["Hani"]=expansionLatinToJpn,
    ["Kankanaey"]=expansionLatinToJpn,
    ["Lahu"]=expansionLatinToJpn,
    ["Maranao"]=expansionLatinToJpn,
    ["Manobo"]=expansionLatinToJpn,
    ["Paiwan"]=expansionLatinToJpn,
    ["Rukai"]=expansionLatinToJpn,
    ["Tausug"]=expansionLatinToJpn,
    ["Yami"]=expansionLatinToJpn,
    ["Aja"]=expansionLatinToJpn,
    ["Anyin"]=expansionLatinToJpn,
    ["Bafut"]=expansionLatinToJpn,
    ["Fante"]=expansionLatinToJpn,
    ["Ga"]=expansionLatinToJpn,
    ["Kabiye"]=expansionLatinToJpn,
    ["Lozi"]=expansionLatinToJpn,
    ["Mbundu"]=expansionLatinToJpn,
    ["Sandawe"]=expansionLatinToJpn,
    ["Sukuma"]=expansionLatinToJpn,
    ["Teso"]=expansionLatinToJpn,
    ["Zande"]=expansionLatinToJpn,


    -- Imported 100-language expansion: shared Latin orthography adapter.
    ["Abenaki"]=function(w) return expansionLatinToJpn(w) end,
    ["Achuar"]=function(w) return expansionLatinToJpn(w) end,
    ["Afar"]=function(w) return expansionLatinToJpn(w) end,
    ["Aguaruna"]=function(w) return expansionLatinToJpn(w) end,
    ["Alemannic"]=function(w) return expansionLatinToJpn(w) end,
    ["Amis"]=function(w) return expansionLatinToJpn(w) end,
    ["Anuak"]=function(w) return expansionLatinToJpn(w) end,
    ["Aranese"]=function(w) return expansionLatinToJpn(w) end,
    ["Arawak"]=function(w) return expansionLatinToJpn(w) end,
    ["Ashaninka"]=function(w) return expansionLatinToJpn(w) end,
    ["Atayal"]=function(w) return expansionLatinToJpn(w) end,
    ["Atikamekw"]=function(w) return expansionLatinToJpn(w) end,
    ["Bafia"]=function(w) return expansionLatinToJpn(w) end,
    ["Banjarese"]=function(w) return expansionLatinToJpn(w) end,
    ["Bassa"]=function(w) return expansionLatinToJpn(w) end,
    ["Batak"]=function(w) return expansionLatinToJpn(w) end,
    ["Beja"]=function(w) return expansionLatinToJpn(w) end,
    ["Bete"]=function(w) return expansionLatinToJpn(w) end,
    ["Bodo"]=function(w) return expansionLatinToJpn(w) end,
    ["Bolognese"]=function(w) return expansionLatinToJpn(w) end,
    ["Bontoc"]=function(w) return expansionLatinToJpn(w) end,
    ["Bribri"]=function(w) return expansionLatinToJpn(w) end,
    ["Bunun"]=function(w) return expansionLatinToJpn(w) end,
    ["Bura"]=function(w) return expansionLatinToJpn(w) end,
    ["Cabécar"]=function(w) return expansionLatinToJpn(w) end,
    ["Caddo"]=function(w) return expansionLatinToJpn(w) end,
    ["Campidanese"]=function(w) return expansionLatinToJpn(w) end,
    ["Cayuga"]=function(w) return expansionLatinToJpn(w) end,
    ["Chaga"]=function(w) return expansionLatinToJpn(w) end,
    ["Chibcha"]=function(w) return expansionLatinToJpn(w) end,
    ["Chimariko"]=function(w) return expansionLatinToJpn(w) end,
    ["Chitimacha"]=function(w) return expansionLatinToJpn(w) end,
    ["Chontal"]=function(w) return expansionLatinToJpn(w) end,
    ["Cocama"]=function(w) return expansionLatinToJpn(w) end,
    ["Cupeño"]=function(w) return expansionLatinToJpn(w) end,
    ["Dagaare"]=function(w) return expansionLatinToJpn(w) end,
    ["Dagbani"]=function(w) return expansionLatinToJpn(w) end,
    ["Dalmatian"]=function(w) return expansionLatinToJpn(w) end,
    ["Dangme"]=function(w) return expansionLatinToJpn(w) end,
    ["Dungan"]=function(w) return expansionLatinToJpn(w) end,
    ["Gallo"]=function(w) return expansionLatinToJpn(w) end,
    ["Gascon"]=function(w) return expansionLatinToJpn(w) end,
    ["Genoese"]=function(w) return expansionLatinToJpn(w) end,
    ["Gondi"]=function(w) return expansionLatinToJpn(w) end,
    ["Gurene"]=function(w) return expansionLatinToJpn(w) end,
    ["Hupa"]=function(w) return expansionLatinToJpn(w) end,
    ["Iban"]=function(w) return expansionLatinToJpn(w) end,
    ["Ibanag"]=function(w) return expansionLatinToJpn(w) end,
    ["Idoma"]=function(w) return expansionLatinToJpn(w) end,
    ["Inga"]=function(w) return expansionLatinToJpn(w) end,
    ["Istriot"]=function(w) return expansionLatinToJpn(w) end,
    ["Istro-Romanian"]=function(w) return expansionLatinToJpn(w) end,
    ["Jingpho"]=function(w) return expansionLatinToJpn(w) end,
    ["Judeo-Spanish"]=function(w) return expansionLatinToJpn(w) end,
    ["Katu"]=function(w) return expansionLatinToJpn(w) end,
    ["Kiliwa"]=function(w) return expansionLatinToJpn(w) end,
    ["Kinaray-a"]=function(w) return expansionLatinToJpn(w) end,
    ["Kpelle"]=function(w) return expansionLatinToJpn(w) end,
    ["Kuna"]=function(w) return expansionLatinToJpn(w) end,
    ["Lisu"]=function(w) return expansionLatinToJpn(w) end,
    ["Livvi"]=function(w) return expansionLatinToJpn(w) end,
    ["Lobi"]=function(w) return expansionLatinToJpn(w) end,
    ["Maasai"]=function(w) return expansionLatinToJpn(w) end,
    ["Madurese"]=function(w) return expansionLatinToJpn(w) end,
    ["Makassarese"]=function(w) return expansionLatinToJpn(w) end,
    ["Mandinka"]=function(w) return expansionLatinToJpn(w) end,
    ["Mende"]=function(w) return expansionLatinToJpn(w) end,
    ["Mentawai"]=function(w) return expansionLatinToJpn(w) end,
    ["Miskito"]=function(w) return expansionLatinToJpn(w) end,
    ["Mossi"]=function(w) return expansionLatinToJpn(w) end,
    ["Mòcheno"]=function(w) return expansionLatinToJpn(w) end,
    ["Nawat"]=function(w) return expansionLatinToJpn(w) end,
    ["Nias"]=function(w) return expansionLatinToJpn(w) end,
    ["Nobiin"]=function(w) return expansionLatinToJpn(w) end,
    ["Nones"]=function(w) return expansionLatinToJpn(w) end,
    ["Norman"]=function(w) return expansionLatinToJpn(w) end,
    ["Nupe"]=function(w) return expansionLatinToJpn(w) end,
    ["Old Prussian"]=function(w) return expansionLatinToJpn(w) end,
    ["Palembang"]=function(w) return expansionLatinToJpn(w) end,
    ["Pima"]=function(w) return expansionLatinToJpn(w) end,
    ["Pite Sami"]=function(w) return expansionLatinToJpn(w) end,
    ["Provençal"]=function(w) return expansionLatinToJpn(w) end,
    ["Q'anjob'al"]=function(w) return expansionLatinToJpn(w) end,
    ["Rejang"]=function(w) return expansionLatinToJpn(w) end,
    ["Rotokas"]=function(w) return expansionLatinToJpn(w) end,
    ["Senufo"]=function(w) return expansionLatinToJpn(w) end,
    ["Seri"]=function(w) return expansionLatinToJpn(w) end,
    ["Shtokavian"]=function(w) return expansionLatinToJpn(w) end,
    ["Sikkimese"]=function(w) return expansionLatinToJpn(w) end,
    ["Tagbanwa"]=function(w) return expansionLatinToJpn(w) end,
    ["Temne"]=function(w) return expansionLatinToJpn(w) end,
    ["Töitschu"]=function(w) return expansionLatinToJpn(w) end,
    ["Valencian"]=function(w) return expansionLatinToJpn(w) end,
    ["Vallader"]=function(w) return expansionLatinToJpn(w) end,
    ["West Flemish"]=function(w) return expansionLatinToJpn(w) end,
    ["Wichí"]=function(w) return expansionLatinToJpn(w) end,
    ["Yakan"]=function(w) return expansionLatinToJpn(w) end,
    ["Zaghawa"]=function(w) return expansionLatinToJpn(w) end,
    ["Zarma"]=function(w) return expansionLatinToJpn(w) end,
    ["Zarphatic"]=function(w) return expansionLatinToJpn(w) end,
    ["Zimbrish"]=function(w) return expansionLatinToJpn(w) end,
}




-- 200-language SynthV expansion. Each source language has its own named
-- converter and orthography profile; output is subsequently adapted by
-- convertSystem() to the selected SynthV phoneme inventory.
local addedLanguageProfiles = {
    ["Abaza"] = "caucasus",
    ["Adyghe"] = "caucasus",
    ["Kabardian"] = "caucasus",
    ["Ingush"] = "caucasus",
    ["Lezgian"] = "caucasus",
    ["Lak"] = "caucasus",
    ["Dargwa"] = "caucasus",
    ["Tabasaran"] = "caucasus",
    ["Aghul"] = "caucasus",
    ["Rutul"] = "caucasus",
    ["Tsakhur"] = "caucasus",
    ["Udi"] = "caucasus",
    ["Archi"] = "caucasus",
    ["Tsez"] = "caucasus",
    ["Andi"] = "caucasus",
    ["Akhvakh"] = "caucasus",
    ["Tindi"] = "caucasus",
    ["Karata"] = "caucasus",
    ["Botlikh"] = "caucasus",
    ["Godoberi"] = "caucasus",
    ["Bagvalal"] = "caucasus",
    ["Chamalal"] = "caucasus",
    ["Hinuq"] = "caucasus",
    ["Khwarshi"] = "caucasus",
    ["Bezhta"] = "caucasus",
    ["Krio"] = "west_african",
    ["Kusaal"] = "west_african",
    ["Nzema"] = "west_african",
    ["Ga-Adangbe"] = "west_african",
    ["Gurenɛ"] = "west_african",
    ["Loma"] = "west_african",
    ["Vai"] = "west_african",
    ["Susu"] = "west_african",
    ["Kissi"] = "west_african",
    ["Kono"] = "west_african",
    ["Limba"] = "west_african",
    ["Mambila"] = "west_african",
    ["Jola"] = "west_african",
    ["Serer"] = "west_african",
    ["Manjak"] = "west_african",
    ["Balanta"] = "west_african",
    ["Badyara"] = "west_african",
    ["Noon"] = "west_african",
    ["Safaliba"] = "west_african",
    ["Wasa"] = "west_african",
    ["Gonja"] = "west_african",
    ["Konkomba"] = "west_african",
    ["Bissa"] = "west_african",
    ["Tokelauan"] = "pacific",
    ["Rapa Nui"] = "pacific",
    ["Awadhi"] = "south_asian",
    ["Bagri"] = "south_asian",
    ["Bajjika"] = "south_asian",
    ["Bundeli"] = "south_asian",
    ["Chhattisgarhi"] = "south_asian",
    ["Garhwali"] = "south_asian",
    ["Haryanvi"] = "south_asian",
    ["Kangri"] = "south_asian",
    ["Kumaoni"] = "south_asian",
    ["Magahi"] = "south_asian",
    ["Marwari"] = "south_asian",
    ["Mewari"] = "south_asian",
    ["Rajasthani"] = "south_asian",
    ["Saraiki"] = "south_asian",
    ["Saurashtra"] = "south_asian",
    ["Apatani"] = "himalayan",
    ["Ao"] = "himalayan",
    ["Angami"] = "himalayan",
    ["Lepcha"] = "himalayan",
    ["Limbu"] = "himalayan",
    ["Sherpa"] = "himalayan",
    ["Tamang"] = "himalayan",
    ["Tharu"] = "himalayan",
    ["Khowar"] = "himalayan",
    ["Shina"] = "himalayan",
    ["Pohnpeian"] = "pacific",
    ["Kosraean"] = "pacific",
    ["Yapese"] = "pacific",
    ["Nauruan"] = "pacific",
    ["Mokilese"] = "pacific",
    ["Pingelapese"] = "pacific",
    ["Woleaian"] = "pacific",
    ["Ulithian"] = "pacific",
    ["Tumbuka"] = "west_african",
    ["Yao"] = "west_african",
    ["Sena"] = "west_african",
    ["Lomwe"] = "west_african",
    ["Makonde"] = "west_african",
    ["Ndau"] = "west_african",
    ["Nyungwe"] = "west_african",
    ["Chuwabu"] = "west_african",
    ["Zuni"] = "americas",
    ["Keres"] = "americas",
    ["Tewa"] = "americas",
    ["Wampanoag"] = "americas",
    ["Chinook Jargon"] = "americas",
    ["Yurok"] = "americas",
    ["Washo"] = "americas",
    ["Halkomelem"] = "americas",
    ["Nuu-chah-nulth"] = "americas",
    ["Awa Pit"] = "americas",
    ["Barí"] = "americas",
    ["Chiquitano"] = "americas",
    ["Guambiano"] = "americas",
    ["Mapoyo"] = "americas",
    ["Panare"] = "americas",
    ["Pemon"] = "americas",
    ["Piapoco"] = "americas",
    ["Puinave"] = "americas",
    ["Shuar"] = "americas",
    ["Siona"] = "americas",
    ["Tucano"] = "americas",
    ["Warao"] = "americas",
    ["Wayuu"] = "americas",
    ["Xavante"] = "americas",
    ["Xerente"] = "americas",
    ["Yagua"] = "americas",
    ["Yanomami"] = "americas",
    ["Yanesha"] = "americas",
    ["Yine"] = "americas",
    ["Gullah"] = "americas",
    ["Nheengatu"] = "americas",
    ["Arvanitika"] = "european",
    ["Bats"] = "european",
    ["Dalecarlian"] = "european",
    ["Fala"] = "european",
    ["Gorani"] = "european",
    ["Kildin Sami"] = "european",
    ["Laz"] = "european",
    ["Lule Sami"] = "european",
    ["Meänkieli"] = "european",
    ["Northern Frisian"] = "european",
    ["Balti"] = "asian",
    ["Bhili"] = "asian",
    ["Boro"] = "asian",
    ["Burushaski"] = "asian",
    ["Chakma"] = "asian",
    ["Chittagonian"] = "asian",
    ["Gojri"] = "asian",
    ["Ho"] = "asian",
    ["Irula"] = "asian",
    ["Karbi"] = "asian",
    ["Kharia"] = "asian",
    ["Kinnauri"] = "asian",
    ["Kodava"] = "asian",
    ["Kolami"] = "asian",
    ["Korku"] = "asian",
    ["Koya"] = "asian",
    ["Kui"] = "asian",
    ["Kuvi"] = "asian",
    ["Kurukh"] = "asian",
    ["Ladakhi"] = "asian",
    ["Malto"] = "asian",
    ["Mandeali"] = "asian",
    ["Marma"] = "asian",
    ["Mru"] = "asian",
    ["Mundari"] = "asian",
    ["Paniya"] = "asian",
    ["Parji"] = "asian",
    ["Pnar"] = "asian",
    ["Rangpuri"] = "asian",
    ["Rakhine"] = "asian",
    ["Rengma"] = "asian",
    ["Rohingya"] = "asian",
    ["Sema"] = "asian",
    ["Sylheti"] = "asian",
    ["Tangkhul"] = "asian",
    ["Toda"] = "asian",
    ["Toto"] = "asian",
    ["Wa"] = "asian",
    ["Wancho"] = "asian",
    ["Zeme"] = "asian",
    ["Bubi"] = "west_african",
    ["Gamo"] = "west_african",
    ["Gedeo"] = "west_african",
    ["Hadiyya"] = "west_african",
    ["Haya"] = "west_african",
    ["Iraqw"] = "west_african",
    ["Kipsigis"] = "west_african",
    ["Luba-Katanga"] = "west_african",
    ["Maba"] = "west_african",
    ["Nandi"] = "west_african",
    ["Nyamwezi"] = "west_african",
    ["Rendille"] = "west_african",
    ["Anuta"] = "pacific",
    ["Arosi"] = "pacific",
    ["Drehu"] = "pacific",
    ["Kapingamarangi"] = "pacific",
    ["Mangareva"] = "pacific",
    ["Nakanai"] = "pacific",
    ["Niuafo'ou"] = "pacific",
    ["Nukuoro"] = "pacific",
    ["Pileni"] = "pacific",
    ["Rennellese"] = "pacific",
    ["Sikaiana"] = "pacific",
    ["Takuu"] = "pacific",
    ["Tikopia"] = "pacific",
    ["Tuvaluan"] = "pacific",
    ["Vaeakau-Taumako"] = "pacific",
    ["West Futuna"] = "pacific",
}

local function addedLanguageToJpn(word, language)
    local profile = addedLanguageProfiles[language] or "general"
    local w = u8((word or ""):lower(), {
        ["á"]="a",["à"]="a",["â"]="a",["ä"]="a",["ã"]="a",["å"]="a",["ā"]="a",["ă"]="a",["ą"]="a",
        ["é"]="e",["è"]="e",["ê"]="e",["ë"]="e",["ē"]="e",["ě"]="e",["ė"]="e",["ę"]="e",
        ["í"]="i",["ì"]="i",["î"]="i",["ï"]="i",["ī"]="i",["į"]="i",
        ["ó"]="o",["ò"]="o",["ô"]="o",["ö"]="o",["õ"]="o",["ō"]="o",["ő"]="o",
        ["ú"]="u",["ù"]="u",["û"]="u",["ü"]="u",["ū"]="u",["ů"]="u",["ű"]="u",
        ["ñ"]="ny",["ń"]="ny",["ň"]="ny",["ç"]="s",["š"]="sh",["ś"]="s",["ž"]="zh",["ź"]="z",["ż"]="z",
        ["č"]="ch",["ć"]="ch",["đ"]="d",["ð"]="d",["þ"]="th",["ł"]="w",["ŋ"]="ng",["ɛ"]="e",["ɔ"]="o",["ə"]="a",["ɨ"]="i",["ʉ"]="u",
        ["ɓ"]="b",["ɗ"]="d",["ƙ"]="k",["ƴ"]="y",["ɣ"]="g",["ɲ"]="ny",["ʃ"]="sh",["ʒ"]="zh",["ʔ"]="'",["’"]="'",["ʼ"]="'",["ʻ"]="'",
        ["а"]="a",["б"]="b",["в"]="v",["г"]="g",["д"]="d",["е"]="e",["ё"]="o",["ж"]="zh",["з"]="z",["и"]="i",["й"]="y",["к"]="k",["л"]="l",["м"]="m",["н"]="n",["о"]="o",["п"]="p",["р"]="r",["с"]="s",["т"]="t",["у"]="u",["ф"]="f",["х"]="kh",["ц"]="ts",["ч"]="ch",["ш"]="sh",["щ"]="shch",["ъ"]="",["ы"]="i",["ь"]="",["э"]="e",["ю"]="yu",["я"]="ya",["ә"]="a",["ғ"]="g",["қ"]="k",["ң"]="ng",["ө"]="o",["ү"]="u",["һ"]="h",
        ["अ"]="a",["आ"]="a",["इ"]="i",["ई"]="i",["उ"]="u",["ऊ"]="u",["ए"]="e",["ऐ"]="ai",["ओ"]="o",["औ"]="au",["क"]="k",["ख"]="kh",["ग"]="g",["घ"]="gh",["च"]="ch",["छ"]="ch",["ज"]="j",["झ"]="jh",["ट"]="t",["ठ"]="th",["ड"]="d",["ढ"]="dh",["ण"]="n",["त"]="t",["थ"]="th",["द"]="d",["ध"]="dh",["न"]="n",["प"]="p",["फ"]="ph",["ब"]="b",["भ"]="bh",["म"]="m",["य"]="y",["र"]="r",["ल"]="l",["व"]="v",["श"]="sh",["ष"]="sh",["स"]="s",["ह"]="h",["ं"]="n",["ँ"]="n",["्"]="",["़"]="",
        ["া"]="a",["ি"]="i",["ী"]="i",["ু"]="u",["ূ"]="u",["ে"]="e",["ৈ"]="ai",["ো"]="o",["ৌ"]="au",["ক"]="k",["খ"]="kh",["গ"]="g",["ঘ"]="gh",["চ"]="ch",["ছ"]="ch",["জ"]="j",["ঝ"]="jh",["ট"]="t",["ঠ"]="th",["ড"]="d",["ঢ"]="dh",["ণ"]="n",["ত"]="t",["থ"]="th",["দ"]="d",["ধ"]="dh",["ন"]="n",["প"]="p",["ফ"]="ph",["ব"]="b",["ভ"]="bh",["ম"]="m",["য"]="j",["র"]="r",["ল"]="l",["শ"]="sh",["ষ"]="sh",["স"]="s",["হ"]="h",["ং"]="ng",["্"]=""
    }, "[a-z']")
    local rules = {
        "TCH","CH", "DZH","DZ", "SHCH","SH", "TCH","CH", "PH","F", "QU","KW",
        "NY","NY", "NG","N", "ZH","Z", "CH","CH", "SH","SH", "TS","TS", "DZ","DZ"
    }
    if profile == "caucasus" then
        rules = {"SHCH","SH", "ZH","Z", "KH","H", "GH","G", "TS","TS", "DZ","DZ", "CH","CH", "Q","K", "X","H", "PH","F"}
    elseif profile == "west_african" then
        rules = {"GB","B", "KP","P", "NY","NY", "NG","N", "TSH","CH", "SH","SH", "CH","CH", "GH","G", "Ɔ","O", "Ɛ","E"}
    elseif profile == "south_asian" then
        rules = {"CHH","CH", "JHH","J", "KH","H", "GH","G", "TH","T", "DH","D", "PH","F", "BH","B", "SH","SH", "CH","CH", "Q","K"}
    elseif profile == "himalayan" then
        rules = {"SHCH","SH", "KH","H", "GH","G", "PH","F", "TSH","CH", "DZ","DZ", "TS","TS", "NG","N", "NY","NY"}
    elseif profile == "pacific" then
        rules = {"NG","N", "WH","W", "GH","G", "PH","F", "CH","CH", "SH","SH", "TS","TS", "DZ","DZ"}
    elseif profile == "americas" then
        rules = {"TL","T", "TZ","TS", "TSH","CH", "CH","CH", "SH","SH", "NY","NY", "NG","N", "X","H", "QU","KW"}
    elseif profile == "european" then
        rules = {"SCH","SH", "CH","CH", "ZH","Z", "SH","SH", "TS","TS", "DZ","DZ", "KH","H", "GH","G", "QU","KW"}
    elseif profile == "asian" then
        rules = {"CHH","CH", "KH","H", "GH","G", "NG","N", "NY","NY", "SH","SH", "TS","TS", "DZ","DZ", "PH","F"}
    end
    w = rep(w, rules)
    w = w:upper()
    w = rep(w, {"PH","F", "QU","KW", "Q","K", "X","H", "V","B", "L","R", "JH","J", "KH","H", "GH","G"})
    return assemble(w, "expansion")
end


-- Dedicated callable entry points for the 200 additional languages.
function added001_abazaToJpn(w) return addedLanguageToJpn(w, "Abaza") end
function added002_adygheToJpn(w) return addedLanguageToJpn(w, "Adyghe") end
function added003_kabardianToJpn(w) return addedLanguageToJpn(w, "Kabardian") end
function added004_ingushToJpn(w) return addedLanguageToJpn(w, "Ingush") end
function added005_lezgianToJpn(w) return addedLanguageToJpn(w, "Lezgian") end
function added006_lakToJpn(w) return addedLanguageToJpn(w, "Lak") end
function added007_dargwaToJpn(w) return addedLanguageToJpn(w, "Dargwa") end
function added008_tabasaranToJpn(w) return addedLanguageToJpn(w, "Tabasaran") end
function added009_aghulToJpn(w) return addedLanguageToJpn(w, "Aghul") end
function added010_rutulToJpn(w) return addedLanguageToJpn(w, "Rutul") end
function added011_tsakhurToJpn(w) return addedLanguageToJpn(w, "Tsakhur") end
function added012_udiToJpn(w) return addedLanguageToJpn(w, "Udi") end
function added013_archiToJpn(w) return addedLanguageToJpn(w, "Archi") end
function added014_tsezToJpn(w) return addedLanguageToJpn(w, "Tsez") end
function added015_andiToJpn(w) return addedLanguageToJpn(w, "Andi") end
function added016_akhvakhToJpn(w) return addedLanguageToJpn(w, "Akhvakh") end
function added017_tindiToJpn(w) return addedLanguageToJpn(w, "Tindi") end
function added018_karataToJpn(w) return addedLanguageToJpn(w, "Karata") end
function added019_botlikhToJpn(w) return addedLanguageToJpn(w, "Botlikh") end
function added020_godoberiToJpn(w) return addedLanguageToJpn(w, "Godoberi") end
function added021_bagvalalToJpn(w) return addedLanguageToJpn(w, "Bagvalal") end
function added022_chamalalToJpn(w) return addedLanguageToJpn(w, "Chamalal") end
function added023_hinuqToJpn(w) return addedLanguageToJpn(w, "Hinuq") end
function added024_khwarshiToJpn(w) return addedLanguageToJpn(w, "Khwarshi") end
function added025_bezhtaToJpn(w) return addedLanguageToJpn(w, "Bezhta") end
function added026_krioToJpn(w) return addedLanguageToJpn(w, "Krio") end
function added027_kusaalToJpn(w) return addedLanguageToJpn(w, "Kusaal") end
function added028_nzemaToJpn(w) return addedLanguageToJpn(w, "Nzema") end
function added029_ga_adangbeToJpn(w) return addedLanguageToJpn(w, "Ga-Adangbe") end
function added030_gurenToJpn(w) return addedLanguageToJpn(w, "Gurenɛ") end
function added031_lomaToJpn(w) return addedLanguageToJpn(w, "Loma") end
function added032_vaiToJpn(w) return addedLanguageToJpn(w, "Vai") end
function added033_susuToJpn(w) return addedLanguageToJpn(w, "Susu") end
function added034_kissiToJpn(w) return addedLanguageToJpn(w, "Kissi") end
function added035_konoToJpn(w) return addedLanguageToJpn(w, "Kono") end
function added036_limbaToJpn(w) return addedLanguageToJpn(w, "Limba") end
function added037_mambilaToJpn(w) return addedLanguageToJpn(w, "Mambila") end
function added038_jolaToJpn(w) return addedLanguageToJpn(w, "Jola") end
function added039_sererToJpn(w) return addedLanguageToJpn(w, "Serer") end
function added040_manjakToJpn(w) return addedLanguageToJpn(w, "Manjak") end
function added041_balantaToJpn(w) return addedLanguageToJpn(w, "Balanta") end
function added042_badyaraToJpn(w) return addedLanguageToJpn(w, "Badyara") end
function added043_noonToJpn(w) return addedLanguageToJpn(w, "Noon") end
function added044_safalibaToJpn(w) return addedLanguageToJpn(w, "Safaliba") end
function added045_wasaToJpn(w) return addedLanguageToJpn(w, "Wasa") end
function added046_gonjaToJpn(w) return addedLanguageToJpn(w, "Gonja") end
function added047_konkombaToJpn(w) return addedLanguageToJpn(w, "Konkomba") end
function added048_bissaToJpn(w) return addedLanguageToJpn(w, "Bissa") end
function added049_tokelauanToJpn(w) return addedLanguageToJpn(w, "Tokelauan") end
function added050_rapa_nuiToJpn(w) return addedLanguageToJpn(w, "Rapa Nui") end
function added051_awadhiToJpn(w) return addedLanguageToJpn(w, "Awadhi") end
function added052_bagriToJpn(w) return addedLanguageToJpn(w, "Bagri") end
function added053_bajjikaToJpn(w) return addedLanguageToJpn(w, "Bajjika") end
function added054_bundeliToJpn(w) return addedLanguageToJpn(w, "Bundeli") end
function added055_chhattisgarhiToJpn(w) return addedLanguageToJpn(w, "Chhattisgarhi") end
function added056_garhwaliToJpn(w) return addedLanguageToJpn(w, "Garhwali") end
function added057_haryanviToJpn(w) return addedLanguageToJpn(w, "Haryanvi") end
function added058_kangriToJpn(w) return addedLanguageToJpn(w, "Kangri") end
function added059_kumaoniToJpn(w) return addedLanguageToJpn(w, "Kumaoni") end
function added060_magahiToJpn(w) return addedLanguageToJpn(w, "Magahi") end
function added061_marwariToJpn(w) return addedLanguageToJpn(w, "Marwari") end
function added062_mewariToJpn(w) return addedLanguageToJpn(w, "Mewari") end
function added063_rajasthaniToJpn(w) return addedLanguageToJpn(w, "Rajasthani") end
function added064_saraikiToJpn(w) return addedLanguageToJpn(w, "Saraiki") end
function added065_saurashtraToJpn(w) return addedLanguageToJpn(w, "Saurashtra") end
function added066_apataniToJpn(w) return addedLanguageToJpn(w, "Apatani") end
function added067_aoToJpn(w) return addedLanguageToJpn(w, "Ao") end
function added068_angamiToJpn(w) return addedLanguageToJpn(w, "Angami") end
function added069_lepchaToJpn(w) return addedLanguageToJpn(w, "Lepcha") end
function added070_limbuToJpn(w) return addedLanguageToJpn(w, "Limbu") end
function added071_sherpaToJpn(w) return addedLanguageToJpn(w, "Sherpa") end
function added072_tamangToJpn(w) return addedLanguageToJpn(w, "Tamang") end
function added073_tharuToJpn(w) return addedLanguageToJpn(w, "Tharu") end
function added074_khowarToJpn(w) return addedLanguageToJpn(w, "Khowar") end
function added075_shinaToJpn(w) return addedLanguageToJpn(w, "Shina") end
function added076_pohnpeianToJpn(w) return addedLanguageToJpn(w, "Pohnpeian") end
function added077_kosraeanToJpn(w) return addedLanguageToJpn(w, "Kosraean") end
function added078_yapeseToJpn(w) return addedLanguageToJpn(w, "Yapese") end
function added079_nauruanToJpn(w) return addedLanguageToJpn(w, "Nauruan") end
function added080_mokileseToJpn(w) return addedLanguageToJpn(w, "Mokilese") end
function added081_pingelapeseToJpn(w) return addedLanguageToJpn(w, "Pingelapese") end
function added082_woleaianToJpn(w) return addedLanguageToJpn(w, "Woleaian") end
function added083_ulithianToJpn(w) return addedLanguageToJpn(w, "Ulithian") end
function added084_tumbukaToJpn(w) return addedLanguageToJpn(w, "Tumbuka") end
function added085_yaoToJpn(w) return addedLanguageToJpn(w, "Yao") end
function added086_senaToJpn(w) return addedLanguageToJpn(w, "Sena") end
function added087_lomweToJpn(w) return addedLanguageToJpn(w, "Lomwe") end
function added088_makondeToJpn(w) return addedLanguageToJpn(w, "Makonde") end
function added089_ndauToJpn(w) return addedLanguageToJpn(w, "Ndau") end
function added090_nyungweToJpn(w) return addedLanguageToJpn(w, "Nyungwe") end
function added091_chuwabuToJpn(w) return addedLanguageToJpn(w, "Chuwabu") end
function added092_zuniToJpn(w) return addedLanguageToJpn(w, "Zuni") end
function added093_keresToJpn(w) return addedLanguageToJpn(w, "Keres") end
function added094_tewaToJpn(w) return addedLanguageToJpn(w, "Tewa") end
function added095_wampanoagToJpn(w) return addedLanguageToJpn(w, "Wampanoag") end
function added096_chinook_jargonToJpn(w) return addedLanguageToJpn(w, "Chinook Jargon") end
function added097_yurokToJpn(w) return addedLanguageToJpn(w, "Yurok") end
function added098_washoToJpn(w) return addedLanguageToJpn(w, "Washo") end
function added099_halkomelemToJpn(w) return addedLanguageToJpn(w, "Halkomelem") end
function added100_nuu_chah_nulthToJpn(w) return addedLanguageToJpn(w, "Nuu-chah-nulth") end
function added101_awa_pitToJpn(w) return addedLanguageToJpn(w, "Awa Pit") end
function added102_bariToJpn(w) return addedLanguageToJpn(w, "Barí") end
function added103_chiquitanoToJpn(w) return addedLanguageToJpn(w, "Chiquitano") end
function added104_guambianoToJpn(w) return addedLanguageToJpn(w, "Guambiano") end
function added105_mapoyoToJpn(w) return addedLanguageToJpn(w, "Mapoyo") end
function added106_panareToJpn(w) return addedLanguageToJpn(w, "Panare") end
function added107_pemonToJpn(w) return addedLanguageToJpn(w, "Pemon") end
function added108_piapocoToJpn(w) return addedLanguageToJpn(w, "Piapoco") end
function added109_puinaveToJpn(w) return addedLanguageToJpn(w, "Puinave") end
function added110_shuarToJpn(w) return addedLanguageToJpn(w, "Shuar") end
function added111_sionaToJpn(w) return addedLanguageToJpn(w, "Siona") end
function added112_tucanoToJpn(w) return addedLanguageToJpn(w, "Tucano") end
function added113_waraoToJpn(w) return addedLanguageToJpn(w, "Warao") end
function added114_wayuuToJpn(w) return addedLanguageToJpn(w, "Wayuu") end
function added115_xavanteToJpn(w) return addedLanguageToJpn(w, "Xavante") end
function added116_xerenteToJpn(w) return addedLanguageToJpn(w, "Xerente") end
function added117_yaguaToJpn(w) return addedLanguageToJpn(w, "Yagua") end
function added118_yanomamiToJpn(w) return addedLanguageToJpn(w, "Yanomami") end
function added119_yaneshaToJpn(w) return addedLanguageToJpn(w, "Yanesha") end
function added120_yineToJpn(w) return addedLanguageToJpn(w, "Yine") end
function added121_gullahToJpn(w) return addedLanguageToJpn(w, "Gullah") end
function added122_nheengatuToJpn(w) return addedLanguageToJpn(w, "Nheengatu") end
function added123_arvanitikaToJpn(w) return addedLanguageToJpn(w, "Arvanitika") end
function added124_batsToJpn(w) return addedLanguageToJpn(w, "Bats") end
function added125_dalecarlianToJpn(w) return addedLanguageToJpn(w, "Dalecarlian") end
function added126_falaToJpn(w) return addedLanguageToJpn(w, "Fala") end
function added127_goraniToJpn(w) return addedLanguageToJpn(w, "Gorani") end
function added128_kildin_samiToJpn(w) return addedLanguageToJpn(w, "Kildin Sami") end
function added129_lazToJpn(w) return addedLanguageToJpn(w, "Laz") end
function added130_lule_samiToJpn(w) return addedLanguageToJpn(w, "Lule Sami") end
function added131_meankieliToJpn(w) return addedLanguageToJpn(w, "Meänkieli") end
function added132_northern_frisianToJpn(w) return addedLanguageToJpn(w, "Northern Frisian") end
function added133_baltiToJpn(w) return addedLanguageToJpn(w, "Balti") end
function added134_bhiliToJpn(w) return addedLanguageToJpn(w, "Bhili") end
function added135_boroToJpn(w) return addedLanguageToJpn(w, "Boro") end
function added136_burushaskiToJpn(w) return addedLanguageToJpn(w, "Burushaski") end
function added137_chakmaToJpn(w) return addedLanguageToJpn(w, "Chakma") end
function added138_chittagonianToJpn(w) return addedLanguageToJpn(w, "Chittagonian") end
function added139_gojriToJpn(w) return addedLanguageToJpn(w, "Gojri") end
function added140_hoToJpn(w) return addedLanguageToJpn(w, "Ho") end
function added141_irulaToJpn(w) return addedLanguageToJpn(w, "Irula") end
function added142_karbiToJpn(w) return addedLanguageToJpn(w, "Karbi") end
function added143_khariaToJpn(w) return addedLanguageToJpn(w, "Kharia") end
function added144_kinnauriToJpn(w) return addedLanguageToJpn(w, "Kinnauri") end
function added145_kodavaToJpn(w) return addedLanguageToJpn(w, "Kodava") end
function added146_kolamiToJpn(w) return addedLanguageToJpn(w, "Kolami") end
function added147_korkuToJpn(w) return addedLanguageToJpn(w, "Korku") end
function added148_koyaToJpn(w) return addedLanguageToJpn(w, "Koya") end
function added149_kuiToJpn(w) return addedLanguageToJpn(w, "Kui") end
function added150_kuviToJpn(w) return addedLanguageToJpn(w, "Kuvi") end
function added151_kurukhToJpn(w) return addedLanguageToJpn(w, "Kurukh") end
function added152_ladakhiToJpn(w) return addedLanguageToJpn(w, "Ladakhi") end
function added153_maltoToJpn(w) return addedLanguageToJpn(w, "Malto") end
function added154_mandealiToJpn(w) return addedLanguageToJpn(w, "Mandeali") end
function added155_marmaToJpn(w) return addedLanguageToJpn(w, "Marma") end
function added156_mruToJpn(w) return addedLanguageToJpn(w, "Mru") end
function added157_mundariToJpn(w) return addedLanguageToJpn(w, "Mundari") end
function added158_paniyaToJpn(w) return addedLanguageToJpn(w, "Paniya") end
function added159_parjiToJpn(w) return addedLanguageToJpn(w, "Parji") end
function added160_pnarToJpn(w) return addedLanguageToJpn(w, "Pnar") end
function added161_rangpuriToJpn(w) return addedLanguageToJpn(w, "Rangpuri") end
function added162_rakhineToJpn(w) return addedLanguageToJpn(w, "Rakhine") end
function added163_rengmaToJpn(w) return addedLanguageToJpn(w, "Rengma") end
function added164_rohingyaToJpn(w) return addedLanguageToJpn(w, "Rohingya") end
function added165_semaToJpn(w) return addedLanguageToJpn(w, "Sema") end
function added166_sylhetiToJpn(w) return addedLanguageToJpn(w, "Sylheti") end
function added167_tangkhulToJpn(w) return addedLanguageToJpn(w, "Tangkhul") end
function added168_todaToJpn(w) return addedLanguageToJpn(w, "Toda") end
function added169_totoToJpn(w) return addedLanguageToJpn(w, "Toto") end
function added170_waToJpn(w) return addedLanguageToJpn(w, "Wa") end
function added171_wanchoToJpn(w) return addedLanguageToJpn(w, "Wancho") end
function added172_zemeToJpn(w) return addedLanguageToJpn(w, "Zeme") end
function added173_bubiToJpn(w) return addedLanguageToJpn(w, "Bubi") end
function added174_gamoToJpn(w) return addedLanguageToJpn(w, "Gamo") end
function added175_gedeoToJpn(w) return addedLanguageToJpn(w, "Gedeo") end
function added176_hadiyyaToJpn(w) return addedLanguageToJpn(w, "Hadiyya") end
function added177_hayaToJpn(w) return addedLanguageToJpn(w, "Haya") end
function added178_iraqwToJpn(w) return addedLanguageToJpn(w, "Iraqw") end
function added179_kipsigisToJpn(w) return addedLanguageToJpn(w, "Kipsigis") end
function added180_luba_katangaToJpn(w) return addedLanguageToJpn(w, "Luba-Katanga") end
function added181_mabaToJpn(w) return addedLanguageToJpn(w, "Maba") end
function added182_nandiToJpn(w) return addedLanguageToJpn(w, "Nandi") end
function added183_nyamweziToJpn(w) return addedLanguageToJpn(w, "Nyamwezi") end
function added184_rendilleToJpn(w) return addedLanguageToJpn(w, "Rendille") end
function added185_anutaToJpn(w) return addedLanguageToJpn(w, "Anuta") end
function added186_arosiToJpn(w) return addedLanguageToJpn(w, "Arosi") end
function added187_drehuToJpn(w) return addedLanguageToJpn(w, "Drehu") end
function added188_kapingamarangiToJpn(w) return addedLanguageToJpn(w, "Kapingamarangi") end
function added189_mangarevaToJpn(w) return addedLanguageToJpn(w, "Mangareva") end
function added190_nakanaiToJpn(w) return addedLanguageToJpn(w, "Nakanai") end
function added191_niuafo_ouToJpn(w) return addedLanguageToJpn(w, "Niuafo'ou") end
function added192_nukuoroToJpn(w) return addedLanguageToJpn(w, "Nukuoro") end
function added193_pileniToJpn(w) return addedLanguageToJpn(w, "Pileni") end
function added194_rennelleseToJpn(w) return addedLanguageToJpn(w, "Rennellese") end
function added195_sikaianaToJpn(w) return addedLanguageToJpn(w, "Sikaiana") end
function added196_takuuToJpn(w) return addedLanguageToJpn(w, "Takuu") end
function added197_tikopiaToJpn(w) return addedLanguageToJpn(w, "Tikopia") end
function added198_tuvaluanToJpn(w) return addedLanguageToJpn(w, "Tuvaluan") end
function added199_vaeakau_taumakoToJpn(w) return addedLanguageToJpn(w, "Vaeakau-Taumako") end
function added200_west_futunaToJpn(w) return addedLanguageToJpn(w, "West Futuna") end

fnMap["Abaza"] = added001_abazaToJpn
fnMap["Adyghe"] = added002_adygheToJpn
fnMap["Kabardian"] = added003_kabardianToJpn
fnMap["Ingush"] = added004_ingushToJpn
fnMap["Lezgian"] = added005_lezgianToJpn
fnMap["Lak"] = added006_lakToJpn
fnMap["Dargwa"] = added007_dargwaToJpn
fnMap["Tabasaran"] = added008_tabasaranToJpn
fnMap["Aghul"] = added009_aghulToJpn
fnMap["Rutul"] = added010_rutulToJpn
fnMap["Tsakhur"] = added011_tsakhurToJpn
fnMap["Udi"] = added012_udiToJpn
fnMap["Archi"] = added013_archiToJpn
fnMap["Tsez"] = added014_tsezToJpn
fnMap["Andi"] = added015_andiToJpn
fnMap["Akhvakh"] = added016_akhvakhToJpn
fnMap["Tindi"] = added017_tindiToJpn
fnMap["Karata"] = added018_karataToJpn
fnMap["Botlikh"] = added019_botlikhToJpn
fnMap["Godoberi"] = added020_godoberiToJpn
fnMap["Bagvalal"] = added021_bagvalalToJpn
fnMap["Chamalal"] = added022_chamalalToJpn
fnMap["Hinuq"] = added023_hinuqToJpn
fnMap["Khwarshi"] = added024_khwarshiToJpn
fnMap["Bezhta"] = added025_bezhtaToJpn
fnMap["Krio"] = added026_krioToJpn
fnMap["Kusaal"] = added027_kusaalToJpn
fnMap["Nzema"] = added028_nzemaToJpn
fnMap["Ga-Adangbe"] = added029_ga_adangbeToJpn
fnMap["Gurenɛ"] = added030_gurenToJpn
fnMap["Loma"] = added031_lomaToJpn
fnMap["Vai"] = added032_vaiToJpn
fnMap["Susu"] = added033_susuToJpn
fnMap["Kissi"] = added034_kissiToJpn
fnMap["Kono"] = added035_konoToJpn
fnMap["Limba"] = added036_limbaToJpn
fnMap["Mambila"] = added037_mambilaToJpn
fnMap["Jola"] = added038_jolaToJpn
fnMap["Serer"] = added039_sererToJpn
fnMap["Manjak"] = added040_manjakToJpn
fnMap["Balanta"] = added041_balantaToJpn
fnMap["Badyara"] = added042_badyaraToJpn
fnMap["Noon"] = added043_noonToJpn
fnMap["Safaliba"] = added044_safalibaToJpn
fnMap["Wasa"] = added045_wasaToJpn
fnMap["Gonja"] = added046_gonjaToJpn
fnMap["Konkomba"] = added047_konkombaToJpn
fnMap["Bissa"] = added048_bissaToJpn
fnMap["Tokelauan"] = added049_tokelauanToJpn
fnMap["Rapa Nui"] = added050_rapa_nuiToJpn
fnMap["Awadhi"] = added051_awadhiToJpn
fnMap["Bagri"] = added052_bagriToJpn
fnMap["Bajjika"] = added053_bajjikaToJpn
fnMap["Bundeli"] = added054_bundeliToJpn
fnMap["Chhattisgarhi"] = added055_chhattisgarhiToJpn
fnMap["Garhwali"] = added056_garhwaliToJpn
fnMap["Haryanvi"] = added057_haryanviToJpn
fnMap["Kangri"] = added058_kangriToJpn
fnMap["Kumaoni"] = added059_kumaoniToJpn
fnMap["Magahi"] = added060_magahiToJpn
fnMap["Marwari"] = added061_marwariToJpn
fnMap["Mewari"] = added062_mewariToJpn
fnMap["Rajasthani"] = added063_rajasthaniToJpn
fnMap["Saraiki"] = added064_saraikiToJpn
fnMap["Saurashtra"] = added065_saurashtraToJpn
fnMap["Apatani"] = added066_apataniToJpn
fnMap["Ao"] = added067_aoToJpn
fnMap["Angami"] = added068_angamiToJpn
fnMap["Lepcha"] = added069_lepchaToJpn
fnMap["Limbu"] = added070_limbuToJpn
fnMap["Sherpa"] = added071_sherpaToJpn
fnMap["Tamang"] = added072_tamangToJpn
fnMap["Tharu"] = added073_tharuToJpn
fnMap["Khowar"] = added074_khowarToJpn
fnMap["Shina"] = added075_shinaToJpn
fnMap["Pohnpeian"] = added076_pohnpeianToJpn
fnMap["Kosraean"] = added077_kosraeanToJpn
fnMap["Yapese"] = added078_yapeseToJpn
fnMap["Nauruan"] = added079_nauruanToJpn
fnMap["Mokilese"] = added080_mokileseToJpn
fnMap["Pingelapese"] = added081_pingelapeseToJpn
fnMap["Woleaian"] = added082_woleaianToJpn
fnMap["Ulithian"] = added083_ulithianToJpn
fnMap["Tumbuka"] = added084_tumbukaToJpn
fnMap["Yao"] = added085_yaoToJpn
fnMap["Sena"] = added086_senaToJpn
fnMap["Lomwe"] = added087_lomweToJpn
fnMap["Makonde"] = added088_makondeToJpn
fnMap["Ndau"] = added089_ndauToJpn
fnMap["Nyungwe"] = added090_nyungweToJpn
fnMap["Chuwabu"] = added091_chuwabuToJpn
fnMap["Zuni"] = added092_zuniToJpn
fnMap["Keres"] = added093_keresToJpn
fnMap["Tewa"] = added094_tewaToJpn
fnMap["Wampanoag"] = added095_wampanoagToJpn
fnMap["Chinook Jargon"] = added096_chinook_jargonToJpn
fnMap["Yurok"] = added097_yurokToJpn
fnMap["Washo"] = added098_washoToJpn
fnMap["Halkomelem"] = added099_halkomelemToJpn
fnMap["Nuu-chah-nulth"] = added100_nuu_chah_nulthToJpn
fnMap["Awa Pit"] = added101_awa_pitToJpn
fnMap["Barí"] = added102_bariToJpn
fnMap["Chiquitano"] = added103_chiquitanoToJpn
fnMap["Guambiano"] = added104_guambianoToJpn
fnMap["Mapoyo"] = added105_mapoyoToJpn
fnMap["Panare"] = added106_panareToJpn
fnMap["Pemon"] = added107_pemonToJpn
fnMap["Piapoco"] = added108_piapocoToJpn
fnMap["Puinave"] = added109_puinaveToJpn
fnMap["Shuar"] = added110_shuarToJpn
fnMap["Siona"] = added111_sionaToJpn
fnMap["Tucano"] = added112_tucanoToJpn
fnMap["Warao"] = added113_waraoToJpn
fnMap["Wayuu"] = added114_wayuuToJpn
fnMap["Xavante"] = added115_xavanteToJpn
fnMap["Xerente"] = added116_xerenteToJpn
fnMap["Yagua"] = added117_yaguaToJpn
fnMap["Yanomami"] = added118_yanomamiToJpn
fnMap["Yanesha"] = added119_yaneshaToJpn
fnMap["Yine"] = added120_yineToJpn
fnMap["Gullah"] = added121_gullahToJpn
fnMap["Nheengatu"] = added122_nheengatuToJpn
fnMap["Arvanitika"] = added123_arvanitikaToJpn
fnMap["Bats"] = added124_batsToJpn
fnMap["Dalecarlian"] = added125_dalecarlianToJpn
fnMap["Fala"] = added126_falaToJpn
fnMap["Gorani"] = added127_goraniToJpn
fnMap["Kildin Sami"] = added128_kildin_samiToJpn
fnMap["Laz"] = added129_lazToJpn
fnMap["Lule Sami"] = added130_lule_samiToJpn
fnMap["Meänkieli"] = added131_meankieliToJpn
fnMap["Northern Frisian"] = added132_northern_frisianToJpn
fnMap["Balti"] = added133_baltiToJpn
fnMap["Bhili"] = added134_bhiliToJpn
fnMap["Boro"] = added135_boroToJpn
fnMap["Burushaski"] = added136_burushaskiToJpn
fnMap["Chakma"] = added137_chakmaToJpn
fnMap["Chittagonian"] = added138_chittagonianToJpn
fnMap["Gojri"] = added139_gojriToJpn
fnMap["Ho"] = added140_hoToJpn
fnMap["Irula"] = added141_irulaToJpn
fnMap["Karbi"] = added142_karbiToJpn
fnMap["Kharia"] = added143_khariaToJpn
fnMap["Kinnauri"] = added144_kinnauriToJpn
fnMap["Kodava"] = added145_kodavaToJpn
fnMap["Kolami"] = added146_kolamiToJpn
fnMap["Korku"] = added147_korkuToJpn
fnMap["Koya"] = added148_koyaToJpn
fnMap["Kui"] = added149_kuiToJpn
fnMap["Kuvi"] = added150_kuviToJpn
fnMap["Kurukh"] = added151_kurukhToJpn
fnMap["Ladakhi"] = added152_ladakhiToJpn
fnMap["Malto"] = added153_maltoToJpn
fnMap["Mandeali"] = added154_mandealiToJpn
fnMap["Marma"] = added155_marmaToJpn
fnMap["Mru"] = added156_mruToJpn
fnMap["Mundari"] = added157_mundariToJpn
fnMap["Paniya"] = added158_paniyaToJpn
fnMap["Parji"] = added159_parjiToJpn
fnMap["Pnar"] = added160_pnarToJpn
fnMap["Rangpuri"] = added161_rangpuriToJpn
fnMap["Rakhine"] = added162_rakhineToJpn
fnMap["Rengma"] = added163_rengmaToJpn
fnMap["Rohingya"] = added164_rohingyaToJpn
fnMap["Sema"] = added165_semaToJpn
fnMap["Sylheti"] = added166_sylhetiToJpn
fnMap["Tangkhul"] = added167_tangkhulToJpn
fnMap["Toda"] = added168_todaToJpn
fnMap["Toto"] = added169_totoToJpn
fnMap["Wa"] = added170_waToJpn
fnMap["Wancho"] = added171_wanchoToJpn
fnMap["Zeme"] = added172_zemeToJpn
fnMap["Bubi"] = added173_bubiToJpn
fnMap["Gamo"] = added174_gamoToJpn
fnMap["Gedeo"] = added175_gedeoToJpn
fnMap["Hadiyya"] = added176_hadiyyaToJpn
fnMap["Haya"] = added177_hayaToJpn
fnMap["Iraqw"] = added178_iraqwToJpn
fnMap["Kipsigis"] = added179_kipsigisToJpn
fnMap["Luba-Katanga"] = added180_luba_katangaToJpn
fnMap["Maba"] = added181_mabaToJpn
fnMap["Nandi"] = added182_nandiToJpn
fnMap["Nyamwezi"] = added183_nyamweziToJpn
fnMap["Rendille"] = added184_rendilleToJpn
fnMap["Anuta"] = added185_anutaToJpn
fnMap["Arosi"] = added186_arosiToJpn
fnMap["Drehu"] = added187_drehuToJpn
fnMap["Kapingamarangi"] = added188_kapingamarangiToJpn
fnMap["Mangareva"] = added189_mangarevaToJpn
fnMap["Nakanai"] = added190_nakanaiToJpn
fnMap["Niuafo'ou"] = added191_niuafo_ouToJpn
fnMap["Nukuoro"] = added192_nukuoroToJpn
fnMap["Pileni"] = added193_pileniToJpn
fnMap["Rennellese"] = added194_rennelleseToJpn
fnMap["Sikaiana"] = added195_sikaianaToJpn
fnMap["Takuu"] = added196_takuuToJpn
fnMap["Tikopia"] = added197_tikopiaToJpn
fnMap["Tuvaluan"] = added198_tuvaluanToJpn
fnMap["Vaeakau-Taumako"] = added199_vaeakau_taumakoToJpn
fnMap["West Futuna"] = added200_west_futunaToJpn

local function convertWordRaw(w, m, nw, outSys)
    local cus = w:match("^%[.-=(.-)%]$"); if cus then return { cus } end
    -- Keep Korean Hangul syllable structure (initial, vowel, batchim and
    -- common liaison/assimilation) instead of routing it through Japanese romaji.
    if m == "Korean" and outSys ~= "Japanese (SynthV Phonemes)" then
        local native = hangulToKoreanNative(w)
        if native then return native end
    end
    -- Spanish gets its own orthography-to-phoneme analysis for every non-Japanese
    -- SynthV bank; dialect switches remain meaningful (seseo/ceceo, yeismo, etc.).
    if m:find("^ES:") and outSys ~= "Japanese (SynthV Phonemes)" then
        return spanishToNative(w, ({["ES: LatAm"]="Latin American",["ES: Castilian"]="Castilian",["ES: Rioplatense"]="Rioplatense",["ES: Caribbean"]="Caribbean"})[m] or "Latin American")
    end
    if m == "English" and outSys == "Mandarin Chinese (SynthV Phonemes)" then return englishToChinese(w, nw)
    elseif m == "English" then return engToJpn(w, nw)
    elseif fnMap[m] then return fnMap[m](w)
    elseif m == "Slavic: Auto" or m == "Russian" or m == "Ukrainian" or m == "Belarusian" then return slavicToJpn(w, m == "Slavic: Auto" and "Auto-Detect" or m)
    elseif m:find("^ES:") then return spaToJpn(w, ({["ES: LatAm"]="Latin American",["ES: Castilian"]="Castilian",["ES: Rioplatense"]="Rioplatense",["ES: Caribbean"]="Caribbean"})[m] or "Latin American")
    elseif m:find("^PT:") then return porToJpn(w, m == "PT: Brazil")
    elseif m:find("^FR:") then return fraToJpn(w, ({["FR: Spoken"]="Standard Spoken",["FR: Sung"]="Standard Sung",["FR: Canadian"]="Canadian Spoken",["FR: Can. Sung"]="Canadian Sung"})[m] or "Standard Spoken", nw)
    elseif m:find("^DE:") then return gerToJpn(w, ({["DE: Standard"]="Standard",["DE: Austrian"]="Austrian / Bavarian",["DE: Swiss"]="Swiss"})[m] or "Standard")
    elseif m == "Swedish" or m == "Norwegian" then return scandToJpn(w, m == "Norwegian")
    elseif m == "Mandarin" or m == "Cantonese" then return chnToJpn(w, m == "Cantonese")
    elseif m:find("^AR:") then return araToJpn(w, m:sub(5))
    elseif m:find("^VI:") then return vieToJpn(w, m == "VI: Saigon") end
    return {}
end

-- Recover /l/ versus /r/ when a legacy source adapter has collapsed both to
-- the Japanese flap token. Native Korean/Spanish and Mandarin-English paths
-- are already target-aware and are left untouched.
local function convertWord(w, m, nw, outSys)
    local phones = convertWordRaw(w, m, nw, outSys)
    if outSys == "Japanese (SynthV Phonemes)"
        or (m == "Korean" and outSys == "Korean (SynthV Phonemes)")
        or (m:find("^ES:") and outSys == "Spanish (SynthV Phonemes)")
        or (m == "English" and outSys == "Mandarin Chinese (SynthV Phonemes)") then
        return phones
    end
    local liquidSpellings = {}
    for ch in (w or ""):lower():gmatch("[rl]") do liquidSpellings[#liquidSpellings+1] = ch end
    local liquidIndex, repaired = 0, {}
    for _, syllable in ipairs(phones) do
        if syllable:match("^@[A-Z][A-Z]@") then
            repaired[#repaired+1] = syllable
        else
            local out = {}
            for token in syllable:gmatch("%S+") do
                if token == "4" or token == "4'" then
                    liquidIndex = liquidIndex + 1
                    if liquidSpellings[liquidIndex] == "l" then out[#out+1] = "l"
                    else out[#out+1] = "4" end
                else out[#out+1] = token end
            end
            repaired[#repaired+1] = table.concat(out, " ")
        end
    end
    return repaired
end

local langDisp = {
    ["Aari"] = "Aari",
    ["Abaza"] = "Abaza",
    ["Abenaki"] = "Abenaki / Alnôbaôdwawôgan",
    ["Abidji"] = "Abidji",
    ["Abkhaz"] = "Abkhaz / Аҧсшәа",
    ["Abui"] = "Abui",
    ["Acehnese"] = "Acehnese / Basa Acèh",
    ["Achang"] = "Achang",
    ["Acholi"] = "Acholi / Leblango",
    ["Achuar"] = "Achuar / Achuar Chicham",
    ["Achumawi"] = "Achumawi",
    ["Adang"] = "Adang",
    ["Adi"] = "Adi",
    ["Adyghe"] = "Adyghe",
    ["Afade"] = "Afade",
    ["Afar"] = "Afar / Qafár af",
    ["Afrikaans"] = "Afrikaans",
    ["Aghem"] = "Aghem",
    ["Aghul"] = "Aghul",
    ["Aghwan"] = "Aghwan",
    ["Aguaruna"] = "Aguaruna / Awajún",
    ["Ahtna"] = "Ahtna",
    ["Ainu"] = "Ainu / アイヌ・イタㇰ",
    ["Aja"] = "Aja",
    ["Aja-Gbe"] = "Aja-Gbe",
    ["Akan"] = "Akan / Twi",
    ["Akhvakh"] = "Akhvakh",
    ["Aklanon"] = "Aklanon",
    ["Aklanon Inabaknon"] = "Aklanon Inabaknon",
    ["Alaba"] = "Alaba",
    ["Albanian"] = "Albanian / Shqip",
    ["Alemannic"] = "Alemannic / Alemannisch",
    ["Alemannic Walser"] = "Alemannic Walser",
    ["Algonquin"] = "Algonquin / Anicinàbemowin",
    ["Alsatian"] = "Alsatian",
    ["Altai"] = "Altai / Алтай тил",
    ["Alur"] = "Alur",
    ["Alutor"] = "Alutor",
    ["Amahuaca"] = "Amahuaca",
    ["Amba"] = "Amba",
    ["Amdo Tibetan"] = "Amdo Tibetan",
    ["Amharic"] = "Amharic / አማርኛ",
    ["Amis"] = "Amis / Pangcah",
    ["Andi"] = "Andi",
    ["Andoque"] = "Andoque",
    ["Angami"] = "Angami",
    ["Angloromani"] = "Angloromani",
    ["Anii"] = "Anii",
    ["Anong"] = "Anong",
    ["Anuak"] = "Anuak / Anywaa",
    ["Anuta"] = "Anuta",
    ["Anuta Tikopia"] = "Anuta Tikopia",
    ["Anyin"] = "Anyin",
    ["Ao"] = "Ao",
    ["Apatani"] = "Apatani",
    ["Apinayé"] = "Apinayé",
    ["AR: Egyptian"] = "AR: Egyptian / مصري",
    ["AR: Gulf"] = "AR: Gulf / خليجي",
    ["AR: Levantine"] = "AR: Levantine / شامي",
    ["AR: Maghrebi"] = "AR: Maghrebi / مغربي",
    ["AR: MSA"] = "AR: MSA / فصحى",
    ["Aragonese"] = "Aragonese / Aragonés",
    ["Arakanese"] = "Arakanese",
    ["Aranese"] = "Aranese / Aranés",
    ["Arawak"] = "Arawak / Lokono",
    ["Arbëresh"] = "Arbëresh",
    ["Arbëreshë"] = "Arbëreshë",
    ["Arbore"] = "Arbore",
    ["Archi"] = "Archi",
    ["Arhuaco"] = "Arhuaco",
    ["Arikara"] = "Arikara",
    ["Armenian"] = "Armenian / Հայերեն",
    ["Armenian Hamshen"] = "Armenian Hamshen",
    ["Aromanian"] = "Aromanian / Armãneashce",
    ["Arosi"] = "Arosi",
    ["Arpitan"] = "Arpitan / Arpitan",
    ["Arvanitic"] = "Arvanitic",
    ["Arvanitika"] = "Arvanitika",
    ["Asa"] = "Asa",
    ["Ashaninka"] = "Ashaninka / Asháninka",
    ["Assamese"] = "Assamese / অসমীয়া",
    ["Assamese Goalpariya"] = "Assamese Goalpariya",
    ["Astur-Leonese"] = "Astur-Leonese",
    ["Asturian"] = "Asturian / Asturianu",
    ["Atakapa"] = "Atakapa",
    ["Atayal"] = "Atayal / Tayal",
    ["Atikamekw"] = "Atikamekw / Nehiromowin",
    ["Atong"] = "Atong",
    ["Avar"] = "Avar / Магӏарул мацӏ",
    ["Awa Pit"] = "Awa Pit",
    ["Awa-Cuaiquer"] = "Awa-Cuaiquer",
    ["Awadhi"] = "Awadhi",
    ["Aymara"] = "Aymara / Aymar aru",
    ["Azerbaijani"] = "Azerbaijani / Azərbaycanca",
    ["Babanki"] = "Babanki",
    ["Babuza"] = "Babuza",
    ["Badaga"] = "Badaga",
    ["Badyara"] = "Badyara",
    ["Bafaw-Balong"] = "Bafaw-Balong",
    ["Bafia"] = "Bafia / Rikpa",
    ["Bafut"] = "Bafut",
    ["Bagri"] = "Bagri",
    ["Bagvalal"] = "Bagvalal",
    ["Bai"] = "Bai",
    ["Bajjika"] = "Bajjika",
    ["Baka"] = "Baka",
    ["Bakossi"] = "Bakossi",
    ["Bakweri"] = "Bakweri",
    ["Balanta"] = "Balanta",
    ["Balinese"] = "Balinese / Basa Bali",
    ["Balkan Romani"] = "Balkan Romani",
    ["Balochi"] = "Balochi / بلوچی",
    ["Balti"] = "Balti",
    ["Balti Shina"] = "Balti Shina",
    ["Bambara"] = "Bambara / Bamanankan",
    ["Bamileke"] = "Bamileke",
    ["Banda"] = "Banda",
    ["Bandi"] = "Bandi",
    ["Banggai"] = "Banggai",
    ["Bangi"] = "Bangi",
    ["Banjarese"] = "Banjarese / Basa Banjar",
    ["Banjarese Hulu"] = "Banjarese Hulu",
    ["Banyun"] = "Banyun",
    ["Bargam"] = "Bargam",
    ["Barí"] = "Barí",
    ["Bariba"] = "Bariba",
    ["Bashkir"] = "Bashkir / Башҡортса",
    ["Bashkir Mishar"] = "Bashkir Mishar",
    ["Basque"] = "Basque / Euskara",
    ["Bassa"] = "Bassa / Ɓàsàa",
    ["Bassa Vah"] = "Bassa Vah",
    ["Batak"] = "Batak / Hata Batak",
    ["Bats"] = "Bats",
    ["Batsbi"] = "Batsbi",
    ["Bavarian"] = "Bavarian / Boarisch",
    ["Bawm"] = "Bawm",
    ["BE: Taraskievica"] = "BE: Taraskievica / Тарашкевіца",
    ["Beja"] = "Beja / Bidhaawyeet",
    ["Belarusian"] = "Belarusian / Беларуская",
    ["Bemba"] = "Bemba / ChiBemba",
    ["Bena"] = "Bena",
    ["Bengali"] = "Bengali / বাংলা",
    ["Bergamasque"] = "Bergamasque",
    ["Berrichon"] = "Berrichon",
    ["Bete"] = "Bété",
    ["Bété Gagnoa"] = "Bété Gagnoa",
    ["Bezhta"] = "Bezhta",
    ["Bhadrawahi"] = "Bhadrawahi",
    ["Bhatri"] = "Bhatri",
    ["Bhili"] = "Bhili",
    ["Bhojpuri"] = "Bhojpuri / भोजपुरी",
    ["Biafada"] = "Biafada",
    ["Bikol"] = "Bikol",
    ["Bikol Central"] = "Bikol Central",
    ["Bilen"] = "Bilen",
    ["Bima"] = "Bima",
    ["Birwa"] = "Birwa",
    ["Bisa"] = "Bisa",
    ["Bishnupriya Manipuri"] = "Bishnupriya Manipuri",
    ["Bislama"] = "Bislama",
    ["Bislama Rural"] = "Bislama Rural",
    ["Bissa"] = "Bissa",
    ["Blackfoot"] = "Blackfoot / Siksiká",
    ["Bodo"] = "Bodo / बर'",
    ["Bodo Parja"] = "Bodo Parja",
    ["Boko"] = "Boko",
    ["Bolognese"] = "Bolognese / Bulgnaiṡ",
    ["Boma"] = "Boma",
    ["Bomwali"] = "Bomwali",
    ["Bondei"] = "Bondei",
    ["Bongo"] = "Bongo",
    ["Bontoc"] = "Bontoc / Finallig",
    ["Bora"] = "Bora",
    ["Boro"] = "Boro",
    ["Bosnian"] = "Bosnian / Bosanski",
    ["Botlikh"] = "Botlikh",
    ["Bourguignon"] = "Bourguignon",
    ["Brahui"] = "Brahui / براہوئی",
    ["Brahui Sarawani"] = "Brahui Sarawani",
    ["Brescian"] = "Brescian",
    ["Breton"] = "Breton / Brezhoneg",
    ["Bribri"] = "Bribri / Se'ie",
    ["Brokpa"] = "Brokpa",
    ["Bube"] = "Bube",
    ["Bubi"] = "Bubi",
    ["Buduma"] = "Buduma",
    ["Buginese"] = "Buginese / Basa Ugi",
    ["Bulgarian"] = "Bulgarian / Български",
    ["Bulu"] = "Bulu",
    ["Bunak"] = "Bunak",
    ["Bundeli"] = "Bundeli",
    ["Bunun"] = "Bunun / Bunun",
    ["Bura"] = "Bura / Pabir",
    ["Burgenland Croatian"] = "Burgenland Croatian",
    ["Burmese"] = "Burmese / မြန်မာစာ",
    ["Burmese Tavoyan"] = "Burmese Tavoyan",
    ["Burushaski"] = "Burushaski",
    ["Burushaski Hunza"] = "Burushaski Hunza",
    ["Buryat"] = "Buryat / Буряад хэлэн",
    ["Cabécar"] = "Cabécar / Kabékär",
    ["Cacua"] = "Cacua",
    ["Caddo"] = "Caddo / Hasí:nay",
    ["Cahuilla"] = "Cahuilla",
    ["Campidanese"] = "Campidanese / Campidanesu",
    ["Campidanian Sardinian"] = "Campidanian Sardinian",
    ["Cantabrian"] = "Cantabrian / Cántabru",
    ["Cantonese"] = "Cantonese / 粵語",
    ["Cao Lan"] = "Cao Lan",
    ["Carib"] = "Carib",
    ["Carpathian Rusyn"] = "Carpathian Rusyn",
    ["Catalan"] = "Catalan / Català",
    ["Cayuga"] = "Cayuga / Gayogo̱hó:nǫʼ",
    ["Cebuano"] = "Cebuano / Sinugboanon",
    ["Chaga"] = "Chaga / Kichagga",
    ["Chaha"] = "Chaha",
    ["Chak"] = "Chak",
    ["Chakma"] = "Chakma",
    ["Chamalal"] = "Chamalal",
    ["Chambeali"] = "Chambeali",
    ["Chamicuro"] = "Chamicuro",
    ["Chamorro"] = "Chamorro / Finu' Chamoru",
    ["Chantyal"] = "Chantyal",
    ["Chavacano"] = "Chavacano / Chabacano",
    ["Chavchuven"] = "Chavchuven",
    ["Chechen"] = "Chechen / Нохчийн",
    ["Chepang"] = "Chepang",
    ["Cherokee"] = "Cherokee / ᏣᎳᎩ",
    ["Cheyenne"] = "Cheyenne / Tsėhésenėstsestōtse",
    ["Chhattisgarhi"] = "Chhattisgarhi",
    ["Chibcha"] = "Chibcha / Muysccubun",
    ["Chichewa"] = "Chichewa / Chinyanja",
    ["Chimariko"] = "Chimariko",
    ["Chin Falam"] = "Chin Falam",
    ["Chin Hakha"] = "Chin Hakha",
    ["Chin Mizo"] = "Chin Mizo",
    ["Chin Tedim"] = "Chin Tedim",
    ["Chinantec"] = "Chinantec / Tsa jujmí",
    ["Chinook"] = "Chinook",
    ["Chinook Jargon"] = "Chinook Jargon",
    ["Chippewa"] = "Chippewa / Anishinaabemowin",
    ["Chiquitano"] = "Chiquitano",
    ["Chiru"] = "Chiru",
    ["Chitimacha"] = "Chitimacha",
    ["Chittagonian"] = "Chittagonian",
    ["Choctaw"] = "Choctaw / Chahta",
    ["Chokri"] = "Chokri",
    ["Chokwe"] = "Chokwe / Chokwe",
    ["Cholón"] = "Cholón",
    ["Chontal"] = "Chontal / Yokot'an",
    ["Chothe"] = "Chothe",
    ["Chukchi"] = "Chukchi / Ԓыгъоравэтԓьэн",
    ["Churahi"] = "Churahi",
    ["Chuukese"] = "Chuukese / Foosun Chuuk",
    ["Chuvash"] = "Chuvash / Чӑвашла",
    ["Chuwabu"] = "Chuwabu",
    ["Cimbrian"] = "Cimbrian",
    ["Cisalpine"] = "Cisalpine",
    ["Cocama"] = "Cocama / Kukamɨɨ",
    ["Cocopa"] = "Cocopa",
    ["Cofán"] = "Cofán",
    ["Comanche"] = "Comanche / Nʉmʉ Tekwapʉ",
    ["Coreguaje"] = "Coreguaje",
    ["Cornish"] = "Cornish / Kernewek",
    ["Corsican"] = "Corsican / Corsu",
    ["Cree"] = "Cree / ᓀᐦᐃᔭᐍᐏᐣ",
    ["Croatian"] = "Croatian / Hrvatski",
    ["Cupeño"] = "Cupeño / Kuupangaxwichem",
    ["Czech"] = "Czech / Čeština",
    ["Daba"] = "Daba",
    ["Dafla"] = "Dafla",
    ["Daga"] = "Daga",
    ["Dagaare"] = "Dagaare / Dagaare",
    ["Dagbani"] = "Dagbani / Dagbanli",
    ["Dahalo"] = "Dahalo",
    ["Daju"] = "Daju",
    ["Daju Darfur"] = "Daju Darfur",
    ["Dalecarlian"] = "Dalecarlian",
    ["Dalecarlian Swedish"] = "Dalecarlian Swedish",
    ["Dalmatian"] = "Dalmatian / Dalmàt",
    ["Dangme"] = "Dangme / Dɛnɛ",
    ["Danish"] = "Danish / Dansk",
    ["Darai"] = "Darai",
    ["Dargwa"] = "Dargwa",
    ["Darma"] = "Darma",
    ["Dazaga"] = "Dazaga",
    ["DE: Austrian"] = "DE: Austrian / Österreichisch",
    ["DE: Standard"] = "DE: Standard / Deutsch",
    ["DE: Swiss"] = "DE: Swiss / Schwiizerdütsch",
    ["Dendi"] = "Dendi",
    ["Deori"] = "Deori",
    ["Desano"] = "Desano",
    ["Dhimal"] = "Dhimal",
    ["Dholuo"] = "Dholuo / Dholuo",
    ["Didinga"] = "Didinga",
    ["Dimasa"] = "Dimasa",
    ["Dinka"] = "Dinka / Thuɔŋjäŋ",
    ["Dirang Monpa"] = "Dirang Monpa",
    ["Dizi"] = "Dizi",
    ["Dogri"] = "Dogri / डोगरी",
    ["Doyayo"] = "Doyayo",
    ["Drehu"] = "Drehu",
    ["Dugun"] = "Dugun",
    ["Dulong"] = "Dulong",
    ["Dungan"] = "Dungan / Хуэйзў",
    ["Dusun"] = "Dusun",
    ["Dutch"] = "Dutch / Nederlands",
    ["Dzongkha"] = "Dzongkha / རྫོང་ཁ",
    ["East Futuna"] = "East Futuna",
    ["East Uvean"] = "East Uvean",
    ["Eastern Kayah"] = "Eastern Kayah",
    ["Eastern Tamang"] = "Eastern Tamang",
    ["Edo"] = "Edo / Ẹ̀dó",
    ["Efik"] = "Efik / Efịk",
    ["Ega"] = "Ega",
    ["Ejagham"] = "Ejagham",
    ["Ekajuk"] = "Ekajuk",
    ["Ekpeye"] = "Ekpeye",
    ["Emberá"] = "Emberá",
    ["Emilian"] = "Emilian",
    ["Emilian-Romagnol"] = "Emilian-Romagnol / Emiliàn-Rumagnòl",
    ["EN: Australian"] = "EN: Australian / Aussie English",
    ["EN: British"] = "EN: British / UK English",
    ["Engenni"] = "Engenni",
    ["English"] = "English",
    ["Enwan"] = "Enwan",
    ["Ersu"] = "Ersu",
    ["Erzya"] = "Erzya / Эрзянь кель",
    ["ES: Caribbean"] = "ES: Caribbean / Caribeño",
    ["ES: Castilian"] = "ES: Castilian / Castellano",
    ["ES: LatAm"] = "ES: LatAm / Español",
    ["ES: Rioplatense"] = "ES: Rioplatense / Rioplatense",
    ["Esan"] = "Esan",
    ["Esperanto"] = "Esperanto",
    ["Estonian"] = "Estonian / Eesti",
    ["Evenki"] = "Evenki / Эвэнки",
    ["Ewe"] = "Ewe / Eʋegbe",
    ["Ewondo"] = "Ewondo",
    ["Extremaduran"] = "Extremaduran / Estremeñu",
    ["Faetar"] = "Faetar",
    ["Fagauvea"] = "Fagauvea",
    ["Fala"] = "Fala",
    ["Fali"] = "Fali",
    ["Fang"] = "Fang",
    ["Fante"] = "Fante",
    ["Faroese"] = "Faroese / Føroyskt",
    ["Fijian"] = "Fijian / Na Vosa Vakaviti",
    ["Filipino"] = "Filipino / Tagalog",
    ["Finnish"] = "Finnish / Suomi",
    ["Fipa"] = "Fipa",
    ["Flemish"] = "Flemish",
    ["Fon"] = "Fon / Fongbe",
    ["FR: Can. Sung"] = "FR: Can. Sung / Québécois (Chanté)",
    ["FR: Canadian"] = "FR: Canadian / Québécois",
    ["FR: Spoken"] = "FR: Spoken / Français",
    ["FR: Sung"] = "FR: Sung / Français (Chanté)",
    ["Franco-Canadian French"] = "Franco-Canadian French",
    ["Franco-Provençal"] = "Franco-Provençal",
    ["Frisian"] = "Frisian / Frysk",
    ["Friulian"] = "Friulian / Furlan",
    ["Fula"] = "Fula / Fulfulde",
    ["Fulfulde"] = "Fulfulde / Pulaar",
    ["Futunan"] = "Futunan",
    ["Ga"] = "Ga",
    ["Ga-Adangbe"] = "Ga-Adangbe",
    ["Gagauz"] = "Gagauz / Gagauz dili",
    ["Galician"] = "Galician / Galego",
    ["Gallo"] = "Gallo / Galo",
    ["Gallo-Italic"] = "Gallo-Italic",
    ["Gallo-Romance"] = "Gallo-Romance",
    ["Galo"] = "Galo",
    ["Gamo"] = "Gamo",
    ["Gan"] = "Gan / 贛語",
    ["Gangte"] = "Gangte",
    ["Gardiol"] = "Gardiol",
    ["Garhwali"] = "Garhwali",
    ["Garo"] = "Garo / A·chik",
    ["Garo A·we"] = "Garo A·we",
    ["Gascon"] = "Gascon / Gascon",
    ["Gbagyi"] = "Gbagyi",
    ["Gbaya"] = "Gbaya",
    ["Gedeo"] = "Gedeo",
    ["Genoese"] = "Genoese / Zeneize",
    ["Georgian"] = "Georgian / ქართული",
    ["Gheg Albanian"] = "Gheg Albanian",
    ["Gikuyu"] = "Gikuyu / Gĩkũyũ",
    ["Gikyode"] = "Gikyode",
    ["Gilbertese"] = "Gilbertese / Taetae ni Kiribati",
    ["Godoberi"] = "Godoberi",
    ["Gojri"] = "Gojri",
    ["Gola"] = "Gola",
    ["Gondi"] = "Gondi / Gondi",
    ["Gonja"] = "Gonja",
    ["Gorani"] = "Gorani",
    ["Greek"] = "Greek / Ελληνικά",
    ["Griko"] = "Griko",
    ["Guahibo"] = "Guahibo",
    ["Guambiano"] = "Guambiano",
    ["Guarani"] = "Guarani / Avañe'ẽ",
    ["Gude"] = "Gude",
    ["Gujarati"] = "Gujarati / ગુજરાતી",
    ["Gumuz"] = "Gumuz",
    ["Gurene"] = "Gurene / Farefare",
    ["Gurenɛ"] = "Gurenɛ",
    ["Gurma"] = "Gurma",
    ["Gurung"] = "Gurung",
    ["Gusii"] = "Gusii",
    ["Gwere"] = "Gwere",
    ["Hadiyya"] = "Hadiyya",
    ["Haitian Creole"] = "Haitian Creole / Kreyòl Ayisyen",
    ["Hajong"] = "Hajong",
    ["Hakka"] = "Hakka / 客家話",
    ["Halbi"] = "Halbi",
    ["Halkomelem"] = "Halkomelem",
    ["Hamar"] = "Hamar",
    ["Hani"] = "Hani",
    ["Hani Bisu"] = "Hani Bisu",
    ["Harauti"] = "Harauti",
    ["Haryanvi"] = "Haryanvi",
    ["Hausa"] = "Hausa / هَوُسَ",
    ["Hawaiian"] = "Hawaiian / ʻŌlelo Hawaiʻi",
    ["Haya"] = "Haya",
    ["Hebrew"] = "Hebrew / עברית",
    ["Hehe"] = "Hehe",
    ["Hemba"] = "Hemba",
    ["Herero"] = "Herero / Otjiherero",
    ["Hiligaynon"] = "Hiligaynon / Ilonggo",
    ["Hill Mari"] = "Hill Mari / Кырык мары",
    ["Hindi"] = "Hindi / हिन्दी",
    ["Hinuq"] = "Hinuq",
    ["Hiri Motu"] = "Hiri Motu",
    ["Hixkaryana"] = "Hixkaryana",
    ["Hmar"] = "Hmar",
    ["Hmong"] = "Hmong / Hmoob",
    ["Ho"] = "Ho",
    ["Hokkien"] = "Hokkien / 閩南語・臺語",
    ["Holoholo"] = "Holoholo",
    ["Hopi"] = "Hopi / Hopílavayi",
    ["Hrangkhol"] = "Hrangkhol",
    ["Huastec"] = "Huastec / Teenek",
    ["Huichol"] = "Huichol / Wixárika",
    ["Huitoto"] = "Huitoto",
    ["Hungarian"] = "Hungarian / Magyar",
    ["Hupa"] = "Hupa / Na:tinixwe",
    ["Iaai"] = "Iaai",
    ["Iban"] = "Iban / Jaku Iban",
    ["Ibanag"] = "Ibanag / Ibanag",
    ["Icelandic"] = "Icelandic / Íslenska",
    ["Idoma"] = "Idoma",
    ["Idu Mishmi"] = "Idu Mishmi",
    ["Ifira-Mele"] = "Ifira-Mele",
    ["Igbo"] = "Igbo / Asụsụ Igbo",
    ["Ik"] = "Ik",
    ["Ikpeng"] = "Ikpeng",
    ["Ilocano"] = "Ilocano / Ilokano",
    ["Inari Sami"] = "Inari Sami / Anarâškielâ",
    ["Indonesian"] = "Indonesian / Bahasa Indonesia",
    ["Inga"] = "Inga / Inga Kichwa",
    ["Ingrian"] = "Ingrian",
    ["Ingush"] = "Ingush",
    ["Inuktitut"] = "Inuktitut / ᐃᓄᒃᑎᑐᑦ",
    ["Inupiaq"] = "Inupiaq / Iñupiaq",
    ["Inuvialuktun"] = "Inuvialuktun / Inuinnaqtun",
    ["Iquito"] = "Iquito",
    ["Iraqw"] = "Iraqw",
    ["Irish"] = "Irish / Gaeilge",
    ["Irula"] = "Irula",
    ["Isoko"] = "Isoko",
    ["Istriot"] = "Istriot / Istrioto",
    ["Istro-Romanian"] = "Istro-Romanian / Vlășește",
    ["Italian"] = "Italian / Italiano",
    ["Jamaican Patois"] = "Jamaican Patois / Patwa",
    ["Japanese"] = "Japanese / 日本語",
    ["Jaqaru"] = "Jaqaru",
    ["Javanese"] = "Javanese / Basa Jawa",
    ["Jèrriais"] = "Jèrriais",
    ["Jingpho"] = "Jingpho / Jinghpaw",
    ["Jirel"] = "Jirel",
    ["Jju"] = "Jju",
    ["Jola"] = "Jola",
    ["Juang"] = "Juang",
    ["Judeo-Italian"] = "Judeo-Italian",
    ["Judeo-Spanish"] = "Judeo-Spanish / Ladino",
    ["Jukun"] = "Jukun",
    ["Jutish"] = "Jutish",
    ["K'iche'"] = "K'iche' / Qatzijob'al",
    ["Kabardian"] = "Kabardian",
    ["Kabiye"] = "Kabiye",
    ["Kabwa"] = "Kabwa",
    ["Kabyle"] = "Kabyle / Taqbaylit",
    ["Kachari"] = "Kachari",
    ["Kachin Jinghpaw"] = "Kachin Jinghpaw",
    ["Kafa"] = "Kafa",
    ["Kagate"] = "Kagate",
    ["Kakwa"] = "Kakwa",
    ["Kalasha"] = "Kalasha",
    ["Kalenjin"] = "Kalenjin / Kalenjin",
    ["Kalmyk"] = "Kalmyk / Хальмг келн",
    ["Kamang"] = "Kamang",
    ["Kamba"] = "Kamba / Kikamba",
    ["Kamuku"] = "Kamuku",
    ["Kanembu"] = "Kanembu",
    ["Kangri"] = "Kangri",
    ["Kani"] = "Kani",
    ["Kankanaey"] = "Kankanaey",
    ["Kannada"] = "Kannada / ಕನ್ನಡ",
    ["Kanuri"] = "Kanuri / Kanuri",
    ["Kapampangan"] = "Kapampangan",
    ["Kapingamarangi"] = "Kapingamarangi",
    ["Kapingamarangi Pohnpeic"] = "Kapingamarangi Pohnpeic",
    ["Kaqchikel"] = "Kaqchikel / Kaqchikel",
    ["Karakalpak"] = "Karakalpak / Qaraqalpaqsha",
    ["Karamojong"] = "Karamojong",
    ["Karata"] = "Karata",
    ["Karbi"] = "Karbi",
    ["Karbi Amri"] = "Karbi Amri",
    ["Karekare"] = "Karekare",
    ["Karelian"] = "Karelian / Karjalan kieli",
    ["Karen"] = "Karen / ကညီကျိာ်",
    ["Karuk"] = "Karuk",
    ["Kashmiri"] = "Kashmiri / کٲشُر",
    ["Kashubian"] = "Kashubian / Kaszëbsczi",
    ["Kashubian Slovincian"] = "Kashubian Slovincian",
    ["Katu"] = "Katu / Katu",
    ["Kawésqar"] = "Kawésqar",
    ["Kazakh"] = "Kazakh / Қазақша",
    ["Kekchi"] = "Kekchi / Q'eqchi'",
    ["Kera"] = "Kera",
    ["Keres"] = "Keres",
    ["Kerewe"] = "Kerewe",
    ["Khamti"] = "Khamti / ခန္တီး",
    ["Kharia"] = "Kharia",
    ["Khasi"] = "Khasi / Ka Ktien Khasi",
    ["Khmer"] = "Khmer / ភាសាខ្មែរ",
    ["Khowar"] = "Khowar",
    ["Khwarshi"] = "Khwarshi",
    ["Kichwa"] = "Kichwa",
    ["Kildin Sami"] = "Kildin Sami",
    ["Kiliwa"] = "Kiliwa / Ko'lew",
    ["Kimbundu"] = "Kimbundu / Kimbundu",
    ["Kimeru"] = "Kimeru / Kĩmĩrũ",
    ["Kinaray-a"] = "Kinaray-a / Karay-a",
    ["Kinnauri"] = "Kinnauri",
    ["Kinyarwanda"] = "Kinyarwanda / Ikinyarwanda",
    ["Kipsigis"] = "Kipsigis",
    ["Kirundi"] = "Kirundi / Ikirundi",
    ["Kisi"] = "Kisi",
    ["Kissi"] = "Kissi",
    ["Klamath-Modoc"] = "Klamath-Modoc",
    ["KO: North Korean"] = "KO: North Korean / 조선말",
    ["Kodava"] = "Kodava",
    ["Kokama-Kokamilla"] = "Kokama-Kokamilla",
    ["Kokborok"] = "Kokborok / Kokborok",
    ["Kolami"] = "Kolami",
    ["Komi"] = "Komi / Коми кыв",
    ["Kongo"] = "Kongo / Kikongo",
    ["Konkani"] = "Konkani / कोंकणी",
    ["Konkomba"] = "Konkomba",
    ["Kono"] = "Kono",
    ["Konso"] = "Konso",
    ["Korean"] = "Korean / 한국어",
    ["Korku"] = "Korku",
    ["Kosraean"] = "Kosraean",
    ["Koya"] = "Koya",
    ["Kpelle"] = "Kpelle / Kpɛlɛɛ",
    ["Krio"] = "Krio",
    ["Kui"] = "Kui",
    ["Kulina"] = "Kulina",
    ["Kumaoni"] = "Kumaoni",
    ["Kuna"] = "Kuna / Dulegaya",
    ["Kurdish"] = "Kurdish / Kurdî",
    ["Kuria"] = "Kuria",
    ["Kurukh"] = "Kurukh",
    ["Kusaal"] = "Kusaal",
    ["Kuvi"] = "Kuvi",
    ["Kven"] = "Kven",
    ["Kyrgyz"] = "Kyrgyz / Кыргызча",
    ["Ladakhi"] = "Ladakhi",
    ["Ladin"] = "Ladin / Ladin",
    ["Lahu"] = "Lahu",
    ["Lak"] = "Lak",
    ["Lakota"] = "Lakota / Lakȟótiyapi",
    ["Lango"] = "Lango / Leb Lango",
    ["Languedocien"] = "Languedocien",
    ["Lao"] = "Lao / ພາສາລາວ",
    ["Latgalian"] = "Latgalian / Latgalīšu",
    ["Latin"] = "Latin / Latina",
    ["Latvian"] = "Latvian / Latviešu",
    ["Lau"] = "Lau",
    ["Laz"] = "Laz",
    ["Lega"] = "Lega",
    ["Leko"] = "Leko",
    ["Lendu"] = "Lendu",
    ["Lepcha"] = "Lepcha",
    ["Lezgian"] = "Lezgian",
    ["Lifu"] = "Lifu",
    ["Ligurian"] = "Ligurian / Ligure",
    ["Ligurian Genoese"] = "Ligurian Genoese",
    ["Limba"] = "Limba",
    ["Limbu"] = "Limbu",
    ["Lingala"] = "Lingala / Lingála",
    ["Lisu"] = "Lisu / ꓡꓲ-ꓢꓴ",
    ["Lithuanian"] = "Lithuanian / Lietuvių",
    ["Livonian"] = "Livonian / Līvõ kēļ",
    ["Livvi"] = "Livvi / Livvinkarjala",
    ["Lobi"] = "Lobi / Lobiri",
    ["Loma"] = "Loma",
    ["Lombard"] = "Lombard / Lumbaart",
    ["Lombard Western"] = "Lombard Western",
    ["Lomwe"] = "Lomwe",
    ["Lorrain"] = "Lorrain",
    ["Low German"] = "Low German / Plattdüütsch",
    ["Lower Sorbian"] = "Lower Sorbian / Dolnoserbšćina",
    ["Lozi"] = "Lozi",
    ["Luba-Kasai"] = "Luba-Kasai / Tshiluba",
    ["Luba-Katanga"] = "Luba-Katanga",
    ["Luganda"] = "Luganda / Oluganda",
    ["Lugbara"] = "Lugbara / Lugbarati",
    ["Lule Sami"] = "Lule Sami",
    ["Lusatian"] = "Lusatian",
    ["Lushootseed"] = "Lushootseed / dxʷləšucid",
    ["Luxembourgish"] = "Luxembourgish / Lëtzebuergesch",
    ["Maasai"] = "Maasai / Maa",
    ["Maba"] = "Maba",
    ["Macedonian"] = "Macedonian / Македонски",
    ["Machiguenga"] = "Machiguenga",
    ["Madurese"] = "Madurese / Basa Madhurâ",
    ["Magahi"] = "Magahi",
    ["Maithili"] = "Maithili / मैथिली",
    ["Makassarese"] = "Makassarese / Basa Mangkasara'",
    ["Makhuwa"] = "Makhuwa / Emakhuwa",
    ["Makonde"] = "Makonde",
    ["Malagasy"] = "Malagasy / Fiteny Malagasy",
    ["Malay"] = "Malay / Bahasa Melayu",
    ["Malayalam"] = "Malayalam / മലയാളം",
    ["Maldivian"] = "Maldivian / ދިވެހި",
    ["Maltese"] = "Maltese / Malti",
    ["Malto"] = "Malto",
    ["Mam"] = "Mam / Qyol Mam",
    ["Mambila"] = "Mambila",
    ["Mandarin"] = "Mandarin / 普通話",
    ["Mandeali"] = "Mandeali",
    ["Mandinka"] = "Mandinka / Mandinka",
    ["Mangareva"] = "Mangareva",
    ["Manjak"] = "Manjak",
    ["Manobo"] = "Manobo",
    ["Manx"] = "Manx / Gaelg",
    ["Maori"] = "Maori / Te Reo Māori",
    ["Mapoyo"] = "Mapoyo",
    ["Mapudungun"] = "Mapudungun / Mapuzugun",
    ["Maranao"] = "Maranao",
    ["Marathi"] = "Marathi / मराठी",
    ["Marma"] = "Marma",
    ["Marshallese"] = "Marshallese / Kajin M̧ajeļ",
    ["Marwari"] = "Marwari",
    ["Matsés"] = "Matsés",
    ["Mazatec"] = "Mazatec / Ha shuta enima",
    ["Mbundu"] = "Mbundu",
    ["Meadow Mari"] = "Meadow Mari / Олык марий",
    ["Meänkieli"] = "Meänkieli",
    ["Megleno-Romanian"] = "Megleno-Romanian",
    ["Meitei"] = "Meitei / মৈতৈলোন্",
    ["Mele-Fila"] = "Mele-Fila",
    ["Mende"] = "Mende / Mɛnde",
    ["Mentawai"] = "Mentawai / Sabulungan",
    ["Mewari"] = "Mewari",
    ["Mi'kmaq"] = "Mi'kmaq / Míkmawísimk",
    ["Minangkabau"] = "Minangkabau / Baso Minang",
    ["Mirandese"] = "Mirandese / Mirandés",
    ["Miskito"] = "Miskito / Miskitu",
    ["Mixe"] = "Mixe / Ayuujk",
    ["Mixtec"] = "Mixtec / Tu'un Savi",
    ["Mizo"] = "Mizo / Mizo ṭawng",
    ["Mòcheno"] = "Mòcheno / Bersntolerisch",
    ["Mòcheno Fersentaler"] = "Mòcheno Fersentaler",
    ["Mohave"] = "Mohave",
    ["Mohawk"] = "Mohawk / Kanienʼkéha",
    ["Mokilese"] = "Mokilese",
    ["Moksha"] = "Moksha / Мокшень кяль",
    ["Moldovan"] = "Moldovan",
    ["Monegasque"] = "Monegasque",
    ["Mongolian"] = "Mongolian / Монгол",
    ["Moselle Franconian"] = "Moselle Franconian",
    ["Mossi"] = "Mossi / Moore",
    ["Mota"] = "Mota",
    ["Movima"] = "Movima",
    ["Mru"] = "Mru",
    ["Mundari"] = "Mundari",
    ["Munduruku"] = "Munduruku",
    ["Murui"] = "Murui",
    ["Muscogee"] = "Muscogee / Mvskoke",
    ["Nahuatl"] = "Nahuatl / Nāhuatl",
    ["Nakanai"] = "Nakanai",
    ["Nambikwara"] = "Nambikwara",
    ["Nanai"] = "Nanai / Нāни",
    ["Nandi"] = "Nandi",
    ["Nauruan"] = "Nauruan",
    ["Navajo"] = "Navajo / Diné Bizaad",
    ["Nawat"] = "Nawat / Nawat Pipil",
    ["Ndau"] = "Ndau",
    ["Ndebele"] = "Ndebele / isiNdebele",
    ["Ndonga"] = "Ndonga / Oshindonga",
    ["Neapolitan"] = "Neapolitan / Napulitano",
    ["Neapolitan-Calabrian"] = "Neapolitan-Calabrian",
    ["Nepali"] = "Nepali / नेपाली",
    ["Newar"] = "Newar / नेपाल भाषा",
    ["Nias"] = "Nias / Li Niha",
    ["Nigerian Fulfulde"] = "Nigerian Fulfulde / Fulfulde",
    ["Niuafo’ou"] = "Niuafo’ou",
    ["Niuean"] = "Niuean / Vagahau Niuē",
    ["Nobiin"] = "Nobiin / Nòbíin",
    ["Nomatsigenga"] = "Nomatsigenga",
    ["Nones"] = "Nones / Nònes",
    ["Noon"] = "Noon",
    ["Norman"] = "Norman / Normaund",
    ["Norman French"] = "Norman French",
    ["Northern Frisian"] = "Northern Frisian",
    ["Northern Sami"] = "Northern Sami / Davvisámegiella",
    ["Northern Thai"] = "Northern Thai / Kam Mueang",
    ["Norwegian"] = "Norwegian / Norsk",
    ["Nuer"] = "Nuer / Thok Naath",
    ["Nukuoro"] = "Nukuoro",
    ["Nukuoro Polynesian"] = "Nukuoro Polynesian",
    ["Nupe"] = "Nupe / Nupe",
    ["Nuu-chah-nulth"] = "Nuu-chah-nulth",
    ["Nyakyusa"] = "Nyakyusa / Kinyakyusa",
    ["Nyamwezi"] = "Nyamwezi",
    ["Nyungwe"] = "Nyungwe",
    ["Nzema"] = "Nzema",
    ["Occitan"] = "Occitan / Occitan",
    ["Odia"] = "Odia / ଓଡ଼ିଆ",
    ["Ojibwe"] = "Ojibwe / ᐊᓂᔑᓈᐯᒧᐎᓐ",
    ["Okinawan"] = "Okinawan / 沖縄口",
    ["Old Church Slavonic"] = "Old Church Slavonic",
    ["Old English"] = "Old English",
    ["Old Norse"] = "Old Norse",
    ["Old Prussian"] = "Old Prussian / Prūsiskan",
    ["Omagua"] = "Omagua",
    ["Oneida"] = "Oneida / Onʌyoteʔa·ká",
    ["Oromo"] = "Oromo / Afaan Oromoo",
    ["Oshiwambo"] = "Oshiwambo / Oshiwambo",
    ["Ossetian"] = "Ossetian / Ирон æвзаг",
    ["Otomi"] = "Otomi / Hñähñu",
    ["Páez"] = "Páez",
    ["Paiwan"] = "Paiwan",
    ["Palauan"] = "Palauan / a tekoi er a Belau",
    ["Palaung"] = "Palaung",
    ["Palembang"] = "Palembang / Baso Pelembang",
    ["Palenquero"] = "Palenquero",
    ["Panare"] = "Panare",
    ["Pangasinan"] = "Pangasinan",
    ["Paniya"] = "Paniya",
    ["Pankararu"] = "Pankararu",
    ["Pannonian Rusyn"] = "Pannonian Rusyn",
    ["Papiamento"] = "Papiamento / Papiamentu",
    ["Parji"] = "Parji",
    ["Pashto"] = "Pashto / پښتو",
    ["Pemon"] = "Pemon",
    ["Pennsylvania Dutch"] = "Pennsylvania Dutch / Deitsch",
    ["Persian"] = "Persian / فارسی",
    ["Piapoco"] = "Piapoco",
    ["Picard"] = "Picard / Ch'picard",
    ["Picard Walloon"] = "Picard Walloon",
    ["Piedmontese"] = "Piedmontese / Piemontèis",
    ["Pijin"] = "Pijin",
    ["Pileni"] = "Pileni",
    ["Pima"] = "Pima / O'odham",
    ["Pingelapese"] = "Pingelapese",
    ["Piro"] = "Piro",
    ["Pite Sami"] = "Pite Sami / Bidumsámegiella",
    ["Pnar"] = "Pnar",
    ["Pohnpeian"] = "Pohnpeian",
    ["Poitou-Saintongeais"] = "Poitou-Saintongeais",
    ["Polish"] = "Polish / Polski",
    ["Ponthieu"] = "Ponthieu",
    ["Potawatomi"] = "Potawatomi / Bodwéwadmimwen",
    ["Provençal"] = "Provençal / Provençau",
    ["PT: Brazil"] = "PT: Brazil / Português (BR)",
    ["PT: Portugal"] = "PT: Portugal / Português (PT)",
    ["Puinave"] = "Puinave",
    ["Punjabi"] = "Punjabi / ਪੰਜਾਬੀ",
    ["Purépecha"] = "Purépecha / P'urhépecha",
    ["Q'anjob'al"] = "Q'anjob'al / Kanjobal",
    ["Qawasqar"] = "Qawasqar",
    ["Quechan"] = "Quechan",
    ["Quechua"] = "Quechua / Runasimi",
    ["Raga"] = "Raga",
    ["Rajasthani"] = "Rajasthani",
    ["Rakhine"] = "Rakhine",
    ["Rangpuri"] = "Rangpuri",
    ["Rapa Nui"] = "Rapa Nui",
    ["Rejang"] = "Rejang / Baso Jang",
    ["Rendille"] = "Rendille",
    ["Rengma"] = "Rengma",
    ["Rennell-Bellona"] = "Rennell-Bellona",
    ["Rennellese"] = "Rennellese",
    ["Resígaro"] = "Resígaro",
    ["Rohingya"] = "Rohingya",
    ["Romani"] = "Romani / Romani čhib",
    ["Romanian"] = "Romanian / Română",
    ["Romansh"] = "Romansh / Rumantsch",
    ["Rotokas"] = "Rotokas",
    ["Rotuman"] = "Rotuman / Fäeag Rotuma",
    ["Rukai"] = "Rukai",
    ["Russian"] = "Russian / Русский",
    ["Rusyn"] = "Rusyn / Русиньскый",
    ["Rutul"] = "Rutul",
    ["Sa'a"] = "Sa'a",
    ["Safaliba"] = "Safaliba",
    ["Sakha"] = "Sakha / Саха тыла",
    ["Samoan"] = "Samoan / Gagana Sāmoa",
    ["Samogitian"] = "Samogitian / Žemaitiu kalba",
    ["Sandawe"] = "Sandawe",
    ["Sango"] = "Sango / Yângâ tî Sängö",
    ["Santali"] = "Santali / ᱥᱟᱱᱛᱟᱲᱤ",
    ["Saraiki"] = "Saraiki",
    ["Sardinian"] = "Sardinian / Sardu",
    ["Sassarese"] = "Sassarese",
    ["Saterfriesisch"] = "Saterfriesisch",
    ["Saterland Frisian"] = "Saterland Frisian / Seeltersk",
    ["Saterlandic"] = "Saterlandic",
    ["Saurashtra"] = "Saurashtra",
    ["Scottish Gaelic"] = "Scottish Gaelic / Gàidhlig",
    ["Sema"] = "Sema",
    ["Sena"] = "Sena",
    ["Seneca"] = "Seneca / Onödowáʼga:",
    ["Senufo"] = "Senufo / Senari",
    ["Serbian"] = "Serbian / Српски",
    ["Serer"] = "Serer",
    ["Seri"] = "Seri / Cmiique Iitom",
    ["Sesotho"] = "Sesotho",
    ["Shan"] = "Shan / လိၵ်ႈတႆး",
    ["Sherpa"] = "Sherpa",
    ["Shetlandic"] = "Shetlandic",
    ["Shina"] = "Shina",
    ["Shipibo-Konibo"] = "Shipibo-Konibo",
    ["Shona"] = "Shona / chiShona",
    ["Shtokavian"] = "Shtokavian / Štokavski",
    ["Shuar"] = "Shuar",
    ["Sicilian"] = "Sicilian / Sicilianu",
    ["Sikaiana"] = "Sikaiana",
    ["Sikaiana Polynesian"] = "Sikaiana Polynesian",
    ["Sikkimese"] = "Sikkimese / Drendzongké",
    ["Silesian"] = "Silesian / Ślůnsko godka",
    ["Silesian German"] = "Silesian German",
    ["Sindhi"] = "Sindhi / سنڌي",
    ["Sinhala"] = "Sinhala / සිංහල",
    ["Siona"] = "Siona",
    ["Skolt Sami"] = "Skolt Sami / Saaʹmǩiõll",
    ["Slavic: Auto"] = "Slavic: Auto / Славянский",
    ["Slovak"] = "Slovak / Slovenčina",
    ["Slovenian"] = "Slovenian / Slovenščina",
    ["Söl"] = "Söl",
    ["Somali"] = "Somali / Af-Soomaali",
    ["South Estonian"] = "South Estonian",
    ["Southern Sami"] = "Southern Sami",
    ["Southern Thai"] = "Southern Thai / ภาษาไทยถิ่นใต้",
    ["Sranan Tongo"] = "Sranan Tongo",
    ["Sukuma"] = "Sukuma",
    ["Sundanese"] = "Sundanese / Basa Sunda",
    ["Susu"] = "Susu",
    ["Swahili"] = "Swahili / Kiswahili",
    ["Swati"] = "Swati / siSwati",
    ["Swedish"] = "Swedish / Svenska",
    ["Swiss German"] = "Swiss German / Schwiizerdütsch",
    ["Sylheti"] = "Sylheti",
    ["Syriac"] = "Syriac / ܣܘܪܝܝܐ",
    ["Tabasaran"] = "Tabasaran",
    ["Tacana"] = "Tacana",
    ["Tagbanwa"] = "Tagbanwa / Aborlan Tagbanwa",
    ["Tahitian"] = "Tahitian / Reo Tahiti",
    ["Tahitian Austral"] = "Tahitian Austral",
    ["Tajik"] = "Tajik / Тоҷикӣ",
    ["Takuu"] = "Takuu",
    ["Tamang"] = "Tamang",
    ["Tamazight"] = "Tamazight / ⵜⴰⵎⴰⵣⵉⵖⵜ",
    ["Tamil"] = "Tamil / தமிழ்",
    ["Tangkhul"] = "Tangkhul",
    ["Tarantino"] = "Tarantino",
    ["Tariana"] = "Tariana",
    ["Tatar"] = "Tatar / Татарча",
    ["Tausug"] = "Tausug",
    ["Telugu"] = "Telugu / తెలుగు",
    ["Temne"] = "Temne / Themne",
    ["Teochew"] = "Teochew / 潮州話",
    ["Teso"] = "Teso",
    ["Tetum"] = "Tetum / Lia-Tetun",
    ["Tewa"] = "Tewa",
    ["Thai"] = "Thai / ไทย",
    ["Tharu"] = "Tharu",
    ["Tibetan"] = "Tibetan / བོད་སྐད",
    ["Ticuna"] = "Ticuna",
    ["Tigrinya"] = "Tigrinya / ትግርኛ",
    ["Tikopia"] = "Tikopia",
    ["Tindi"] = "Tindi",
    ["Tiv"] = "Tiv / Tiv",
    ["Tlingit"] = "Tlingit / Lingít",
    ["Toda"] = "Toda",
    ["Töitschu"] = "Töitschu",
    ["Tok Pisin"] = "Tok Pisin",
    ["Tokelauan"] = "Tokelauan",
    ["Tongan"] = "Tongan / Lea Faka-Tonga",
    ["Tongan Niuafo'ou"] = "Tongan Niuafo'ou",
    ["Tornedalen Finnish"] = "Tornedalen Finnish",
    ["Tosk Albanian"] = "Tosk Albanian",
    ["Toto"] = "Toto",
    ["Totonac"] = "Totonac / Tutunakú",
    ["Trentino"] = "Trentino",
    ["Trumai"] = "Trumai",
    ["Tsakhur"] = "Tsakhur",
    ["Tsez"] = "Tsez",
    ["Tsonga"] = "Tsonga / Xitsonga",
    ["Tswana"] = "Tswana / Setswana",
    ["Tucano"] = "Tucano",
    ["Tulu"] = "Tulu / ತುಳು",
    ["Tumbuka"] = "Tumbuka",
    ["Tupi"] = "Tupi / Nheengatu",
    ["Turkish"] = "Turkish / Türkçe",
    ["Turkmen"] = "Turkmen / Türkmençe",
    ["Tuvaluan"] = "Tuvaluan",
    ["Tuvan"] = "Tuvan / Тыва дыл",
    ["Tz'utujil"] = "Tz'utujil / Tz'utujil",
    ["Tzeltal"] = "Tzeltal / Bats'il k'op",
    ["Tzotzil"] = "Tzotzil / Bats'i k'op",
    ["Udi"] = "Udi",
    ["Udmurt"] = "Udmurt / Удмурт кыл",
    ["Ukrainian"] = "Ukrainian / Українська",
    ["Ulithian"] = "Ulithian",
    ["Upper Sorbian"] = "Upper Sorbian / Hornjoserbšćina",
    ["Urarina"] = "Urarina",
    ["Urdu"] = "Urdu / اردو",
    ["Uyghur"] = "Uyghur / ئۇيغۇرچە",
    ["Uzbek"] = "Uzbek / Oʻzbekcha",
    ["Vaeakau-Taumako"] = "Vaeakau-Taumako",
    ["Vai"] = "Vai",
    ["Valdôtain"] = "Valdôtain",
    ["Valencian"] = "Valencian / Valencià",
    ["Vallader"] = "Vallader / Vallader",
    ["Venda"] = "Venda / Tshivenḓa",
    ["Venetian"] = "Venetian / Vèneto",
    ["Veps"] = "Veps",
    ["VI: Hanoi"] = "VI: Hanoi / Tiếng Việt (Bắc)",
    ["VI: Saigon"] = "VI: Saigon / Tiếng Việt (Nam)",
    ["Voro"] = "Voro / Võro kiil",
    ["Võro"] = "Võro",
    ["Wa"] = "Wa",
    ["Walloon"] = "Walloon / Walon",
    ["Wampanoag"] = "Wampanoag",
    ["Wancho"] = "Wancho",
    ["Wappo"] = "Wappo",
    ["Warao"] = "Warao",
    ["Waray"] = "Waray / Winaray",
    ["Wasa"] = "Wasa",
    ["Washo"] = "Washo",
    ["Wayuu"] = "Wayuu",
    ["Welsh"] = "Welsh / Cymraeg",
    ["West Flemish"] = "West Flemish / West-Vlaams",
    ["West Frisian Hindeloopen"] = "West Frisian Hindeloopen",
    ["West Futuna"] = "West Futuna",
    ["Wichí"] = "Wichí / Wichí Lhamtés",
    ["Woleaian"] = "Woleaian",
    ["Wolof"] = "Wolof / Wolof",
    ["Wu"] = "Wu / 吳語",
    ["Xavante"] = "Xavante",
    ["Xerente"] = "Xerente",
    ["Xhosa"] = "Xhosa / isiXhosa",
    ["Xiang"] = "Xiang / 湘語",
    ["Yaeyama"] = "Yaeyama / 八重山物言",
    ["Yagua"] = "Yagua",
    ["Yakan"] = "Yakan / Bahasa Yakan",
    ["Yami"] = "Yami",
    ["Yaminawa"] = "Yaminawa",
    ["Yanesha"] = "Yanesha",
    ["Yanomami"] = "Yanomami",
    ["Yao"] = "Yao",
    ["Yapese"] = "Yapese",
    ["Yavapai"] = "Yavapai",
    ["Yiddish"] = "Yiddish / ייִדיש",
    ["Yine"] = "Yine",
    ["Yola"] = "Yola",
    ["Yoruba"] = "Yoruba / Èdè Yorùbá",
    ["Yucatec Maya"] = "Yucatec Maya / Maya T'aan",
    ["Yukpa"] = "Yukpa",
    ["Yupik"] = "Yupik / Yugtun",
    ["Yuracaré"] = "Yuracaré",
    ["Yurok"] = "Yurok",
    ["Zaghawa"] = "Zaghawa / Beria",
    ["Zande"] = "Zande",
    ["Záparo"] = "Záparo",
    ["Zapotec"] = "Zapotec / Diidxazá",
    ["Zarma"] = "Zarma / Zarma ciine",
    ["Zarphatic"] = "Zarphatic / Judeo-French",
    ["Zarphatic Judeo-French"] = "Zarphatic Judeo-French",
    ["Zaza"] = "Zaza / Zazaki",
    ["Zazaki Northern"] = "Zazaki Northern",
    ["Zazaki Southern"] = "Zazaki Southern",
    ["Zeme"] = "Zeme",
    ["Zemgalian"] = "Zemgalian",
    ["Zimbrish"] = "Zimbrish / Tzimbar",
    ["Zulu"] = "Zulu / isiZulu",
    ["Zuni"] = "Zuni",
}

local function toDisp(csv, sel)
    local out = (sel and langDisp[sel]) and { langDisp[sel] } or {}
    for k in csv:gmatch("[^,]+") do local d = langDisp[k] or k; if d ~= out[1] then out[#out+1] = d end end
    return table.concat(out, ",")
end

local function fromDisp(v)
    if not v or v == "-- Select --" then return nil end
    for k, d in pairs(langDisp) do if d == v then return k end end; return v
end

local function parsePitch(s)
    local n = tonumber(s); if n then return math.max(0, math.min(127, math.floor(n))) end
    local nt, ac, oc = (s or ""):match("^%s*([A-Ga-g])([#bB]?)([%-]?%d+)%s*$"); if not nt then return 72 end
    local b = ({c=0,d=2,e=4,f=5,g=7,a=9,b=11})[nt:lower()] + (ac=="#" and 1 or ((ac=="b" or ac=="B") and -1 or 0))
    return math.max(0, math.min(127, (tonumber(oc) + 2) * 12 + b))
end

local function prefPath() return (os.getenv("TEMP") or os.getenv("TMP") or ".") .. "\\kotoba_omni_prefs.txt" end
local function loadPrefs()
    local p, f = { ui="English", defLang="English", nlen="Eighth (240)", npitch="C4", out="Japanese (SynthV Phonemes)", autoins=1, wlyr=1, vib=0, dyn=1 }, io.open(prefPath(), "r")
    if f then for ln in f:lines() do local k, v = ln:match("^([^=]+)=(.*)$"); if k then p[k] = (k=="autoins" or k=="wlyr" or k=="vib" or k=="dyn") and (tonumber(v) or p[k]) or v end end; f:close() end
    -- Migrate output labels saved by earlier versions; conversion tables remain unchanged.
    local legacyOutputNames = {
        ["Japanese X-SAMPA"] = "Japanese (SynthV Phonemes)",
        ["English X-SAMPA"] = "English Arpasing",
        ["Korean X-SAMPA"] = "Korean (SynthV Phonemes)",
        ["Chinese X-SAMPA"] = "Mandarin Chinese (SynthV Phonemes)",
        ["Cantonese X-SAMPA"] = "Cantonese (SynthV Phonemes)",
        ["Spanish X-SAMPA"] = "Spanish (SynthV Phonemes)"
    }
    if p.out == "English Arpasing (V4+ Voicebanks)" then p.out = "English Arpasing" end
    p.out = legacyOutputNames[p.out] or p.out
    return p
end

local function savePrefs(p) local f = io.open(prefPath(), "w"); if f then for k, v in pairs(p) do f:write(k .. "=" .. tostring(v) .. "\n") end; f:close() end end
local function dropStr(list, sel)
    if not sel or sel == "" or sel == "-- Select --" then return list end
    local out = { sel }; for it in list:gmatch("[^,]+") do if it ~= sel then out[#out+1] = it end end; return table.concat(out, ",")
end
local function findLang(q, allL)
    if not q then return nil end
    local s = q:match("^%s*(.-)%s*$"):lower()
    if s == "" then return nil end
    local u = s:gsub("[%[%]]", ""):upper()
    if tagMap[u] then return tagMap[u] end
    for k in allL:gmatch("[^,]+") do
        if k:lower() == s then return k end
    end
    for k in allL:gmatch("[^,]+") do
        local d = (langDisp[k] or k):lower()
        if k:lower():find(s, 1, true) or d:find(s, 1, true) then return k end
    end
    return nil
end

-- Native Korean and Spanish source adapters (Synthesizer V port).
-- These preserve phonological contrasts before target-bank adaptation.
local function englishToChinese(w, nextWord)
    local source = engToJpn(w, nextWord)
    local lower = (w or ""):lower()
    -- engToJpn uses 4 for both English /r/ and /l/. Recover their written
    -- order so words such as "world" do not turn both sounds into /r/.
    local liquidSpellings = {}
    for ch in lower:gmatch("[rl]") do liquidSpellings[#liquidSpellings+1] = ch end
    local liquidIndex = 0
    local phoneMap = {
        a="a", i="i", M="u", e="7", o="o",
        ["4"]="z`", ["p\\"]="f", C="x", J="n", ["N\\"]="N",
        b="p", d="t", g="k", k="k_h", p="p_h", t="t_h",
        m="m", n="n", l="l", f="f", h="x", s="s", z="s",
        j="j", w="w", v="f",
        ts="ts", dz="ts", tS="ts`_h", dZ="ts`",
        S="s`", Z="s`", ["t'"]="t_h", ["d'"]="t",
        ["n'"]="n", ["k'"]="k_h", ["p'"]="p_h", ["b'"]="p",
        ["g'"]="k", ["m'"]="m", ["4'"]="z`"
    }
    local result = {}
    for _, syllable in ipairs(source) do
        local converted = {}
        for token in syllable:gmatch("%S+") do
            local mapped = phoneMap[token]
            if token == "4" then
                liquidIndex = liquidIndex + 1
                if liquidSpellings[liquidIndex] == "l" then mapped = "l" end
            end
            if mapped then converted[#converted+1] = mapped end
        end
        if #converted == 0 then converted[1] = "a" end
        result[#result+1] = "@CN@" .. table.concat(converted, " ")
    end
    return result
end


local function hangulToKoreanNative(word)
    word=word:gsub("[%p%s]","")
    if word=="" or word:find("[%z\1-\127]") then return nil end
    local initials = {"g","g'","n","d","d'","r","m","b","b'","s","s'","","c","c'","ch","k","t","p","h"}
    local vowels = {
        [0]="a",[1]="je",[2]="ja",[3]="je",[4]="7",[5]="e",[6]="j7",[7]="je",
        [8]="o",[9]="oa",[10]="ue",[11]="ue",[12]="jo",[13]="u",[14]="u7",
        [15]="ue",[16]="ui",[17]="ju",[18]="M",[19]="Mi",[20]="i"
    }
    local finals = {
        [0]="",[1]="gp",[2]="gp",[3]="gp",[4]="np",[5]="np",[6]="np",[7]="dp",
        [8]="rp",[9]="gp",[10]="mp",[11]="bp",[12]="dp",[13]="dp",[14]="bp",
        [15]="dp",[16]="mp",[17]="bp",[18]="bp",[19]="dp",[20]="dp",[21]="Np",
        [22]="dp",[23]="dp",[24]="gp",[25]="dp",[26]="bp",[27]="dp"
    }
    local simpleLiaison = {[1]=0,[2]=1,[4]=2,[7]=3,[8]=5,[16]=6,[17]=7,[19]=9,[20]=10,[22]=12,[23]=14,[24]=15,[25]=16,[26]=17,[27]=18}
    -- Complex jongseong: retain the first consonant as batchim and move the
    -- second consonant to the following silent-ieung onset before a vowel.
    local complexLiaison = {
        [3]={coda=1,onset=9},[5]={coda=4,onset=12},[6]={coda=4,onset=18},
        [9]={coda=8,onset=0},[10]={coda=8,onset=6},[11]={coda=8,onset=7},
        [12]={coda=8,onset=9},[13]={coda=8,onset=16},[14]={coda=8,onset=17},
        [15]={coda=8,onset=18},[18]={coda=17,onset=9}
    }
    local syllables = {}
    for ch in word:gmatch("[\234-\237][\128-\191][\128-\191]") do
        local b1,b2,b3=ch:byte(1,3)
        local cp=(b1-224)*4096+(b2-128)*64+(b3-128)
        if cp < 0xAC00 or cp > 0xD7A3 then return nil end
        local n=cp-0xAC00
        syllables[#syllables+1]={ini=math.floor(n/588),v=math.floor((n%588)/28),fin=n%28}
    end
    if #syllables == 0 then return nil end

    for i=1,#syllables-1 do
        local a,b=syllables[i],syllables[i+1]
        -- ㅎ-induced aspiration and deletion before a vowel.
        if a.fin==27 then
            if b.ini==11 then a.fin=0
            elseif b.ini==0 then a.fin=0; b.ini=15
            elseif b.ini==3 then a.fin=0; b.ini=16
            elseif b.ini==12 then a.fin=0; b.ini=14 end
        elseif b.ini==18 and a.fin~=0 then
            if a.fin==1 or a.fin==2 or a.fin==3 or a.fin==9 or a.fin==24 then a.fin=0; b.ini=15
            elseif a.fin==7 or a.fin==19 or a.fin==20 or a.fin==22 or a.fin==23 or a.fin==25 then a.fin=0; b.ini=16
            elseif a.fin==17 or a.fin==18 or a.fin==26 then a.fin=0; b.ini=17
            elseif a.fin==8 then a.fin=0; b.ini=18 end
        end
        if a.fin ~= 0 and b.ini == 11 then
            local complex=complexLiaison[a.fin]
            if complex then a.fin=complex.coda; b.ini=complex.onset
            elseif simpleLiaison[a.fin] then b.ini=simpleLiaison[a.fin]; a.fin=0 end
        end
        -- Lateralization: ㄴ+ㄹ and ㄹ+ㄴ become ㄹ+ㄹ.
        if a.fin==4 and b.ini==5 then a.fin=8
        elseif a.fin==8 and b.ini==2 then b.ini=5 end
        -- Stop batchim triggers tense following plain obstruents (학교, 국밥).
        if a.fin~=0 then
            local tense={[0]=1,[3]=4,[7]=8,[9]=10,[12]=13}
            if tense[b.ini] and (a.fin==1 or a.fin==2 or a.fin==7 or a.fin==17 or a.fin==19 or a.fin==20 or a.fin==22 or a.fin==24 or a.fin==25 or a.fin==26) then
                b.ini=tense[b.ini]
            end
        end
    end
    -- Korean nasal assimilation before ㄴ/ㅁ (e.g. 국물, 앞문, 받는).
    for i=1,#syllables-1 do
        local a,b=syllables[i],syllables[i+1]
        if a.fin ~= 0 and (b.ini == 2 or b.ini == 6) then
            if ({[1]=1,[2]=1,[3]=1,[9]=1,[24]=1})[a.fin] then a.fin=21
            elseif ({[7]=1,[12]=1,[19]=1,[20]=1,[22]=1,[23]=1,[25]=1,[27]=1})[a.fin] then a.fin=4
            elseif ({[17]=1,[18]=1,[26]=1,[14]=1})[a.fin] then a.fin=16 end
        end
    end

    local out={}
    for i,sy in ipairs(syllables) do
        local parts={}
        local onset=initials[sy.ini+1]
        local palatalVowel=({[1]=1,[2]=1,[3]=1,[6]=1,[7]=1,[12]=1,[16]=1,[17]=1,[19]=1,[20]=1})[sy.v]
        if sy.ini==9 and palatalVowel then onset="sh"
        elseif sy.ini==10 and palatalVowel then onset="sh'"
        elseif sy.ini==5 and i>1 and syllables[i-1].fin==8 then onset="l" end
        if onset ~= "" then parts[#parts+1]=onset end
        parts[#parts+1]=vowels[sy.v]
        if sy.fin ~= 0 then parts[#parts+1]=finals[sy.fin] end
        out[#out+1]="@KR@"..table.concat(parts," ")
    end
    return out
end


local function spanishToNative(word, dialect)
    local accent={
        ["á"]="a",["é"]="e",["í"]="1",["ó"]="o",["ú"]="2",["ü"]="w",
        ["Á"]="a",["É"]="e",["Í"]="1",["Ó"]="o",["Ú"]="2",["Ü"]="w",
        ["ñ"]="NY",["Ñ"]="NY"
    }
    local w=u8(word,accent,"[%a]"):lower()
    if w=="" then return {} end
    local cast=(dialect=="Castilian")
    local rio=(dialect=="Rioplatense")
    local carib=(dialect=="Caribbean")
    local andal=(dialect=="Andalusian")
    local phones,p={},1
    local function add(v,t,brk) phones[#phones+1]={v=v,t=t,breakNucleus=brk or false} end
    local function vowel(c) return c and c:match("^[aeiou]$")~=nil end
    while p<=#w do
        local s2=w:sub(p,p+1); local c=w:sub(p,p)
        if s2=="ny" then add("J","C"); p=p+2
        elseif s2=="ch" then add("tS","C"); p=p+2
        elseif s2=="rr" then add("rr","C"); p=p+2
        elseif s2=="ll" then add(rio and "j\\" or "j","C"); p=p+2
        elseif s2=="qu" and (w:sub(p+2,p+2)=="e" or w:sub(p+2,p+2)=="i") then add("k","C"); p=p+2
        elseif s2=="gu" and (w:sub(p+2,p+2)=="e" or w:sub(p+2,p+2)=="i") then
            local prev=phones[#phones]; add(prev and prev.t=="V" and "G" or "g","C"); p=p+2
        elseif c=="h" then p=p+1
        elseif c=="1" then add("i","V",true); p=p+1
        elseif c=="2" then add("u","V",true); p=p+1
        elseif vowel(c) then
            -- Weak unstressed i/u adjacent to a strong vowel becomes a glide;
            -- explicit I/U phones are retained for falling diphthongs.
            local prev=w:sub(p-1,p-1); local nxt=w:sub(p+1,p+1)
            local silentU=(p>=2 and (w:sub(p-2,p-1)=="qu" or w:sub(p-2,p-1)=="gu"))
            if c=="y" then add("I","V")
            elseif (c=="i" or c=="u") and ((vowel(prev) and not silentU) or vowel(nxt)) then
                if vowel(prev) then add(c=="i" and "I" or "U","V")
                else add(c=="i" and "j" or "w","C") end
            else add(c,"V") end
            p=p+1
        elseif c=="y" then
            if p==#w then add("I","V") else add(rio and "j\\" or "j","C") end
            p=p+1
        elseif c=="c" then
            local nx=w:sub(p+1,p+1)
            add((nx=="e" or nx=="i") and (cast and "T" or "s") or "k","C"); p=p+1
        elseif c=="z" then add(cast and "T" or "s","C"); p=p+1
        elseif c=="g" then
            local nx=w:sub(p+1,p+1)
            if nx=="e" or nx=="i" then add("x","C")
            else local prev=phones[#phones]; add(prev and prev.t=="V" and "G" or "g","C") end
            p=p+1
        elseif c=="j" then add("x","C"); p=p+1
        elseif c=="x" then add("k","C"); add("s","C"); p=p+1
        elseif c=="b" or c=="v" then
            local prev=phones[#phones]
            add(prev and prev.t=="V" and "B" or "b","C"); p=p+1
        elseif c=="d" then
            local prev=phones[#phones]
            add(prev and prev.t=="V" and "D" or "d","C"); p=p+1
        elseif c=="r" then
            local prev=w:sub(p-1,p-1)
            add((p==1 or prev:match("^[nls]$")) and "rr" or "r","C"); p=p+1
        else
            local cm={p="p",t="t",k="k",f="f",m="m",n="n",s="s",l="l",w="w"}
            if cm[c] then add(cm[c],"C") end
            p=p+1
        end
    end
    if #phones==0 then return {} end

    -- Group vowel nuclei; assign a single legal coda and legal onset clusters.
    local nuclei,pending={},{ }; local i=1
    while i<=#phones do
        if phones[i].t=="V" then
            local nuc={}
            nuc[#nuc+1]=phones[i].v
            i=i+1
            while i<=#phones and phones[i].t=="V" and not phones[i].breakNucleus
                and not phones[i-1].breakNucleus
                and (phones[i-1].v=="I" or phones[i-1].v=="U" or phones[i].v=="I" or phones[i].v=="U") do
                nuc[#nuc+1]=phones[i].v; i=i+1
            end
            nuclei[#nuclei+1]={nuc=nuc,onset=pending}; pending={}
        else
            local run={}
            while i<=#phones and phones[i].t=="C" do run[#run+1]=phones[i].v; i=i+1 end
            if #nuclei==0 then pending=run else nuclei[#nuclei].after=run end
        end
    end
    local onsetClusters={pr=1,br=1,tr=1,dr=1,kr=1,gr=1,fr=1,pl=1,bl=1,kl=1,gl=1,fl=1,tl=1}
    -- Resolve intervocalic consonant groups before emitting notes so coda
    -- consonants are not lost due to output-order side effects.
    for ni=2,#nuclei do
        local prev=nuclei[ni-1].after or {}
        if #prev==1 then
            nuclei[ni].onset=prev
        elseif #prev>=2 then
            local last2=prev[#prev-1]..prev[#prev]
            if onsetClusters[last2] or prev[#prev]=="j" or prev[#prev]=="w" then
                nuclei[ni].onset={prev[#prev-1],prev[#prev]}
                if #prev>2 then
                    nuclei[ni-1].coda={}
                    for k=1,#prev-2 do nuclei[ni-1].coda[#nuclei[ni-1].coda+1]=prev[k] end
                end
            else
                nuclei[ni].onset={prev[#prev]}
                nuclei[ni-1].coda={}
                for k=1,#prev-1 do nuclei[ni-1].coda[#nuclei[ni-1].coda+1]=prev[k] end
            end
        end
    end
    local out={}
    for ni,sy in ipairs(nuclei) do
        local parts={}
        for _,c in ipairs(sy.onset or {}) do parts[#parts+1]=c end
        for _,v in ipairs(sy.nuc) do parts[#parts+1]=v end
        if ni==#nuclei then
            local tail=sy.after or {}
            if #tail>0 then sy.coda={tail[1]} end
        end
        for _,c in ipairs(sy.coda or {}) do
            if (carib or andal) and c=="s" then c="h" end
            if carib and c=="r" then c="l" end
            if c=="h" then c="x" end
            if ({n=1,m=1,s=1,l=1,r=1,d=1,T=1,x=1,k=1})[c] then parts[#parts+1]=c end
        end
        if #parts>0 then out[#out+1]="@ES@"..table.concat(parts," ") end
    end
    return out
end


local sysMaps = {
    ["Japanese (SynthV Phonemes)"] = {
        a="a", i="i", M="u", e="e", o="o",
        ["N\\"]="N", ["4"]="r", ["p\\"]="f", C="h", J="j",
        ts="ts", dz="z", tS="ts", dZ="j", S="sh", Z="j",
        j="y", w="w", h="h", b="b", d="d", g="g", k="k", m="m", n="n", p="p", s="s", t="t", z="z",
        Q="cl"
    },
    ["English Arpasing"] = {
        a="ae", i="iy", M="uw", e="eh", o="ow",
        ["N\\"]="ng", ["4"]="r", ["p\\"]="f", C="hh", J="jh",
        ts="t s", dz="d z", tS="ch", dZ="jh", S="sh", Z="zh",
        j="y", w="w", h="hh", b="b", d="d", g="g", k="k", m="m", n="n", p="p", s="s", t="t", z="z",
        Q="ah"
    },
    ["Korean (SynthV Phonemes)"] = {
        a="a", i="i", M="u", e="e", o="o",
        ["N\\"]="Np", ["4"]="r", ["p\\"]="f", C="h", J="n j",
        ts="t s", dz="z", tS="ch", dZ="c", S="sh", Z="c",
        j="j", w="w", h="h", b="b", d="d", g="g", k="k", m="m", n="n", p="p", s="s", t="t", z="z"
    },
    ["Mandarin Chinese (SynthV Phonemes)"] = {
        a="a", i="i", M="u", e="e", o="o",
        ["N\\"]="n", ["4"]="z`", ["p\\"]="f", C="x", J="n",
        ts="ts", dz="dz", tS="ts`", dZ="dz`", S="s`", Z="z`",
        j="j", w="w", h="x", b="p", d="t", g="k", k="k_h", m="m", n="n", p="p_h", s="s", t="t_h", z="dz"
    },
    ["Spanish (SynthV Phonemes)"] = {
        a="a", i="i", M="u", e="e", o="o",
        ["N\\"]="n", ["4"]="r", ["p\\"]="f", C="x", J="J",
        ts="t s", dz="d z", tS="tS", dZ="tS", S="tS", Z="j\\",
        j="j", w="w", h="x", b="b", d="d", g="g", k="k", m="m", n="n", p="p", s="s", t="t", z="s"
    },
    ["Cantonese (SynthV Phonemes)"] = {
        a="a:", i="i:", M="u:", e="e", o="o:",
        ["N\\"]="N", ["4"]="l", ["p\\"]="f", C="h", J="n",
        ts="ts_h", dz="ts", tS="ts_h", dZ="ts", S="s", Z="s",
        j="j", w="w", h="h", b="p", d="t", g="k", k="k_h", m="m", n="n", p="p_h", s="s", t="t_h", z="s"
    }

}

local sysDefV = {
    ["Japanese (SynthV Phonemes)"]      = "a",
    ["English Arpasing"]       = "ah",
    ["Korean (SynthV Phonemes)"]        = "a",
    ["Mandarin Chinese (SynthV Phonemes)"]       = "a",
    ["Cantonese (SynthV Phonemes)"]     = "a:",
    ["Spanish (SynthV Phonemes)"]       = "a"
}

-- Native source inventories are converted directly into the exact SynthV
-- target-bank symbols. These are deliberately separate from the Japanese
-- intermediate mapping so Hangul batchim and Spanish phoneme contrasts survive.
local nativeSourceMaps = {
    ["English Arpasing"] = {
        KR={g="g",["g'"]="k",n="n",d="d",["d'"]="t",r="r",m="m",b="b",["b'"]="p",s="s",["s'"]="s",c="jh",["c'"]="ch",ch="ch",k="k",t="t",p="p",h="hh",a="aa",je="eh",ja="ae",["7"]="ah",e="eh",j7="ae",o="ow",oa="ao",ue="uw",jo="oy",u="uw",u7="uh",ui="iy",ju="uw",M="uh",Mi="ih",i="iy",gp="k",np="n",dp="t",rp="l",mp="m",bp="p",Np="ng"},
        ES={a="aa",e="eh",i="iy",o="ow",u="uw",I="iy",U="uw",y="y",j="y",["j\\"]="y",w="w",b="b",B="b",d="d",D="d",g="g",G="g",k="k",p="p",t="t",cl="t",l="l",rr="r",r="r",m="m",n="n",N="ng",J="ng",f="f",s="s",C="th",sh="sh",ch="ch",x="hh",T="th"}
    },
    ["Korean (SynthV Phonemes)"] = {
        KR={g="g",["g'"]="g'",n="n",d="d",["d'"]="d'",r="r",m="m",b="b",["b'"]="b'",s="s",["s'"]="s'",c="j",["c'"]="ch",ch="ch",k="k",t="t",p="p",h="h",a="a",je="je",ja="ja",["7"]="7",e="e",j7="j7",o="o",oa="oa",ue="ue",jo="jo",u="u",u7="u7",ui="ui",ju="ju",M="M",Mi="Mi",i="i",gp="gp",np="np",dp="dp",rp="rp",mp="mp",bp="bp",Np="Np"},
        ES={a="a",e="e",i="i",o="o",u="u",I="I",U="U",y="y",j="y",["j\\"]="y",w="w",b="b",B="b",d="d",D="d",g="g",G="g",k="k",p="p",t="t",cl="t",l="l",rr="r",r="r",m="m",n="n",N="N",J="N",f="f",s="s",C="s",sh="sh",ch="ch",x="h",T="s"}
    },
    ["Spanish (SynthV Phonemes)"] = {
        KR={g="g",["g'"]="k",n="n",d="d",["d'"]="t",r="r",m="m",b="b",["b'"]="p",s="s",["s'"]="s",c="ch",["c'"]="ch",ch="ch",k="k",t="t",p="p",h="x",a="a",je="e",ja="a",["7"]="e",e="e",j7="e",o="o",oa="o",ue="u",jo="o",u="u",u7="u",ui="i",ju="u",M="u",Mi="i",i="i",gp="k",np="n",dp="t",rp="r",mp="m",bp="p",Np="n"},
        ES={a="a",e="e",i="i",o="o",u="u",I="I",U="U",y="y",j="y",["j\\"]="y",w="U",b="b",B="B",d="d",D="D",g="g",G="G",k="k",p="p",t="t",cl="cl",l="l",rr="rr",r="r",m="m",n="n",N="N",J="J",f="f",s="s",C="C",sh="sh",ch="ch",x="x",T="C"}
    },
    ["Mandarin Chinese (SynthV Phonemes)"] = {
        CN={a="a",i="i",u="u",["7"]="7",o="o",["z`"]="z`",f="f",x="x",n="n",N="N",p="p",t="t",k="k",k_h="k_h",p_h="p_h",t_h="t_h",m="m",l="l",j="j",ts="ts",["ts`_h"]="ts`_h",["ts`"]="ts`",["s`"]="s`"},
        KR={g="k",["g'"]="k_h",n="n",d="t",["d'"]="t_h",r="z`",m="m",b="p",["b'"]="p_h",s="s",["s'"]="s",c="ts\\",["c'"]="ts\\_h",ch="ts`",k="k",t="t",p="p",h="x",a="a",je="ie",ja="ia",["7"]="e",e="e",j7="ie",o="o",oa="uo",ue="ue",jo="io",u="u",u7="u",ui="uei",ju="u",M="u",Mi="i",i="i",gp="k",np="n",dp="t",rp="l",mp="m",bp="p",Np="N"},
        ES={a="a",e="e",i="i",o="o",u="u",I="i",U="u",y="y",j="j",["j\\"]="j",w="w",b="p",B="p",d="t",D="t",g="k",G="k",k="k",p="p_h",t="t_h",cl="t",l="l",rr="z`",r="z`",m="m",n="n",N="N",J="n",f="f",s="s",C="s\\",sh="s`",ch="ts`",x="x",T="s\\"}
    },
    ["Cantonese (SynthV Phonemes)"] = {
        KR={g="k",["g'"]="k_h",n="n",d="t",["d'"]="t_h",r="l",m="m",b="p",["b'"]="p_h",s="s",["s'"]="s",c="ts",["c'"]="ts_h",ch="ts_h",k="k",t="t",p="p",h="h",a="a:",je="e",ja="a:",["7"]="e",e="e",j7="e",o="o:",oa="o:",ue="u:",jo="o:",u="u:",u7="u:",ui="i:",ju="u:",M="u:",Mi="i:",i="i:",gp="k",np="n",dp="t",rp="l",mp="m",bp="p",Np="N"},
        ES={a="a:",e="e",i="i:",o="o:",u="u:",I="i:",U="u:",y="y",j="j",["j\\"]="j",w="w",b="p",B="p",d="t",D="t",g="k",G="k",k="k",p="p_h",t="t_h",cl="t",l="l",rr="l",r="l",m="m",n="n",N="N",J="n",f="f",s="s",C="s",sh="s",ch="ts_h",x="h",T="s"}
    }
}

local function convertNativeTagged(qList, sys)
    local target = nativeSourceMaps[sys]
    if not target then return nil end
    local out = {}
    for _, tagged in ipairs(qList) do
        local kind, body = tagged:match("^@([A-Z][A-Z])@(.*)$")
        if not kind then return nil end
        local map = target[kind]
        if not map then return nil end
        local parts = {}
        for token in body:gmatch("%S+") do
            local mapped = map[token]
            if mapped then
                for sub in mapped:gmatch("%S+") do parts[#parts+1] = sub end
            else
                parts[#parts+1] = token
            end
        end
        if #parts == 0 then parts[1] = sysDefV[sys] or "a" end
        out[#out+1] = table.concat(parts, " ")
    end
    return out
end

local function convertSystem(qList, sys, isJpn)
    local native = convertNativeTagged(qList, sys)
    if native then return native end
    local mp = sysMaps[sys]
    if not mp then return qList end

    -- 1. Merge standalone nasals/codas into the previous syllable
    local rawMerged = {}
    for _, ph in ipairs(qList) do
        if (ph == "N\\" or ph == "n" or ph == "m") and #rawMerged > 0 then
            rawMerged[#rawMerged] = rawMerged[#rawMerged] .. " " .. ph
        else
            rawMerged[#rawMerged+1] = ph
        end
    end

    -- 1b. Universal Non-Japanese Syllable Cleanup (applies to ALL non-Japanese (SynthV Phonemes) dropdowns)
    -- Strips Japanese ghost vowels (M/o), fixes tsu/fu splits, and merges diphthongs before symbol mapping
    local merged = {}
    local idx = 1
    while idx <= #rawMerged do
        local cur = rawMerged[idx]
        local nxt = rawMerged[idx+1]

        -- Fix Japanese "S M" + "ts M"/"p\ M" -> "S M" (e.g. "shooting" -> "shoo-")
        if (cur == "S M" or cur == "s M") and (nxt == "ts M" or nxt == "p\\ M") then
            merged[#merged+1] = "S M"
            idx = idx + 2
        -- Fix Japanese "ts M" -> "t M" only when NOT converting Japanese
        elseif cur:match("^ts M") and not isJpn then
            merged[#merged+1] = cur:gsub("^ts M", "t M")
            idx = idx + 1
        -- Merge ghost-vowel consonant clusters into next syllable (e.g. "s M" + "t a" -> "s t a", "b M" + "4 M" -> "b 4 M")
        elseif nxt and (
            cur:match("^s [Mo]$") and nxt:match("^[tpkmn4] ") or
            cur:match("^[bpgkftd] [Mo]$") and nxt:match("^[4j] ")
        ) then
            local c1 = cur:match("^(%S+)")
            rawMerged[idx+1] = c1 .. " " .. nxt
            idx = idx + 1
        -- Merge split diphthongs onto one note (e.g. "a" + "i m" -> "a i m", "n a" + "i" -> "n a i")
        elseif #merged > 0 and cur:match("^[iM]( [N\\nmptkbs4])?$") and merged[#merged]:match("[aeo]$") then
            merged[#merged] = merged[#merged] .. " " .. cur
            idx = idx + 1
        -- Fold trailing Japanese ghost-vowel syllables onto the previous syllable (e.g. "n a i" + "t o" -> "n a i t")
        elseif #merged > 0 and idx == #rawMerged and cur:match("^[kptbdg4mn] [Mo]$") and merged[#merged]:match("[aeiouM]$") then
            local coda = cur:match("^(%S+)")
            merged[#merged] = merged[#merged] .. " " .. coda
            idx = idx + 1
        else
            merged[#merged+1] = cur
            idx = idx + 1
        end
    end

    -- 2. Translate every cleaned token into the target language's valid X-SAMPA symbols
    local out = {}
    for _, ph in ipairs(merged) do
        local nativeKind, nativeBody = ph:match("^@([A-Z][A-Z])@(.*)$")
        if nativeKind and nativeSourceMaps[sys] and nativeSourceMaps[sys][nativeKind] then
            local map = nativeSourceMaps[sys][nativeKind]
            local cleanNative = {}
            for token in nativeBody:gmatch("%S+") do
                local mapped = map[token] or token
                for sub in mapped:gmatch("%S+") do
                    if cleanNative[#cleanNative] ~= sub then cleanNative[#cleanNative+1] = sub end
                end
            end
            if #cleanNative == 0 then cleanNative[1] = sysDefV[sys] or "a" end
            out[#out+1] = table.concat(cleanNative, " ")
        else
        local tk = {}
        for t in ph:gmatch("%S+") do
            if mp[t] then
                tk[#tk+1] = mp[t]
            elseif t:sub(-1) == "'" then
                local base = t:sub(1, -2)
                local mapped = mp[base] or base
                if sys == "Korean (SynthV Phonemes)" or sys == "Spanish (SynthV Phonemes)" then
                    tk[#tk+1] = mapped
                else
                    tk[#tk+1] = mapped .. " j"
                end
            else
                tk[#tk+1] = t
            end
        end

        -- 3. Collapse duplicate adjacent symbols (e.g. "j j" -> "j", "n n" -> "n")
        local clean = {}
        for _, sym in ipairs(tk) do
            for sub in sym:gmatch("%S+") do
                if clean[#clean] ~= sub then
                    clean[#clean+1] = sub
                end
            end
        end

        -- 4. Guarantee every note contains a vowel token for the selected legacy output mapping.
        local hasVowel = false
        for _, sym in ipairs(clean) do
            if sym:match("[aeiouAEIOUMQ@7]") then hasVowel = true; break end
        end
        if not hasVowel then
            clean[#clean+1] = sysDefV[sys] or "a"
        end

        -- 4b. Convert trailing Korean consonants into official Batchim (받침) symbols
        if sys == "Korean (SynthV Phonemes)" and #clean >= 2 then
            local batchim = { k="gp", g="gp", n="np", t="dp", d="dp", s="dp", r="rp", l="rp", m="mp", p="bp", b="bp", N="Np" }
            local last = clean[#clean]
            if not last:match("[aeiou7M]") and batchim[last] then
                clean[#clean] = batchim[last]
            end
        end

                -- 4c. Simplify illegal final consonant clusters for Spanish voicebanks (e.g. "s t" -> "s")
        if sys == "Spanish (SynthV Phonemes)" and #clean >= 3 then
            local vIdx = 0
            for idx = #clean, 1, -1 do
                if clean[idx]:match("[aeiou]") then vIdx = idx; break end
            end
            if vIdx > 0 and (#clean - vIdx) >= 2 then
                while #clean > vIdx + 1 do table.remove(clean) end
            end
        end
        -- 4d. Velar 'n' assimilation for English Arpasing
        if sys:find("^English X%-SAMPA") and #clean >= 2 then
            local joined = table.concat(clean, " "):gsub("n ([kg])", "N %1")
            clean = {}
            for s in joined:gmatch("%S+") do clean[#clean+1] = s end
        end

        out[#out+1] = table.concat(clean, " ")
        end -- native-tagged syllable vs legacy intermediate syllable
    end
    return out
end

local locK = {"t","sec1","lyr","srch","am","eu","as","af","sec2","sys","sty","len","pit","def","ui","ins","wlyr","vib","dyn","prev","rst","rstMsg","abt"}
local locD = {
    English = {"✦ KOTOBA OMNIVERSE v10.7 // 500 LANGS [%s] ✦","━━━ 🎤 LYRIC & LANGUAGE ENGINE ━━━","▸ Lyrics  (%d notes | '-' Hold | [ISO])","🔎 Quick Search  (Name, Native, or ISO)","🌎 Americas  (72)","🌍 Europe  (117)","🌏 Asia & Pacific  (121)","🌍 Africa & Middle East  (90)","━━━ 🎛️ SYNTHESIS & PREFERENCES ━━━","🗣️ Phoneme System","🎭 Vocal Style","⏱️ Auto-Note Length","🎵 Starting Pitch  (e.g. C4, F#3)","⭐ Default Language  (Saved)","🌐 UI / Idioma / Langue / Sprache / Lingua / Wika / 界面 / 言語 / 언어","✨ Auto-insert missing notes","📝 Write readable syllables to note lyrics (makes the shit understandable for basic humans)","〰️ Auto-vibrato on long notes","🎚️ Auto-dynamics (velocity)","🔍 Preview Phonemes Only (Will Not Edit Notes)","🔄 Reset Preferences to Default","All Kotoba OMNIVERSE preferences have been reset to default!","ℹ️ Show About & Quick Guide"},
    ["Español"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250 IDIOMAS [%s] ✦","━━━ 🎤 MOTOR DE LETRAS E IDIOMAS ━━━","▸ Letra  (%d notas | '-' Alargar | [ISO])","🔎 Búsqueda Rápida  (Nombre o ISO)","🌎 América  (40)","🌍 Europa  (75)","🌏 Asia y Pacífico  (82)","🌍 África y Medio Oriente  (53)","━━━ 🎛️ SÍNTESIS Y PREFERENCIAS ━━━","🗣️ Sistema de Fonemas","🎭 Estilo Vocal","⏱️ Duración Auto-Nota","🎵 Tono Inicial  (ej. C4, F#3)","⭐ Idioma Predeterminado  (Guardado)","🌐 Idioma de Interfaz / UI Language","✨ Auto-insertar notas faltantes","📝 Escribir sílabas legibles en las notas","〰️ Auto-vibrato en notas largas","🎚️ Auto-dinámica (velocidad)","🔍 Vista Previa de Fonemas (No Editar Notas)","🔄 Restablecer Preferencias por Defecto","¡Todas las preferencias de Kotoba OMNIVERSE se han restablecido!","ℹ️ Mostrar Acerca de y Guía Rápida"},
    ["中文"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250种语言 [%s] ✦","━━━ 🎤 歌词与多语言引擎 ━━━","▸ 歌词输入  (%d 音符 | '-' 延音 | [ISO])","🔎 快速搜索语言  (语言名 / 原文 / ISO)","🌎 美洲地区  (40)","🌍 欧洲地区  (75)","🌏 亚洲及太平洋  (82)","🌍 非洲及中东  (53)","━━━ 🎛️ 合成参数与偏好设置 ━━━","🗣️ 音素输出系统","🎭 演唱风格","⏱️ 自动插入音符长度","🎵 起始音高  (例如 C4, F#3)","⭐ 默认语言  (自动保存)","🌐 界面语言 / UI Language","✨ 自动插入缺失音符","📝 将可读音节写入音符歌词","〰️ 长音自动添加颤音","🎚️ 自动力度曲线 (Dynamics)","🔍 仅预览音素（不修改音符）","🔄 重置所有偏好设置为默认","Kotoba OMNIVERSE 的所有偏好设置已重置为默认值！","ℹ️ 显示关于与快速指南"},
    ["日本語"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250言語 [%s] ✦","━━━ 🎤 歌詞＆多言語エンジン ━━━","▸ 歌詞入力  (%d ノート | '-' 伸ばす | [ISO])","🔎 クイック言語検索  (言語名 / 原語 / ISO)","🌎 アメリカ大陸  (40)","🌍 ヨーロッパ  (75)","🌏 アジア・太平洋  (82)","🌍 アフリカ・中東  (53)","━━━ 🎛️ 合成設定＆プリファレンス ━━━","🗣️ 音素システム","🎭 ボーカルスタイル","⏱️ 自動挿入ノート長","🎵 開始音程  (例: C4, F#3)","⭐ デフォルト言語  (保存済)","🌐 表示言語 / UI Language","✨ 不足ノートを自動挿入","📝 読みやすい音節をノート歌詞に書き込む","〰️ ロングノートに自動ビブラート","🎚️ 自動ダイナミクス (ベロシティ)","🔍 音素のみプレビュー（ノートを編集しない）","🔄 設定をデフォルトにリセット","Kotoba OMNIVERSE のすべての設定が初期値にリセットされました！","ℹ️ バージョン情報とクイックガイドを表示"},
    ["한국어"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250개 언어 [%s] ✦","━━━ 🎤 가사 및 다국어 엔진 ━━━","▸ 가사 입력  (%d 노트 | '-' 장음 | [ISO])","🔎 빠른 언어 검색  (언어명 / 원어 / ISO)","🌎 아메리카  (40)","🌍 유럽  (75)","🌏 아시아 및 태평양  (82)","🌍 아프리카 및 중동  (53)","━━━ 🎛️ 합성 옵션 및 환경설정 ━━━","🗣️ 음소 시스템","🎭 보컬 스타일","⏱️ 자동 삽입 노트 길이","🎵 시작 음정  (예: C4, F#3)","⭐ 기본 언어  (저장됨)","🌐 인터페이스 언어 / UI Language","✨ 부족한 노트 자동 삽입","📝 읽기 쉬운 음절을 노트 가사에 기록","〰️ 긴 노트에 자동 비브라토","🎚️ 자동 다이내믹스 (벨로시티)","🔍 음소 미리보기만 실행 (노트 수정 안 함)","🔄 환경설정 기본값으로 초기화","모든 Kotoba OMNIVERSE 환경설정이 기본값으로 초기화되었습니다!","ℹ️ 정보 및 빠른 가이드 표시"},
    ["Français"] = {"✦ KOTOBA OMNIVERSE v9.0 // 400 LANGUES [%s] ✦","━━━ 🎤 MOTEUR DE PAROLES ET LANGUES ━━━","▸ Paroles  (%d notes | '-' Tenir | [ISO])","🔎 Recherche Rapide  (Nom, Natif ou ISO)","🌎 Amériques  (72)","🌍 Europe  (117)","🌏 Asie et Pacifique  (121)","🌍 Afrique et Moyen-Orient  (90)","━━━ 🎛️ SYNTHÈSE ET PRÉFÉRENCES ━━━","🗣️ Système de Phonèmes","🎭 Style Vocal","⏱️ Durée Auto des Notes","🎵 Hauteur Initiale  (ex. C4, F#3)","⭐ Langue par Défaut  (Sauvegardée)","🌐 Langue de l'Interface / UI Language","✨ Insérer auto. les notes manquantes","📝 Écrire les syllabes lisibles sur les notes","〰️ Auto-vibrato sur les notes longues","🎚️ Auto-dynamique (vélocité)","🔍 Aperçu des Phonèmes (Ne Pas Modifier les Notes)","🔄 Réinitialiser les Préférences par Défaut","Toutes les préférences de Kotoba OMNIVERSE ont été réinitialisées !","ℹ️ Afficher À Propos & Guide Rapide"},
    ["Deutsch"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250 SPRACHEN [%s] ✦","━━━ 🎤 TEXT- & SPRACH-ENGINE ━━━","▸ Liedtext  (%d Noten | '-' Halten | [ISO])","🔎 Schnellsuche  (Name, Nativ oder ISO)","🌎 Amerika  (40)","🌍 Europa  (75)","🌏 Asien & Pazifik  (82)","🌍 Afrika & Naher Osten  (53)","━━━ 🎛️ SYNTHESE & EINSTELLUNGEN ━━━","🗣️ Phonem-System","🎭 Gesangsstil","⏱️ Auto-Notenlänge","🎵 Starttonhöhe  (z. B. C4, F#3)","⭐ Standardsprache  (Gespeichert)","🌐 UI-Sprache / UI Language","✨ Fehlende Noten auto. einfügen","📝 Lesbare Silben in Notentext schreiben","〰️ Auto-Vibrato bei langen Noten","🎚️ Auto-Dynamik (Anschlagstärke)","🔍 Nur Phonem-Vorschau (Noten nicht bearbeiten)","🔄 Einstellungen auf Standard zurücksetzen","Alle Kotoba OMNIVERSE-Einstellungen wurden zurückgesetzt!","ℹ️ Über & Kurzanleitung anzeigen"},
    ["Filipino"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250 WIKA [%s] ✦","━━━ 🎤 MAKINA NG LIRIKO AT WIKA ━━━","▸ Liriko  (%d nota | '-' Pahabain | [ISO])","🔎 Mabilisang Hanap  (Pangalan o ISO)","🌎 Amerika  (40)","🌍 Europa  (75)","🌏 Asya at Pasipiko  (82)","🌍 Aprika at Gitnang Silangan  (53)","━━━ 🎛️ SINTESIS AT MGA PREPERENSYA ━━━","🗣️ Sistema ng Phoneme","🎭 Estilo ng Boses","⏱️ Auto-Haba ng Nota","🎵 Panimulang Tono  (hal. C4, F#3)","⭐ Default na Wika  (Naka-save)","🌐 Wika ng Interface / UI Language","✨ Auto-dagdag ng kulang na nota","📝 Isulat ang nababasang pantig sa mga nota","〰️ Auto-vibrato sa mahahabang nota","🎚️ Auto-dynamics (velocity)","🔍 I-preview Lang ang Phonemes (Huwag Baguhin ang Nota)","🔄 I-reset ang Mga Preperensya sa Default","Na-reset na sa default ang lahat ng preperensya ng Kotoba OMNIVERSE!","ℹ️ Ipakita ang Tungkol Dito at Gabay"},
     ["Italiano"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250 LINGUE [%s] ✦","━━━ 🎤 MOTORE TESTI E LINGUE ━━━","▸ Testo  (%d note | '-' Tieni | [ISO])","🔎 Ricerca Rapida  (Nome, Nativo o ISO)","🌎 Americhe  (40)","🌍 Europa  (75)","🌏 Asia e Pacifico  (82)","🌍 Africa e Medio Oriente  (53)","━━━ 🎛️ SINTESI E PREFERENZE ━━━","🗣️ Sistema Fonemi","🎭 Stile Vocale","⏱️ Durata Auto-Nota","🎵 Altezza Iniziale  (es. C4, F#3)","⭐ Lingua Predefinita  (Salvata)","🌐 Lingua Interfaccia / UI Language","✨ Inserisci auto. note mancanti","📝 Scrivi sillabe leggibili sulle note","〰️ Auto-vibrato sulle note lunghe","🎚️ Auto-dinamica (velocity)","🔍 Solo Anteprima Fonemi (Non Modificare le Note)","🔄 Ripristina Preferenze Predefinite","Tutte le preferenze di Kotoba OMNIVERSE sono state ripristinate!","ℹ️ Mostra Info e Guida Rapida"},
    ["Português"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250 IDIOMAS [%s] ✦","━━━ 🎤 MOTOR DE LETRAS E IDIOMAS ━━━","▸ Letra  (%d notas | '-' Estender | [ISO])","🔎 Busca Rápida  (Nome, Nativo ou ISO)","🌎 Américas  (40)","🌍 Europa  (75)","🌏 Ásia e Pacífico  (82)","🌍 África e Oriente Médio  (53)","━━━ 🎛️ SÍNTESE E PREFERÊNCIAS ━━━","🗣️ Sistema de Fonemas","🎭 Estilo Vocal","⏱️ Duração Auto-Nota","🎵 Tom Inicial  (ex. C4, F#3)","⭐ Idioma Padrão  (Salvo)","🌐 Idioma da Interface / UI Language","✨ Auto-inserir notas faltantes","📝 Escrever sílabas legíveis nas notas","〰️ Auto-vibrato em notas longas","🎚️ Auto-dinâmica (velocidade)","🔍 Apenas Pré-visualizar Fonemas (Não Editar Notas)","🔄 Redefinir Preferências para o Padrão","Todas as preferências do Kotoba OMNIVERSE foram redefinidas para o padrão!","ℹ️ Mostrar Sobre e Guia Rápido"},
    ["繁體中文"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250種語言 [%s] ✦","━━━ 🎤 歌詞與多語言引擎 ━━━","▸ 歌詞輸入  (%d 音符 | '-' 延音 | [ISO])","🔎 快速搜尋語言  (語言名 / 原文 / ISO)","🌎 美洲地區  (40)","🌍 歐洲地區  (75)","🌏 亞洲及太平洋  (82)","🌍 非洲及中東  (53)","━━━ 🎛️ 合成參數與偏好設定 ━━━","🗣️ 音素輸出系統","🎭 演唱風格","⏱️ 自動插入音符長度","🎵 起始音高  (例如 C4, F#3)","⭐ 預設語言  (自動儲存)","🌐 介面語言 / UI Language","✨ 自動插入缺失音符","📝 將可讀音節寫入音符歌詞","〰️ 長音自動添加顫音","🎚️ 自動力度曲線 (Dynamics)","🔍 僅預覽音素（不修改音符）","🔄 重設所有偏好設定為預設值","Kotoba OMNIVERSE 的所有偏好設定已重設為預設值！","ℹ️ 顯示關於與快速指南"},
    ["粵語"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250種語言 [%s] ✦","━━━ 🎤 歌詞同多語言引擎 ━━━","▸ 輸入歌詞  (%d 粒音符 | '-' 拖長 | [ISO])","🔎 快速搵語言  (語言名 / 原文 / ISO)","🌎 美洲地區  (40)","🌍 歐洲地區  (75)","🌏 亞洲及太平洋  (82)","🌍 非洲及中東  (53)","━━━ 🎛️ 合成設定同偏好 ━━━","🗣️ 音素輸出系統","🎭 唱腔風格","⏱️ 自動插入音符長度","🎵 起始音高  (例如 C4, F#3)","⭐ 預設語言  (已儲存)","🌐 介面語言 / UI Language","✨ 自動補返唔夠嘅音符","📝 將易讀音節寫入音符歌詞","〰️ 長音自動加顫音","🎚️ 自動力度曲線 (Dynamics)","🔍 淨係預覽音素（唔改音符）","🔄 重設所有偏好設定做預設值","Kotoba OMNIVERSE 嘅所有偏好設定已經重設做預設值！","ℹ️ 顯示關於同快速指南"},
    ["العربية"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250 لغة [%s] ✦","━━━ 🎤 محرك الكلمات واللغات ━━━","▸ الكلمات  (%d نوتات | '-' مد الصوت | [ISO])","🔎 بحث سريع  (الاسم أو الرمز ISO)","🌎 الأمريكتان  (40)","🌍 أوروبا  (75)","🌏 آسيا والمحيط الهادئ  (82)","🌍 إفريقيا والشرق الأوسط  (53)","━━━ 🎛️ التوليف والتفضيلات ━━━","🗣️ نظام الفونيمات","🎭 أسلوب الغناء","⏱️ الطول التلقائي للنوتة","🎵 الطبقة الصوتية الابتدائية  (مثل C4, F#3)","⭐ اللغة الافتراضية  (محفوظة)","🌐 لغة الواجهة / UI Language","✨ إضافة النوتات الناقصة تلقائياً","📝 كتابة المقاطع المقروءة في كلمات النوتات","〰️ اهتزاز تلقائي (Vibrato) للنوتات الطويلة","🎚️ ديناميكية تلقائية (السرعة)","🔍 معاينة الفونيمات فقط (دون تعديل النوتات)","🔄 إعادة ضبط التفضيلات إلى الافتراضي","تمت إعادة ضبط جميع تفضيلات Kotoba OMNIVERSE إلى الوضع الافتراضي!","ℹ️ عرض حول البرنامج والدليل السريع"},
    ["Русский"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250 ЯЗЫКОВ [%s] ✦","━━━ 🎤 ДВИЖОК ТЕКСТА И ЯЗЫКОВ ━━━","▸ Текст песни  (%d нот | '-' Тянуть | [ISO])","🔎 Быстрый поиск  (Название или ISO)","🌎 Америка  (40)","🌍 Европа  (75)","🌏 Азия и Океания  (82)","🌍 Африка и Ближний Восток  (53)","━━━ 🎛️ СИНТЕЗ И НАСТРОЙКИ ━━━","🗣️ Система фонем","🎭 Стиль вокала","⏱️ Длина авто-нот","🎵 Начальная нота  (напр. C4, F#3)","⭐ Язык по умолчанию  (Сохранён)","🌐 Язык интерфейса / UI Language","✨ Авто-вставка недостающих нот","📝 Записывать читаемые слоги в ноты","〰️ Авто-вибрато на длинных нотах","🎚️ Авто-динамика (velocity)","🔍 Только предпросмотр фонем (не менять ноты)","🔄 Сбросить настройки по умолчанию","Все настройки Kotoba OMNIVERSE сброшены до значений по умолчанию!","ℹ️ Показать О программе и Краткое руководство"},
    ["ไทย"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250 ภาษา [%s] ✦","━━━ 🎤 ระบบเนื้อร้องและภาษา ━━━","▸ เนื้อร้อง  (%d โน้ต | '-' ลากเสียง | [ISO])","🔎 ค้นหาภาษาด่วน  (ชื่อภาษา หรือ ISO)","🌎 อเมริกา  (40)","🌍 ยุโรป  (75)","🌏 เอเชียและแปซิฟิก  (82)","🌍 แอฟริกาและตะวันออกกลาง  (53)","━━━ 🎛️ การสังเคราะห์เสียงและการตั้งค่า ━━━","🗣️ ระบบหน่วยเสียง (Phoneme)","🎭 สไตล์เสียงร้อง","⏱️ ความยาวโน้ตอัตโนมัติ","🎵 ระดับเสียงเริ่มต้น  (เช่น C4, F#3)","⭐ ภาษาเริ่มต้น  (บันทึกแล้ว)","🌐 ภาษาหน้าจอ / UI Language","✨ เพิ่มโน้ตที่ขาดอัตโนมัติ","📝 เขียนพยางค์ที่อ่านง่ายลงในโน้ต","〰️ ใส่ลูกคอ (Vibrato) อัตโนมัติบนโน้ตยาว","🎚️ ไดนามิกอัตโนมัติ (Velocity)","🔍 แสดงตัวอย่างหน่วยเสียงเท่านั้น (ไม่แก้ไขโน้ต)","🔄 รีเซ็ตการตั้งค่าเป็นค่าเริ่มต้น","รีเซ็ตการตั้งค่าทั้งหมดของ Kotoba OMNIVERSE เป็นค่าเริ่มต้นแล้ว!","ℹ️ แสดงเกี่ยวกับโปรแกรมและคู่มือย่อ"},
    ["Tiếng Việt"] = {"✦ KOTOBA OMNIVERSE v10.7 // 250 NGÔN NGỮ [%s] ✦","━━━ 🎤 BỘ XỬ LÝ LỜI BÀI HÁT & NGÔN NGỮ ━━━","▸ Lời bài hát  (%d nốt | '-' Kéo dài | [ISO])","🔎 Tìm nhanh ngôn ngữ  (Tên hoặc ISO)","🌎 Châu Mỹ  (40)","🌍 Châu Âu  (75)","🌏 Châu Á & Thái Bình Dương  (82)","🌍 Châu Phi & Trung Đông  (53)","━━━ 🎛️ TỔNG HỢP & TÙY CHỈNH ━━━","🗣️ Hệ thống âm vị (Phoneme)","🎭 Phong cách giọng hát","⏱️ Độ dài nốt tự động","🎵 Cao độ bắt đầu  (vd: C4, F#3)","⭐ Ngôn ngữ mặc định  (Đã lưu)","🌐 Ngôn ngữ giao diện / UI Language","✨ Tự động chèn nốt còn thiếu","📝 Ghi âm tiết dễ đọc vào lời nốt nhạc","〰️ Tự động ngân (Vibrato) cho nốt dài","🎚️ Tự động sắc thái (Velocity)","🔍 Chỉ xem trước âm vị (Không sửa nốt)","🔄 Đặt lại tùy chỉnh về mặc định","Tất cả tùy chỉnh của Kotoba OMNIVERSE đã được đặt lại về mặc định!","ℹ️ Hiện Giới thiệu & Hướng dẫn nhanh"}
}


-- KOTOBA OMNIVERSE PHASE 2 TOOLING
-- Safe, user-managed pronunciation data. Dictionary values use the script's
-- existing intermediate phoneme tokens and are passed through the chosen
-- legacy output adapter. A manually supplied voice inventory is required
-- before the script claims a phoneme is supported by a particular voicebank.

local function trimText(s)
    return (tostring(s or ""):gsub("^%s+", ""):gsub("%s+$", ""))
end

local function userDataPath(name)
    local home = os.getenv("APPDATA") or os.getenv("HOME") or "."
    local sep = (home:find("\\", 1, true) and "\\" or "/")
    return home .. sep .. name
end

local function readTextFile(path)
    local f = io.open(path, "r")
    if not f then return "" end
    local data = f:read("*a") or ""
    f:close()
    return data
end

local function writeTextFile(path, data)
    local f, err = io.open(path, "w")
    if not f then return false, err end
    f:write(data or "")
    f:close()
    return true
end

local function parseUserMap(data, lowercaseKeys)
    local map = {}
    if lowercaseKeys == nil then lowercaseKeys = true end
    for line in (data or ""):gmatch("[^\r\n]+") do
        line = trimText(line)
        if line ~= "" and line:sub(1,1) ~= "#" then
            local k, v = line:match("^(.-)%s*=%s*(.-)$")
            if k and v and trimText(k) ~= "" and trimText(v) ~= "" then
                map[lowercaseKeys and trimText(k):lower() or trimText(k)] = trimText(v)
            end
        end
    end
    return map
end

local function parseInventory(data)
    local set = {}
    for token in (data or ""):gmatch("%S+") do set[token] = true end
    return set
end

local function detectScriptLanguage(word, fallback)
    -- Script-level detection only: Han characters are ambiguous between
    -- Mandarin and Cantonese, so the selected language remains the tie-breaker.
    local ok, hasKana, hasHangul, hasHan = pcall(function()
        local kana, hangul, han = false, false, false
        if utf8 and utf8.codes then
            for _, cp in utf8.codes(word) do
                if (cp >= 0x3040 and cp <= 0x30FF) or (cp >= 0x31F0 and cp <= 0x31FF) then kana = true end
                if cp >= 0xAC00 and cp <= 0xD7AF then hangul = true end
                if (cp >= 0x3400 and cp <= 0x4DBF) or (cp >= 0x4E00 and cp <= 0x9FFF) then han = true end
            end
        end
        return kana, hangul, han
    end)
    if not ok then return fallback end
    if hasKana then return "Japanese" end
    if hasHangul then return "Korean" end
    if hasHan then
        if fallback == "Cantonese" then return "Cantonese" end
        return "Mandarin"
    end
    return fallback
end

-- IPA input is deliberately explicit and conservative. One whitespace-delimited
-- IPA syllable is converted to one note; unknown symbols are retained for the
-- later inventory check instead of silently guessed.
local ipaToIntermediate = {
    ["p"]="p", ["b"]="b", ["t"]="t", ["d"]="d", ["k"]="k", ["g"]="g",
    ["m"]="m", ["n"]="n", ["ŋ"]="N\\", ["f"]="p\\", ["v"]="p\\",
    ["s"]="s", ["z"]="z", ["ʃ"]="S", ["ʒ"]="Z", ["h"]="h",
    ["tʃ"]="tS", ["dʒ"]="dZ", ["ɹ"]="4", ["r"]="4", ["ɾ"]="4",
    ["l"]="l", ["w"]="w", ["j"]="j",
    ["i"]="i", ["ɪ"]="i", ["e"]="e", ["ɛ"]="e", ["æ"]="a",
    ["ɑ"]="a", ["ɒ"]="o", ["ɔ"]="o", ["o"]="o", ["ʊ"]="M",
    ["u"]="M", ["ə"]="4", ["ʌ"]="a", ["ɜ"]="4", ["ɚ"]="4",
    ["a"]="a", ["ɐ"]="4", ["ɨ"]="i", ["y"]="i", ["ø"]="e",
    ["œ"]="e", ["ɯ"]="M", ["ɤ"]="o", ["ɡ"]="g"
}

local function ipaSyllableToIntermediate(syllable)
    local out, i = {}, 1
    while i <= #syllable do
        local two = syllable:sub(i, i + 2)
        local one = syllable:sub(i, i + 2)
        local oneByte = syllable:sub(i, i)
        local matched, consumed = nil, 0
        -- Prefer common two-symbol affricates, then UTF-8 codepoints.
        if two == "tʃ" or two == "dʒ" then
            matched, consumed = ipaToIntermediate[two], #two
        elseif one == "ŋ" or one == "ʃ" or one == "ʒ" or one == "ɹ" or one == "ɾ"
            or one == "ɪ" or one == "ɛ" or one == "æ" or one == "ɑ" or one == "ɒ"
            or one == "ɔ" or one == "ʊ" or one == "ə" or one == "ʌ" or one == "ɜ"
            or one == "ɚ" or one == "ɐ" or one == "ɨ" or one == "ø" or one == "œ"
            or one == "ɯ" or one == "ɤ" or one == "ɡ" then
            matched, consumed = ipaToIntermediate[one], #one
        else
            matched, consumed = ipaToIntermediate[oneByte], 1
        end
        if matched then
            out[#out + 1] = matched
        else
            -- Preserve an unknown UTF-8 codepoint as a token so diagnostics
            -- can report it instead of silently deleting it.
            local b = syllable:byte(i)
            local n = (b and b >= 240) and 4 or ((b and b >= 224) and 3 or ((b and b >= 192) and 2 or 1))
            out[#out + 1] = syllable:sub(i, i + n - 1)
            consumed = n
        end
        i = i + math.max(consumed, 1)
    end
    return table.concat(out, " ")
end

local function applyUserSubstitutions(phonemeString, mode, substitutions, inventory)
    local exact, changed, missing = 0, 0, {}
    local tokens, out = {}, {}
    for token in (phonemeString or ""):gmatch("%S+") do tokens[#tokens + 1] = token end
    for _, token in ipairs(tokens) do
        if not inventory or next(inventory) == nil or inventory[token] then
            out[#out + 1] = token
            exact = exact + 1
        else
            local replacement = (mode ~= "Strict") and (substitutions[token] or substitutions[token:lower()]) or nil
            if replacement then
                local replacementTokens = {}
                for t in replacement:gmatch("%S+") do replacementTokens[#replacementTokens + 1] = t end
                local replacementOK = #replacementTokens > 0
                for _, t in ipairs(replacementTokens) do
                    if not inventory[t] then replacementOK = false end
                end
                if replacementOK then
                    for _, t in ipairs(replacementTokens) do out[#out + 1] = t end
                    changed = changed + 1
                else
                    out[#out + 1] = token
                    missing[#missing + 1] = token
                end
            else
                out[#out + 1] = token
                missing[#missing + 1] = token
            end
        end
    end
    -- Aggressive mode permits one additional user-defined substitution pass.
    if mode == "Aggressive" and changed > 0 then
        local second = {}
        for _, token in ipairs(out) do
            local replacement = substitutions[token] or substitutions[token:lower()]
            if replacement then
                local valid, repl = true, {}
                for t in replacement:gmatch("%S+") do
                    repl[#repl + 1] = t
                    if not inventory[t] then valid = false end
                end
                if valid and #repl > 0 then
                    for _, t in ipairs(repl) do second[#second + 1] = t end
                else
                    second[#second + 1] = token
                end
            else
                second[#second + 1] = token
            end
        end
        out = second
    end
    local total = #tokens
    local confidence = total > 0 and math.floor((exact / total) * 100 + 0.5) or 0
    return table.concat(out, " "), confidence, missing, changed
end

local function formatMapHelp()
    return "# One entry per line\n# word=intermediate phoneme tokens\n# Example: kotoba=k o t o b a\n"
end


local function phToLyric(ph, isHold)
    if isHold then return "-" end
    local s = " " .. ph .. " "
    local rules = {
        " tS ", " ch ", " dZ ", " j ", " S ", " sh ", " Z ", " zh ",
        " ts ", " ts ", " dz ", " dz ", " N\\ ", " n ", " Np ", " ng ",
        " p\\ ", " f ", " C ", " h ", " J ", " ny ", " 4 ", " r ",
        " A: ", " a ", " O: ", " o ", " i: ", " i ", " u: ", " u ",
        " M ", " u ", " @ ", " e ", " V ", " a ", " U ", " u ",
        " k_h ", " k ", " p_h ", " p ", " t_h ", " t ",
        " ts` ", " ch ", " dz` ", " j ", " s` ", " sh ", " z` ", " zh ",
        " gp ", " k ", " np ", " n ", " dp ", " t ", " rp ", " l ", " mp ", " m ", " bp ", " p ",
        " Sil ", " - "
    }
    for i = 1, #rules, 2 do
        s = s:gsub(rules[i], rules[i + 1])
    end
    s = s:gsub("'", ""):gsub(":", ""):gsub("%s+", "")
    return (s ~= "") and s or "a"
end

-- Kotoba OMNIVERSE Phase 3.
-- Studio 1.x / legacy output path retained; Studio 2.3+ has a guarded native
-- English simplified-phoneme adapter. Other Studio 2.3+ languages remain disabled
-- until their language-specific tables are independently verified.
-- Synthesizer V Studio 1.x host adapter and UI.
-- The language engines above this section are intentionally kept intact.
-- NOTE: subMode is persisted/configurable in this phase. Automatic per-voicebank
-- phoneme inventory detection and substitution are deliberately not guessed here:
-- the public script API exposes note phonemes, but does not document a reliable
-- general-purpose query for every installed voicebank's complete accepted inventory.

function getClientInfo()
    return {
        name = "Kotoba OMNIVERSE",
        category = "KOTOBA OMNI",
        author = "VSUTAU and contributors",
        versionNumber = 22,
        minEditorVersion = 65536
    }
end

local function prefPath()
    local home = os.getenv("APPDATA") or os.getenv("HOME") or "."
    local sep = (home:find("\\", 1, true) and "\\" or "/")
    return home .. sep .. "kotoba_omni_sv1_prefs.txt"
end

local function dictionaryPath() return userDataPath("kotoba_omni_dictionary.txt") end
local function substitutionPath() return userDataPath("kotoba_omni_substitutions.txt") end
local function inventoryPath(profile)
    local safe = trimText(profile or "Manual"):gsub("[^%w%-_]", "_")
    if safe == "" then safe = "Manual" end
    return userDataPath("kotoba_omni_voice_" .. safe .. "_inventory.txt")
end

local function loadPrefs()
    local p = { ui="English", defLang="English", nlen="Eighth (240)", npitch="C4", out="Japanese (SynthV Phonemes)", subMode="Balanced", autoins=1, wlyr=1, vib=0, dyn=1, autoDetect=0, ipaInput=0, voiceProfile="Manual / unspecified" }
    local f = io.open(prefPath(), "r")
    if f then
        for ln in f:lines() do
            local k, v = ln:match("^([^=]+)=(.*)$")
            if k then
                if k == "autoins" or k == "wlyr" or k == "vib" or k == "dyn" or k == "autoDetect" or k == "ipaInput" then p[k] = tonumber(v) or p[k]
                else p[k] = v end
            end
        end
        f:close()
    end
    -- Keep output selections saved by pre-v18 versions compatible with the renamed choices.
    local legacyOutputNames = {
        ["Japanese X-SAMPA"] = "Japanese (SynthV Phonemes)",
        ["English X-SAMPA"] = "English Arpasing",
        ["Korean X-SAMPA"] = "Korean (SynthV Phonemes)",
        ["Chinese X-SAMPA"] = "Mandarin Chinese (SynthV Phonemes)",
        ["Cantonese X-SAMPA"] = "Cantonese (SynthV Phonemes)",
        ["Spanish X-SAMPA"] = "Spanish (SynthV Phonemes)"
    }
    if p.out == "English Arpasing (V4+ Voicebanks)" then p.out = "English Arpasing" end
    p.out = legacyOutputNames[p.out] or p.out
    return p
end

local function savePrefs(p)
    local f = io.open(prefPath(), "w")
    if f then
        for k, v in pairs(p) do f:write(k, "=", tostring(v), "\n") end
        f:close()
    end
end

local function splitChoices(csv, display)
    local out = {}
    for item in (csv or ""):gmatch("[^,]+") do
        item = item:match("^%s*(.-)%s*$")
        out[#out + 1] = display and (langDisp[item] or item) or item
    end
    return out
end

local function choiceIndex(choices, value)
    for i, v in ipairs(choices) do if v == value then return i - 1 end end
    return 0
end

local function selectedLanguage(answers, regionWidgets, search, defaultLang)
    local found = findLang(search, table.concat((function()
        local a = {"English"}
        for k in pairs(langDisp) do if k ~= "English" then a[#a+1] = k end end
        table.sort(a)
        return a
    end)(), ","))
    if found then return found end
    for _, id in ipairs(regionWidgets) do
        local idx = answers[id]
        local choices = regionWidgets._choices and regionWidgets._choices[id]
        if type(idx) == "number" and choices and choices[idx + 1] then
            local k = fromDisp(choices[idx + 1])
            if k and k ~= "-- Select --" then return k end
        end
    end
    return defaultLang or "English"
end

local function noteOnset(n) return n:getOnset() end
local function noteDuration(n) return n:getDuration() end
local function noteLyrics(n) return n:getLyrics() or "" end
local function notePitch(n) return n:getPitch() end

local function applyAutoVibrato(note, duration, timeAxis, onset)
    -- Version-1 note attributes support vibrato directly (unlike the old VS* API).
    local startSec, endSec = timeAxis:getSecondsFromBlick(onset), timeAxis:getSecondsFromBlick(onset + duration)
    local seconds = math.max(0, endSec - startSec)
    if seconds < 0.45 then return end
    local attrs = note:getAttributes() or {}
    attrs.tF0VbrStart = seconds * 0.62
    attrs.tF0VbrLeft = math.min(0.12, seconds * 0.12)
    attrs.tF0VbrRight = math.min(0.12, seconds * 0.12)
    attrs.dF0Vbr = 0.18
    attrs.pF0Vbr = 0
    attrs.fF0Vbr = 5.2
    note:setAttributes(attrs)
end

local function applyAutoDynamics(group, note, isHold)
    -- Studio 1 exposes Loudness as NoteGroup automation rather than Vocaloid velocity.
    local ok, loudness = pcall(function() return group:getParameter("loudness") end)
    if not ok or not loudness then return end
    local onset, finish = note:getOnset(), note:getEnd()
    local value = (isHold or note:getDuration() < 240) and -6.0 or -2.0
    loudness:add(onset, value)
    loudness:add(finish, value)
end

function main()
    local hostInfo = nil
    pcall(function() hostInfo = SV:getHostInfo() end)
    local hostMajor, hostMinor = nil, nil
    local isStudio23Plus = false
    if hostInfo and hostInfo.hostVersion then
        hostMajor, hostMinor = tostring(hostInfo.hostVersion):match("^(%d+)%.(%d+)")
        hostMajor, hostMinor = tonumber(hostMajor), tonumber(hostMinor)
        isStudio23Plus = hostMajor and hostMinor and hostMajor >= 2 and
            (hostMajor > 2 or hostMinor >= 3) or false
    end
    local editor = SV:getMainEditor()
    if not editor then SV:showMessageBox("Kotoba OMNIVERSE", "Open a piano-roll track before running this script."); SV:finish(); return end
    local groupRef = editor:getCurrentGroup()
    if not groupRef then SV:showMessageBox("Kotoba OMNIVERSE", "No note group is currently open."); SV:finish(); return end
    local group = groupRef:getTarget()
    if not group then SV:showMessageBox("Kotoba OMNIVERSE", "The current note group could not be accessed."); SV:finish(); return end

    local all = {}
    for i = 1, group:getNumNotes() do all[#all+1] = group:getNote(i) end
    local selected = editor:getSelection():getSelectedNotes() or {}
    local selectedSet, tgt = {}, {}
    for _, n in ipairs(selected) do selectedSet[n:getIndexInParent()] = true end
    if #selected > 0 then
        for i, n in ipairs(all) do if selectedSet[i] then tgt[#tgt+1] = n end end
    else
        tgt = all
    end
    table.sort(tgt, function(a,b) return noteOnset(a) < noteOnset(b) end)

    local pf = loadPrefs()
    local rawL = locD[pf.ui] or locD.English
    local L = {}
    for i, k in ipairs(locK) do L[k] = rawL[i] end

    -- Keep control captions short and plain: SynthV's custom-dialog label
    -- column is narrow on some platforms and clips long/emoji-prefixed text.
    -- Full explanations remain in the page descriptions and help text.
    L.am, L.eu, L.as, L.af = "Americas (177)", "Europe (213)", "Asia-Pacific (364)", "Africa-ME (246)"
    L.sys, L.prev = "Phoneme set", "Preview only (no note edits)"
    L.len, L.pit, L.def = "Note length", "Start pitch", "Default language"
    L.ins, L.wlyr, L.vib, L.dyn = "Insert missing notes", "Write syllables to lyrics", "Auto-vibrato", "Auto-dynamics"
    L.rst, L.abt = "Reset preferences", "About / Quick guide"

    local regionDefs = {
        {id="am", cap=L.am, list="-- Select --,Abenaki,Achuar,Achumawi,Aguaruna,Ahtna,Algonquin,Amahuaca,Andoque,Apinayé,Arawak,Arhuaco,Arikara,Ashaninka,Atakapa,Atikamekw,Awa Pit,Awa-Cuaiquer,Aymara,Barí,Blackfoot,Bora,Bribri,Cabécar,Cacua,Caddo,Cahuilla,Carib,Cayuga,Chamicuro,Cherokee,Cheyenne,Chibcha,Chimariko,Chinantec,Chinook,Chinook Jargon,Chippewa,Chiquitano,Chitimacha,Choctaw,Cholón,Chontal,Cocama,Cocopa,Cofán,Comanche,Coreguaje,Cree,Cupeño,Desano,Emberá,English,ES: Caribbean,ES: LatAm,ES: Rioplatense,FR: Can. Sung,FR: Canadian,Guahibo,Guambiano,Guarani,Haitian Creole,Halkomelem,Hixkaryana,Hopi,Huastec,Huichol,Huitoto,Hupa,Ikpeng,Inga,Inuktitut,Inupiaq,Inuvialuktun,Iquito,Jamaican Patois,Jaqaru,K'iche',Kaqchikel,Karuk,Kawésqar,Kekchi,Keres,Kichwa,Kiliwa,Klamath-Modoc,Kokama-Kokamilla,Kulina,Kuna,Lakota,Leko,Lushootseed,Machiguenga,Mam,Mapoyo,Mapudungun,Matsés,Mazatec,Mi'kmaq,Miskito,Mixe,Mixtec,Mohave,Mohawk,Movima,Munduruku,Murui,Muscogee,Nahuatl,Nambikwara,Navajo,Nawat,Nomatsigenga,Nuu-chah-nulth,Ojibwe,Omagua,Oneida,Otomi,Páez,Palenquero,Panare,Pankararu,Papiamento,Pemon,Piapoco,Pima,Piro,Potawatomi,PT: Brazil,Puinave,Purépecha,Q'anjob'al,Qawasqar,Quechan,Quechua,Rapa Nui,Resígaro,Seneca,Seri,Shipibo-Konibo,Shuar,Siona,Sranan Tongo,Tacana,Tariana,Tewa,Ticuna,Tlingit,Totonac,Trumai,Tucano,Tupi,Tz'utujil,Tzeltal,Tzotzil,Urarina,Wampanoag,Wappo,Warao,Washo,Wayuu,Wichí,Xavante,Xerente,Yagua,Yaminawa,Yanesha,Yanomami,Yavapai,Yine,Yucatec Maya,Yukpa,Yupik,Yuracaré,Yurok,Záparo,Zapotec,Zuni"},
        {id="eu", cap=L.eu, list="-- Select --,Abkhaz,Albanian,Alemannic,Alemannic Walser,Alsatian,Angloromani,Aragonese,Aranese,Arbëresh,Arbëreshë,Aromanian,Arpitan,Arvanitic,Arvanitika,Astur-Leonese,Asturian,Avar,Balkan Romani,Basque,Bats,Bavarian,BE: Taraskievica,Belarusian,Bergamasque,Berrichon,Bolognese,Bosnian,Bourguignon,Brescian,Breton,Bulgarian,Burgenland Croatian,Campidanese,Campidanian Sardinian,Cantabrian,Carpathian Rusyn,Catalan,Cimbrian,Cisalpine,Cornish,Corsican,Croatian,Czech,Dalecarlian,Dalecarlian Swedish,Dalmatian,Danish,DE: Austrian,DE: Standard,DE: Swiss,Dutch,Emilian,Emilian-Romagnol,EN: British,Erzya,ES: Castilian,Esperanto,Estonian,Extremaduran,Faetar,Fala,Faroese,Finnish,Flemish,FR: Spoken,FR: Sung,Franco-Canadian French,Franco-Provençal,Frisian,Friulian,Gagauz,Galician,Gallo,Gallo-Italic,Gallo-Romance,Gardiol,Gascon,Genoese,Georgian,Gheg Albanian,Gorani,Greek,Griko,Hill Mari,Hungarian,Icelandic,Inari Sami,Ingrian,Irish,Istriot,Istro-Romanian,Italian,Jèrriais,Judeo-Italian,Judeo-Spanish,Jutish,Kalmyk,Karelian,Kashubian,Kashubian Slovincian,Kildin Sami,Komi,Kven,Ladin,Languedocien,Latgalian,Latin,Latvian,Laz,Ligurian,Ligurian Genoese,Lithuanian,Livonian,Livvi,Lombard,Lombard Western,Lorrain,Low German,Lower Sorbian,Lule Sami,Lusatian,Luxembourgish,Macedonian,Maltese,Manx,Meadow Mari,Meänkieli,Megleno-Romanian,Mirandese,Mòcheno,Mòcheno Fersentaler,Moksha,Moldovan,Monegasque,Moselle Franconian,Neapolitan,Neapolitan-Calabrian,Nones,Norman,Norman French,Northern Frisian,Northern Sami,Norwegian,Occitan,Old Church Slavonic,Old English,Old Norse,Old Prussian,Ossetian,Pannonian Rusyn,Pennsylvania Dutch,Picard,Picard Walloon,Piedmontese,Pite Sami,Poitou-Saintongeais,Polish,Ponthieu,Provençal,PT: Portugal,Romani,Romanian,Romansh,Russian,Rusyn,Samogitian,Sardinian,Sassarese,Saterfriesisch,Saterland Frisian,Saterlandic,Scottish Gaelic,Serbian,Shetlandic,Shtokavian,Sicilian,Silesian,Silesian German,Skolt Sami,Slavic: Auto,Slovak,Slovenian,South Estonian,Southern Sami,Swedish,Swiss German,Tarantino,Töitschu,Tornedalen Finnish,Tosk Albanian,Trentino,Udmurt,Ukrainian,Upper Sorbian,Valdôtain,Valencian,Vallader,Venetian,Veps,Voro,Võro,Walloon,Welsh,West Flemish,West Frisian Hindeloopen,Yiddish,Yola,Zarphatic,Zarphatic Judeo-French,Zazaki Northern,Zazaki Southern,Zemgalian,Zimbrish"},
        {id="as", cap=L.as, list="-- Select --,Aari,Abaza,Abui,Acehnese,Achang,Adang,Adi,Adyghe,Aghul,Aghwan,Ainu,Akhvakh,Aklanon,Aklanon Inabaknon,Altai,Alutor,Amdo Tibetan,Amis,Andi,Angami,Anong,Anuta,Anuta Tikopia,Ao,Apatani,Arakanese,Archi,Armenian Hamshen,Arosi,Assamese,Assamese Goalpariya,Atayal,Atong,Awadhi,Babuza,Badaga,Bagri,Bai,Bajjika,Balinese,Balochi,Balti,Balti Shina,Banggai,Banjarese,Banjarese Hulu,Bargam,Bashkir Mishar,Batak,Batsbi,Bawm,Bena,Bengali,Bezhta,Bhadrawahi,Bhatri,Bhili,Bhojpuri,Bikol,Bikol Central,Bima,Bishnupriya Manipuri,Bislama,Bislama Rural,Bodo,Bodo Parja,Bontoc,Boro,Botlikh,Brahui,Brahui Sarawani,Brokpa,Buginese,Bunak,Bundeli,Bunun,Burmese,Burmese Tavoyan,Burushaski,Burushaski Hunza,Buryat,Cantonese,Cao Lan,Cebuano,Chak,Chakma,Chamalal,Chambeali,Chamorro,Chantyal,Chavacano,Chavchuven,Chepang,Chhattisgarhi,Chin Falam,Chin Hakha,Chin Mizo,Chin Tedim,Chiru,Chittagonian,Chokri,Chothe,Chukchi,Churahi,Chuukese,Dafla,Daga,Daju,Darai,Dargwa,Darma,Deori,Dhimal,Dimasa,Dirang Monpa,Dogri,Drehu,Dulong,Dungan,Dusun,Dzongkha,East Futuna,East Uvean,Eastern Kayah,Eastern Tamang,EN: Australian,Ersu,Evenki,Fagauvea,Fijian,Filipino,Futunan,Galo,Gan,Gangte,Garhwali,Garo,Garo A·we,Gilbertese,Godoberi,Gojri,Gondi,Gujarati,Gurung,Hajong,Hakka,Halbi,Hani,Hani Bisu,Harauti,Haryanvi,Hawaiian,Hiligaynon,Hindi,Hinuq,Hiri Motu,Hmar,Hmong,Ho,Hokkien,Hrangkhol,Iaai,Iban,Ibanag,Idu Mishmi,Ifira-Mele,Ilocano,Indonesian,Ingush,Irula,Japanese,Javanese,Jingpho,Jirel,Juang,Kabardian,Kachari,Kachin Jinghpaw,Kagate,Kalasha,Kamang,Kangri,Kani,Kankanaey,Kannada,Kapampangan,Kapingamarangi,Kapingamarangi Pohnpeic,Karakalpak,Karata,Karbi,Karbi Amri,Karen,Kashmiri,Katu,Kazakh,Khamti,Kharia,Khasi,Khmer,Khowar,Khwarshi,Kinaray-a,Kinnauri,KO: North Korean,Kodava,Kokborok,Kolami,Konkani,Korean,Korku,Kosraean,Koya,Kui,Kumaoni,Kurukh,Kuvi,Kyrgyz,Ladakhi,Lahu,Lak,Lao,Lau,Lepcha,Lezgian,Lifu,Limbu,Lisu,Madurese,Magahi,Maithili,Makassarese,Malay,Malayalam,Malto,Mandarin,Mandeali,Mangareva,Manobo,Maori,Maranao,Marathi,Marma,Marshallese,Marwari,Meitei,Mele-Fila,Mentawai,Mewari,Minangkabau,Mizo,Mokilese,Mongolian,Mota,Mru,Mundari,Nakanai,Nanai,Nauruan,Nepali,Newar,Nias,Niuafo’ou,Niuean,Northern Thai,Nukuoro,Nukuoro Polynesian,Odia,Okinawan,Paiwan,Palauan,Palaung,Palembang,Pangasinan,Paniya,Parji,Pijin,Pileni,Pingelapese,Pnar,Pohnpeian,Punjabi,Raga,Rajasthani,Rakhine,Rangpuri,Rejang,Rengma,Rennell-Bellona,Rennellese,Rohingya,Rotokas,Rotuman,Rukai,Rutul,Sa'a,Samoan,Santali,Saraiki,Saurashtra,Sema,Shan,Sherpa,Shina,Sikaiana,Sikaiana Polynesian,Sikkimese,Sindhi,Sinhala,Söl,Southern Thai,Sundanese,Sylheti,Tabasaran,Tagbanwa,Tahitian,Tahitian Austral,Tajik,Takuu,Tamang,Tamil,Tangkhul,Tatar,Tausug,Telugu,Teochew,Tetum,Thai,Tharu,Tibetan,Tikopia,Tindi,Toda,Tok Pisin,Tokelauan,Tongan,Tongan Niuafo'ou,Toto,Tsakhur,Tsez,Tulu,Turkmen,Tuvaluan,Tuvan,Udi,Ulithian,Urdu,Uyghur,Uzbek,Vaeakau-Taumako,VI: Hanoi,VI: Saigon,Wa,Wancho,Waray,West Futuna,Woleaian,Wu,Xiang,Yaeyama,Yakan,Yami,Yapese,Zeme"},
        {id="af", cap=L.af, list="-- Select --,Abidji,Acholi,Afade,Afar,Afrikaans,Aghem,Aja,Aja-Gbe,Akan,Alaba,Alur,Amba,Amharic,Anii,Anuak,Anyin,AR: Egyptian,AR: Gulf,AR: Levantine,AR: Maghrebi,AR: MSA,Arbore,Armenian,Asa,Azerbaijani,Babanki,Badyara,Bafaw-Balong,Bafia,Bafut,Bagvalal,Baka,Bakossi,Bakweri,Balanta,Bambara,Bamileke,Banda,Bandi,Bangi,Banyun,Bariba,Bashkir,Bassa,Bassa Vah,Beja,Bemba,Bete,Bété Gagnoa,Biafada,Bilen,Birwa,Bisa,Bissa,Boko,Boma,Bomwali,Bondei,Bongo,Bube,Bubi,Buduma,Bulu,Bura,Chaga,Chaha,Chechen,Chichewa,Chokwe,Chuvash,Chuwabu,Daba,Dagaare,Dagbani,Dahalo,Daju Darfur,Dangme,Dazaga,Dendi,Dholuo,Didinga,Dinka,Dizi,Doyayo,Dugun,Edo,Efik,Ega,Ejagham,Ekajuk,Ekpeye,Engenni,Enwan,Esan,Ewe,Ewondo,Fali,Fang,Fante,Fipa,Fon,Fula,Fulfulde,Ga,Ga-Adangbe,Gamo,Gbagyi,Gbaya,Gedeo,Gikuyu,Gikyode,Gola,Gonja,Gude,Gumuz,Gurene,Gurenɛ,Gurma,Gusii,Gwere,Hadiyya,Hamar,Hausa,Haya,Hebrew,Hehe,Hemba,Herero,Holoholo,Idoma,Igbo,Ik,Iraqw,Isoko,Jju,Jola,Jukun,Kabiye,Kabwa,Kabyle,Kafa,Kakwa,Kalenjin,Kamba,Kamuku,Kanembu,Kanuri,Karamojong,Karekare,Kera,Kerewe,Kimbundu,Kimeru,Kinyarwanda,Kipsigis,Kirundi,Kisi,Kissi,Kongo,Konkomba,Kono,Konso,Kpelle,Krio,Kurdish,Kuria,Kusaal,Lango,Lega,Lendu,Limba,Lingala,Lobi,Loma,Lomwe,Lozi,Luba-Kasai,Luba-Katanga,Luganda,Lugbara,Maasai,Maba,Makhuwa,Makonde,Malagasy,Maldivian,Mambila,Mandinka,Manjak,Mbundu,Mende,Mossi,Nandi,Ndau,Ndebele,Ndonga,Nigerian Fulfulde,Nobiin,Noon,Nuer,Nupe,Nyakyusa,Nyamwezi,Nyungwe,Nzema,Oromo,Oshiwambo,Pashto,Persian,Rendille,Safaliba,Sakha,Sandawe,Sango,Sena,Senufo,Serer,Sesotho,Shona,Somali,Sukuma,Susu,Swahili,Swati,Syriac,Tamazight,Temne,Teso,Tigrinya,Tiv,Tsonga,Tswana,Tumbuka,Turkish,Vai,Venda,Wasa,Wolof,Xhosa,Yao,Yoruba,Zaghawa,Zande,Zarma,Zaza,Zulu"}
    }

    local uiChoices = {"Deutsch","English","Español","Filipino","Français","Italiano","Português","Tiếng Việt","Русский","العربية","ไทย","中文","日本語","粵語","繁體中文","한국어"}
    local outChoices
    if isStudio23Plus then
        outChoices = {"English Arpasing"}
    else
        outChoices = {"Cantonese (SynthV Phonemes)","English Arpasing","Japanese (SynthV Phonemes)","Korean (SynthV Phonemes)","Mandarin Chinese (SynthV Phonemes)","Spanish (SynthV Phonemes)"}
    end
    local substitutionChoices = {"Strict", "Balanced", "Aggressive"}
    local lenChoices = {"Eighth (240)","Quarter (480)","Sixteenth (120)","Half (960)"}
    local allLangChoices = {"English"}
    for k in pairs(langDisp) do if k ~= "English" then allLangChoices[#allLangChoices+1] = k end end
    table.sort(allLangChoices)
    local allDisp = {}
    for _, k in ipairs(allLangChoices) do allDisp[#allDisp+1] = langDisp[k] or k end

    -- Universal page-based workspace. SynthV custom dialogs do not expose
    -- portable tab buttons, so each page is opened from a compact selector.
    -- Answers are staged in `a` and retained while moving between pages.
    local regionIds, regionChoices = {}, {}
    for _, d in ipairs(regionDefs) do
        regionIds[#regionIds+1] = d.id
        regionChoices[d.id] = splitChoices(d.list, true)
    end
    regionIds._choices = regionChoices

    local uiChoices = {"Deutsch","English","Español","Filipino","Français","Italiano","Português","Tiếng Việt","Русский","العربية","ไทย","中文","日本語","粵語","繁體中文","한국어"}
    local outChoices
    if isStudio23Plus then
        outChoices = {"English Arpasing"}
    else
        outChoices = {"Cantonese (SynthV Phonemes)","English Arpasing","Japanese (SynthV Phonemes)","Korean (SynthV Phonemes)","Mandarin Chinese (SynthV Phonemes)","Spanish (SynthV Phonemes)"}
    end
    local substitutionChoices = {"Strict", "Balanced", "Aggressive"}
    local lenChoices = {"Eighth (240)","Quarter (480)","Sixteenth (120)","Half (960)"}
    local allLangChoices = {"English"}
    for k in pairs(langDisp) do if k ~= "English" then allLangChoices[#allLangChoices+1] = k end end
    table.sort(allLangChoices)
    local allDisp = {}
    for _, k in ipairs(allLangChoices) do allDisp[#allDisp+1] = langDisp[k] or k end

    local a = {}
    local preLyr, hasCustomLyr = {}, false
    for _, n in ipairs(tgt) do
        local lyr = noteLyrics(n):match("^%s*(.-)%s*$")
        if lyr ~= "" then preLyr[#preLyr+1] = lyr; if lyr ~= "a" and lyr ~= "あ" then hasCustomLyr = true end end
    end
    a.txt = hasCustomLyr and table.concat(preLyr, " ") or ""
    a.search = ""
    a.preview = false
    for _, id in ipairs(regionIds) do a[id] = 0 end
    a.out = choiceIndex(outChoices, pf.out)
    a.uilang = choiceIndex(uiChoices, pf.ui)
    a.subMode = choiceIndex(substitutionChoices, pf.subMode or "Balanced")
    a.autoDetect = (pf.autoDetect == 1)
    a.ipaInput = (pf.ipaInput == 1)
    a.voiceProfile = pf.voiceProfile or "Manual / unspecified"
    a.voiceInventory = readTextFile(inventoryPath(pf.voiceProfile))
    a.nlen = choiceIndex(lenChoices, pf.nlen)
    a.npitch = pf.npitch
    a.deflang = choiceIndex(allDisp, langDisp[pf.defLang] or pf.defLang)
    a.autoins, a.wlyr, a.vib, a.dyn = pf.autoins == 1, pf.wlyr == 1, pf.vib == 1, pf.dyn == 1
    a.dictText = readTextFile(dictionaryPath())
    a.subsText = readTextFile(substitutionPath())
    a.dictImportPath, a.dictExportPath = "", ""

    local pages = {"Lyrics & Language", "Voicebank & Conversion", "Note Settings", "Dictionary Tools", "About & Reset"}
    local done = false
    while not done do
        local menu = SV:showCustomDialog({
            title="Kotoba OMNIVERSE — Workspace",
            message="Choose a page. Your edits are kept as you switch pages. Select Save & Insert when ready.",
            buttons="OkCancel",
            widgets={
                {name="section", type="ComboBox", label="Section", choices=pages, default=0},
                {name="insertNow", type="CheckBox", text="Save & Insert when I press OK", default=false}
            }
        })
        if not menu or not menu.status then SV:finish(); return end
        local section = (menu.answers and menu.answers.section or 0) + 1
        if menu.answers and menu.answers.insertNow then
            done = true
        elseif section == 1 then
            local pageWidgets = {
                {name="uilang", type="ComboBox", label=L.ui, choices=uiChoices, default=a.uilang},
                {name="txt", type="TextArea", label=string.format(L.lyr,#tgt), height=105, default=a.txt},
                {name="search", type="TextBox", label=L.srch, default=a.search}
            }
            for _, d in ipairs(regionDefs) do
                pageWidgets[#pageWidgets+1] = {name=d.id, type="ComboBox", label=d.cap, choices=regionChoices[d.id], default=a[d.id] or 0}
            end
            pageWidgets[#pageWidgets+1] = {name="out", type="ComboBox", label=L.sys, choices=outChoices, default=a.out}
            pageWidgets[#pageWidgets+1] = {name="preview", type="CheckBox", text=L.prev, default=a.preview}
            local r = SV:showCustomDialog({title="Kotoba OMNIVERSE — Lyrics & Language", message="Edit lyrics, choose languages, and select the output phoneme set.", buttons="OkCancel", widgets=pageWidgets})
            if not r or not r.status then SV:finish(); return end
            for k,v in pairs(r.answers or {}) do a[k]=v end
        elseif section == 2 then
            local r = SV:showCustomDialog({title="Kotoba OMNIVERSE — Voicebank & Conversion", message="Edit voicebank and conversion options. Press OK to save and return to the page selector.", buttons="OkCancel", widgets={
                {name="subMode", type="ComboBox", label="Unsupported phonemes", choices=substitutionChoices, default=a.subMode},
                {name="autoDetect", type="CheckBox", text="Auto-detect CJK scripts", default=a.autoDetect},
                {name="ipaInput", type="CheckBox", text="Input is IPA (one syllable per word)", default=a.ipaInput},
                {name="voiceProfile", type="TextBox", label="Voicebank profile", default=a.voiceProfile},
                {name="voiceInventory", type="TextArea", label="Voicebank phonemes (space-separated)", height=65, default=a.voiceInventory}
            }})
            if not r or not r.status then SV:finish(); return end
            for k,v in pairs(r.answers or {}) do a[k]=v end
        elseif section == 3 then
            local r = SV:showCustomDialog({title="Kotoba OMNIVERSE — Note Settings", message="Your changes are kept when you return to the page selector.", buttons="OkCancel", widgets={
                {name="nlen", type="ComboBox", label=L.len, choices=lenChoices, default=a.nlen},
                {name="npitch", type="TextBox", label=L.pit, default=a.npitch},
                {name="deflang", type="ComboBox", label=L.def, choices=allDisp, default=a.deflang},
                {name="autoins", type="CheckBox", text=L.ins, default=a.autoins},
                {name="wlyr", type="CheckBox", text=L.wlyr, default=a.wlyr},
                {name="vib", type="CheckBox", text=L.vib, default=a.vib},
                {name="dyn", type="CheckBox", text=L.dyn, default=a.dyn}
            }})
            if not r or not r.status then SV:finish(); return end
            for k,v in pairs(r.answers or {}) do a[k]=v end
        elseif section == 4 then
            local r = SV:showCustomDialog({title="Kotoba OMNIVERSE — Dictionary Tools", message="Edit your dictionary and substitutions. Changes are kept when you return.", buttons="OkCancel", widgets={
                {name="dictText", type="TextArea", label="Dictionary (word=phonemes)", height=90, default=a.dictText},
                {name="subsText", type="TextArea", label="Substitutions (unsupported=replacement)", height=75, default=a.subsText},
                {name="dictImportPath", type="TextBox", label="Import file path", default=a.dictImportPath},
                {name="dictExportPath", type="TextBox", label="Export file path", default=a.dictExportPath}
            }})
            if not r or not r.status then SV:finish(); return end
            for k,v in pairs(r.answers or {}) do a[k]=v end
        elseif section == 5 then
            local r = SV:showCustomDialog({title="Kotoba OMNIVERSE — About & Reset", message="View plugin information or reset preferences.", buttons="OkCancel", widgets={
                {name="about", type="CheckBox", text=L.abt, default=false},
                {name="reset", type="CheckBox", text=L.rst, default=false}
            }})
            if not r or not r.status then SV:finish(); return end
            a.about, a.reset = r.answers and r.answers.about, r.answers and r.answers.reset
            -- Show the guide as soon as the user confirms the About checkbox.
            -- Do not defer it until the main workflow exits: that made the help
            -- option appear unresponsive when the lyrics field was empty.
            if a.about then
                SV:showMessageBox("Kotoba OMNIVERSE — About", "Multilingual lyric-to-phoneme converter with 1,000 language and dialect entries. Coverage varies by language; entries without dedicated adapters use shared spelling-based conversion.\n\nSelect a language by regional list or search by name/ISO tag. Enter lyrics, choose a Synthesizer V phoneme system, preview the result, then apply it to the selected notes (or all notes in the current group).\n\nThe original language engines and regional variants are retained. Phase 2 tools include custom dictionaries, substitutions, script detection, starter IPA input, and manual voicebank inventory checks. Phase 3 adds target-aware multilingual adapters for SynthV English Arpasing, Korean, Mandarin, Cantonese, and Spanish phoneme inventories. Studio 2.3+ output for Japanese, Mandarin, Cantonese, Korean, Spanish, French, German, Italian, and Portuguese is not yet enabled; Studio 2.0–2.2 still needs in-host validation. Native Hangul and Spanish source adapters preserve syllable structure and map to the selected SynthV inventory.")
            end
        end
    end

    local function mergeAnswers(dst, src)
        if src then for k, v in pairs(src) do dst[k] = v end end
    end

    local function combo(list, key, fallback) local v=a[key]; if type(v)=="number" then return list[v+1] or fallback end; return fallback end
    local text = a.txt or ""
    pf.ui = combo(uiChoices,"uilang",pf.ui)
    pf.out = combo(outChoices,"out",pf.out)
    if isStudio23Plus and pf.out ~= "English Arpasing" then
        pf.out = "English Arpasing"
    end
    pf.subMode = combo(substitutionChoices,"subMode",pf.subMode or "Balanced")
    if a.autoDetect ~= nil then pf.autoDetect = a.autoDetect and 1 or 0 end
    if a.ipaInput ~= nil then pf.ipaInput = a.ipaInput and 1 or 0 end
    pf.voiceProfile = trimText(a.voiceProfile or pf.voiceProfile or "Manual / unspecified")
    pf.nlen = combo(lenChoices,"nlen",pf.nlen)
    pf.npitch = (a.npitch and a.npitch ~= "") and a.npitch or pf.npitch
    pf.defLang = fromDisp(combo(allDisp,"deflang",langDisp[pf.defLang] or pf.defLang)) or pf.defLang
    for _, k in ipairs({"autoins","wlyr","vib","dyn"}) do
        if a[k] ~= nil then pf[k] = a[k] and 1 or 0 end
    end

    local dictionaryText = a.dictText or readTextFile(dictionaryPath())
    local substitutionsText = a.subsText or readTextFile(substitutionPath())
    local inventoryText = a.voiceInventory or readTextFile(inventoryPath(pf.voiceProfile))
    local importPath = trimText(a.dictImportPath or "")
    local exportPath = trimText(a.dictExportPath or "")
    if importPath ~= "" then
        local imported = readTextFile(importPath)
        if imported ~= "" then dictionaryText = imported end
    end
    writeTextFile(dictionaryPath(), dictionaryText)
    writeTextFile(substitutionPath(), substitutionsText)
    writeTextFile(inventoryPath(pf.voiceProfile), inventoryText)
    if exportPath ~= "" then writeTextFile(exportPath, dictionaryText) end

    if a.reset then
        pf = {ui="English",defLang="English",nlen="Eighth (240)",npitch="C4",out="Japanese (SynthV Phonemes)",subMode="Balanced",autoins=1,wlyr=1,vib=0,dyn=1,autoDetect=0,ipaInput=0,voiceProfile="Manual / unspecified"}
        savePrefs(pf)
        SV:showMessageBox("Kotoba OMNIVERSE", L.rstMsg)
        SV:finish(); return
    end
    savePrefs(pf)
    if text == "" then SV:finish(); return end

    local curMode = selectedLanguage(a, regionIds, a.search or "", pf.defLang)
    -- Kotoba's saved note-length presets originate from VOCALOID Job Plugin
    -- ticks (480 ticks per quarter). SynthV uses blicks, so convert the
    -- legacy preset before creating notes; using 240/480 directly made
    -- inserted notes effectively invisible because they were microscopic.
    local legacyStep = tonumber(pf.nlen:match("%((%d+)%)")) or 240
    local step = legacyStep * (SV.QUARTER / 480)
    local pitch = parsePitch(pf.npitch)
    local dictionary = parseUserMap(dictionaryText)
    local tokens, rawQ, q = {}, {}, {}
    for w in text:gmatch("%S+") do tokens[#tokens+1] = w end
    for idx = 1, #tokens do
        local w = tokens[idx]
        local tag = w:match("^%[([%u_]+)%]$")
        if tag and tagMap[tag] then
            curMode = tagMap[tag]
        elseif w == "-" then
            if #rawQ > 0 then rawQ[#rawQ+1] = "-" end
        elseif pf.ipaInput == 1 then
            rawQ[#rawQ+1] = ipaSyllableToIntermediate(w)
        else
            local tokenMode = (pf.autoDetect == 1) and detectScriptLanguage(w, curMode) or curMode
            local custom = dictionary[w:lower()]
            if custom then
                rawQ[#rawQ+1] = custom
            else
                for _, p in ipairs(convertWord(w, tokenMode, tokens[idx+1], pf.out)) do rawQ[#rawQ+1] = p end
            end
        end
    end
    for _, item in ipairs(rawQ) do
        if item == "-" and #q > 0 then
            local p = q[#q]
            local b, c = p:match("^(.- [aiMeo]) ([^aiMeo].*)$")
            if not b then b, c = p:match("^([aiMeo]) ([^aiMeo].*)$") end
            if b and c then q[#q] = b; q[#q+1] = (b:match("([aiMeo])$") or "a") .. " " .. c
            else q[#q+1] = p:match("([aiMeo])[^aiMeo]*$") or "a" end
        else q[#q+1] = item end
    end
    q = convertSystem(q, pf.out, curMode == "Japanese")

    local inventory = parseInventory(inventoryText)
    local substitutions = parseUserMap(substitutionsText, false)
    local inventoryEnabled = next(inventory) ~= nil
    local phonemeWarnings, confidenceTotal, confidenceCount, substitutionCount = {}, 0, 0, 0
    for i, phonemeString in ipairs(q) do
        if phonemeString ~= "-" then
            if inventoryEnabled then
                local updated, score, missing, changed = applyUserSubstitutions(phonemeString, pf.subMode or "Balanced", substitutions, inventory)
                q[i] = updated
                confidenceTotal = confidenceTotal + score
                confidenceCount = confidenceCount + 1
                substitutionCount = substitutionCount + changed
                if #missing > 0 then
                    phonemeWarnings[#phonemeWarnings+1] = string.format("Note %d: unsupported / unresolved: %s", i, table.concat(missing, ", "))
                end
            end
        end
    end
    local confidenceLabel = inventoryEnabled and (confidenceCount > 0 and (math.floor(confidenceTotal / confidenceCount + 0.5) .. "% inventory match") or "Not scored") or "Unverified (no voice inventory supplied)"

    local diff = #q - #tgt
    local allowOverflow = pf.autoins == 1
    if a.preview or (#tgt > 0 and diff ~= 0) or #phonemeWarnings > 0 then
        local hostLabel = "Host version: unavailable"
        pcall(function()
            local hi = SV:getHostInfo()
            if hi and hi.hostVersion then hostLabel = "Host version: " .. tostring(hi.hostVersion) end
        end)
        local adapterLabel = isStudio23Plus and "Adapter: Studio 2.3+ native English simplified phonemes (limited Phase 3)" or "Adapter: legacy phoneme tables"
        local lines = {"Language: "..curMode.." | System: "..pf.out, hostLabel, adapterLabel, "Voice profile: "..(pf.voiceProfile or "Manual / unspecified"), "Substitution mode: "..(pf.subMode or "Balanced"), "Pronunciation estimate: "..confidenceLabel}
        if substitutionCount > 0 then lines[#lines+1] = "User-defined substitutions applied: "..substitutionCount end
        if not inventoryEnabled then lines[#lines+1] = "Inventory check unavailable: add the selected voicebank's phoneme list to enable validation." end
        if #phonemeWarnings > 0 then
            lines[#lines+1] = "PHONEME WARNINGS:"
            for _, warning in ipairs(phonemeWarnings) do lines[#lines+1] = warning end
        end
        if #tgt == 0 then lines[#lines+1] = "No notes in the current group. Will insert "..#q.." notes."
        elseif diff > 0 then lines[#lines+1] = string.format("Note mismatch: %d target notes, %d syllables (+%d)",#tgt,#q,diff)
        elseif diff < 0 then lines[#lines+1] = string.format("Note mismatch: %d target notes, %d syllables (%d notes remain unchanged)",#tgt,#q,math.abs(diff))
        else lines[#lines+1] = "Exact match: "..#q.." notes" end
        lines[#lines+1] = "------------------------------"
        for i = 1, #q do lines[#lines+1] = string.format("Note %d: %s%s",i,q[i],(rawQ[i] == "-" and " (Hold)" or "")) end
        lines[#lines+1] = "------------------------------"
        if #tgt > 0 and diff > 0 then
            local ans = SV:showYesNoCancelBox("Kotoba OMNIVERSE — Preview",table.concat(lines,"\n").."\n\nYes: insert overflow notes\nNo: trim to selected notes\nCancel: abort")
            if ans == "yes" then allowOverflow = true elseif ans == "no" then allowOverflow = false else SV:finish(); return end
        else
            if not SV:showOkCancelBox("Kotoba OMNIVERSE — Preview",table.concat(lines,"\n").."\n\nApply these phonemes?") then SV:finish(); return end
        end
    end

    local project = SV:getProject()
    if project then project:newUndoRecord() end
    local timeAxis = project and project:getTimeAxis()
    local upd = math.min(#tgt,#q)
    for i = 1, upd do
        local note = tgt[i]
        -- Set lyrics first: SynthV may regenerate phonemes when lyrics change.
        -- Apply the converted phonemes last so they remain the final note phonemes.
        if pf.wlyr == 1 then note:setLyrics(phToLyric(q[i],rawQ[i] == "-")) end
        note:setPhonemes(q[i])
        if pf.vib == 1 and noteDuration(note) >= 480 and timeAxis then
            applyAutoVibrato(note,noteDuration(note),timeAxis,noteOnset(note))
        end
        if pf.dyn == 1 then applyAutoDynamics(group,note,rawQ[i] == "-") end
    end

    local insertedCount = 0
    if allowOverflow and #q > upd then
        local startAt = upd > 0 and (noteOnset(tgt[upd]) + noteDuration(tgt[upd])) or 0
        if upd > 0 then pitch = notePitch(tgt[upd]) end
        for i = upd + 1, #q do
            local onset = startAt + (i-upd-1)*step
            local note = SV:create("Note")
            note:setTimeRange(onset, step)
            note:setPitch(pitch)
            note:setLyrics((pf.wlyr == 1) and phToLyric(q[i],rawQ[i] == "-") or "a")
            note:setPhonemes(q[i])
            group:addNote(note)
            insertedCount = insertedCount + 1
            if pf.vib == 1 and step >= (SV.QUARTER / 2) and timeAxis then applyAutoVibrato(note,step,timeAxis,onset) end
            if pf.dyn == 1 then applyAutoDynamics(group,note,rawQ[i] == "-") end
        end
    end
    if insertedCount > 0 then
        SV:showMessageBox("Kotoba OMNIVERSE", insertedCount .. " missing note(s) inserted. Note lengths were converted to SynthV timing.")
    end
    SV:finish()
end
