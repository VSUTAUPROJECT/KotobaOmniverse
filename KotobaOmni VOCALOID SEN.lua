function manifest()
    return {
        name = "Kotoba OMNIVERSE",
        comment = "Multilanguage Universal Phonemizer",
        author = "VSUTAUPROJECT and a bunch of AIs",
        pluginID = "{a0b1c2d3-e4f5-6789-abcd-ef0123456789}",
        pluginVersion = "14.0",
        apiVersion = "4.3"
    }
end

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

-- 1. ENGLISH (REALISTIC ACCENT-FREE PHONEMIZER USING FULL VOCALOID PHONEME SET)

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

    -- 7. Direct tokenization into VOCALOID's full Japanese phoneme inventory (no Katakana padding)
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

    -- Common English words mapped directly to Spanish X-SAMPA syllables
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

    -- Map characters to Spanish X-SAMPA symbols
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
    local w = u8(word, {["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",["Ü"]="w",["ü"]="w",["Ñ"]="NY",["ñ"]="NY"}, "%a")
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
        ["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u",["Ü"]="w",["ü"]="w",["Ÿ"]="i",["ÿ"]="i"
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
    local w = u8(word, {["Ä"]="e",["ä"]="e",["Ö"]="e",["ö"]="e",["Ü"]="w",["ü"]="w",["ß"]="ss"}, "%a"); if w == "" then return {} end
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

-- Direct Mandarin Pinyin -> VOCALOID Chinese X-SAMPA conversion.
-- This bypasses the Japanese-oriented intermediate phoneme inventory.
local function mandarinToChinese(word)
    local toneMap = {
        ["ā"]="a",["á"]="a",["ǎ"]="a",["à"]="a",["Ā"]="a",["Á"]="a",["Ǎ"]="a",["À"]="a",
        ["ē"]="e",["é"]="e",["ě"]="e",["è"]="e",["Ē"]="e",["É"]="e",["Ě"]="e",["È"]="e",
        ["ī"]="i",["í"]="1",["ǐ"]="i",["ì"]="i",["Ī"]="i",["Í"]="1",["Ǐ"]="i",["Ì"]="i",
        ["ō"]="o",["ó"]="o",["ǒ"]="o",["ò"]="o",["Ō"]="o",["Ó"]="o",["Ǒ"]="o",["Ò"]="o",
        ["ū"]="u",["ú"]="2",["ǔ"]="u",["ù"]="u",["Ū"]="u",["Ú"]="2",["Ǔ"]="u",["Ù"]="u",
        ["ǖ"]="v",["ǘ"]="v",["ǚ"]="v",["ǜ"]="v",["Ǖ"]="v",["Ǘ"]="v",["Ǚ"]="v",["Ǜ"]="v",["ü"]="v",["Ü"]="v"
    }
    local raw = u8(word, toneMap, "[%a1-5üÜvV':]"):lower():gsub("ü", "v"):gsub("u:", "v"):gsub("[1-5]", ""):gsub("([jqx])u", "%1v")
    if raw == "" then return {} end
    -- Optional erhua suffix (e.g. huar, wanr) attaches to the final rather
    -- than becoming an invalid standalone consonant.
    local hasErhua=false
    if raw:sub(-1)=="r" and raw~="er" and #raw>2 then
        raw=raw:sub(1,-2)
        hasErhua=true
    end

    -- Pinyin's y/w spellings are orthographic, not separate consonant phonemes.
    local yMap = {
        yi="i", ya="ia", ye="ie", yao="iao", you="iu", yan="ian", yin="in", yang="iang", ying="ing", yong="iong",
        yu="v", yue="ve", yuan="van", yun="vn",
        wu="u", wa="ua", wo="uo", wai="uai", wei="ui", wan="uan", wen="un", wang="uang", weng="ueng"
    }

    -- Legal Pinyin finals by onset. This table is also used to segment glued syllables.
    local legal = {
        [""]="a o e ai ei ao ou an en ang eng er",
        b="a o ai ei ao an en ang eng i ie iao iu ian in ing u",
        p="a o ai ei ao an en ang eng i ie iao ian in ing u",
        m="a o e ai ei ao ou an en ang eng i ie iao ian in ing u",
        f="a o ei ou an en ang eng u",
        d="a e ai ei ao ou an en ang eng ong i ia ie iao iu ian ing u ua uo uai ui uan un uang",
        t="a e ai ei ao ou an en ang eng ong i ia ie iao iu ian ing u ua uo uai ui uan un uang",
        n="a e ai ei ao ou an en ang eng ong i ie iao iu ian in iang ing u ua uo uan un v ve van vn",
        l="a o e ai ei ao ou an en ang eng ong i ia ie iao iu ian in iang ing u ua uo uai ui uan un uang v ve van vn",
        g="a e ai ei ao ou an en ang eng ong u ua uo uai ui uan un uang ueng",
        k="a e ai ei ao ou an en ang eng ong u ua uo uai ui uan un uang ueng",
        h="a e ai ei ao ou an en ang eng ong u ua uo uai ui uan un uang ueng",
        j="i ia ie iao iu ian in iang ing iong v ve van vn",
        q="i ia ie iao iu ian in iang ing iong v ve van vn",
        x="i ia ie iao iu ian in iang ing iong v ve van vn",
        zh="a e ai ei ao ou an en ang eng ong i u ua uo uai ui uan un uang",
        ch="a e ai ei ao ou an en ang eng ong i u ua uo uai ui uan un uang",
        sh="a e ai ei ao ou an en ang eng ong i u ua uo uai ui uan un uang",
        r="e ao ou an en ang eng ong i u ua uo ui uan un",
        z="a e ai ei ao ou an en ang eng ong i u ua uo ui uan un",
        c="a e ai ei ao ou an en ang eng ong i u ua uo ui uan un",
        s="a e ai ei ao ou an en ang eng ong i u ua uo ui uan un"
    }
    local initialMap = {
        b="p",p="p_h",m="m",f="f",d="t",t="t_h",n="n",l="l",g="k",k="k_h",h="x",
        j="ts\\",q="ts\\_h",x="s\\",zh="ts`",ch="ts`_h",sh="s`",r="z`",z="ts",c="ts_h",s="s"
    }
    local finalMap = {
        a="a",o="o",e="7",er="@`",ai="aI",ei="ei",ao="AU",ou="@U",
        an="a_n",en="@_n",ang="AN",eng="@N",ong="UN",
        i="i",ia="ia",ie="iE_r",iao="iAU",iu="i@U",ian="iE_n",["in"]="i_n",iang="iAN",ing="iN",iong="iUN",
        u="u",ua="ua",uo="uo",uai="uaI",ui="uei",uan="ua_n",un="u@_n",uang="uAN",ueng="u@N",
        v="y",ve="yE_r",van="y{_n",vn="y_n"
    }
    local candidates = {}
    for onset, finals in pairs(legal) do
        for fin in finals:gmatch("%S+") do
            local syllable = onset .. fin
            candidates[syllable] = {onset=onset, final=fin}
        end
    end
    local keys = {}
    for syl in pairs(candidates) do keys[#keys+1] = syl end
    table.sort(keys, function(a,b) if #a == #b then return a < b end return #a > #b end)

    -- Split by dynamic programming, preferring a complete valid Pinyin parse.
    local yKeys = {}
    for spelling in pairs(yMap) do yKeys[#yKeys+1] = spelling end
    table.sort(yKeys, function(a,b) if #a == #b then return a < b end return #a > #b end)
    local memo = {}
    local function split(pos)
        if pos > #raw then return {} end
        if memo[pos] ~= nil then return memo[pos] or nil end
        local tail = raw:sub(pos)
        if raw:sub(pos, pos) == "'" then
            local rest = split(pos + 1)
            memo[pos] = rest
            return rest
        end
        for _, spelling in ipairs(yKeys) do
            if tail:sub(1, #spelling) == spelling then
                local rest = split(pos + #spelling)
                if rest then
                    local result = {"@" .. yMap[spelling]}
                    for _, v in ipairs(rest) do result[#result+1] = v end
                    memo[pos] = result
                    return result
                end
            end
        end
        for _, syl in ipairs(keys) do
            if tail:sub(1, #syl) == syl then
                local rest = split(pos + #syl)
                if rest then
                    local result = {syl}
                    for _, v in ipairs(rest) do result[#result+1] = v end
                    memo[pos] = result
                    return result
                end
            end
        end
        memo[pos] = false
        return nil
    end
    local syllables = split(1)
    if not syllables then
        -- A single syllable is still accepted when a y/w spelling normalizes directly.
        local normalized = yMap[raw]
        if normalized then syllables = {"@" .. normalized} else return {} end
    end

    local out = {}
    for si, syl in ipairs(syllables) do
        local onset, fin
        if syl:sub(1,1) == "@" then
            onset, fin = "", syl:sub(2)
        else
            local entry = candidates[syl]
            if entry then onset, fin = entry.onset, entry.final end
        end
        if onset ~= nil and finalMap[fin] then
            local c = initialMap[onset] or ""
            local v = finalMap[fin]
            if hasErhua and si == #syllables then v = v .. " @`" end
            if fin == "i" then
                if onset == "z" or onset == "c" or onset == "s" then v = "i\\"
                elseif onset == "zh" or onset == "ch" or onset == "sh" or onset == "r" then v = "i`" end
            end
            out[#out+1] = (c ~= "" and (c .. " " .. v) or v)
        end
    end
    return out
end

-- 7. CHINESE (MANDARIN PINYIN & CANTONESE JYUTPING/YALE - FIXED)
function chnToJpn(word, isCant)
    local toneMap = {
        ["ā"]="a",["á"]="a",["ǎ"]="a",["à"]="a",["Ā"]="a",["Á"]="a",["Ǎ"]="a",["À"]="a",
        ["ē"]="e",["é"]="e",["ě"]="e",["è"]="e",["Ē"]="e",["É"]="e",["Ě"]="e",["È"]="e",
        ["ī"]="i",["í"]="1",["ǐ"]="i",["ì"]="i",["Ī"]="i",["Í"]="1",["Ǐ"]="i",["Ì"]="i",
        ["ō"]="o",["ó"]="o",["ǒ"]="o",["ò"]="o",["Ō"]="o",["Ó"]="o",["Ǒ"]="o",["Ò"]="o",
        ["ū"]="u",["ú"]="2",["ǔ"]="u",["ù"]="u",["Ū"]="u",["Ú"]="2",["Ǔ"]="u",["Ù"]="u",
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
                    b="p",p="pH",m="m",f="p\\",d="t",t="tH",n="n",l="4",g="k",k="kH",ng="g",
                    h="h",gw="k w",kw="kH w",w="w",z="dz",c="tsH",s="s",j="j",[""]=""
                })[it] or ""
                local v = ({
                    aa="a",aai="a i",aau="a o",ai="a i",au="a o",e="e",ei="e i",i="i",iu="i M",
                    o="o",oi="o i",ou="o M",u="M",ui="M i",oe="o",eoi="o i",yu="j M",
                    aam="a m",aan="a n",aang="a N\\",am="a m",an="a n",ang="a N\\",
                    em="e m",en="e n",eng="e N\\",im="i m",["in"]="i n",ing="i N\\",
                    on="o n",ong="o N\\",un="M n",ung="o N\\",oeng="o N\\",eon="o n",yun="j M n",
                    aap="a p",aat="a t",aak="a k",ap="a p",at="a t",ak="a k",
                    ep="e p",et="e t",ek="e k",ip="i p",it="i t",ik="i k",
                    ot="o t",ok="o k",ut="M t",uk="o k",oek="o k",eot="o t",yut="j M t"
                })[fn] or fn

                if c == "" then
                    out[#out + 1] = v
                else
                    -- Jyutping initials remain distinct before /i/; do not
                    -- apply the Japanese palatalization rules used by assemble().
                    local fv = v:sub(1, 1)
                    if (c == "h" or c == "p\\") and fv == "M" then c = "p\\"
                    elseif c == "t" and fv == "M" then c = "ts" end
                    out[#out + 1] = c .. " " .. v
                end
            end
        else
            -- Mandarin Pinyin
            local bz = { zhi="dZ M", chi="tS M", shi="SHR M", ri="4 M", zi="dz M", ci="ts M", si="s M" }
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
                    b="p",p="pH",m="m",f="p\\",d="t",t="tH",n="n",l="4",g="k",k="kH",h="h",
                    j="dZ",q="tSH",x="S",zh="dZ",ch="tSH",sh="SHR",r="4",z="dz",c="tsH",s="s",[""]=""
                })[it] or ""

                local v = ({
                    a="a", o="o", e="e", er="e 4",
                    ai="a i", ei="e i", ao="a o", ou="o M",
                    an="a n", en="e n", ang="a N\\", eng="e N\\", ong="o N\\",
                    i="i", ia="j a", ie="j e", iao="j a o", iou="j o M",
                    ian="j e n", ["in"]="i n", iang="j a N\\", ing="i N\\", iong="j o N\\",
                    u="M", ua="w a", uo="w o", uai="w a i", uei="w e i",
                    uan="w a n", uen="w e n", uang="w a N\\", ueng="w e N\\",
                    v="j M", ve="j e", van="j e n", vn="j M N\\"
                })[fn] or fn

                if c == "" then
                    out[#out + 1] = v .. (hasErhua and " 4" or "")
                else
                    -- Mandarin n/l/b/p/m/f/d/t before /i/ are not Japanese-style
                    -- palatalized consonants. j/q/x are already represented by
                    -- their own affricate/fricative initials above.
                    if c == "h" and v:sub(1, 1) == "M" then c = "p\\"
                    elseif c == "t" and v:sub(1, 1) == "M" then c = "ts" end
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
        ["Ì"]="i",["Í"]="1",["Ỉ"]="i",["Ĩ"]="i",["Ị"]="i",["ì"]="i",["í"]="1",["ỉ"]="i",["ĩ"]="i",["ị"]="i",
        ["Ò"]="o",["Ó"]="o",["Ỏ"]="o",["Õ"]="o",["Ọ"]="o",["ò"]="o",["ó"]="o",["ỏ"]="o",["õ"]="o",["ọ"]="o",
        ["Ô"]="o",["Ồ"]="o",["Ố"]="o",["Ổ"]="o",["Ỗ"]="o",["Ộ"]="o",["ô"]="o",["ồ"]="o",["ố"]="o",["ổ"]="o",["ỗ"]="o",["ộ"]="o",
        ["Ơ"]="o",["Ờ"]="o",["Ớ"]="o",["Ở"]="o",["Ỡ"]="o",["Ợ"]="o",["ơ"]="o",["ờ"]="o",["ớ"]="o",["ở"]="o",["ỡ"]="o",["ợ"]="o",
        ["Ù"]="u",["Ú"]="2",["Ủ"]="u",["Ũ"]="u",["Ụ"]="u",["ù"]="u",["ú"]="2",["ủ"]="u",["ũ"]="u",["ụ"]="u",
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
    local w = u8(word, {["Ä"]="e",["ä"]="e",["Ë"]="e",["ë"]="e",["Ï"]="i",["ï"]="i",["Ö"]="o",["ö"]="o",["Ü"]="w",["ü"]="u"}, "%a"):lower()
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
    local w = u8(word, {["Ä"]="a",["ä"]="a",["Ö"]="o",["ö"]="o",["Ü"]="w",["ü"]="w",["Õ"]="o",["õ"]="o",["Š"]="sh",["š"]="sh",["Ž"]="zh",["ž"]="zh"}, "%a"):lower()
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
    local tM = {["Ç"]="ch",["ç"]="ch",["Ğ"]="",["ğ"]="",["İ"]="i",["I"]="u",["ı"]="u",["Ö"]="o",["ö"]="o",["Ş"]="sh",["ş"]="sh",["Ü"]="w",["ü"]="u"}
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
        ["É"]="e",["é"]="e",["Ê"]="e",["ê"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",
        ["Ô"]="o",["ô"]="o",["Õ"]="on",["õ"]="on",["Ú"]="2",["ú"]="2",["Ü"]="w",["ü"]="w",["Ç"]="s",["ç"]="s"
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
        ["Ì"]="i",["ì"]="i",["Í"]="1",["í"]="1",["Ò"]="o",["ò"]="o",
        ["Ó"]="o",["ó"]="o",["Ù"]="u",["ù"]="u",["Ú"]="2",["ú"]="2"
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
        ["Ú"]="uu",["ú"]="uu",["Ü"]="w",["ü"]="w",["Ű"]="uu",["ű"]="uu"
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
        ["Ş"]="sh",["ş"]="sh",["Ü"]="w",["ü"]="u"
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
        ["Í"]="1",["í"]="1",["Ï"]="i",["ï"]="i",["Ò"]="o",["ò"]="o",["Ó"]="o",["ó"]="o",
        ["Ú"]="2",["ú"]="2",["Ü"]="w",["ü"]="w",["Ç"]="s",["ç"]="s",["·"]=""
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
        ["Í"]="1",["í"]="1",["Ì"]="i",["ì"]="i",["Î"]="i",["î"]="i",["Ī"]="i",["ī"]="i",["I̍"]="i",["i̍"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ô"]="o",["ô"]="o",["Ō"]="o",["ō"]="o",["O̍"]="o",["o̍"]="o",
        ["Ú"]="2",["ú"]="2",["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u",["Ū"]="u",["ū"]="u",["U̍"]="u",["u̍"]="u",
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
        ["Í"]="1",["í"]="1",["Į"]="in",["į"]="in",["Į́"]="in",["į́"]="in",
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
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",
        ["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",["Ñ"]="NY",["ñ"]="NY",["ʼ"]="",["'"]=""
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
        ["Ï"]="i",["ï"]="i",["Ë"]="e",["ë"]="e",["Ü"]="w",["ü"]="w",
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
        ["Í"]="1",["í"]="1",["Ì"]="i",["ì"]="i",["Ī"]="i",["ī"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ō"]="o",["ō"]="o",
        ["Ú"]="2",["ú"]="2",["Ù"]="u",["ù"]="u",["Ū"]="u",["ū"]="u",
        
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
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["ʼ"]="",["'"]=""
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
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",["Ý"]="u",["ý"]="u",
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
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="i",["ú"]="i",["Ẃ"]="u",["ẃ"]="u",["Ý"]="i",["ý"]="i",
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
    local bM = { ["Ñ"]="NY",["ñ"]="NY",["Ü"]="w",["ü"]="u" }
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
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",
        ["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",["Ü"]="w",["ü"]="w",["Ñ"]="NY",["ñ"]="NY"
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
        ["Í"]="1",["í"]="1",["Ì"]="i",["ì"]="i",["Ī"]="i",["ī"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ō"]="o",["ō"]="o",
        ["Ọ́"]="o",["ọ́"]="o",["Ọ̀"]="o",["ọ̀"]="o",
        ["Ú"]="2",["ú"]="2",["Ù"]="u",["ù"]="u",["Ū"]="u",["ū"]="u",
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
        ["Í"]="1",["í"]="1",["Ì"]="i",["ì"]="i",["Î"]="i",["î"]="i",["Ī"]="i",["ī"]="i",["I̍"]="i",["i̍"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ô"]="o",["ô"]="o",["Ō"]="o",["ō"]="o",["O̍"]="o",["o̍"]="o",
        ["Ú"]="2",["ú"]="2",["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u",["Ū"]="u",["ū"]="u",["U̍"]="u",["u̍"]="u",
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
        ["Á"]="a",["á"]="a",["Í"]="1",["í"]="1",["Ú"]="2",["ú"]="2",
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
        ["Ü"]="w",["ü"]="w",["Ñ"]="NY",["ñ"]="NY",["Ḻ"]="l",["ḻ"]="l",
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
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",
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
        ["Í"]="1",["í"]="1",["Ì"]="i",["ì"]="i",["Î"]="i",["î"]="i",["Ǐ"]="i",["ǐ"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ô"]="o",["ô"]="o",["Ǒ"]="o",["ǒ"]="o",
        ["Ɔ"]="o",["ɔ"]="o",["Ɔ́"]="o",["ɔ́"]="o",["Ɔ̀"]="o",["ɔ̀"]="o",["Ɔ̂"]="o",["ɔ̂"]="o",
        ["Ú"]="2",["ú"]="2",["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u",["Ǔ"]="u",["ǔ"]="u"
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
        ["Í"]="1",["í"]="1",["Ñ"]="NY",["ñ"]="NY",["Ŋ"]="ng",["ŋ"]="ng",
        ["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",["ʼ"]="",["'"]=""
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
        ["Í"]="1",["í"]="1",["Ï"]="i",["ï"]="i",["Ò"]="o",["ò"]="o",["Ó"]="o",["ó"]="o",
        ["Ú"]="2",["ú"]="2",["Ü"]="w",["ü"]="w",["Ç"]="s",["ç"]="s",["·"]=""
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
        ["Á"]="e",["á"]="e",["É"]="u",["é"]="u",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",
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
        ["Ä"]="u",["ä"]="u",["Ë"]="e",["ë"]="e",["Ï"]="i",["ï"]="i",["Ö"]="o",["ö"]="o",["Ü"]="w",["ü"]="w",["ʼ"]="",["'"]=""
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
        ["Í"]="1",["í"]="1",["Ì"]="i",["ì"]="i",["Ī"]="i",["ī"]="i",["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ō"]="o",["ō"]="o",
        ["Ú"]="2",["ú"]="2",["Ù"]="u",["ù"]="u",["Ū"]="u",["ū"]="u",["Ɨ"]="u",["ɨ"]="u",["Ñ"]="NY",["ñ"]="NY",["ʼ"]="",["'"]=""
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
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",["Ñ"]="NY",["ñ"]="NY",["ʼ"]="",["'"]=""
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
        ["Ỹ"]="un",["ỹ"]="un",["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",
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
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["È"]="e",["è"]="e",["Í"]="1",["í"]="1",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ú"]="2",["ú"]="2",["Ü"]="w",["ü"]="w",["Ñ"]="NY",["ñ"]="NY"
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
    local bM = { ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",["ʼ"]="",["'"]="" }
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
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ú"]="2",["ú"]="2",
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
    local m = {["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",["Ü"]="w",["ü"]="w",["Ñ"]="NY",["ñ"]="NY",["Ḥ"]="h",["ḥ"]="h",["Ḷ"]="ly",["ḷ"]="ly"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"qu([ei])","K%1","gu([ei])","G%1","c([ei])","TH%1","z","TH","ch","CH","ll","LY","ny","NY","x","SH","h","","j","H","v","B","c","K","q","K","y","Y","w","W"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",f="F",g="G",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T"}), isArg and "arg" or "ast")
end
function astToJpn(w) return iberoMinToJpn(w, false) end
function argToJpn(w) return iberoMinToJpn(w, true) end

-- 165, 166, 167 & 168. NEAPOLITAN, LOMBARD, PIEDMONTESE & FRIULIAN
function italoMinToJpn(word, md)
    local m = {["À"]="a",["à"]="a",["Â"]="a",["â"]="a",["È"]="e",["è"]="e",["É"]="e",["é"]="e",["Ê"]="e",["ê"]="e",["Ë"]="u",["ë"]="u",["Ì"]="i",["ì"]="i",["Î"]="i",["î"]="i",["Ò"]="o",["ò"]="o",["Ó"]="o",["ó"]="o",["Ô"]="o",["ô"]="o",["Ö"]="o",["ö"]="o",["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u",["Ü"]="w",["ü"]="w",["Ç"]="ch",["ç"]="ch"}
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
    local m = {["À"]="a",["à"]="a",["Á"]="a",["á"]="a",["È"]="e",["è"]="e",["É"]="e",["é"]="e",["Ì"]="i",["ì"]="i",["Í"]="1",["í"]="1",["Ò"]="o",["ò"]="o",["Ó"]="o",["ó"]="o",["Ö"]="o",["ö"]="o",["Ù"]="u",["ù"]="u",["Ú"]="2",["ú"]="2",["Ü"]="w",["ü"]="u"}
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
    local m = {["Ä"]="a",["ä"]="a",["Ö"]="o",["ö"]="o",["Ü"]="w",["ü"]="w",["Č"]="ch",["č"]="ch",["Š"]="sh",["š"]="sh",["Ž"]="zh",["ž"]="zh",["ʼ"]="",["'"]=""}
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
    local m = {["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Ë"]="u",["ë"]="u",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2"}
    local w = u8(word, m, "%a"):lower(); if w == "" then return {} end
    w = rep(w, {"ngg","NG","ng","N","ny","NY","ts","TS","ty","CH","sy","SH","dy","J","ai","AI","ay","AI","aw","AO","ao","AO","oy","OI","oi","OI","c([ei])","S%1","c","K","qu","K","q","K","v","B","f","P","z","S","x","KS","j","J","y","Y"})
    return assemble(w:gsub("[a-z]", {a="A",e="E",i="I",o="O",u="U",b="B",d="D",g="G",h="H",k="K",l="R",m="M",n="N",p="P",r="R",s="S",t="T",w="W"}), md)
end
function pamToJpn(w) return phLuzToJpn(w, "pam") end
function pagToJpn(w) return phLuzToJpn(w, "pag") end
function bikToJpn(w) return phLuzToJpn(w, "bik") end

-- 188. TETUM
function tetToJpn(word)
    local m = {["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",["Ñ"]="NY",["ñ"]="NY",["ʼ"]="",["'"]=""}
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
    local m = {["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",["Ą"]="an",["ą"]="an",["Ę"]="en",["ę"]="en",["Į"]="in",["į"]="in",["Ǫ"]="on",["ǫ"]="on",["Ł"]="s",["ł"]="s",["ʼ"]="",["'"]="",["ˀ"]="",["ː"]=""}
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
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",["Ü"]="w",["ü"]="w",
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
    local m = {["Ā"]="aa",["ā"]="aa",["Ē"]="ee",["ē"]="ee",["Ī"]="ii",["ī"]="ii",["Ō"]="oo",["ō"]="oo",["Ū"]="uu",["ū"]="uu",["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",["Ñ"]="NY",["ñ"]="NY",["ʻ"]="",["'"]=""}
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
    local m = {["Ɛ"]="e",["ɛ"]="e",["Ɔ"]="o",["ɔ"]="o",["Ŋ"]="ng",["ŋ"]="ng",["Ĩ"]="i",["ĩ"]="i",["Ũ"]="u",["ũ"]="u",["Ä"]="a",["ä"]="a",["Ë"]="u",["ë"]="u",["Ö"]="o",["ö"]="o",["Ü"]="w",["ü"]="w",["Ç"]="ch",["ç"]="ch",["Ğ"]="",["ğ"]="",["İ"]="i",["I"]="u",["ı"]="u",["Ş"]="sh",["ş"]="sh"}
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
        ["Í"]="1",["í"]="1",["Ì"]="i",["ì"]="i",["Î"]="i",["î"]="i",
        ["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",["Ô"]="o",["ô"]="o",["Õ"]="on",["õ"]="on",
        ["Ú"]="2",["ú"]="2",["Ù"]="u",["ù"]="u",["Û"]="u",["û"]="u",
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
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",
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
        ["Ä"]="e",["ä"]="e",["Ö"]="o",["ö"]="o",["Ü"]="w",["ü"]="w",["ß"]="ss",
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2"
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
        ["Á"]="a",["á"]="a",["É"]="e",["é"]="e",["Í"]="1",["í"]="1",["Ó"]="o",["ó"]="o",["Ú"]="2",["ú"]="2",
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
        ["Ê"]="e",["ê"]="e",["Í"]="1",["í"]="1",["Ì"]="i",["ì"]="i",["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",
        ["Ô"]="o",["ô"]="o",["Ú"]="2",["ú"]="2",["Ù"]="u",["ù"]="u",["Ü"]="w",["ü"]="w",["'"]=""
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
        ["Í"]="1",["í"]="1",["Ì"]="i",["ì"]="i",["Ó"]="o",["ó"]="o",["Ò"]="o",["ò"]="o",
        ["Ú"]="2",["ú"]="2",["Ù"]="u",["ù"]="u",["Ñ"]="NY",["ñ"]="NY",["'"]="",["ʼ"]=""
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

    -- Internal short tags for the 300-language expansion; these are not ISO codes.
    QAA="Yuracaré",
    QAB="Amahuaca",
    QAC="Andoque",
    QAD="Apinayé",
    QAE="Arhuaco",
    QAF="Awa-Cuaiquer",
    QAG="Bora",
    QAH="Cacua",
    QAI="Carib",
    QAJ="Chamicuro",
    QAK="Cholón",
    QAL="Movima",
    QAM="Cofán",
    QAN="Coreguaje",
    QAO="Desano",
    QAP="Emberá",
    QAQ="Guahibo",
    QAR="Hixkaryana",
    QAS="Huitoto",
    QAT="Ikpeng",
    QAU="Iquito",
    QAV="Jaqaru",
    QAW="Kawésqar",
    QAX="Kichwa",
    QAY="Kokama-Kokamilla",
    QAZ="Kulina",
    QBA="Leko",
    QBB="Machiguenga",
    QBC="Matsés",
    QBD="Munduruku",
    QBE="Murui",
    QBF="Nambikwara",
    QBG="Nomatsigenga",
    QBH="Omagua",
    QBI="Páez",
    QBJ="Palenquero",
    QBK="Pankararu",
    QBL="Piro",
    QBM="Qawasqar",
    QBN="Resígaro",
    QBO="Shipibo-Konibo",
    QBP="Tacana",
    QBQ="Tariana",
    QBR="Ticuna",
    QBS="Trumai",
    QBT="Urarina",
    QBU="Yaminawa",
    QBV="Yukpa",
    QBW="Záparo",
    QBX="Chinook",
    QBY="Alemannic Walser",
    QBZ="Alsatian",
    QCA="Angloromani",
    QCB="Arbëreshë",
    QCC="Arvanitic",
    QCD="Astur-Leonese",
    QCE="Balkan Romani",
    QCF="Bergamasque",
    QCG="Berrichon",
    QCH="Bourguignon",
    QCI="Brescian",
    QCJ="Campidanian Sardinian",
    QCK="Carpathian Rusyn",
    QCL="Cimbrian",
    QCM="Cisalpine",
    QCN="Dalecarlian Swedish",
    QCO="Emilian",
    QCP="Faetar",
    QCQ="Flemish",
    QCR="Franco-Provençal",
    QCS="Franco-Canadian French",
    QCT="Gallo-Italic",
    QCU="Gallo-Romance",
    QCV="Gardiol",
    QCW="Griko",
    QCX="Jèrriais",
    QCY="Judeo-Italian",
    QCZ="Jutish",
    QDA="Kashubian Slovincian",
    QDB="Languedocien",
    QDC="Ligurian Genoese",
    QDD="Lombard Western",
    QDE="Lorrain",
    QDF="Lusatian",
    QDG="Mòcheno Fersentaler",
    QDH="Moldovan",
    QDI="Monegasque",
    QDJ="Moselle Franconian",
    QDK="Neapolitan-Calabrian",
    QDL="Norman French",
    QDM="Old Church Slavonic",
    QDN="Old English",
    QDO="Old Norse",
    QDP="Picard Walloon",
    QDQ="Poitou-Saintongeais",
    QDR="Ponthieu",
    QDS="Sassarese",
    QDT="Saterlandic",
    QDU="Shetlandic",
    QDV="South Estonian",
    QDW="Southern Sami",
    QDX="Tarantino",
    QDY="Tornedalen Finnish",
    QDZ="Trentino",
    QEA="Valdôtain",
    QEB="West Frisian Hindeloopen",
    QEC="Yola",
    QED="Zazaki Northern",
    QEE="Zazaki Southern",
    QEF="Zarphatic Judeo-French",
    QEG="Zemgalian",
    QEH="Aari",
    QEI="Abui",
    QEJ="Achang",
    QEK="Adi",
    QEL="Aghwan",
    QEM="Aklanon Inabaknon",
    QEN="Alutor",
    QEO="Amdo Tibetan",
    QEP="Anong",
    QEQ="Arakanese",
    QER="Armenian Hamshen",
    QES="Assamese Goalpariya",
    QET="Atong",
    QEU="Bai",
    QEV="Balti Shina",
    QEW="Banggai",
    QEX="Banjarese Hulu",
    QEY="Bargam",
    QEZ="Bashkir Mishar",
    QFA="Batsbi",
    QFB="Bawm",
    QFC="Bena",
    QFD="Bhadrawahi",
    QFE="Bhatri",
    QFF="Bikol Central",
    QFG="Bima",
    QFH="Bishnupriya Manipuri",
    QFI="Bodo Parja",
    QFJ="Brahui Sarawani",
    QFK="Brokpa",
    QFL="Bunak",
    QFM="Burmese Tavoyan",
    QFN="Burushaski Hunza",
    QFO="Cao Lan",
    QFP="Chak",
    QFQ="Chambeali",
    QFR="Chantyal",
    QFS="Chavchuven",
    QFT="Chepang",
    QFU="Chin Falam",
    QFV="Chin Hakha",
    QFW="Chin Mizo",
    QFX="Chin Tedim",
    QFY="Chiru",
    QFZ="Chokri",
    QGA="Chothe",
    QGB="Churahi",
    QGC="Dafla",
    QGD="Daga",
    QGE="Daju",
    QGF="Darai",
    QGG="Darma",
    QGH="Deori",
    QGI="Dhimal",
    QGJ="Dimasa",
    QGK="Dirang Monpa",
    QGL="Dulong",
    QGM="Eastern Tamang",
    QGN="Eastern Kayah",
    QGO="Ersu",
    QGP="Galo",
    QGQ="Gangte",
    QGR="Garo A·we",
    QGS="Gurung",
    QGT="Hajong",
    QGU="Halbi",
    QGV="Hani Bisu",
    QGW="Harauti",
    QGX="Hmar",
    QGY="Hrangkhol",
    QGZ="Idu Mishmi",
    QHA="Jirel",
    QHB="Juang",
    QHC="Kachari",
    QHD="Kachin Jinghpaw",
    QHE="Kagate",
    QHF="Kalasha",
    QHG="Kamang",
    QHH="Kani",
    QHI="Karbi Amri",
    QHJ="Abidji",
    QHK="Afade",
    QHL="Aghem",
    QHM="Aja-Gbe",
    QHN="Alaba",
    QHO="Alur",
    QHP="Amba",
    QHQ="Anii",
    QHR="Arbore",
    QHS="Asa",
    QHT="Baka",
    QHU="Bakossi",
    QHV="Bamileke",
    QHW="Banda",
    QHX="Bangi",
    QHY="Banyun",
    QHZ="Bariba",
    QIA="Bassa Vah",
    QIB="Bafaw-Balong",
    QIC="Babanki",
    QID="Bakweri",
    QIE="Bandi",
    QIF="Bété Gagnoa",
    QIG="Biafada",
    QIH="Bilen",
    QII="Birwa",
    QIJ="Bisa",
    QIK="Boko",
    QIL="Boma",
    QIM="Bomwali",
    QIN="Bondei",
    QIO="Bongo",
    QIP="Bube",
    QIQ="Buduma",
    QIR="Bulu",
    QIS="Chaha",
    QIT="Daba",
    QIU="Dahalo",
    QIV="Daju Darfur",
    QIW="Dazaga",
    QIX="Dendi",
    QIY="Didinga",
    QIZ="Dizi",
    QJA="Doyayo",
    QJB="Dugun",
    QJC="Ega",
    QJD="Ejagham",
    QJE="Ekajuk",
    QJF="Ekpeye",
    QJG="Engenni",
    QJH="Enwan",
    QJI="Esan",
    QJJ="Ewondo",
    QJK="Fali",
    QJL="Fang",
    QJM="Fipa",
    QJN="Gbagyi",
    QJO="Gbaya",
    QJP="Gikyode",
    QJQ="Gola",
    QJR="Gude",
    QJS="Gumuz",
    QJT="Gurma",
    QJU="Gusii",
    QJV="Gwere",
    QJW="Hamar",
    QJX="Hehe",
    QJY="Hemba",
    QJZ="Holoholo",
    QKA="Ik",
    QKB="Isoko",
    QKC="Jju",
    QKD="Jukun",
    QKE="Kabwa",
    QKF="Kafa",
    QKG="Kakwa",
    QKH="Kamuku",
    QKI="Kanembu",
    QKJ="Karamojong",
    QKK="Karekare",
    QKL="Kera",
    QKM="Kerewe",
    QKN="Kisi",
    QKO="Konso",
    QKP="Kuria",
    QKQ="Lega",
    QKR="Lendu",
    QKS="Anuta Tikopia",
    QKT="Bislama Rural",
    QKU="East Futuna",
    QKV="East Uvean",
    QKW="Fagauvea",
    QKX="Futunan",
    QKY="Iaai",
    QKZ="Ifira-Mele",
    QLA="Kapingamarangi Pohnpeic",
    QLB="Lau",
    QLC="Lifu",
    QLD="Mele-Fila",
    QLE="Mota",
    QLF="Nukuoro Polynesian",
    QLG="Pijin",
    QLH="Raga",
    QLI="Rennell-Bellona",
    QLJ="Sa'a",
    QLK="Sikaiana Polynesian",
    QLL="Söl",
    QLM="Tahitian Austral",
    QLN="Tongan Niuafo'ou",

}


-- Shared Latin-script phonemizer for the 100-language expansion pack.
-- These are practical spelling-based approximations; language-specific phonology
-- can be refined independently without changing the language selector.
local function expansionLatinToJpn(word, language)
    local latin = {
        ["á"]="a",["à"]="a",["â"]="a",["ä"]="e",["ã"]="a",["å"]="o",["ā"]="a",["ă"]="a",["ą"]="a",
        ["é"]="e",["è"]="e",["ê"]="e",["ë"]="e",["ē"]="e",["ė"]="e",["ę"]="e",
        ["í"]="1",["ì"]="i",["î"]="i",["ï"]="i",["ī"]="i",["į"]="i",
        ["ó"]="o",["ò"]="o",["ô"]="o",["ö"]="e",["õ"]="o",["ō"]="o",["ő"]="o",
        ["ú"]="2",["ù"]="u",["û"]="u",["ü"]="w",["ū"]="u",["ů"]="u",["ű"]="u",
        ["ý"]="i",["ÿ"]="i",["ç"]="s",["ć"]="s",["č"]="CH",["š"]="SH",["ž"]="J",
        ["ñ"]="NY",["ń"]="NY",["ł"]="w",["đ"]="d",["ð"]="d",["þ"]="TH",["ŋ"]="N",
        ["æ"]="e",["œ"]="e",["ø"]="o",["ħ"]="h",["ı"]="i",["ə"]="a",
        ["Á"]="a",["À"]="a",["Â"]="a",["Ä"]="e",["Ã"]="a",["Å"]="o",["Ā"]="a",["Ă"]="a",["Ą"]="a",
        ["É"]="e",["È"]="e",["Ê"]="e",["Ë"]="e",["Ē"]="e",["Ė"]="e",["Ę"]="e",
        ["Í"]="1",["Ì"]="i",["Î"]="i",["Ï"]="i",["Ī"]="i",["Į"]="i",
        ["Ó"]="o",["Ò"]="o",["Ô"]="o",["Ö"]="e",["Õ"]="o",["Ō"]="o",["Ő"]="o",
        ["Ú"]="2",["Ù"]="u",["Û"]="u",["Ü"]="w",["Ū"]="u",["Ů"]="u",["Ű"]="u",
        ["Ý"]="i",["Ÿ"]="i",["Ç"]="s",["Ć"]="s",["Č"]="CH",["Š"]="SH",["Ž"]="J",
        ["Ñ"]="NY",["Ń"]="NY",["Ł"]="w",["Đ"]="d",["Ð"]="d",["Þ"]="TH",["Ŋ"]="N",
        ["Æ"]="e",["Œ"]="e",["Ø"]="o",["Ə"]="a"
    }
    local w = u8(word or "", latin, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {
        "tch","CH", "sch","SH", "sh","SH", "ch","CH", "zh","J", "dj","J",
        "th","TH", "ph","F", "kh","H", "gh","G", "ng","N", "ny","NY",
        "ts","TS", "dz","DZ", "qu","KW", "ck","K", "rr","R", "ll","R",
        "c([ei])","S%1", "g([ei])","J%1", "c","K", "q","K", "x","KS",
        "j","J", "v","B", "w","W", "y","Y", "r","R", "l","R",
        "b","B", "d","D", "f","F", "g","G", "h","H", "k","K",
        "m","M", "n","N", "p","P", "s","S", "t","T", "z","Z"
    })
    w = w:gsub("[^A-Zaeiou]", "")
    w = w:gsub("([aeiou])%1+", "%1")
    w = w:gsub("([A-Z])%1+", "%1")
    w = w:gsub("a","A"):gsub("e","E"):gsub("i","I"):gsub("o","O"):gsub("u","U")
    return assemble(w, "expansion")
end

-- ============================================================================
-- 50 ADDITIONAL INDEPENDENT LANGUAGE PHONEMIZERS (451 - 500)
-- Each language has its own conversion function and spelling rules. The shared
-- assemble() routine is only the final VOCALOID syllable formatter.
-- ============================================================================
-- Abaza: independent spelling and phonotactic rules.
function abzToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "oo", "OO", "dz", "DZ", "tsh", "CH", "sh", "SH", "zh", "J", "kh", "H", "gh", "G", "q", "K", "x", "KS", "j", "J", "c", "K", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "abz")
end

-- Adyghe: independent spelling and phonotactic rules.
function adyToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ə", "a", "ı", "i", "psh", "SH", "zh", "J", "sh", "SH", "ch", "CH", "kh", "H", "gh", "G", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "ady")
end

-- Kabardian: independent spelling and phonotactic rules.
function kbdToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "uu", "UU", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "gh", "G", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "kbd")
end

-- Ingush: independent spelling and phonotactic rules.
function inhToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "oo", "OO", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "gh", "G", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "inh")
end

-- Lezgian: independent spelling and phonotactic rules.
function lezToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ə", "a", "ü", "w", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "gh", "G", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "lez")
end

-- Lak: independent spelling and phonotactic rules.
function lkiToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "lki")
end

-- Dargwa: independent spelling and phonotactic rules.
function darToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "oo", "OO", "ə", "a", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "gh", "G", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "dar")
end

-- Tabasaran: independent spelling and phonotactic rules.
function tabToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "oo", "OO", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "tab")
end

-- Aghul: independent spelling and phonotactic rules.
function aghToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ə", "a", "ı", "i", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "gh", "G", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "agh")
end

-- Rutul: independent spelling and phonotactic rules.
function rutToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "rut")
end

-- Tsakhur: independent spelling and phonotactic rules.
function tkuToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "oo", "OO", "ü", "w", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "gh", "G", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "tku")
end

-- Udi: independent spelling and phonotactic rules.
function udiToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "ə", "a", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "udi")
end

-- Archi: independent spelling and phonotactic rules.
function arcToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "oo", "OO", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "gh", "G", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "arc")
end

-- Tsez: independent spelling and phonotactic rules.
function ddoToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ə", "a", "ı", "i", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "gh", "G", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "ddo")
end

-- Andi: independent spelling and phonotactic rules.
function aniToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "oo", "OO", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "ani")
end

-- Akhvakh: independent spelling and phonotactic rules.
function akvToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ə", "a", "ü", "w", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "gh", "G", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "akv")
end

-- Tindi: independent spelling and phonotactic rules.
function tinToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "tin")
end

-- Karata: independent spelling and phonotactic rules.
function krtToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "oo", "OO", "ə", "a", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "krt")
end

-- Botlikh: independent spelling and phonotactic rules.
function btlToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "oo", "OO", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "btl")
end

-- Godoberi: independent spelling and phonotactic rules.
function gdoToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ə", "a", "ı", "i", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "gh", "G", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "gdo")
end

-- Bagvalal: independent spelling and phonotactic rules.
function bgvToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "bgv")
end

-- Chamalal: independent spelling and phonotactic rules.
function cjiToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "oo", "OO", "ü", "w", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "cji")
end

-- Hinuq: independent spelling and phonotactic rules.
function ginToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "ə", "a", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "gin")
end

-- Khwarshi: independent spelling and phonotactic rules.
function khwToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "oo", "OO", "ü", "w", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "khw")
end

-- Bezhta: independent spelling and phonotactic rules.
function bztToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ә"]="a", ["Ә"]="a", ["ӏ"]="'", ["Ӏ"]="'", ["ғ"]="g", ["Ғ"]="g", ["қ"]="k", ["Қ"]="k", ["ҳ"]="h", ["Ҳ"]="h", ["җ"]="J", ["Җ"]="J"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "oo", "OO", "ts", "TS", "dz", "DZ", "sh", "SH", "zh", "J", "ch", "CH", "kh", "H", "q", "K", "x", "KS", "j", "J", "w", "W", "y", "Y", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "bzt")
end

-- Krio: independent spelling and phonotactic rules.
function kriToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ng", "N", "ny", "NY", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "j", "J", "y", "Y", "w", "W", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "kri")
end

-- Kusaal: independent spelling and phonotactic rules.
function kusToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ng", "N", "ny", "NY", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "ŋ", "N", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "kus")
end

-- Nzema: independent spelling and phonotactic rules.
function nzeToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "ŋ", "N", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "nze")
end

-- Ga-Adangbe: independent spelling and phonotactic rules.
function gaaToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "gb", "B", "kp", "P", "ng", "N", "ny", "NY", "sh", "SH", "ch", "CH", "j", "J", "w", "W", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "gaa")
end

-- Gurenɛ: independent spelling and phonotactic rules.
function gurToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "ŋ", "N", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "gur")
end

-- Loma: independent spelling and phonotactic rules.
function lomToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "gb", "B", "kp", "P", "ng", "N", "ny", "NY", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "lom")
end

-- Vai: independent spelling and phonotactic rules.
function vaiToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "vai")
end

-- Susu: independent spelling and phonotactic rules.
function susToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "ŋ", "N", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "sus")
end

-- Kissi: independent spelling and phonotactic rules.
function kisToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "kis")
end

-- Kono: independent spelling and phonotactic rules.
function konToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "kon")
end

-- Limba: independent spelling and phonotactic rules.
function limToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "mb", "MB", "nd", "ND", "ng", "N", "ny", "NY", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "lim")
end

-- Mambila: independent spelling and phonotactic rules.
function mmbToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "mb", "MB", "nd", "ND", "ng", "N", "ny", "NY", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "mmb")
end

-- Jola: independent spelling and phonotactic rules.
function dyoToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "mb", "MB", "nd", "ND", "sh", "SH", "ch", "CH", "j", "J", "w", "W", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "dyo")
end

-- Serer: independent spelling and phonotactic rules.
function srrToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "mb", "MB", "nd", "ND", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "srr")
end

-- Manjak: independent spelling and phonotactic rules.
function mjaToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "mb", "MB", "nd", "ND", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "mja")
end

-- Balanta: independent spelling and phonotactic rules.
function bltToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "mb", "MB", "nd", "ND", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "blt")
end

-- Badyara: independent spelling and phonotactic rules.
function bdjToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "mb", "MB", "nd", "ND", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "bdj")
end

-- Noon: independent spelling and phonotactic rules.
function nooToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "mb", "MB", "nd", "ND", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "noo")
end

-- Safaliba: independent spelling and phonotactic rules.
function safToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "mb", "MB", "nd", "ND", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "saf")
end

-- Wasa: independent spelling and phonotactic rules.
function wasToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "mb", "MB", "nd", "ND", "gb", "B", "kp", "P", "sh", "SH", "ch", "CH", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "was")
end

-- Gonja: independent spelling and phonotactic rules.
function gonToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "mb", "MB", "nd", "ND", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "gon")
end

-- Konkomba: independent spelling and phonotactic rules.
function kmbToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "mb", "MB", "nd", "ND", "sh", "SH", "ch", "CH", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "kmb")
end

-- Bissa: independent spelling and phonotactic rules.
function bisToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ɲ"]="n", ["Ɲ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ɛ", "e", "ɔ", "o", "ŋ", "n", "ny", "NY", "ng", "N", "mb", "MB", "nd", "ND", "sh", "SH", "ch", "CH", "ɛ", "E", "ɔ", "O", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "bis")
end

-- Tokelauan: independent spelling and phonotactic rules.
function tklToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ʻ"]="", ["’"]=""}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "oo", "OO", "ʻ", "", "ng", "N", "wh", "F", "ʻ", "", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "tkl")
end

-- Rapa Nui: independent spelling and phonotactic rules.
function rapToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ə"]="a", ["Ə"]="a", ["ı"]="i", ["I"]="i", ["ü"]="w", ["Ü"]="w", ["š"]="SH", ["Š"]="SH", ["ž"]="J", ["Ž"]="J", ["č"]="CH", ["Č"]="CH", ["ŋ"]="n", ["Ŋ"]="n", ["ɛ"]="e", ["Ɛ"]="e", ["ɔ"]="o", ["Ɔ"]="o", ["ɓ"]="b", ["Ɓ"]="b", ["ɗ"]="d", ["Ɗ"]="d", ["ƴ"]="y", ["Ƴ"]="y", ["ɣ"]="g", ["Ɣ"]="g", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"aa", "AA", "ee", "II", "oo", "OO", "ŋ", "n", "ng", "N", "r", "R", "h", "H", "t", "T", "v", "B", "ʻ", "", "tch", "CH", "sh", "SH", "ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "c([ei])", "S%1", "c", "K", "q", "K", "x", "KS", "j", "J", "v", "B", "w", "W", "y", "Y", "z", "Z", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "rap")
end

-- Awadhi: independent spelling and phonotactic rules.
function lang_awa_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ś"]="S", ["ṣ"]="S"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "chh", "CH", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "ñ", "NY", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "awa")
end

-- Bagri: independent spelling and phonotactic rules.
function lang_bg_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "bg")
end

-- Bajjika: independent spelling and phonotactic rules.
function lang_bjj_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ś"]="S"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "chh", "CH", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "bjj")
end

-- Bundeli: independent spelling and phonotactic rules.
function lang_bns_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṣ"]="S"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "bns")
end

-- Chhattisgarhi: independent spelling and phonotactic rules.
function lang_hne_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "chh", "CH", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "hne")
end

-- Garhwali: independent spelling and phonotactic rules.
function lang_gbm_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "gbm")
end

-- Haryanvi: independent spelling and phonotactic rules.
function lang_bgc_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "bgc")
end

-- Kangri: independent spelling and phonotactic rules.
function lang_xnr_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "xnr")
end

-- Kumaoni: independent spelling and phonotactic rules.
function lang_kfy_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "kfy")
end

-- Magahi: independent spelling and phonotactic rules.
function lang_mag_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "chh", "CH", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "mag")
end

-- Marwari: independent spelling and phonotactic rules.
function lang_mwr_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ḷ"]="l"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "mwr")
end

-- Mewari: independent spelling and phonotactic rules.
function lang_mtr_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ḷ"]="l"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "mtr")
end

-- Rajasthani: independent spelling and phonotactic rules.
function lang_raj_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ḷ"]="l"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "raj")
end

-- Saraiki: independent spelling and phonotactic rules.
function lang_skr_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ẓ"]="z", ["ṣ"]="S"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "zh", "J", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "skr")
end

-- Saurashtra: independent spelling and phonotactic rules.
function lang_saz_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ḷ"]="l", ["ṭ"]="t", ["ḍ"]="d", ["ṇ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ai", "AI", "au", "OU", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "saz")
end

-- Apatani: independent spelling and phonotactic rules.
function lang_apt_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ə"]="a", ["ɨ"]="i", ["ŋ"]="n", ["ʔ"]="'"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ny", "NY", "sh", "SH", "ch", "CH", "ts", "TS", "dz", "DZ", "kh", "KH", "gh", "G", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "apt")
end

-- Ao: independent spelling and phonotactic rules.
function lang_njo_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n", ["ə"]="a", ["ü"]="u", ["ö"]="o"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ny", "NY", "sh", "SH", "ch", "CH", "ts", "TS", "dz", "DZ", "kh", "KH", "gh", "G", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "njo")
end

-- Angami: independent spelling and phonotactic rules.
function lang_njm_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ə"]="a", ["ü"]="u", ["ö"]="o", ["ŋ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"pf", "PF", "ts", "TS", "dz", "DZ", "kh", "KH", "gh", "G", "sh", "SH", "ch", "CH", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "njm")
end

-- Lepcha: independent spelling and phonotactic rules.
function lang_lep_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n", ["ə"]="a"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ny", "NY", "ng", "N", "sh", "SH", "ch", "CH", "ts", "TS", "dz", "DZ", "kh", "KH", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "lep")
end

-- Limbu: independent spelling and phonotactic rules.
function lang_lif_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n", ["ʔ"]="'"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ph", "F", "th", "TH", "kh", "KH", "sh", "SH", "ch", "CH", "ng", "N", "ny", "NY", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "lif")
end

-- Sherpa: independent spelling and phonotactic rules.
function lang_xsr_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṅ"]="n", ["ṭ"]="t", ["ḍ"]="d"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "sh", "SH", "th", "TH", "ph", "F", "ng", "N", "ny", "NY", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "xsr")
end

-- Tamang: independent spelling and phonotactic rules.
function lang_taj_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n", ["ə"]="a"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "sh", "SH", "th", "TH", "ph", "F", "ng", "N", "ny", "NY", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "taj")
end

-- Tharu: independent spelling and phonotactic rules.
function lang_thl_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "ch", "CH", "jh", "J", "th", "TH", "dh", "D", "ph", "F", "bh", "B", "sh", "SH", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "thl")
end

-- Khowar: independent spelling and phonotactic rules.
function lang_khw2_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ṭ"]="t", ["ḍ"]="d", ["ṣ"]="S", ["ž"]="J", ["č"]="CH", ["ŋ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "sh", "SH", "zh", "J", "ch", "CH", "ts", "TS", "dz", "DZ", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "khw2")
end

-- Shina: independent spelling and phonotactic rules.
function lang_scl_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ṛ"]="r", ["ṭ"]="t", ["ḍ"]="d", ["ṣ"]="S", ["ž"]="J", ["č"]="CH", ["ŋ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "G", "sh", "SH", "zh", "J", "ch", "CH", "ts", "TS", "dz", "DZ", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "scl")
end

-- Pohnpeian: independent spelling and phonotactic rules.
function lang_pon_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["mw"]="M"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "pw", "P", "mw", "M", "ng", "N", "ch", "CH", "sh", "SH", "ou", "OU", "ei", "EI", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "pon")
end

-- Kosraean: independent spelling and phonotactic rules.
function lang_kos_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "sr", "S", "sru", "S", "ch", "CH", "sh", "SH", "ou", "OU", "ei", "EI", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "kos")
end

-- Yapese: independent spelling and phonotactic rules.
function lang_yap_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["aa"]="a", ["ee"]="e", ["ii"]="i", ["oo"]="o", ["uu"]="u", ["ŋ"]="n", ["ʔ"]="'"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"th", "TH", "ng", "N", "ch", "CH", "sh", "SH", "ae", "AI", "oe", "OI", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "yap")
end

-- Nauruan: independent spelling and phonotactic rules.
function lang_nau_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "b", "B", "j", "J", "ch", "CH", "sh", "SH", "ou", "OU", "ei", "EI", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "nau")
end

-- Mokilese: independent spelling and phonotactic rules.
function lang_mkj_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "mw", "M", "pw", "P", "ch", "CH", "sh", "SH", "ou", "OU", "ei", "EI", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "mkj")
end

-- Pingelapese: independent spelling and phonotactic rules.
function lang_pif_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "mw", "M", "pw", "P", "ch", "CH", "sh", "SH", "ou", "OU", "ei", "EI", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "pif")
end

-- Woleaian: independent spelling and phonotactic rules.
function lang_woe_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "ou", "OU", "ei", "EI", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "woe")
end

-- Ulithian: independent spelling and phonotactic rules.
function lang_uli_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "ou", "OU", "ei", "EI", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "uli")
end

-- Tumbuka: independent spelling and phonotactic rules.
function lang_tum_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŵ"]="w", ["ŋ"]="n", ["ny"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "sh", "SH", "mb", "M", "nd", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "tum")
end

-- Yao: independent spelling and phonotactic rules.
function lang_yao_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŵ"]="w", ["ŋ"]="n", ["ḿ"]="m"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "sh", "SH", "mb", "M", "nd", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "yao")
end

-- Sena: independent spelling and phonotactic rules.
function lang_seh_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŵ"]="w", ["ŋ"]="n", ["ḽ"]="l"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "sh", "SH", "mb", "M", "nd", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "seh")
end

-- Lomwe: independent spelling and phonotactic rules.
function lang_ngl_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŵ"]="w", ["ŋ"]="n", ["ḽ"]="l"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "sh", "SH", "mb", "M", "nd", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "ngl")
end

-- Makonde: independent spelling and phonotactic rules.
function lang_kde_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n", ["ɲ"]="n", ["ḽ"]="l"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "sh", "SH", "mb", "M", "nd", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "kde")
end

-- Ndau: independent spelling and phonotactic rules.
function lang_ndc_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n", ["ḽ"]="l", ["ḓ"]="d"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "sh", "SH", "mb", "M", "nd", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "ndc")
end

-- Nyungwe: independent spelling and phonotactic rules.
function lang_nyu_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n", ["ḽ"]="l", ["ḓ"]="d"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "sh", "SH", "mb", "M", "nd", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "nyu")
end

-- Chuwabu: independent spelling and phonotactic rules.
function lang_chw_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ŋ"]="n", ["ḽ"]="l", ["ḓ"]="d"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "ph", "F", "th", "TH", "ng", "N", "ny", "NY", "sh", "SH", "mb", "M", "nd", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "chw")
end

-- Zuni: independent spelling and phonotactic rules.
function lang_zun_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ł"]="l", ["ʔ"]="'", ["ä"]="a", ["ö"]="o"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ts", "TS", "ch", "CH", "sh", "SH", "kw", "KW", "ky", "K", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "zun")
end

-- Keres: independent spelling and phonotactic rules.
function lang_ker_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ł"]="l", ["ʔ"]="'"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ts", "TS", "ch", "CH", "sh", "SH", "kw", "KW", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "ker")
end

-- Tewa: independent spelling and phonotactic rules.
function lang_tew_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ʔ"]="'"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ts", "TS", "ch", "CH", "sh", "SH", "kw", "KW", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "tew")
end

-- Wampanoag: independent spelling and phonotactic rules.
function lang_wam_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ꝏ"]="uu", ["â"]="a", ["ô"]="o"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"sh", "SH", "ch", "CH", "qu", "KW", "oo", "UU", "ee", "II", "aa", "AA", "ng", "N", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "wam")
end

-- Chinook Jargon: independent spelling and phonotactic rules.
function lang_chn_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ł"]="l", ["ə"]="a", ["ʔ"]="'", ["č"]="CH"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"tl", "T", "ts", "TS", "ch", "CH", "sh", "SH", "kw", "KW", "qu", "KW", "ng", "N", "x", "KS", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "chn")
end

-- Yurok: independent spelling and phonotactic rules.
function lang_yur_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ʔ"]="'", ["ɬ"]="l", ["č"]="CH", ["š"]="SH", ["ŋ"]="n"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "ts", "TS", "ng", "N", "ll", "L", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "yur")
end

-- Washo: independent spelling and phonotactic rules.
function lang_was2_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ʔ"]="'", ["š"]="SH", ["č"]="CH", ["ŋ"]="n", ["ɨ"]="i"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "ts", "TS", "ng", "N", "kw", "KW", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "was2")
end

-- Halkomelem: independent spelling and phonotactic rules.
function lang_hur_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ʔ"]="'", ["ə"]="a", ["ɬ"]="l", ["š"]="SH", ["č"]="CH", ["x̌"]="x"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"th", "TH", "sh", "SH", "ch", "CH", "ts", "TS", "kw", "KW", "ng", "N", "lh", "L", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "hur")
end

-- Nuu-chah-nulth: independent spelling and phonotactic rules.
function lang_nuk_ToJpn(word)
    local accent = {["á"]="a", ["Á"]="a", ["é"]="e", ["É"]="e", ["í"]="i", ["Í"]="i", ["ó"]="o", ["Ó"]="o", ["ú"]="u", ["Ú"]="u", ["ā"]="a", ["Ā"]="a", ["ē"]="e", ["Ē"]="e", ["ī"]="i", ["Ī"]="i", ["ō"]="o", ["Ō"]="o", ["ū"]="u", ["Ū"]="u", ["ñ"]="n", ["Ñ"]="n", ["ç"]="s", ["Ç"]="s", ["ʔ"]="'", ["č"]="CH", ["š"]="SH", ["ł"]="l", ["ḥ"]="h"}
    local w = u8(word or "", accent, "[%a']")
    w = w:lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "ts", "TS", "kw", "KW", "ng", "N", "tl", "T", "lh", "L", "v", "B", "z", "Z", "j", "J", "y", "Y", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "s", "S", "t", "T", "w", "W"})
    w = w:gsub("[^A-Zaeiou']", "")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "nuk")
end


-- 100 additional language-specific phonemizers (601-700).
-- Awa Pit: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_awa_pit(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_awa_pit")
end

-- Barí: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_bari(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_bari")
end

-- Chiquitano: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_chiquitano(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_chiquitano")
end

-- Guambiano: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_guambiano(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_guambiano")
end

-- Mapoyo: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_mapoyo(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_mapoyo")
end

-- Panare: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_panare(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "h", "H", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_panare")
end

-- Pemon: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_pemon(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "h", "H", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_pemon")
end

-- Piapoco: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_piapoco(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_piapoco")
end

-- Puinave: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_puinave(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_puinave")
end

-- Siona: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_siona(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_siona")
end

-- Tucano: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_tucano(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_tucano")
end

-- Warao: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_warao(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "h", "H", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_warao")
end

-- Wayuu: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_wayuu(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "h", "H", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_wayuu")
end

-- Xavante: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_xavante(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_xavante")
end

-- Xerente: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_xerente(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_xerente")
end

-- Yagua: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_yagua(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_yagua")
end

-- Yanomami: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_yanomami(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_yanomami")
end

-- Yanesha: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_yanesha(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_yanesha")
end

-- Yine: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_yine(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_yine")
end

-- Shuar: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_shuar(word)
    local orth = {["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u", ["ü"]="w", ["ñ"]="ny", ["ɨ"]="i", ["ʉ"]="u", ["ʃ"]="sh", ["ʒ"]="zh", ["ɲ"]="ny", ["ŋ"]="ng", ["ʔ"]="", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ch", "CH", "sh", "SH", "zh", "J", "ny", "NY", "ng", "N", "qu", "K", "ll", "Y", "rr", "R", "j", "H", "x", "SH", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_shuar")
end

-- Arvanitika: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_arvanitika(word)
    local orth = {["ä"]="e", ["ö"]="e", ["ü"]="w", ["å"]="o", ["æ"]="e", ["ø"]="o", ["œ"]="e", ["č"]="CH", ["š"]="SH", ["ž"]="J", ["ć"]="CH", ["đ"]="d", ["ł"]="w", ["ń"]="ny", ["ŋ"]="ng", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"sch", "SH", "ch", "CH", "sh", "SH", "zh", "J", "ts", "TS", "dz", "DZ", "nj", "NY", "lj", "LY", "ng", "N", "qu", "K", "j", "Y", "c([ei])", "S%1", "c", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_arvanitika")
end

-- Bats: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_bats(word)
    local orth = {["ä"]="e", ["ö"]="e", ["ü"]="w", ["å"]="o", ["æ"]="e", ["ø"]="o", ["œ"]="e", ["č"]="CH", ["š"]="SH", ["ž"]="J", ["ć"]="CH", ["đ"]="d", ["ł"]="w", ["ń"]="ny", ["ŋ"]="ng", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"sch", "SH", "ch", "CH", "sh", "SH", "zh", "J", "ts", "TS", "dz", "DZ", "nj", "NY", "lj", "LY", "ng", "N", "qu", "K", "j", "Y", "c([ei])", "S%1", "c", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_bats")
end

-- Dalecarlian: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_dalecarlian(word)
    local orth = {["ä"]="e", ["ö"]="e", ["ü"]="w", ["å"]="o", ["æ"]="e", ["ø"]="o", ["œ"]="e", ["č"]="CH", ["š"]="SH", ["ž"]="J", ["ć"]="CH", ["đ"]="d", ["ł"]="w", ["ń"]="ny", ["ŋ"]="ng", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"sch", "SH", "ch", "CH", "sh", "SH", "zh", "J", "ts", "TS", "dz", "DZ", "nj", "NY", "lj", "LY", "ng", "N", "qu", "K", "j", "Y", "c([ei])", "S%1", "c", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_dalecarlian")
end

-- Fala: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_fala(word)
    local orth = {["ä"]="e", ["ö"]="e", ["ü"]="w", ["å"]="o", ["æ"]="e", ["ø"]="o", ["œ"]="e", ["č"]="CH", ["š"]="SH", ["ž"]="J", ["ć"]="CH", ["đ"]="d", ["ł"]="w", ["ń"]="ny", ["ŋ"]="ng", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"sch", "SH", "ch", "CH", "sh", "SH", "zh", "J", "ts", "TS", "dz", "DZ", "nj", "NY", "lj", "LY", "ng", "N", "qu", "K", "j", "Y", "c([ei])", "S%1", "c", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_fala")
end

-- Gorani: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_gorani(word)
    local orth = {["ä"]="e", ["ö"]="e", ["ü"]="w", ["å"]="o", ["æ"]="e", ["ø"]="o", ["œ"]="e", ["č"]="CH", ["š"]="SH", ["ž"]="J", ["ć"]="CH", ["đ"]="d", ["ł"]="w", ["ń"]="ny", ["ŋ"]="ng", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"sch", "SH", "ch", "CH", "sh", "SH", "zh", "J", "ts", "TS", "dz", "DZ", "nj", "NY", "lj", "LY", "ng", "N", "qu", "K", "j", "Y", "c([ei])", "S%1", "c", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_gorani")
end

-- Kildin Sami: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_kildin_sami(word)
    local orth = {["ä"]="e", ["ö"]="e", ["ü"]="w", ["å"]="o", ["æ"]="e", ["ø"]="o", ["œ"]="e", ["č"]="CH", ["š"]="SH", ["ž"]="J", ["ć"]="CH", ["đ"]="d", ["ł"]="w", ["ń"]="ny", ["ŋ"]="ng", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"sch", "SH", "ch", "CH", "sh", "SH", "zh", "J", "ts", "TS", "dz", "DZ", "nj", "NY", "lj", "LY", "ng", "N", "qu", "K", "j", "Y", "c([ei])", "S%1", "c", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_kildin_sami")
end

-- Lule Sami: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_lule_sami(word)
    local orth = {["ä"]="e", ["ö"]="e", ["ü"]="w", ["å"]="o", ["æ"]="e", ["ø"]="o", ["œ"]="e", ["č"]="CH", ["š"]="SH", ["ž"]="J", ["ć"]="CH", ["đ"]="d", ["ł"]="w", ["ń"]="ny", ["ŋ"]="ng", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"sch", "SH", "ch", "CH", "sh", "SH", "zh", "J", "ts", "TS", "dz", "DZ", "nj", "NY", "lj", "LY", "ng", "N", "qu", "K", "j", "Y", "c([ei])", "S%1", "c", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_lule_sami")
end

-- Meänkieli: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_meankieli(word)
    local orth = {["ä"]="e", ["ö"]="e", ["ü"]="w", ["å"]="o", ["æ"]="e", ["ø"]="o", ["œ"]="e", ["č"]="CH", ["š"]="SH", ["ž"]="J", ["ć"]="CH", ["đ"]="d", ["ł"]="w", ["ń"]="ny", ["ŋ"]="ng", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"sch", "SH", "ch", "CH", "sh", "SH", "zh", "J", "ts", "TS", "dz", "DZ", "nj", "NY", "lj", "LY", "ng", "N", "qu", "K", "j", "Y", "c([ei])", "S%1", "c", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_meankieli")
end

-- Northern Frisian: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_northern_frisian(word)
    local orth = {["ä"]="e", ["ö"]="e", ["ü"]="w", ["å"]="o", ["æ"]="e", ["ø"]="o", ["œ"]="e", ["č"]="CH", ["š"]="SH", ["ž"]="J", ["ć"]="CH", ["đ"]="d", ["ł"]="w", ["ń"]="ny", ["ŋ"]="ng", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"sch", "SH", "ch", "CH", "sh", "SH", "zh", "J", "ts", "TS", "dz", "DZ", "nj", "NY", "lj", "LY", "ng", "N", "qu", "K", "j", "Y", "c([ei])", "S%1", "c", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_northern_frisian")
end

-- Laz: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_laz(word)
    local orth = {["ä"]="e", ["ö"]="e", ["ü"]="w", ["å"]="o", ["æ"]="e", ["ø"]="o", ["œ"]="e", ["č"]="CH", ["š"]="SH", ["ž"]="J", ["ć"]="CH", ["đ"]="d", ["ł"]="w", ["ń"]="ny", ["ŋ"]="ng", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["à"]="a", ["è"]="e", ["ì"]="i", ["ò"]="o", ["ù"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"sch", "SH", "ch", "CH", "sh", "SH", "zh", "J", "ts", "TS", "dz", "DZ", "nj", "NY", "lj", "LY", "ng", "N", "qu", "K", "j", "Y", "c([ei])", "S%1", "c", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_laz")
end

-- Balti: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_balti(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "q", "KH", "x", "KH", "ṛ", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_balti")
end

-- Burushaski: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_burushaski(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "q", "KH", "x", "KH", "ṛ", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_burushaski")
end

-- Gojri: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_gojri(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "q", "KH", "x", "KH", "ṛ", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_gojri")
end

-- Karbi: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_karbi(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_karbi")
end

-- Kinnauri: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_kinnauri(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_kinnauri")
end

-- Ladakhi: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_ladakhi(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "q", "KH", "x", "KH", "ṛ", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_ladakhi")
end

-- Mandeali: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_mandeali(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_mandeali")
end

-- Pnar: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_pnar(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_pnar")
end

-- Rangpuri: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_rangpuri(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_rangpuri")
end

-- Rengma: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_rengma(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_rengma")
end

-- Sema: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_sema(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_sema")
end

-- Tangkhul: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_tangkhul(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_tangkhul")
end

-- Toto: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_toto(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_toto")
end

-- Wancho: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_wancho(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_wancho")
end

-- Zeme: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_zeme(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_zeme")
end

-- Chittagonian: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_chittagonian(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_chittagonian")
end

-- Sylheti: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_sylheti(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_sylheti")
end

-- Rohingya: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_rohingya(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_rohingya")
end

-- Mru: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_mru(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_mru")
end

-- Chakma: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_chakma(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_chakma")
end

-- Marma: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_marma(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_marma")
end

-- Rakhine: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_rakhine(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_rakhine")
end

-- Palaung: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_palaung(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_palaung")
end

-- Wa: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_wa(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_wa")
end

-- Boro: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_boro(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_boro")
end

-- Bhili: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_bhili(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_bhili")
end

-- Korku: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_korku(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_korku")
end

-- Koya: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_koya(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_koya")
end

-- Kui: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_kui(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_kui")
end

-- Kuvi: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_kuvi(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_kuvi")
end

-- Kolami: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_kolami(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_kolami")
end

-- Parji: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_parji(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_parji")
end

-- Kurukh: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_kurukh(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_kurukh")
end

-- Malto: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_malto(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_malto")
end

-- Badaga: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_badaga(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_badaga")
end

-- Toda: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_toda(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_toda")
end

-- Irula: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_irula(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_irula")
end

-- Paniya: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_paniya(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_paniya")
end

-- Kodava: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_kodava(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_kodava")
end

-- Mundari: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_mundari(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_mundari")
end

-- Ho: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_ho(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_ho")
end

-- Kharia: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_kharia(word)
    local orth = {["ā"]="a", ["ī"]="i", ["ū"]="u", ["ē"]="e", ["ō"]="o", ["ṛ"]="r", ["ḍ"]="d", ["ṭ"]="t", ["ṇ"]="n", ["ṅ"]="ng", ["ñ"]="ny", ["ś"]="sh", ["ṣ"]="sh", ["ḷ"]="l", ["ṃ"]="m", ["ḥ"]="h", ["ə"]="a", ["ɛ"]="e", ["ɔ"]="o", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ã"]="a", ["ĩ"]="i", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"kh", "KH", "gh", "GH", "ch", "CH", "jh", "JH", "th", "TH", "dh", "DH", "ph", "PH", "bh", "BH", "sh", "SH", "zh", "J", "ng", "N", "ny", "NY", "ts", "TS", "dz", "DZ", "qu", "K", "x", "KS", "c([ei])", "S%1", "c", "K", "j", "J", "v", "B", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_kharia")
end

-- Bubi: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_bubi(word)
    local orth = {["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ɛ"]="e", ["ɔ"]="o", ["ə"]="a", ["ŋ"]="ng", ["ɲ"]="ny", ["ʃ"]="sh", ["ʒ"]="zh", ["ɓ"]="b", ["ɗ"]="d", ["ƴ"]="y", ["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"tsh", "CH", "sh", "SH", "ch", "CH", "kh", "KH", "gh", "GH", "ny", "NY", "ng", "N", "ph", "F", "th", "TH", "dh", "DH", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_bubi")
end

-- Gamo: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_gamo(word)
    local orth = {["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ɛ"]="e", ["ɔ"]="o", ["ə"]="a", ["ŋ"]="ng", ["ɲ"]="ny", ["ʃ"]="sh", ["ʒ"]="zh", ["ɓ"]="b", ["ɗ"]="d", ["ƴ"]="y", ["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"tsh", "CH", "sh", "SH", "ch", "CH", "kh", "KH", "gh", "GH", "ny", "NY", "ng", "N", "ph", "F", "th", "TH", "dh", "DH", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "ʼ", "", "'", "", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_gamo")
end

-- Gedeo: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_gedeo(word)
    local orth = {["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ɛ"]="e", ["ɔ"]="o", ["ə"]="a", ["ŋ"]="ng", ["ɲ"]="ny", ["ʃ"]="sh", ["ʒ"]="zh", ["ɓ"]="b", ["ɗ"]="d", ["ƴ"]="y", ["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"tsh", "CH", "sh", "SH", "ch", "CH", "kh", "KH", "gh", "GH", "ny", "NY", "ng", "N", "ph", "F", "th", "TH", "dh", "DH", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "ʼ", "", "'", "", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_gedeo")
end

-- Hadiyya: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_hadiyya(word)
    local orth = {["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ɛ"]="e", ["ɔ"]="o", ["ə"]="a", ["ŋ"]="ng", ["ɲ"]="ny", ["ʃ"]="sh", ["ʒ"]="zh", ["ɓ"]="b", ["ɗ"]="d", ["ƴ"]="y", ["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"tsh", "CH", "sh", "SH", "ch", "CH", "kh", "KH", "gh", "GH", "ny", "NY", "ng", "N", "ph", "F", "th", "TH", "dh", "DH", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "ʼ", "", "'", "", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_hadiyya")
end

-- Haya: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_haya(word)
    local orth = {["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ɛ"]="e", ["ɔ"]="o", ["ə"]="a", ["ŋ"]="ng", ["ɲ"]="ny", ["ʃ"]="sh", ["ʒ"]="zh", ["ɓ"]="b", ["ɗ"]="d", ["ƴ"]="y", ["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"tsh", "CH", "sh", "SH", "ch", "CH", "kh", "KH", "gh", "GH", "ny", "NY", "ng", "N", "ph", "F", "th", "TH", "dh", "DH", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_haya")
end

-- Iraqw: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_iraqw(word)
    local orth = {["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ɛ"]="e", ["ɔ"]="o", ["ə"]="a", ["ŋ"]="ng", ["ɲ"]="ny", ["ʃ"]="sh", ["ʒ"]="zh", ["ɓ"]="b", ["ɗ"]="d", ["ƴ"]="y", ["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"tsh", "CH", "sh", "SH", "ch", "CH", "kh", "KH", "gh", "GH", "ny", "NY", "ng", "N", "ph", "F", "th", "TH", "dh", "DH", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_iraqw")
end

-- Kipsigis: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_kipsigis(word)
    local orth = {["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ɛ"]="e", ["ɔ"]="o", ["ə"]="a", ["ŋ"]="ng", ["ɲ"]="ny", ["ʃ"]="sh", ["ʒ"]="zh", ["ɓ"]="b", ["ɗ"]="d", ["ƴ"]="y", ["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"tsh", "CH", "sh", "SH", "ch", "CH", "kh", "KH", "gh", "GH", "ny", "NY", "ng", "N", "ph", "F", "th", "TH", "dh", "DH", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_kipsigis")
end

-- Luba-Katanga: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_luba_katanga(word)
    local orth = {["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ɛ"]="e", ["ɔ"]="o", ["ə"]="a", ["ŋ"]="ng", ["ɲ"]="ny", ["ʃ"]="sh", ["ʒ"]="zh", ["ɓ"]="b", ["ɗ"]="d", ["ƴ"]="y", ["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"tsh", "CH", "sh", "SH", "ch", "CH", "kh", "KH", "gh", "GH", "ny", "NY", "ng", "N", "ph", "F", "th", "TH", "dh", "DH", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_luba_katanga")
end

-- Maba: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_maba(word)
    local orth = {["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ɛ"]="e", ["ɔ"]="o", ["ə"]="a", ["ŋ"]="ng", ["ɲ"]="ny", ["ʃ"]="sh", ["ʒ"]="zh", ["ɓ"]="b", ["ɗ"]="d", ["ƴ"]="y", ["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"tsh", "CH", "sh", "SH", "ch", "CH", "kh", "KH", "gh", "GH", "ny", "NY", "ng", "N", "ph", "F", "th", "TH", "dh", "DH", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_maba")
end

-- Nandi: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_nandi(word)
    local orth = {["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ɛ"]="e", ["ɔ"]="o", ["ə"]="a", ["ŋ"]="ng", ["ɲ"]="ny", ["ʃ"]="sh", ["ʒ"]="zh", ["ɓ"]="b", ["ɗ"]="d", ["ƴ"]="y", ["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"tsh", "CH", "sh", "SH", "ch", "CH", "kh", "KH", "gh", "GH", "ny", "NY", "ng", "N", "ph", "F", "th", "TH", "dh", "DH", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_nandi")
end

-- Nyamwezi: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_nyamwezi(word)
    local orth = {["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ɛ"]="e", ["ɔ"]="o", ["ə"]="a", ["ŋ"]="ng", ["ɲ"]="ny", ["ʃ"]="sh", ["ʒ"]="zh", ["ɓ"]="b", ["ɗ"]="d", ["ƴ"]="y", ["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"tsh", "CH", "sh", "SH", "ch", "CH", "kh", "KH", "gh", "GH", "ny", "NY", "ng", "N", "ph", "F", "th", "TH", "dh", "DH", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_nyamwezi")
end

-- Rendille: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_rendille(word)
    local orth = {["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ɛ"]="e", ["ɔ"]="o", ["ə"]="a", ["ŋ"]="ng", ["ɲ"]="ny", ["ʃ"]="sh", ["ʒ"]="zh", ["ɓ"]="b", ["ɗ"]="d", ["ƴ"]="y", ["ã"]="a", ["ẽ"]="e", ["ĩ"]="i", ["õ"]="o", ["ũ"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"tsh", "CH", "sh", "SH", "ch", "CH", "kh", "KH", "gh", "GH", "ny", "NY", "ng", "N", "ph", "F", "th", "TH", "dh", "DH", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_rendille")
end

-- Arosi: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_arosi(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_arosi")
end

-- Drehu: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_drehu(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "ng", "N", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_drehu")
end

-- Kapingamarangi: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_kapingamarangi(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "ng", "N", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_kapingamarangi")
end

-- Mangareva: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_mangareva(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_mangareva")
end

-- Nukuoro: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_nukuoro(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "ng", "N", "r", "R", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_nukuoro")
end

-- Rennellese: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_rennellese(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_rennellese")
end

-- Tuvaluan: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_tuvaluan(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_tuvaluan")
end

-- West Futuna: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_west_futuna(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_west_futuna")
end

-- Niuafo’ou: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_niuafoou(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_niuafoou")
end

-- Pileni: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_pileni(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_pileni")
end

-- Tikopia: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_tikopia(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_tikopia")
end

-- Sikaiana: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_sikaiana(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_sikaiana")
end

-- Anuta: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_anuta(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_anuta")
end

-- Takuu: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_takuu(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_takuu")
end

-- Vaeakau-Taumako: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_vaeakau_taumako(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_vaeakau_taumako")
end

-- Nakanai: dedicated orthography-to-phone rules; refine against native pronunciation references.
function add100_nakanai(word)
    local orth = {["ā"]="a", ["ē"]="e", ["ī"]="i", ["ō"]="o", ["ū"]="u", ["ʻ"]="", ["’"]="", ["ʔ"]="", ["ŋ"]="ng", ["ñ"]="ny", ["ng"]="ng", ["á"]="a", ["é"]="e", ["í"]="i", ["ó"]="o", ["ú"]="u", ["ä"]="a", ["ë"]="e", ["ï"]="i", ["ö"]="o", ["ü"]="u"}
    local w = u8(word or "", orth, "[%a']"):lower()
    if w == "" then return {} end
    w = rep(w, {"ng", "N", "ch", "CH", "sh", "SH", "th", "TH", "wh", "W", "ph", "F", "j", "J", "c", "K", "q", "K", "x", "KS", "w", "W", "y", "Y", "b", "B", "d", "D", "f", "F", "g", "G", "h", "H", "k", "K", "l", "R", "m", "M", "n", "N", "p", "P", "r", "R", "s", "S", "t", "T", "v", "B", "w", "W", "y", "Y", "z", "Z"})
    w = w:gsub("[^A-Zaeiou]", ""):gsub("([aeiou])%1+", "%1"):gsub("([A-Z])%1+", "%1")
    w = w:gsub("a", "A"):gsub("e", "E"):gsub("i", "I"):gsub("o", "O"):gsub("u", "U")
    return assemble(w, "add100_nakanai")
end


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
    ["Luba-Kasai"]=lub2ToJpn, ["Nuer"]=nus2ToJpn, ["Acholi"]=ach2ToJpn, ["Lango"]=laj2ToJpn, ["Ndonga"]=ndo2ToJpn,

    -- 50 additional independent phonemizers (451-500)
    ["Abaza"]=abzToJpn, ["Adyghe"]=adyToJpn, ["Kabardian"]=kbdToJpn, ["Ingush"]=inhToJpn, ["Lezgian"]=lezToJpn, ["Lak"]=lkiToJpn, ["Dargwa"]=darToJpn, ["Tabasaran"]=tabToJpn, ["Aghul"]=aghToJpn, ["Rutul"]=rutToJpn, ["Tsakhur"]=tkuToJpn, ["Udi"]=udiToJpn, ["Archi"]=arcToJpn, ["Tsez"]=ddoToJpn, ["Andi"]=aniToJpn, ["Akhvakh"]=akvToJpn, ["Tindi"]=tinToJpn, ["Karata"]=krtToJpn, ["Botlikh"]=btlToJpn, ["Godoberi"]=gdoToJpn, ["Bagvalal"]=bgvToJpn, ["Chamalal"]=cjiToJpn, ["Hinuq"]=ginToJpn, ["Khwarshi"]=khwToJpn, ["Bezhta"]=bztToJpn, ["Krio"]=kriToJpn, ["Kusaal"]=kusToJpn, ["Nzema"]=nzeToJpn, ["Ga-Adangbe"]=gaaToJpn, ["Gurenɛ"]=gurToJpn, ["Loma"]=lomToJpn, ["Vai"]=vaiToJpn, ["Susu"]=susToJpn, ["Kissi"]=kisToJpn, ["Kono"]=konToJpn, ["Limba"]=limToJpn, ["Mambila"]=mmbToJpn, ["Jola"]=dyoToJpn, ["Serer"]=srrToJpn, ["Manjak"]=mjaToJpn, ["Balanta"]=bltToJpn, ["Badyara"]=bdjToJpn, ["Noon"]=nooToJpn, ["Safaliba"]=safToJpn, ["Wasa"]=wasToJpn, ["Gonja"]=gonToJpn, ["Konkomba"]=kmbToJpn, ["Bissa"]=bisToJpn, ["Tokelauan"]=tklToJpn, ["Rapa Nui"]=rapToJpn,
    -- 100 additional languages (351-450), using the shared Latin orthography core.
    ["Abenaki"]=function(w) return expansionLatinToJpn(w, "Abenaki") end,
    ["Achuar"]=function(w) return expansionLatinToJpn(w, "Achuar") end,
    ["Aguaruna"]=function(w) return expansionLatinToJpn(w, "Aguaruna") end,
    ["Arawak"]=function(w) return expansionLatinToJpn(w, "Arawak") end,
    ["Ashaninka"]=function(w) return expansionLatinToJpn(w, "Ashaninka") end,
    ["Atikamekw"]=function(w) return expansionLatinToJpn(w, "Atikamekw") end,
    ["Bribri"]=function(w) return expansionLatinToJpn(w, "Bribri") end,
    ["Cabécar"]=function(w) return expansionLatinToJpn(w, "Cabécar") end,
    ["Caddo"]=function(w) return expansionLatinToJpn(w, "Caddo") end,
    ["Cayuga"]=function(w) return expansionLatinToJpn(w, "Cayuga") end,
    ["Chibcha"]=function(w) return expansionLatinToJpn(w, "Chibcha") end,
    ["Chitimacha"]=function(w) return expansionLatinToJpn(w, "Chitimacha") end,
    ["Chontal"]=function(w) return expansionLatinToJpn(w, "Chontal") end,
    ["Cocama"]=function(w) return expansionLatinToJpn(w, "Cocama") end,
    ["Cupeño"]=function(w) return expansionLatinToJpn(w, "Cupeño") end,
    ["Hupa"]=function(w) return expansionLatinToJpn(w, "Hupa") end,
    ["Inga"]=function(w) return expansionLatinToJpn(w, "Inga") end,
    ["Kiliwa"]=function(w) return expansionLatinToJpn(w, "Kiliwa") end,
    ["Kuna"]=function(w) return expansionLatinToJpn(w, "Kuna") end,
    ["Miskito"]=function(w) return expansionLatinToJpn(w, "Miskito") end,
    ["Nawat"]=function(w) return expansionLatinToJpn(w, "Nawat") end,
    ["Pima"]=function(w) return expansionLatinToJpn(w, "Pima") end,
    ["Q'anjob'al"]=function(w) return expansionLatinToJpn(w, "Q'anjob'al") end,
    ["Seri"]=function(w) return expansionLatinToJpn(w, "Seri") end,
    ["Wichí"]=function(w) return expansionLatinToJpn(w, "Wichí") end,
    ["Alemannic"]=function(w) return expansionLatinToJpn(w, "Alemannic") end,
    ["Aranese"]=function(w) return expansionLatinToJpn(w, "Aranese") end,
    ["Bolognese"]=function(w) return expansionLatinToJpn(w, "Bolognese") end,
    ["Campidanese"]=function(w) return expansionLatinToJpn(w, "Campidanese") end,
    ["Dalmatian"]=function(w) return expansionLatinToJpn(w, "Dalmatian") end,
    ["Gallo"]=function(w) return expansionLatinToJpn(w, "Gallo") end,
    ["Gascon"]=function(w) return expansionLatinToJpn(w, "Gascon") end,
    ["Genoese"]=function(w) return expansionLatinToJpn(w, "Genoese") end,
    ["Istro-Romanian"]=function(w) return expansionLatinToJpn(w, "Istro-Romanian") end,
    ["Istriot"]=function(w) return expansionLatinToJpn(w, "Istriot") end,
    ["Judeo-Spanish"]=function(w) return expansionLatinToJpn(w, "Judeo-Spanish") end,
    ["Livvi"]=function(w) return expansionLatinToJpn(w, "Livvi") end,
    ["Mòcheno"]=function(w) return expansionLatinToJpn(w, "Mòcheno") end,
    ["Nones"]=function(w) return expansionLatinToJpn(w, "Nones") end,
    ["Norman"]=function(w) return expansionLatinToJpn(w, "Norman") end,
    ["Old Prussian"]=function(w) return expansionLatinToJpn(w, "Old Prussian") end,
    ["Pite Sami"]=function(w) return expansionLatinToJpn(w, "Pite Sami") end,
    ["Provençal"]=function(w) return expansionLatinToJpn(w, "Provençal") end,
    ["Shtokavian"]=function(w) return expansionLatinToJpn(w, "Shtokavian") end,
    ["Töitschu"]=function(w) return expansionLatinToJpn(w, "Töitschu") end,
    ["Valencian"]=function(w) return expansionLatinToJpn(w, "Valencian") end,
    ["Vallader"]=function(w) return expansionLatinToJpn(w, "Vallader") end,
    ["West Flemish"]=function(w) return expansionLatinToJpn(w, "West Flemish") end,
    ["Zarphatic"]=function(w) return expansionLatinToJpn(w, "Zarphatic") end,
    ["Zimbrish"]=function(w) return expansionLatinToJpn(w, "Zimbrish") end,
    ["Amis"]=function(w) return expansionLatinToJpn(w, "Amis") end,
    ["Atayal"]=function(w) return expansionLatinToJpn(w, "Atayal") end,
    ["Banjarese"]=function(w) return expansionLatinToJpn(w, "Banjarese") end,
    ["Batak"]=function(w) return expansionLatinToJpn(w, "Batak") end,
    ["Bodo"]=function(w) return expansionLatinToJpn(w, "Bodo") end,
    ["Bontoc"]=function(w) return expansionLatinToJpn(w, "Bontoc") end,
    ["Bunun"]=function(w) return expansionLatinToJpn(w, "Bunun") end,
    ["Dungan"]=function(w) return expansionLatinToJpn(w, "Dungan") end,
    ["Gondi"]=function(w) return expansionLatinToJpn(w, "Gondi") end,
    ["Iban"]=function(w) return expansionLatinToJpn(w, "Iban") end,
    ["Ibanag"]=function(w) return expansionLatinToJpn(w, "Ibanag") end,
    ["Jingpho"]=function(w) return expansionLatinToJpn(w, "Jingpho") end,
    ["Katu"]=function(w) return expansionLatinToJpn(w, "Katu") end,
    ["Kinaray-a"]=function(w) return expansionLatinToJpn(w, "Kinaray-a") end,
    ["Lisu"]=function(w) return expansionLatinToJpn(w, "Lisu") end,
    ["Madurese"]=function(w) return expansionLatinToJpn(w, "Madurese") end,
    ["Makassarese"]=function(w) return expansionLatinToJpn(w, "Makassarese") end,
    ["Mentawai"]=function(w) return expansionLatinToJpn(w, "Mentawai") end,
    ["Nias"]=function(w) return expansionLatinToJpn(w, "Nias") end,
    ["Palembang"]=function(w) return expansionLatinToJpn(w, "Palembang") end,
    ["Rejang"]=function(w) return expansionLatinToJpn(w, "Rejang") end,
    ["Rotokas"]=function(w) return expansionLatinToJpn(w, "Rotokas") end,
    ["Sikkimese"]=function(w) return expansionLatinToJpn(w, "Sikkimese") end,
    ["Tagbanwa"]=function(w) return expansionLatinToJpn(w, "Tagbanwa") end,
    ["Yakan"]=function(w) return expansionLatinToJpn(w, "Yakan") end,
    ["Afar"]=function(w) return expansionLatinToJpn(w, "Afar") end,
    ["Anuak"]=function(w) return expansionLatinToJpn(w, "Anuak") end,
    ["Bafia"]=function(w) return expansionLatinToJpn(w, "Bafia") end,
    ["Bassa"]=function(w) return expansionLatinToJpn(w, "Bassa") end,
    ["Beja"]=function(w) return expansionLatinToJpn(w, "Beja") end,
    ["Bete"]=function(w) return expansionLatinToJpn(w, "Bete") end,
    ["Bura"]=function(w) return expansionLatinToJpn(w, "Bura") end,
    ["Chaga"]=function(w) return expansionLatinToJpn(w, "Chaga") end,
    ["Dagbani"]=function(w) return expansionLatinToJpn(w, "Dagbani") end,
    ["Dagaare"]=function(w) return expansionLatinToJpn(w, "Dagaare") end,
    ["Dangme"]=function(w) return expansionLatinToJpn(w, "Dangme") end,
    ["Gurene"]=function(w) return expansionLatinToJpn(w, "Gurene") end,
    ["Idoma"]=function(w) return expansionLatinToJpn(w, "Idoma") end,
    ["Kpelle"]=function(w) return expansionLatinToJpn(w, "Kpelle") end,
    ["Lobi"]=function(w) return expansionLatinToJpn(w, "Lobi") end,
    ["Maasai"]=function(w) return expansionLatinToJpn(w, "Maasai") end,
    ["Mandinka"]=function(w) return expansionLatinToJpn(w, "Mandinka") end,
    ["Mende"]=function(w) return expansionLatinToJpn(w, "Mende") end,
    ["Mossi"]=function(w) return expansionLatinToJpn(w, "Mossi") end,
    ["Nobiin"]=function(w) return expansionLatinToJpn(w, "Nobiin") end,
    ["Nupe"]=function(w) return expansionLatinToJpn(w, "Nupe") end,
    ["Senufo"]=function(w) return expansionLatinToJpn(w, "Senufo") end,
    ["Temne"]=function(w) return expansionLatinToJpn(w, "Temne") end,
    ["Zarma"]=function(w) return expansionLatinToJpn(w, "Zarma") end,
    ["Zaghawa"]=function(w) return expansionLatinToJpn(w, "Zaghawa") end,

    ["Achumawi"]=function(w) return expansionLatinToJpn(w, "Achumawi") end,
    ["Adang"]=function(w) return expansionLatinToJpn(w, "Adang") end,
    ["Ahtna"]=function(w) return expansionLatinToJpn(w, "Ahtna") end,
    ["Aja"]=function(w) return expansionLatinToJpn(w, "Aja") end,
    ["Aklanon"]=function(w) return expansionLatinToJpn(w, "Aklanon") end,
    ["Anyin"]=function(w) return expansionLatinToJpn(w, "Anyin") end,
    ["Arbëresh"]=function(w) return expansionLatinToJpn(w, "Arbëresh") end,
    ["Arikara"]=function(w) return expansionLatinToJpn(w, "Arikara") end,
    ["Atakapa"]=function(w) return expansionLatinToJpn(w, "Atakapa") end,
    ["Babuza"]=function(w) return expansionLatinToJpn(w, "Babuza") end,
    ["Bafut"]=function(w) return expansionLatinToJpn(w, "Bafut") end,
    ["Burgenland Croatian"]=function(w) return expansionLatinToJpn(w, "Burgenland Croatian") end,
    ["Cahuilla"]=function(w) return expansionLatinToJpn(w, "Cahuilla") end,
    ["Chimariko"]=function(w) return expansionLatinToJpn(w, "Chimariko") end,
    ["Cocopa"]=function(w) return expansionLatinToJpn(w, "Cocopa") end,
    ["Dusun"]=function(w) return expansionLatinToJpn(w, "Dusun") end,
    ["Fante"]=function(w) return expansionLatinToJpn(w, "Fante") end,
    ["Ga"]=function(w) return expansionLatinToJpn(w, "Ga") end,
    ["Gheg Albanian"]=function(w) return expansionLatinToJpn(w, "Gheg Albanian") end,
    ["Hani"]=function(w) return expansionLatinToJpn(w, "Hani") end,
    ["Ingrian"]=function(w) return expansionLatinToJpn(w, "Ingrian") end,
    ["Kabiye"]=function(w) return expansionLatinToJpn(w, "Kabiye") end,
    ["Kankanaey"]=function(w) return expansionLatinToJpn(w, "Kankanaey") end,
    ["Karuk"]=function(w) return expansionLatinToJpn(w, "Karuk") end,
    ["Klamath-Modoc"]=function(w) return expansionLatinToJpn(w, "Klamath-Modoc") end,
    ["Kven"]=function(w) return expansionLatinToJpn(w, "Kven") end,
    ["Lahu"]=function(w) return expansionLatinToJpn(w, "Lahu") end,
    ["Lozi"]=function(w) return expansionLatinToJpn(w, "Lozi") end,
    ["Manobo"]=function(w) return expansionLatinToJpn(w, "Manobo") end,
    ["Maranao"]=function(w) return expansionLatinToJpn(w, "Maranao") end,
    ["Mbundu"]=function(w) return expansionLatinToJpn(w, "Mbundu") end,
    ["Megleno-Romanian"]=function(w) return expansionLatinToJpn(w, "Megleno-Romanian") end,
    ["Mohave"]=function(w) return expansionLatinToJpn(w, "Mohave") end,
    ["Paiwan"]=function(w) return expansionLatinToJpn(w, "Paiwan") end,
    ["Pannonian Rusyn"]=function(w) return expansionLatinToJpn(w, "Pannonian Rusyn") end,
    ["Quechan"]=function(w) return expansionLatinToJpn(w, "Quechan") end,
    ["Rukai"]=function(w) return expansionLatinToJpn(w, "Rukai") end,
    ["Sandawe"]=function(w) return expansionLatinToJpn(w, "Sandawe") end,
    ["Saterfriesisch"]=function(w) return expansionLatinToJpn(w, "Saterfriesisch") end,
    ["Silesian German"]=function(w) return expansionLatinToJpn(w, "Silesian German") end,
    ["Sukuma"]=function(w) return expansionLatinToJpn(w, "Sukuma") end,
    ["Tausug"]=function(w) return expansionLatinToJpn(w, "Tausug") end,
    ["Teso"]=function(w) return expansionLatinToJpn(w, "Teso") end,
    ["Tosk Albanian"]=function(w) return expansionLatinToJpn(w, "Tosk Albanian") end,
    ["Veps"]=function(w) return expansionLatinToJpn(w, "Veps") end,
    ["Võro"]=function(w) return expansionLatinToJpn(w, "Võro") end,
    ["Wappo"]=function(w) return expansionLatinToJpn(w, "Wappo") end,
    ["Yami"]=function(w) return expansionLatinToJpn(w, "Yami") end,
    ["Yavapai"]=function(w) return expansionLatinToJpn(w, "Yavapai") end,
    ["Zande"]=function(w) return expansionLatinToJpn(w, "Zande") end,
    -- 50 more independent phonemizers (501-550)
    ["Awadhi"]=lang_awa_ToJpn,
    ["Bagri"]=lang_bg_ToJpn,
    ["Bajjika"]=lang_bjj_ToJpn,
    ["Bundeli"]=lang_bns_ToJpn,
    ["Chhattisgarhi"]=lang_hne_ToJpn,
    ["Garhwali"]=lang_gbm_ToJpn,
    ["Haryanvi"]=lang_bgc_ToJpn,
    ["Kangri"]=lang_xnr_ToJpn,
    ["Kumaoni"]=lang_kfy_ToJpn,
    ["Magahi"]=lang_mag_ToJpn,
    ["Marwari"]=lang_mwr_ToJpn,
    ["Mewari"]=lang_mtr_ToJpn,
    ["Rajasthani"]=lang_raj_ToJpn,
    ["Saraiki"]=lang_skr_ToJpn,
    ["Saurashtra"]=lang_saz_ToJpn,
    ["Apatani"]=lang_apt_ToJpn,
    ["Ao"]=lang_njo_ToJpn,
    ["Angami"]=lang_njm_ToJpn,
    ["Lepcha"]=lang_lep_ToJpn,
    ["Limbu"]=lang_lif_ToJpn,
    ["Sherpa"]=lang_xsr_ToJpn,
    ["Tamang"]=lang_taj_ToJpn,
    ["Tharu"]=lang_thl_ToJpn,
    ["Khowar"]=lang_khw2_ToJpn,
    ["Shina"]=lang_scl_ToJpn,
    ["Pohnpeian"]=lang_pon_ToJpn,
    ["Kosraean"]=lang_kos_ToJpn,
    ["Yapese"]=lang_yap_ToJpn,
    ["Nauruan"]=lang_nau_ToJpn,
    ["Mokilese"]=lang_mkj_ToJpn,
    ["Pingelapese"]=lang_pif_ToJpn,
    ["Woleaian"]=lang_woe_ToJpn,
    ["Ulithian"]=lang_uli_ToJpn,
    ["Tumbuka"]=lang_tum_ToJpn,
    ["Yao"]=lang_yao_ToJpn,
    ["Sena"]=lang_seh_ToJpn,
    ["Lomwe"]=lang_ngl_ToJpn,
    ["Makonde"]=lang_kde_ToJpn,
    ["Ndau"]=lang_ndc_ToJpn,
    ["Nyungwe"]=lang_nyu_ToJpn,
    ["Chuwabu"]=lang_chw_ToJpn,
    ["Zuni"]=lang_zun_ToJpn,
    ["Keres"]=lang_ker_ToJpn,
    ["Tewa"]=lang_tew_ToJpn,
    ["Wampanoag"]=lang_wam_ToJpn,
    ["Chinook Jargon"]=lang_chn_ToJpn,
    ["Yurok"]=lang_yur_ToJpn,
    ["Washo"]=lang_was2_ToJpn,
    ["Halkomelem"]=lang_hur_ToJpn,
    ["Nuu-chah-nulth"]=lang_nuk_ToJpn,

    ["Awa Pit"]=add100_awa_pit,
    ["Barí"]=add100_bari,
    ["Chiquitano"]=add100_chiquitano,
    ["Guambiano"]=add100_guambiano,
    ["Mapoyo"]=add100_mapoyo,
    ["Panare"]=add100_panare,
    ["Pemon"]=add100_pemon,
    ["Piapoco"]=add100_piapoco,
    ["Puinave"]=add100_puinave,
    ["Siona"]=add100_siona,
    ["Tucano"]=add100_tucano,
    ["Warao"]=add100_warao,
    ["Wayuu"]=add100_wayuu,
    ["Xavante"]=add100_xavante,
    ["Xerente"]=add100_xerente,
    ["Yagua"]=add100_yagua,
    ["Yanomami"]=add100_yanomami,
    ["Yanesha"]=add100_yanesha,
    ["Yine"]=add100_yine,
    ["Shuar"]=add100_shuar,
    ["Arvanitika"]=add100_arvanitika,
    ["Bats"]=add100_bats,
    ["Dalecarlian"]=add100_dalecarlian,
    ["Fala"]=add100_fala,
    ["Gorani"]=add100_gorani,
    ["Kildin Sami"]=add100_kildin_sami,
    ["Lule Sami"]=add100_lule_sami,
    ["Meänkieli"]=add100_meankieli,
    ["Northern Frisian"]=add100_northern_frisian,
    ["Laz"]=add100_laz,
    ["Balti"]=add100_balti,
    ["Burushaski"]=add100_burushaski,
    ["Gojri"]=add100_gojri,
    ["Karbi"]=add100_karbi,
    ["Kinnauri"]=add100_kinnauri,
    ["Ladakhi"]=add100_ladakhi,
    ["Mandeali"]=add100_mandeali,
    ["Pnar"]=add100_pnar,
    ["Rangpuri"]=add100_rangpuri,
    ["Rengma"]=add100_rengma,
    ["Sema"]=add100_sema,
    ["Tangkhul"]=add100_tangkhul,
    ["Toto"]=add100_toto,
    ["Wancho"]=add100_wancho,
    ["Zeme"]=add100_zeme,
    ["Chittagonian"]=add100_chittagonian,
    ["Sylheti"]=add100_sylheti,
    ["Rohingya"]=add100_rohingya,
    ["Mru"]=add100_mru,
    ["Chakma"]=add100_chakma,
    ["Marma"]=add100_marma,
    ["Rakhine"]=add100_rakhine,
    ["Palaung"]=add100_palaung,
    ["Wa"]=add100_wa,
    ["Boro"]=add100_boro,
    ["Bhili"]=add100_bhili,
    ["Korku"]=add100_korku,
    ["Koya"]=add100_koya,
    ["Kui"]=add100_kui,
    ["Kuvi"]=add100_kuvi,
    ["Kolami"]=add100_kolami,
    ["Parji"]=add100_parji,
    ["Kurukh"]=add100_kurukh,
    ["Malto"]=add100_malto,
    ["Badaga"]=add100_badaga,
    ["Toda"]=add100_toda,
    ["Irula"]=add100_irula,
    ["Paniya"]=add100_paniya,
    ["Kodava"]=add100_kodava,
    ["Mundari"]=add100_mundari,
    ["Ho"]=add100_ho,
    ["Kharia"]=add100_kharia,
    ["Bubi"]=add100_bubi,
    ["Gamo"]=add100_gamo,
    ["Gedeo"]=add100_gedeo,
    ["Hadiyya"]=add100_hadiyya,
    ["Haya"]=add100_haya,
    ["Iraqw"]=add100_iraqw,
    ["Kipsigis"]=add100_kipsigis,
    ["Luba-Katanga"]=add100_luba_katanga,
    ["Maba"]=add100_maba,
    ["Nandi"]=add100_nandi,
    ["Nyamwezi"]=add100_nyamwezi,
    ["Rendille"]=add100_rendille,
    ["Arosi"]=add100_arosi,
    ["Drehu"]=add100_drehu,
    ["Kapingamarangi"]=add100_kapingamarangi,
    ["Mangareva"]=add100_mangareva,
    ["Nukuoro"]=add100_nukuoro,
    ["Rennellese"]=add100_rennellese,
    ["Tuvaluan"]=add100_tuvaluan,
    ["West Futuna"]=add100_west_futuna,
    ["Niuafo’ou"]=add100_niuafoou,
    ["Pileni"]=add100_pileni,
    ["Tikopia"]=add100_tikopia,
    ["Sikaiana"]=add100_sikaiana,
    ["Anuta"]=add100_anuta,
    ["Takuu"]=add100_takuu,
    ["Vaeakau-Taumako"]=add100_vaeakau_taumako,
    ["Nakanai"]=add100_nakanai,
    -- 300 additional language selectors (701-1000).
    ["Yuracaré"]=function(w) return expansionLatinToJpn(w, "Yuracaré") end,
    ["Amahuaca"]=function(w) return expansionLatinToJpn(w, "Amahuaca") end,
    ["Andoque"]=function(w) return expansionLatinToJpn(w, "Andoque") end,
    ["Apinayé"]=function(w) return expansionLatinToJpn(w, "Apinayé") end,
    ["Arhuaco"]=function(w) return expansionLatinToJpn(w, "Arhuaco") end,
    ["Awa-Cuaiquer"]=function(w) return expansionLatinToJpn(w, "Awa-Cuaiquer") end,
    ["Bora"]=function(w) return expansionLatinToJpn(w, "Bora") end,
    ["Cacua"]=function(w) return expansionLatinToJpn(w, "Cacua") end,
    ["Carib"]=function(w) return expansionLatinToJpn(w, "Carib") end,
    ["Chamicuro"]=function(w) return expansionLatinToJpn(w, "Chamicuro") end,
    ["Cholón"]=function(w) return expansionLatinToJpn(w, "Cholón") end,
    ["Movima"]=function(w) return expansionLatinToJpn(w, "Movima") end,
    ["Cofán"]=function(w) return expansionLatinToJpn(w, "Cofán") end,
    ["Coreguaje"]=function(w) return expansionLatinToJpn(w, "Coreguaje") end,
    ["Desano"]=function(w) return expansionLatinToJpn(w, "Desano") end,
    ["Emberá"]=function(w) return expansionLatinToJpn(w, "Emberá") end,
    ["Guahibo"]=function(w) return expansionLatinToJpn(w, "Guahibo") end,
    ["Hixkaryana"]=function(w) return expansionLatinToJpn(w, "Hixkaryana") end,
    ["Huitoto"]=function(w) return expansionLatinToJpn(w, "Huitoto") end,
    ["Ikpeng"]=function(w) return expansionLatinToJpn(w, "Ikpeng") end,
    ["Iquito"]=function(w) return expansionLatinToJpn(w, "Iquito") end,
    ["Jaqaru"]=function(w) return expansionLatinToJpn(w, "Jaqaru") end,
    ["Kawésqar"]=function(w) return expansionLatinToJpn(w, "Kawésqar") end,
    ["Kichwa"]=function(w) return expansionLatinToJpn(w, "Kichwa") end,
    ["Kokama-Kokamilla"]=function(w) return expansionLatinToJpn(w, "Kokama-Kokamilla") end,
    ["Kulina"]=function(w) return expansionLatinToJpn(w, "Kulina") end,
    ["Leko"]=function(w) return expansionLatinToJpn(w, "Leko") end,
    ["Machiguenga"]=function(w) return expansionLatinToJpn(w, "Machiguenga") end,
    ["Matsés"]=function(w) return expansionLatinToJpn(w, "Matsés") end,
    ["Munduruku"]=function(w) return expansionLatinToJpn(w, "Munduruku") end,
    ["Murui"]=function(w) return expansionLatinToJpn(w, "Murui") end,
    ["Nambikwara"]=function(w) return expansionLatinToJpn(w, "Nambikwara") end,
    ["Nomatsigenga"]=function(w) return expansionLatinToJpn(w, "Nomatsigenga") end,
    ["Omagua"]=function(w) return expansionLatinToJpn(w, "Omagua") end,
    ["Páez"]=function(w) return expansionLatinToJpn(w, "Páez") end,
    ["Palenquero"]=function(w) return expansionLatinToJpn(w, "Palenquero") end,
    ["Pankararu"]=function(w) return expansionLatinToJpn(w, "Pankararu") end,
    ["Piro"]=function(w) return expansionLatinToJpn(w, "Piro") end,
    ["Qawasqar"]=function(w) return expansionLatinToJpn(w, "Qawasqar") end,
    ["Resígaro"]=function(w) return expansionLatinToJpn(w, "Resígaro") end,
    ["Shipibo-Konibo"]=function(w) return expansionLatinToJpn(w, "Shipibo-Konibo") end,
    ["Tacana"]=function(w) return expansionLatinToJpn(w, "Tacana") end,
    ["Tariana"]=function(w) return expansionLatinToJpn(w, "Tariana") end,
    ["Ticuna"]=function(w) return expansionLatinToJpn(w, "Ticuna") end,
    ["Trumai"]=function(w) return expansionLatinToJpn(w, "Trumai") end,
    ["Urarina"]=function(w) return expansionLatinToJpn(w, "Urarina") end,
    ["Yaminawa"]=function(w) return expansionLatinToJpn(w, "Yaminawa") end,
    ["Yukpa"]=function(w) return expansionLatinToJpn(w, "Yukpa") end,
    ["Záparo"]=function(w) return expansionLatinToJpn(w, "Záparo") end,
    ["Chinook"]=function(w) return expansionLatinToJpn(w, "Chinook") end,
    ["Alemannic Walser"]=function(w) return expansionLatinToJpn(w, "Alemannic Walser") end,
    ["Alsatian"]=function(w) return expansionLatinToJpn(w, "Alsatian") end,
    ["Angloromani"]=function(w) return expansionLatinToJpn(w, "Angloromani") end,
    ["Arbëreshë"]=function(w) return expansionLatinToJpn(w, "Arbëreshë") end,
    ["Arvanitic"]=function(w) return expansionLatinToJpn(w, "Arvanitic") end,
    ["Astur-Leonese"]=function(w) return expansionLatinToJpn(w, "Astur-Leonese") end,
    ["Balkan Romani"]=function(w) return expansionLatinToJpn(w, "Balkan Romani") end,
    ["Bergamasque"]=function(w) return expansionLatinToJpn(w, "Bergamasque") end,
    ["Berrichon"]=function(w) return expansionLatinToJpn(w, "Berrichon") end,
    ["Bourguignon"]=function(w) return expansionLatinToJpn(w, "Bourguignon") end,
    ["Brescian"]=function(w) return expansionLatinToJpn(w, "Brescian") end,
    ["Campidanian Sardinian"]=function(w) return expansionLatinToJpn(w, "Campidanian Sardinian") end,
    ["Carpathian Rusyn"]=function(w) return expansionLatinToJpn(w, "Carpathian Rusyn") end,
    ["Cimbrian"]=function(w) return expansionLatinToJpn(w, "Cimbrian") end,
    ["Cisalpine"]=function(w) return expansionLatinToJpn(w, "Cisalpine") end,
    ["Dalecarlian Swedish"]=function(w) return expansionLatinToJpn(w, "Dalecarlian Swedish") end,
    ["Emilian"]=function(w) return expansionLatinToJpn(w, "Emilian") end,
    ["Faetar"]=function(w) return expansionLatinToJpn(w, "Faetar") end,
    ["Flemish"]=function(w) return expansionLatinToJpn(w, "Flemish") end,
    ["Franco-Provençal"]=function(w) return expansionLatinToJpn(w, "Franco-Provençal") end,
    ["Franco-Canadian French"]=function(w) return expansionLatinToJpn(w, "Franco-Canadian French") end,
    ["Gallo-Italic"]=function(w) return expansionLatinToJpn(w, "Gallo-Italic") end,
    ["Gallo-Romance"]=function(w) return expansionLatinToJpn(w, "Gallo-Romance") end,
    ["Gardiol"]=function(w) return expansionLatinToJpn(w, "Gardiol") end,
    ["Griko"]=function(w) return expansionLatinToJpn(w, "Griko") end,
    ["Jèrriais"]=function(w) return expansionLatinToJpn(w, "Jèrriais") end,
    ["Judeo-Italian"]=function(w) return expansionLatinToJpn(w, "Judeo-Italian") end,
    ["Jutish"]=function(w) return expansionLatinToJpn(w, "Jutish") end,
    ["Kashubian Slovincian"]=function(w) return expansionLatinToJpn(w, "Kashubian Slovincian") end,
    ["Languedocien"]=function(w) return expansionLatinToJpn(w, "Languedocien") end,
    ["Ligurian Genoese"]=function(w) return expansionLatinToJpn(w, "Ligurian Genoese") end,
    ["Lombard Western"]=function(w) return expansionLatinToJpn(w, "Lombard Western") end,
    ["Lorrain"]=function(w) return expansionLatinToJpn(w, "Lorrain") end,
    ["Lusatian"]=function(w) return expansionLatinToJpn(w, "Lusatian") end,
    ["Mòcheno Fersentaler"]=function(w) return expansionLatinToJpn(w, "Mòcheno Fersentaler") end,
    ["Moldovan"]=function(w) return expansionLatinToJpn(w, "Moldovan") end,
    ["Monegasque"]=function(w) return expansionLatinToJpn(w, "Monegasque") end,
    ["Moselle Franconian"]=function(w) return expansionLatinToJpn(w, "Moselle Franconian") end,
    ["Neapolitan-Calabrian"]=function(w) return expansionLatinToJpn(w, "Neapolitan-Calabrian") end,
    ["Norman French"]=function(w) return expansionLatinToJpn(w, "Norman French") end,
    ["Old Church Slavonic"]=function(w) return expansionLatinToJpn(w, "Old Church Slavonic") end,
    ["Old English"]=function(w) return expansionLatinToJpn(w, "Old English") end,
    ["Old Norse"]=function(w) return expansionLatinToJpn(w, "Old Norse") end,
    ["Picard Walloon"]=function(w) return expansionLatinToJpn(w, "Picard Walloon") end,
    ["Poitou-Saintongeais"]=function(w) return expansionLatinToJpn(w, "Poitou-Saintongeais") end,
    ["Ponthieu"]=function(w) return expansionLatinToJpn(w, "Ponthieu") end,
    ["Sassarese"]=function(w) return expansionLatinToJpn(w, "Sassarese") end,
    ["Saterlandic"]=function(w) return expansionLatinToJpn(w, "Saterlandic") end,
    ["Shetlandic"]=function(w) return expansionLatinToJpn(w, "Shetlandic") end,
    ["South Estonian"]=function(w) return expansionLatinToJpn(w, "South Estonian") end,
    ["Southern Sami"]=function(w) return expansionLatinToJpn(w, "Southern Sami") end,
    ["Tarantino"]=function(w) return expansionLatinToJpn(w, "Tarantino") end,
    ["Tornedalen Finnish"]=function(w) return expansionLatinToJpn(w, "Tornedalen Finnish") end,
    ["Trentino"]=function(w) return expansionLatinToJpn(w, "Trentino") end,
    ["Valdôtain"]=function(w) return expansionLatinToJpn(w, "Valdôtain") end,
    ["West Frisian Hindeloopen"]=function(w) return expansionLatinToJpn(w, "West Frisian Hindeloopen") end,
    ["Yola"]=function(w) return expansionLatinToJpn(w, "Yola") end,
    ["Zazaki Northern"]=function(w) return expansionLatinToJpn(w, "Zazaki Northern") end,
    ["Zazaki Southern"]=function(w) return expansionLatinToJpn(w, "Zazaki Southern") end,
    ["Zarphatic Judeo-French"]=function(w) return expansionLatinToJpn(w, "Zarphatic Judeo-French") end,
    ["Zemgalian"]=function(w) return expansionLatinToJpn(w, "Zemgalian") end,
    ["Aari"]=function(w) return expansionLatinToJpn(w, "Aari") end,
    ["Abui"]=function(w) return expansionLatinToJpn(w, "Abui") end,
    ["Achang"]=function(w) return expansionLatinToJpn(w, "Achang") end,
    ["Adi"]=function(w) return expansionLatinToJpn(w, "Adi") end,
    ["Aghwan"]=function(w) return expansionLatinToJpn(w, "Aghwan") end,
    ["Aklanon Inabaknon"]=function(w) return expansionLatinToJpn(w, "Aklanon Inabaknon") end,
    ["Alutor"]=function(w) return expansionLatinToJpn(w, "Alutor") end,
    ["Amdo Tibetan"]=function(w) return expansionLatinToJpn(w, "Amdo Tibetan") end,
    ["Anong"]=function(w) return expansionLatinToJpn(w, "Anong") end,
    ["Arakanese"]=function(w) return expansionLatinToJpn(w, "Arakanese") end,
    ["Armenian Hamshen"]=function(w) return expansionLatinToJpn(w, "Armenian Hamshen") end,
    ["Assamese Goalpariya"]=function(w) return expansionLatinToJpn(w, "Assamese Goalpariya") end,
    ["Atong"]=function(w) return expansionLatinToJpn(w, "Atong") end,
    ["Bai"]=function(w) return expansionLatinToJpn(w, "Bai") end,
    ["Balti Shina"]=function(w) return expansionLatinToJpn(w, "Balti Shina") end,
    ["Banggai"]=function(w) return expansionLatinToJpn(w, "Banggai") end,
    ["Banjarese Hulu"]=function(w) return expansionLatinToJpn(w, "Banjarese Hulu") end,
    ["Bargam"]=function(w) return expansionLatinToJpn(w, "Bargam") end,
    ["Bashkir Mishar"]=function(w) return expansionLatinToJpn(w, "Bashkir Mishar") end,
    ["Batsbi"]=function(w) return expansionLatinToJpn(w, "Batsbi") end,
    ["Bawm"]=function(w) return expansionLatinToJpn(w, "Bawm") end,
    ["Bena"]=function(w) return expansionLatinToJpn(w, "Bena") end,
    ["Bhadrawahi"]=function(w) return expansionLatinToJpn(w, "Bhadrawahi") end,
    ["Bhatri"]=function(w) return expansionLatinToJpn(w, "Bhatri") end,
    ["Bikol Central"]=function(w) return expansionLatinToJpn(w, "Bikol Central") end,
    ["Bima"]=function(w) return expansionLatinToJpn(w, "Bima") end,
    ["Bishnupriya Manipuri"]=function(w) return expansionLatinToJpn(w, "Bishnupriya Manipuri") end,
    ["Bodo Parja"]=function(w) return expansionLatinToJpn(w, "Bodo Parja") end,
    ["Brahui Sarawani"]=function(w) return expansionLatinToJpn(w, "Brahui Sarawani") end,
    ["Brokpa"]=function(w) return expansionLatinToJpn(w, "Brokpa") end,
    ["Bunak"]=function(w) return expansionLatinToJpn(w, "Bunak") end,
    ["Burmese Tavoyan"]=function(w) return expansionLatinToJpn(w, "Burmese Tavoyan") end,
    ["Burushaski Hunza"]=function(w) return expansionLatinToJpn(w, "Burushaski Hunza") end,
    ["Cao Lan"]=function(w) return expansionLatinToJpn(w, "Cao Lan") end,
    ["Chak"]=function(w) return expansionLatinToJpn(w, "Chak") end,
    ["Chambeali"]=function(w) return expansionLatinToJpn(w, "Chambeali") end,
    ["Chantyal"]=function(w) return expansionLatinToJpn(w, "Chantyal") end,
    ["Chavchuven"]=function(w) return expansionLatinToJpn(w, "Chavchuven") end,
    ["Chepang"]=function(w) return expansionLatinToJpn(w, "Chepang") end,
    ["Chin Falam"]=function(w) return expansionLatinToJpn(w, "Chin Falam") end,
    ["Chin Hakha"]=function(w) return expansionLatinToJpn(w, "Chin Hakha") end,
    ["Chin Mizo"]=function(w) return expansionLatinToJpn(w, "Chin Mizo") end,
    ["Chin Tedim"]=function(w) return expansionLatinToJpn(w, "Chin Tedim") end,
    ["Chiru"]=function(w) return expansionLatinToJpn(w, "Chiru") end,
    ["Chokri"]=function(w) return expansionLatinToJpn(w, "Chokri") end,
    ["Chothe"]=function(w) return expansionLatinToJpn(w, "Chothe") end,
    ["Churahi"]=function(w) return expansionLatinToJpn(w, "Churahi") end,
    ["Dafla"]=function(w) return expansionLatinToJpn(w, "Dafla") end,
    ["Daga"]=function(w) return expansionLatinToJpn(w, "Daga") end,
    ["Daju"]=function(w) return expansionLatinToJpn(w, "Daju") end,
    ["Darai"]=function(w) return expansionLatinToJpn(w, "Darai") end,
    ["Darma"]=function(w) return expansionLatinToJpn(w, "Darma") end,
    ["Deori"]=function(w) return expansionLatinToJpn(w, "Deori") end,
    ["Dhimal"]=function(w) return expansionLatinToJpn(w, "Dhimal") end,
    ["Dimasa"]=function(w) return expansionLatinToJpn(w, "Dimasa") end,
    ["Dirang Monpa"]=function(w) return expansionLatinToJpn(w, "Dirang Monpa") end,
    ["Dulong"]=function(w) return expansionLatinToJpn(w, "Dulong") end,
    ["Eastern Tamang"]=function(w) return expansionLatinToJpn(w, "Eastern Tamang") end,
    ["Eastern Kayah"]=function(w) return expansionLatinToJpn(w, "Eastern Kayah") end,
    ["Ersu"]=function(w) return expansionLatinToJpn(w, "Ersu") end,
    ["Galo"]=function(w) return expansionLatinToJpn(w, "Galo") end,
    ["Gangte"]=function(w) return expansionLatinToJpn(w, "Gangte") end,
    ["Garo A·we"]=function(w) return expansionLatinToJpn(w, "Garo A·we") end,
    ["Gurung"]=function(w) return expansionLatinToJpn(w, "Gurung") end,
    ["Hajong"]=function(w) return expansionLatinToJpn(w, "Hajong") end,
    ["Halbi"]=function(w) return expansionLatinToJpn(w, "Halbi") end,
    ["Hani Bisu"]=function(w) return expansionLatinToJpn(w, "Hani Bisu") end,
    ["Harauti"]=function(w) return expansionLatinToJpn(w, "Harauti") end,
    ["Hmar"]=function(w) return expansionLatinToJpn(w, "Hmar") end,
    ["Hrangkhol"]=function(w) return expansionLatinToJpn(w, "Hrangkhol") end,
    ["Idu Mishmi"]=function(w) return expansionLatinToJpn(w, "Idu Mishmi") end,
    ["Jirel"]=function(w) return expansionLatinToJpn(w, "Jirel") end,
    ["Juang"]=function(w) return expansionLatinToJpn(w, "Juang") end,
    ["Kachari"]=function(w) return expansionLatinToJpn(w, "Kachari") end,
    ["Kachin Jinghpaw"]=function(w) return expansionLatinToJpn(w, "Kachin Jinghpaw") end,
    ["Kagate"]=function(w) return expansionLatinToJpn(w, "Kagate") end,
    ["Kalasha"]=function(w) return expansionLatinToJpn(w, "Kalasha") end,
    ["Kamang"]=function(w) return expansionLatinToJpn(w, "Kamang") end,
    ["Kani"]=function(w) return expansionLatinToJpn(w, "Kani") end,
    ["Karbi Amri"]=function(w) return expansionLatinToJpn(w, "Karbi Amri") end,
    ["Abidji"]=function(w) return expansionLatinToJpn(w, "Abidji") end,
    ["Afade"]=function(w) return expansionLatinToJpn(w, "Afade") end,
    ["Aghem"]=function(w) return expansionLatinToJpn(w, "Aghem") end,
    ["Aja-Gbe"]=function(w) return expansionLatinToJpn(w, "Aja-Gbe") end,
    ["Alaba"]=function(w) return expansionLatinToJpn(w, "Alaba") end,
    ["Alur"]=function(w) return expansionLatinToJpn(w, "Alur") end,
    ["Amba"]=function(w) return expansionLatinToJpn(w, "Amba") end,
    ["Anii"]=function(w) return expansionLatinToJpn(w, "Anii") end,
    ["Arbore"]=function(w) return expansionLatinToJpn(w, "Arbore") end,
    ["Asa"]=function(w) return expansionLatinToJpn(w, "Asa") end,
    ["Baka"]=function(w) return expansionLatinToJpn(w, "Baka") end,
    ["Bakossi"]=function(w) return expansionLatinToJpn(w, "Bakossi") end,
    ["Bamileke"]=function(w) return expansionLatinToJpn(w, "Bamileke") end,
    ["Banda"]=function(w) return expansionLatinToJpn(w, "Banda") end,
    ["Bangi"]=function(w) return expansionLatinToJpn(w, "Bangi") end,
    ["Banyun"]=function(w) return expansionLatinToJpn(w, "Banyun") end,
    ["Bariba"]=function(w) return expansionLatinToJpn(w, "Bariba") end,
    ["Bassa Vah"]=function(w) return expansionLatinToJpn(w, "Bassa Vah") end,
    ["Bafaw-Balong"]=function(w) return expansionLatinToJpn(w, "Bafaw-Balong") end,
    ["Babanki"]=function(w) return expansionLatinToJpn(w, "Babanki") end,
    ["Bakweri"]=function(w) return expansionLatinToJpn(w, "Bakweri") end,
    ["Bandi"]=function(w) return expansionLatinToJpn(w, "Bandi") end,
    ["Bété Gagnoa"]=function(w) return expansionLatinToJpn(w, "Bété Gagnoa") end,
    ["Biafada"]=function(w) return expansionLatinToJpn(w, "Biafada") end,
    ["Bilen"]=function(w) return expansionLatinToJpn(w, "Bilen") end,
    ["Birwa"]=function(w) return expansionLatinToJpn(w, "Birwa") end,
    ["Bisa"]=function(w) return expansionLatinToJpn(w, "Bisa") end,
    ["Boko"]=function(w) return expansionLatinToJpn(w, "Boko") end,
    ["Boma"]=function(w) return expansionLatinToJpn(w, "Boma") end,
    ["Bomwali"]=function(w) return expansionLatinToJpn(w, "Bomwali") end,
    ["Bondei"]=function(w) return expansionLatinToJpn(w, "Bondei") end,
    ["Bongo"]=function(w) return expansionLatinToJpn(w, "Bongo") end,
    ["Bube"]=function(w) return expansionLatinToJpn(w, "Bube") end,
    ["Buduma"]=function(w) return expansionLatinToJpn(w, "Buduma") end,
    ["Bulu"]=function(w) return expansionLatinToJpn(w, "Bulu") end,
    ["Chaha"]=function(w) return expansionLatinToJpn(w, "Chaha") end,
    ["Daba"]=function(w) return expansionLatinToJpn(w, "Daba") end,
    ["Dahalo"]=function(w) return expansionLatinToJpn(w, "Dahalo") end,
    ["Daju Darfur"]=function(w) return expansionLatinToJpn(w, "Daju Darfur") end,
    ["Dazaga"]=function(w) return expansionLatinToJpn(w, "Dazaga") end,
    ["Dendi"]=function(w) return expansionLatinToJpn(w, "Dendi") end,
    ["Didinga"]=function(w) return expansionLatinToJpn(w, "Didinga") end,
    ["Dizi"]=function(w) return expansionLatinToJpn(w, "Dizi") end,
    ["Doyayo"]=function(w) return expansionLatinToJpn(w, "Doyayo") end,
    ["Dugun"]=function(w) return expansionLatinToJpn(w, "Dugun") end,
    ["Ega"]=function(w) return expansionLatinToJpn(w, "Ega") end,
    ["Ejagham"]=function(w) return expansionLatinToJpn(w, "Ejagham") end,
    ["Ekajuk"]=function(w) return expansionLatinToJpn(w, "Ekajuk") end,
    ["Ekpeye"]=function(w) return expansionLatinToJpn(w, "Ekpeye") end,
    ["Engenni"]=function(w) return expansionLatinToJpn(w, "Engenni") end,
    ["Enwan"]=function(w) return expansionLatinToJpn(w, "Enwan") end,
    ["Esan"]=function(w) return expansionLatinToJpn(w, "Esan") end,
    ["Ewondo"]=function(w) return expansionLatinToJpn(w, "Ewondo") end,
    ["Fali"]=function(w) return expansionLatinToJpn(w, "Fali") end,
    ["Fang"]=function(w) return expansionLatinToJpn(w, "Fang") end,
    ["Fipa"]=function(w) return expansionLatinToJpn(w, "Fipa") end,
    ["Gbagyi"]=function(w) return expansionLatinToJpn(w, "Gbagyi") end,
    ["Gbaya"]=function(w) return expansionLatinToJpn(w, "Gbaya") end,
    ["Gikyode"]=function(w) return expansionLatinToJpn(w, "Gikyode") end,
    ["Gola"]=function(w) return expansionLatinToJpn(w, "Gola") end,
    ["Gude"]=function(w) return expansionLatinToJpn(w, "Gude") end,
    ["Gumuz"]=function(w) return expansionLatinToJpn(w, "Gumuz") end,
    ["Gurma"]=function(w) return expansionLatinToJpn(w, "Gurma") end,
    ["Gusii"]=function(w) return expansionLatinToJpn(w, "Gusii") end,
    ["Gwere"]=function(w) return expansionLatinToJpn(w, "Gwere") end,
    ["Hamar"]=function(w) return expansionLatinToJpn(w, "Hamar") end,
    ["Hehe"]=function(w) return expansionLatinToJpn(w, "Hehe") end,
    ["Hemba"]=function(w) return expansionLatinToJpn(w, "Hemba") end,
    ["Holoholo"]=function(w) return expansionLatinToJpn(w, "Holoholo") end,
    ["Ik"]=function(w) return expansionLatinToJpn(w, "Ik") end,
    ["Isoko"]=function(w) return expansionLatinToJpn(w, "Isoko") end,
    ["Jju"]=function(w) return expansionLatinToJpn(w, "Jju") end,
    ["Jukun"]=function(w) return expansionLatinToJpn(w, "Jukun") end,
    ["Kabwa"]=function(w) return expansionLatinToJpn(w, "Kabwa") end,
    ["Kafa"]=function(w) return expansionLatinToJpn(w, "Kafa") end,
    ["Kakwa"]=function(w) return expansionLatinToJpn(w, "Kakwa") end,
    ["Kamuku"]=function(w) return expansionLatinToJpn(w, "Kamuku") end,
    ["Kanembu"]=function(w) return expansionLatinToJpn(w, "Kanembu") end,
    ["Karamojong"]=function(w) return expansionLatinToJpn(w, "Karamojong") end,
    ["Karekare"]=function(w) return expansionLatinToJpn(w, "Karekare") end,
    ["Kera"]=function(w) return expansionLatinToJpn(w, "Kera") end,
    ["Kerewe"]=function(w) return expansionLatinToJpn(w, "Kerewe") end,
    ["Kisi"]=function(w) return expansionLatinToJpn(w, "Kisi") end,
    ["Konso"]=function(w) return expansionLatinToJpn(w, "Konso") end,
    ["Kuria"]=function(w) return expansionLatinToJpn(w, "Kuria") end,
    ["Lega"]=function(w) return expansionLatinToJpn(w, "Lega") end,
    ["Lendu"]=function(w) return expansionLatinToJpn(w, "Lendu") end,
    ["Anuta Tikopia"]=function(w) return expansionLatinToJpn(w, "Anuta Tikopia") end,
    ["Bislama Rural"]=function(w) return expansionLatinToJpn(w, "Bislama Rural") end,
    ["East Futuna"]=function(w) return expansionLatinToJpn(w, "East Futuna") end,
    ["East Uvean"]=function(w) return expansionLatinToJpn(w, "East Uvean") end,
    ["Fagauvea"]=function(w) return expansionLatinToJpn(w, "Fagauvea") end,
    ["Futunan"]=function(w) return expansionLatinToJpn(w, "Futunan") end,
    ["Iaai"]=function(w) return expansionLatinToJpn(w, "Iaai") end,
    ["Ifira-Mele"]=function(w) return expansionLatinToJpn(w, "Ifira-Mele") end,
    ["Kapingamarangi Pohnpeic"]=function(w) return expansionLatinToJpn(w, "Kapingamarangi Pohnpeic") end,
    ["Lau"]=function(w) return expansionLatinToJpn(w, "Lau") end,
    ["Lifu"]=function(w) return expansionLatinToJpn(w, "Lifu") end,
    ["Mele-Fila"]=function(w) return expansionLatinToJpn(w, "Mele-Fila") end,
    ["Mota"]=function(w) return expansionLatinToJpn(w, "Mota") end,
    ["Nukuoro Polynesian"]=function(w) return expansionLatinToJpn(w, "Nukuoro Polynesian") end,
    ["Pijin"]=function(w) return expansionLatinToJpn(w, "Pijin") end,
    ["Raga"]=function(w) return expansionLatinToJpn(w, "Raga") end,
    ["Rennell-Bellona"]=function(w) return expansionLatinToJpn(w, "Rennell-Bellona") end,
    ["Sa'a"]=function(w) return expansionLatinToJpn(w, "Sa'a") end,
    ["Sikaiana Polynesian"]=function(w) return expansionLatinToJpn(w, "Sikaiana Polynesian") end,
    ["Söl"]=function(w) return expansionLatinToJpn(w, "Söl") end,
    ["Tahitian Austral"]=function(w) return expansionLatinToJpn(w, "Tahitian Austral") end,
    ["Tongan Niuafo'ou"]=function(w) return expansionLatinToJpn(w, "Tongan Niuafo'ou") end,

}





-- English -> Mandarin Chinese voicebank inventory. This translates the existing
-- English pronunciation engine's intermediate phones directly, without running
-- them through Japanese syllable cleanup or the generic X-SAMPA mapper.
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

-- Native VOCALOID Korean conversion (VOCALOID 7 Korean phoneme inventory).
-- Hangul is decomposed into onset/vowel/coda and emitted directly, avoiding
-- the lossy Japanese-romaji intermediate path. Latin romanization retains the
-- legacy fallback because romanization conventions are ambiguous.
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

-- Direct Spanish orthography -> VOCALOID Spanish symbols. Uses the official
-- Spanish inventory (including B/D/G lenited allophones, I/U diphthong phones,
-- T for Castilian /theta/, J for ñ, and rr for the trill).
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

-- Detect writing systems per word so a lyric can switch scripts without requiring
-- the user to insert a language tag before every section. Latin-script languages
-- still use the selected default unless an explicit [ISO] tag is supplied.
local function utf8CodepointAt(s, i)
    local b1 = s:byte(i); if not b1 then return nil, i end
    if b1 < 128 then return b1, i + 1 end
    local b2, b3, b4 = s:byte(i+1), s:byte(i+2), s:byte(i+3)
    if b1 >= 194 and b1 <= 223 and b2 then return (b1-192)*64 + (b2-128), i+2 end
    if b1 >= 224 and b1 <= 239 and b2 and b3 then return (b1-224)*4096 + (b2-128)*64 + (b3-128), i+3 end
    if b1 >= 240 and b1 <= 244 and b2 and b3 and b4 then return (b1-240)*262144 + (b2-128)*4096 + (b3-128)*64 + (b4-128), i+4 end
    return b1, i+1
end
local function detectScriptLanguage(word, fallback)
    local counts = {ja=0,ko=0,zh=0,ar=0,he=0,hi=0,th=0,ru=0,el=0,hy=0,ka=0}
    local i = 1
    while i <= #word do
        local cp; cp, i = utf8CodepointAt(word, i)
        if cp >= 0x3040 and cp <= 0x30FF then counts.ja=counts.ja+1
        elseif cp >= 0xAC00 and cp <= 0xD7AF then counts.ko=counts.ko+1
        elseif cp >= 0x3400 and cp <= 0x9FFF then counts.zh=counts.zh+1
        elseif cp >= 0x0600 and cp <= 0x06FF then counts.ar=counts.ar+1
        elseif cp >= 0x0590 and cp <= 0x05FF then counts.he=counts.he+1
        elseif cp >= 0x0900 and cp <= 0x097F then counts.hi=counts.hi+1
        elseif cp >= 0x0E00 and cp <= 0x0E7F then counts.th=counts.th+1
        elseif cp >= 0x0400 and cp <= 0x052F then counts.ru=counts.ru+1
        elseif cp >= 0x0370 and cp <= 0x03FF then counts.el=counts.el+1
        elseif cp >= 0x0530 and cp <= 0x058F then counts.hy=counts.hy+1
        elseif cp >= 0x10A0 and cp <= 0x10FF then counts.ka=counts.ka+1 end
    end
    local best, n = nil, 0
    for k,v in pairs(counts) do if v > n then best,n=k,v end end
    if not best then return fallback end
    -- When the selected language belongs to the same writing-system family,
    -- retain its regional/linguistic variant (e.g. Cantonese vs Mandarin).
    if (best == "ru" and (fallback == "Ukrainian" or fallback == "Belarusian" or fallback == "Russian"))
        or (best == "ar" and (fallback == "Persian" or fallback == "Urdu" or (fallback or ""):find("^AR:")))
        or (best == "zh" and (fallback == "Cantonese" or fallback == "Hakka" or fallback == "Wu" or fallback == "Mandarin"))
        or (best == "ko" and fallback == "KO: North Korean") then return fallback end
    return ({ja="Japanese",ko="Korean",zh="Mandarin",ar="AR: MSA",he="Hebrew",hi="Hindi",th="Thai",ru="Russian",el="Greek",hy="Armenian",ka="Georgian"})[best] or fallback
end

local function detectLatinLanguage(word)
    local w = (word or ""):lower():gsub("^[%p]+", ""):gsub("[%p]+$", "")
    local cues = {
        ["ES: LatAm"]={el=1,los=1,las=1,una=1,unos=1,unas=1,que=1,pero=1,porque=1,como=1,estoy=1,eres=1,corazon=1,amor=1,cielo=1,quiero=1,para=1,con=1,del=1,mi=1,tu=1,su=1},
        ["FR: Spoken"]={le=1,les=1,des=1,une=1,est=1,et=1,mais=1,pour=1,avec=1,je=1,tu=1,nous=1,vous=1,mon=1,ma=1,coeur=1,amour=1},
        ["DE: Standard"]={der=1,die=1,das=1,und=1,ist=1,nicht=1,ich=1,du=1,wir=1,mit=1,["für"]=1,ein=1,eine=1,mein=1,liebe=1},
        Italian={il=1,lo=1,gli=1,che=1,non=1,sono=1,una=1,per=1,con=1,del=1,nel=1,amore=1,cuore=1},
        ["PT: Brazil"]={o=1,os=1,as=1,uma=1,umas=1,["não"]=1,voce=1,["você"]=1,para=1,com=1,que=1,meu=1,minha=1,amor=1,["coração"]=1},
        Dutch={het=1,een=1,en=1,niet=1,ik=1,jij=1,wij=1,voor=1,met=1,maar=1,van=1,mijn=1}
    }
    for lang, words in pairs(cues) do if words[w] then return lang end end
    return nil
end

local customPronunciations = {}
local function convertWordRaw(w, m, nw, outSys)
    local key = (m or "*"):lower() .. "|" .. (w or ""):lower()
    local custom = customPronunciations[key] or customPronunciations["*|" .. (w or ""):lower()]
    if custom then
        local parts = {}
        for part in custom:gmatch("[^/]+") do
            part = part:match("^%s*(.-)%s*$")
            if part ~= "" then parts[#parts+1] = part end
        end
        if #parts > 0 then return parts end
        return { custom }
    end
    local cus = w:match("^%[.-=(.-)%]$"); if cus then return { cus } end
    if m == "English" and outSys == "Chinese X-SAMPA" then return englishToChinese(w, nw)
    elseif m == "English" then return engToJpn(w, nw)
    elseif m == "Korean" then
        -- Keep Hangul's actual onset/vowel/coda analysis for every non-Japanese
        -- target. convertSystem translates the @KR@ inventory into the selected
        -- voicebank inventory, instead of losing Korean contrasts in romaji.
        if outSys ~= "Japanese X-SAMPA" then
            local native = hangulToKoreanNative(w)
            if native then return native end
        end
        return korToJpn(w)
    elseif m:find("^ES:") and outSys ~= "Japanese X-SAMPA" then
        -- Spanish spelling is syllabified directly first; the tagged Spanish
        -- phone inventory is then adapted to whichever non-Japanese bank is used.
        return spanishToNative(w, ({["ES: LatAm"]="Latin American",["ES: Castilian"]="Castilian",["ES: Rioplatense"]="Rioplatense",["ES: Caribbean"]="Caribbean"})[m] or "Latin American")
    elseif fnMap[m] then return fnMap[m](w)
    elseif m == "Slavic: Auto" or m == "Russian" or m == "Ukrainian" or m == "Belarusian" then return slavicToJpn(w, m == "Slavic: Auto" and "Auto-Detect" or m)
    elseif m:find("^ES:") then return spaToJpn(w, ({["ES: LatAm"]="Latin American",["ES: Castilian"]="Castilian",["ES: Rioplatense"]="Rioplatense",["ES: Caribbean"]="Caribbean"})[m] or "Latin American")
    elseif m:find("^PT:") then return porToJpn(w, m == "PT: Brazil")
    elseif m:find("^FR:") then return fraToJpn(w, ({["FR: Spoken"]="Standard Spoken",["FR: Sung"]="Standard Sung",["FR: Canadian"]="Canadian Spoken",["FR: Can. Sung"]="Canadian Sung"})[m] or "Standard Spoken", nw)
    elseif m:find("^DE:") then return gerToJpn(w, ({["DE: Standard"]="Standard",["DE: Austrian"]="Austrian / Bavarian",["DE: Swiss"]="Swiss"})[m] or "Standard")
    elseif m == "Swedish" or m == "Norwegian" then return scandToJpn(w, m == "Norwegian")
    elseif m == "Mandarin" and outSys == "Chinese X-SAMPA" then
        local direct = mandarinToChinese(w)
        for i = 1, #direct do direct[i] = "@CN@" .. direct[i] end
        return direct
    elseif m == "Mandarin" or m == "Cantonese" then return chnToJpn(w, m == "Cantonese")
    elseif m:find("^AR:") then return araToJpn(w, m:sub(5))
    elseif m:find("^VI:") then return vieToJpn(w, m == "VI: Saigon") end
    return {}
end

-- Universal source-language repair for the Mandarin target. Most of the
-- legacy language engines emit a shared intermediate inventory; this wrapper
-- keeps those engines intact while repairing distinctions that the shared
-- Japanese-oriented layer otherwise loses before Chinese X-SAMPA mapping.
local function convertWord(w, m, nw, outSys)
    local phones = convertWordRaw(w, m, nw, outSys)
    -- All four non-Japanese target inventories need the same liquid repair:
    -- the legacy multilingual engines collapse /r/ and /l/ into the Japanese
    -- flap 4. Recover written l/r order before target-specific mapping.
    if (outSys ~= "Chinese X-SAMPA" and outSys ~= "English X-SAMPA"
        and outSys ~= "English X-SAMPA (FOR V4 AND LATER VOICEBANKS)"
        and outSys ~= "Korean X-SAMPA" and outSys ~= "Spanish X-SAMPA")
        or m == "Mandarin"
        or (m == "Korean" and outSys == "Korean X-SAMPA")
        or (m:find("^ES:") and outSys == "Spanish X-SAMPA") then
        return phones
    end

    local liquidSpellings = {}
    for ch in (w or ""):lower():gmatch("[rl]") do
        liquidSpellings[#liquidSpellings+1] = ch
    end
    local liquidIndex, repaired = 0, {}
    for _, syllable in ipairs(phones) do
        local out = {}
        for token in syllable:gmatch("%S+") do
            if token == "4" or token == "4'" then
                liquidIndex = liquidIndex + 1
                local spelling = liquidSpellings[liquidIndex]
                if spelling == "l" then out[#out+1] = "l"
                else out[#out+1] = "4" end
            else
                out[#out+1] = token
            end
        end
        repaired[#repaired+1] = table.concat(out, " ")
    end
    return repaired
end

local langDisp = {
    ["English"]="English",["AR: Egyptian"]="AR: Egyptian / مصري",["AR: Gulf"]="AR: Gulf / خليجي",["AR: Levantine"]="AR: Levantine / شامي",["AR: Maghrebi"]="AR: Maghrebi / مغربي",["AR: MSA"]="AR: MSA / فصحى",
    ["Afrikaans"]="Afrikaans", ["Japanese"]="Japanese / 日本語", ["Ainu"]="Ainu / アイヌ・イタㇰ",["Albanian"]="Albanian / Shqip",["Amharic"]="Amharic / አማርኛ",["Armenian"]="Armenian / Հայերեն",["Azerbaijani"]="Azerbaijani / Azərbaycanca",
    ["Belarusian"]="Belarusian / Беларуская",["Bengali"]="Bengali / বাংলা",["Bosnian"]="Bosnian / Bosanski",["Burmese"]="Burmese / မြန်မာစာ",["Cantonese"]="Cantonese / 粵語",["Catalan"]="Catalan / Català",
    ["Czech"]="Czech / Čeština",["DE: Austrian"]="DE: Austrian / Österreichisch",["DE: Standard"]="DE: Standard / Deutsch",["DE: Swiss"]="DE: Swiss / Schwiizerdütsch",["Dutch"]="Dutch / Nederlands",
    ["ES: Caribbean"]="ES: Caribbean / Caribeño",["ES: Castilian"]="ES: Castilian / Castellano",["ES: LatAm"]="ES: LatAm / Español",["ES: Rioplatense"]="ES: Rioplatense / Rioplatense",["Esperanto"]="Esperanto",
    ["Estonian"]="Estonian / Eesti",["FR: Can. Sung"]="FR: Can. Sung / Québécois (Chanté)",["FR: Canadian"]="FR: Canadian / Québécois",["FR: Spoken"]="FR: Spoken / Français",["FR: Sung"]="FR: Sung / Français (Chanté)",
    ["Filipino"]="Filipino / Tagalog",["Finnish"]="Finnish / Suomi",["Georgian"]="Georgian / ქართული",["Greek"]="Greek / Ελληνικά",["Gujarati"]="Gujarati / ગુજરાતી",["Hakka"]="Hakka / 客家話",["Hausa"]="Hausa / هَوُسَ",
    ["Hebrew"]="Hebrew / עברית",["Hindi"]="Hindi / हिन्दी",["Hmong"]="Hmong / Hmoob",["Hungarian"]="Hungarian / Magyar",["Icelandic"]="Icelandic / Íslenska",["Indonesian"]="Indonesian / Bahasa Indonesia",
    ["Inuktitut"]="Inuktitut / ᐃᓄᒃᑎᑐᑦ",["Irish"]="Irish / Gaeilge",["Italian"]="Italian / Italiano",["Javanese"]="Javanese / Basa Jawa",["Kannada"]="Kannada / ಕನ್ನಡ",["Kazakh"]="Kazakh / Қазақша",
    ["Khmer"]="Khmer / ភាសាខ្មែរ",["Korean"]="Korean / 한국어",["Latin"]="Latin / Latina",["Latvian"]="Latvian / Latviešu",["Lithuanian"]="Lithuanian / Lietuvių",["Malay"]="Malay / Bahasa Melayu",
    ["Malayalam"]="Malayalam / മലയാളം",["Mandarin"]="Mandarin / 普通話",["Maori"]="Maori / Te Reo Māori",["Mongolian"]="Mongolian / Монгол",["Navajo"]="Navajo / Diné Bizaad",["Nepali"]="Nepali / नेपाली",
    ["Norwegian"]="Norwegian / Norsk",["Okinawan"]="Okinawan / 沖縄口",["PT: Brazil"]="PT: Brazil / Português (BR)",["PT: Portugal"]="PT: Portugal / Português (PT)",["Persian"]="Persian / فارسی",["Polish"]="Polish / Polski",
    ["Quechua"]="Quechua / Runasimi",["Romanian"]="Romanian / Română",["Russian"]="Russian / Русский",["Samoan"]="Samoan / Gagana Sāmoa",["Serbian"]="Serbian / Српски",["Slavic: Auto"]="Slavic: Auto / Славянский",
    ["Swahili"]="Swahili / Kiswahili",["Swedish"]="Swedish / Svenska",["Tamil"]="Tamil / தமிழ்",["Telugu"]="Telugu / తెలుగు",["Thai"]="Thai / ไทย",["Tibetan"]="Tibetan / བོད་སྐད",["Turkish"]="Turkish / Türkçe",
    ["Ukrainian"]="Ukrainian / Українська",["Urdu"]="Urdu / اردو",["Uyghur"]="Uyghur / ئۇيغۇرچە",["VI: Hanoi"]="VI: Hanoi / Tiếng Việt (Bắc)",["VI: Saigon"]="VI: Saigon / Tiếng Việt (Nam)",["Wu"]="Wu / 吳語",
    ["Yaeyama"]="Yaeyama / 八重山物言",["Zulu"]="Zulu / isiZulu", ["Igbo"]="Igbo / Asụsụ Igbo",["Basque"]="Basque / Euskara",
["Bulgarian"]="Bulgarian / Български",
["Galician"]="Galician / Galego",
["Scottish Gaelic"]="Scottish Gaelic / Gàidhlig",
["Slovak"]="Slovak / Slovenčina",
["Welsh"]="Welsh / Cymraeg",
["Malagasy"]="Malagasy / Fiteny Malagasy",
["Shona"]="Shona / chiShona",
["Cherokee"]="Cherokee / ᏣᎳᎩ",
["Cree"]="Cree / ᓀᐦᐃᔭᐍᐏᐣ",
["Guarani"]="Guarani / Avañe'ẽ",
["Haitian Creole"]="Haitian Creole / Kreyòl Ayisyen",
["Nahuatl"]="Nahuatl / Nāhuatl",
["Ojibwe"]="Ojibwe / ᐊᓂᔑᓈᐯᒧᐎᓐ",
["Cebuano"]="Cebuano / Sinugboanon",
["Hawaiian"]="Hawaiian / ʻŌlelo Hawaiʻi",
["Lao"]="Lao / ພາສາລາວ",
["Marathi"]="Marathi / मराठी",
["Punjabi"]="Punjabi / ਪੰਜਾਬੀ",
["Sinhala"]="Sinhala / සිංහල",
["Tongan"]="Tongan / Lea Faka-Tonga",
["Kurdish"]="Kurdish / Kurdî",
["Maldivian"]="Maldivian / ދިވެހި",
["Somali"]="Somali / Af-Soomaali",
["Tigrinya"]="Tigrinya / ትግርኛ",
["Yoruba"]="Yoruba / Èdè Yorùbá",
["Gan"]="Gan / 贛語",
["Hokkien"]="Hokkien / 閩南語・臺語",
["Teochew"]="Teochew / 潮州話",
["Xiang"]="Xiang / 湘語",
["Aymara"]="Aymara / Aymar aru",
["Jamaican Patois"]="Jamaican Patois / Patwa",
["Lakota"]="Lakota / Lakȟótiyapi",
["Mapudungun"]="Mapudungun / Mapuzugun",
["Mi'kmaq"]="Mi'kmaq / Míkmawísimk",
["Breton"]="Breton / Brezhoneg",
["Croatian"]="Croatian / Hrvatski",
["Faroese"]="Faroese / Føroyskt",
["Luxembourgish"]="Luxembourgish / Lëtzebuergesch",
["Macedonian"]="Macedonian / Македонски",
["Maltese"]="Maltese / Malti",
["Slovenian"]="Slovenian / Slovenščina",
["Assamese"]="Assamese / অসমীয়া",
["Balinese"]="Balinese / Basa Bali",
["Chamorro"]="Chamorro / Finu' Chamoru",
["Fijian"]="Fijian / Na Vosa Vakaviti",
["Ilocano"]="Ilocano / Ilokano",
["Odia"]="Odia / ଓଡ଼ିଆ",
["Sundanese"]="Sundanese / Basa Sunda",
["Tahitian"]="Tahitian / Reo Tahiti",
["Kinyarwanda"]="Kinyarwanda / Ikinyarwanda",
["Lingala"]="Lingala / Lingála",
["Oromo"]="Oromo / Afaan Oromoo",
["Syriac"]="Syriac / ܣܘܪܝܝܐ",
["Tamazight"]="Tamazight / ⵜⴰⵎⴰⵣⵉⵖⵜ",
["Wolof"]="Wolof / Wolof",
    ["Danish"]="Danish / Dansk",["Cornish"]="Cornish / Kernewek",["Occitan"]="Occitan / Occitan",["Venetian"]="Venetian / Vèneto",
    ["Yiddish"]="Yiddish / ייִדיש",["Sardinian"]="Sardinian / Sardu",["Sicilian"]="Sicilian / Sicilianu",
    ["Tuvan"]="Tuvan / Тыва дыл",["Tatar"]="Tatar / Татарча",["Tok Pisin"]="Tok Pisin",["Bislama"]="Bislama",
    ["Hiligaynon"]="Hiligaynon / Ilonggo",["Chuukese"]="Chuukese / Foosun Chuuk",["Kyrgyz"]="Kyrgyz / Кыргызча",
    ["Xhosa"]="Xhosa / isiXhosa",["Sesotho"]="Sesotho",["Chichewa"]="Chichewa / Chinyanja",["Akan"]="Akan / Twi",["Pashto"]="Pashto / پښتو", ["Yucatec Maya"]="Yucatec Maya / Maya T'aan", ["K'iche'"]="K'iche' / Qatzijob'al", ["Mixtec"]="Mixtec / Tu'un Savi", ["Zapotec"]="Zapotec / Diidxazá", ["Tupi"]="Tupi / Nheengatu", ["Papiamento"]="Papiamento / Papiamentu", ["Sranan Tongo"]="Sranan Tongo", ["Blackfoot"]="Blackfoot / Siksiká", ["Cheyenne"]="Cheyenne / Tsėhésenėstsestōtse", ["Lushootseed"]="Lushootseed / dxʷləšucid", ["Tlingit"]="Tlingit / Lingít", ["Yupik"]="Yupik / Yugtun", ["Asturian"]="Asturian / Asturianu", ["Aragonese"]="Aragonese / Aragonés", ["Neapolitan"]="Neapolitan / Napulitano", ["Lombard"]="Lombard / Lumbaart", ["Piedmontese"]="Piedmontese / Piemontèis", ["Friulian"]="Friulian / Furlan", ["Romansh"]="Romansh / Rumantsch", ["Manx"]="Manx / Gaelg", ["Frisian"]="Frisian / Frysk", ["Silesian"]="Silesian / Ślůnsko godka", ["Kashubian"]="Kashubian / Kaszëbsczi", ["Rusyn"]="Rusyn / Русиньскый", ["Karelian"]="Karelian / Karjalan kieli", ["Bhojpuri"]="Bhojpuri / भोजपुरी", ["Maithili"]="Maithili / मैथिली", ["Santali"]="Santali / ᱥᱟᱱᱛᱟᱲᱤ", ["Dzongkha"]="Dzongkha / རྫོང་ཁ", ["Shan"]="Shan / လိၵ်ႈတႆး", ["Karen"]="Karen / ကညီကျိာ်", ["Acehnese"]="Acehnese / Basa Acèh", ["Minangkabau"]="Minangkabau / Baso Minang", ["Buginese"]="Buginese / Basa Ugi", ["Kapampangan"]="Kapampangan", ["Pangasinan"]="Pangasinan", ["Bikol"]="Bikol", ["Tetum"]="Tetum / Lia-Tetun", ["Marshallese"]="Marshallese / Kajin M̧ajeļ", ["Chechen"]="Chechen / Нохчийн", ["Bashkir"]="Bashkir / Башҡортса", ["Chuvash"]="Chuvash / Чӑвашла", ["Sakha"]="Sakha / Саха тыла", ["Kabyle"]="Kabyle / Taqbaylit", ["Ewe"]="Ewe / Eʋegbe", ["Fon"]="Fon / Fongbe", ["Bambara"]="Bambara / Bamanankan", ["Luganda"]="Luganda / Oluganda", ["Kirundi"]="Kirundi / Ikirundi", ["Tswana"]="Tswana / Setswana",
    ["EN: British"]="EN: British / UK English", ["EN: Australian"]="EN: Australian / Aussie English", ["KO: North Korean"]="KO: North Korean / 조선말",
    ["Algonquin"]="Algonquin / Anicinàbemowin", ["Choctaw"]="Choctaw / Chahta", ["Comanche"]="Comanche / Nʉmʉ Tekwapʉ", ["Mohawk"]="Mohawk / Kanienʼkéha", ["Muscogee"]="Muscogee / Mvskoke", ["Oneida"]="Oneida / Onʌyoteʔa·ká", ["Seneca"]="Seneca / Onödowáʼga:",
    ["BE: Taraskievica"]="BE: Taraskievica / Тарашкевіца", ["Cantabrian"]="Cantabrian / Cántabru", ["Extremaduran"]="Extremaduran / Estremeñu", ["Gagauz"]="Gagauz / Gagauz dili", ["Kalmyk"]="Kalmyk / Хальмг келн", ["Komi"]="Komi / Коми кыв", ["Latgalian"]="Latgalian / Latgalīšu", ["Mirandese"]="Mirandese / Mirandés", ["Voro"]="Voro / Võro kiil",
    ["Chavacano"]="Chavacano / Chabacano", ["Gilbertese"]="Gilbertese / Taetae ni Kiribati", ["Hiri Motu"]="Hiri Motu", ["Niuean"]="Niuean / Vagahau Niuē", ["Palauan"]="Palauan / a tekoi er a Belau", ["Rotuman"]="Rotuman / Fäeag Rotuma", ["Tulu"]="Tulu / ತುಳು", ["Waray"]="Waray / Winaray",
    ["Fula"]="Fula / Fulfulde", ["Bemba"]="Bemba / ChiBemba", ["Dinka"]="Dinka / Thuɔŋjäŋ", ["Gikuyu"]="Gikuyu / Gĩkũyũ", ["Kamba"]="Kamba / Kikamba", ["Lugbara"]="Lugbara / Lugbarati", ["Ndebele"]="Ndebele / isiNdebele", ["Sango"]="Sango / Yângâ tî Sängö", ["Zaza"]="Zaza / Zazaki",




    -- 50-language expansion pack (251-300)
    ["Kekchi"]="Kekchi / Q'eqchi'", ["Mam"]="Mam / Qyol Mam", ["Tz'utujil"]="Tz'utujil / Tz'utujil", ["Kaqchikel"]="Kaqchikel / Kaqchikel", ["Tzotzil"]="Tzotzil / Bats'i k'op",
    ["Tzeltal"]="Tzeltal / Bats'il k'op", ["Chinantec"]="Chinantec / Tsa jujmí", ["Hopi"]="Hopi / Hopílavayi", ["Chippewa"]="Chippewa / Anishinaabemowin", ["Potawatomi"]="Potawatomi / Bodwéwadmimwen",
    ["Lower Sorbian"]="Lower Sorbian / Dolnoserbšćina", ["Upper Sorbian"]="Upper Sorbian / Hornjoserbšćina", ["Udmurt"]="Udmurt / Удмурт кыл", ["Meadow Mari"]="Meadow Mari / Олык марий", ["Hill Mari"]="Hill Mari / Кырык мары",
    ["Erzya"]="Erzya / Эрзянь кель", ["Moksha"]="Moksha / Мокшень кяль", ["Samogitian"]="Samogitian / Žemaitiu kalba", ["Ossetian"]="Ossetian / Ирон æвзаг", ["Abkhaz"]="Abkhaz / Аҧсшәа",
    ["Avar"]="Avar / Магӏарул мацӏ", ["Northern Sami"]="Northern Sami / Davvisámegiella", ["Inari Sami"]="Inari Sami / Anarâškielâ", ["Skolt Sami"]="Skolt Sami / Saaʹmǩiõll", ["Livonian"]="Livonian / Līvõ kēļ",
    ["Bavarian"]="Bavarian / Boarisch", ["Swiss German"]="Swiss German / Schwiizerdütsch", ["Pennsylvania Dutch"]="Pennsylvania Dutch / Deitsch", ["Saterland Frisian"]="Saterland Frisian / Seeltersk", ["Low German"]="Low German / Plattdüütsch",
    ["Uzbek"]="Uzbek / Oʻzbekcha", ["Tajik"]="Tajik / Тоҷикӣ", ["Turkmen"]="Turkmen / Türkmençe", ["Karakalpak"]="Karakalpak / Qaraqalpaqsha", ["Altai"]="Altai / Алтай тил",
    ["Buryat"]="Buryat / Буряад хэлэн", ["Newar"]="Newar / नेपाल भाषा", ["Khamti"]="Khamti / ခန္တီး", ["Northern Thai"]="Northern Thai / Kam Mueang", ["Southern Thai"]="Southern Thai / ภาษาไทยถิ่นใต้",
    ["Nigerian Fulfulde"]="Nigerian Fulfulde / Fulfulde", ["Fulfulde"]="Fulfulde / Pulaar", ["Kanuri"]="Kanuri / Kanuri", ["Tiv"]="Tiv / Tiv", ["Edo"]="Edo / Ẹ̀dó",
    ["Efik"]="Efik / Efịk", ["Dholuo"]="Dholuo / Dholuo", ["Kalenjin"]="Kalenjin / Kalenjin", ["Kimeru"]="Kimeru / Kĩmĩrũ", ["Nyakyusa"]="Nyakyusa / Kinyakyusa",

    -- 46-language expansion pack (305-350)
    ["Inuvialuktun"]="Inuvialuktun / Inuinnaqtun", ["Inupiaq"]="Inupiaq / Iñupiaq", ["Purépecha"]="Purépecha / P'urhépecha",
    ["Otomi"]="Otomi / Hñähñu", ["Mixe"]="Mixe / Ayuujk", ["Totonac"]="Totonac / Tutunakú", ["Huastec"]="Huastec / Teenek",
    ["Huichol"]="Huichol / Wixárika", ["Mazatec"]="Mazatec / Ha shuta enima", 
    ["Romani"]="Romani / Romani čhib", ["Corsican"]="Corsican / Corsu", ["Aromanian"]="Aromanian / Armãneashce",
    ["Walloon"]="Walloon / Walon", ["Picard"]="Picard / Ch'picard", ["Ladin"]="Ladin / Ladin", ["Arpitan"]="Arpitan / Arpitan",
    ["Ligurian"]="Ligurian / Ligure", ["Emilian-Romagnol"]="Emilian-Romagnol / Emiliàn-Rumagnòl", 
    ["Konkani"]="Konkani / कोंकणी", ["Kashmiri"]="Kashmiri / کٲشُر", ["Sindhi"]="Sindhi / سنڌي", ["Dogri"]="Dogri / डोगरी",
    ["Meitei"]="Meitei / মৈতৈলোন্", ["Mizo"]="Mizo / Mizo ṭawng", ["Khasi"]="Khasi / Ka Ktien Khasi", ["Garo"]="Garo / A·chik",
    ["Kokborok"]="Kokborok / Kokborok", ["Balochi"]="Balochi / بلوچی", ["Brahui"]="Brahui / براہوئی", ["Evenki"]="Evenki / Эвэнки",
    ["Nanai"]="Nanai / Нāни", ["Chukchi"]="Chukchi / Ԓыгъоравэтԓьэн", 
    ["Kongo"]="Kongo / Kikongo",  ["Tsonga"]="Tsonga / Xitsonga", ["Venda"]="Venda / Tshivenḓa",
    ["Swati"]="Swati / siSwati", ["Herero"]="Herero / Otjiherero", ["Oshiwambo"]="Oshiwambo / Oshiwambo",
    ["Kimbundu"]="Kimbundu / Kimbundu", ["Chokwe"]="Chokwe / Chokwe", ["Makhuwa"]="Makhuwa / Emakhuwa",
    ["Luba-Kasai"]="Luba-Kasai / Tshiluba", ["Nuer"]="Nuer / Thok Naath", ["Acholi"]="Acholi / Leblango",
    ["Lango"]="Lango / Leb Lango", ["Ndonga"]="Ndonga / Oshindonga",

    -- 100-language expansion pack (351-450)
    ["Abenaki"]="Abenaki / Alnôbaôdwawôgan",
    ["Achuar"]="Achuar / Achuar Chicham",
    ["Aguaruna"]="Aguaruna / Awajún",
    ["Arawak"]="Arawak / Lokono",
    ["Ashaninka"]="Ashaninka / Asháninka",
    ["Atikamekw"]="Atikamekw / Nehiromowin",
    ["Bribri"]="Bribri / Se'ie",
    ["Cabécar"]="Cabécar / Kabékär",
    ["Caddo"]="Caddo / Hasí:nay",
    ["Cayuga"]="Cayuga / Gayogo̱hó:nǫʼ",
    ["Chibcha"]="Chibcha / Muysccubun",
    ["Chitimacha"]="Chitimacha",
    ["Chontal"]="Chontal / Yokot'an",
    ["Cocama"]="Cocama / Kukamɨɨ",
    ["Cupeño"]="Cupeño / Kuupangaxwichem",
    ["Hupa"]="Hupa / Na:tinixwe",
    ["Inga"]="Inga / Inga Kichwa",
    ["Kiliwa"]="Kiliwa / Ko'lew",
    ["Kuna"]="Kuna / Dulegaya",
    ["Miskito"]="Miskito / Miskitu",
    ["Nawat"]="Nawat / Nawat Pipil",
    ["Pima"]="Pima / O'odham",
    ["Q'anjob'al"]="Q'anjob'al / Kanjobal",
    ["Seri"]="Seri / Cmiique Iitom",
    ["Wichí"]="Wichí / Wichí Lhamtés",
    ["Alemannic"]="Alemannic / Alemannisch",
    ["Aranese"]="Aranese / Aranés",
    ["Bolognese"]="Bolognese / Bulgnaiṡ",
    ["Campidanese"]="Campidanese / Campidanesu",
    ["Dalmatian"]="Dalmatian / Dalmàt",
    ["Gallo"]="Gallo / Galo",
    ["Gascon"]="Gascon / Gascon",
    ["Genoese"]="Genoese / Zeneize",
    ["Istro-Romanian"]="Istro-Romanian / Vlășește",
    ["Istriot"]="Istriot / Istrioto",
    ["Judeo-Spanish"]="Judeo-Spanish / Ladino",
    ["Livvi"]="Livvi / Livvinkarjala",
    ["Mòcheno"]="Mòcheno / Bersntolerisch",
    ["Nones"]="Nones / Nònes",
    ["Norman"]="Norman / Normaund",
    ["Old Prussian"]="Old Prussian / Prūsiskan",
    ["Pite Sami"]="Pite Sami / Bidumsámegiella",
    ["Provençal"]="Provençal / Provençau",
    ["Shtokavian"]="Shtokavian / Štokavski",
    ["Töitschu"]="Töitschu",
    ["Valencian"]="Valencian / Valencià",
    ["Vallader"]="Vallader / Vallader",
    ["West Flemish"]="West Flemish / West-Vlaams",
    ["Zarphatic"]="Zarphatic / Judeo-French",
    ["Zimbrish"]="Zimbrish / Tzimbar",
    ["Amis"]="Amis / Pangcah",
    ["Atayal"]="Atayal / Tayal",
    ["Banjarese"]="Banjarese / Basa Banjar",
    ["Batak"]="Batak / Hata Batak",
    ["Bodo"]="Bodo / बर'",
    ["Bontoc"]="Bontoc / Finallig",
    ["Bunun"]="Bunun / Bunun",
    ["Dungan"]="Dungan / Хуэйзў",
    ["Gondi"]="Gondi / Gondi",
    ["Iban"]="Iban / Jaku Iban",
    ["Ibanag"]="Ibanag / Ibanag",
    ["Jingpho"]="Jingpho / Jinghpaw",
    ["Katu"]="Katu / Katu",
    ["Kinaray-a"]="Kinaray-a / Karay-a",
    ["Lisu"]="Lisu / ꓡꓲ-ꓢꓴ",
    ["Madurese"]="Madurese / Basa Madhurâ",
    ["Makassarese"]="Makassarese / Basa Mangkasara'",
    ["Mentawai"]="Mentawai / Sabulungan",
    ["Nias"]="Nias / Li Niha",
    ["Palembang"]="Palembang / Baso Pelembang",
    ["Rejang"]="Rejang / Baso Jang",
    ["Rotokas"]="Rotokas",
    ["Sikkimese"]="Sikkimese / Drendzongké",
    ["Tagbanwa"]="Tagbanwa / Aborlan Tagbanwa",
    ["Yakan"]="Yakan / Bahasa Yakan",
    ["Afar"]="Afar / Qafár af",
    ["Anuak"]="Anuak / Anywaa",
    ["Bafia"]="Bafia / Rikpa",
    ["Bassa"]="Bassa / Ɓàsàa",
    ["Beja"]="Beja / Bidhaawyeet",
    ["Bete"]="Bété",
    ["Bura"]="Bura / Pabir",
    ["Chaga"]="Chaga / Kichagga",
    ["Dagbani"]="Dagbani / Dagbanli",
    ["Dagaare"]="Dagaare / Dagaare",
    ["Dangme"]="Dangme / Dɛnɛ",
    ["Gurene"]="Gurene / Farefare",
    ["Idoma"]="Idoma",
    ["Kpelle"]="Kpelle / Kpɛlɛɛ",
    ["Lobi"]="Lobi / Lobiri",
    ["Maasai"]="Maasai / Maa",
    ["Mandinka"]="Mandinka / Mandinka",
    ["Mende"]="Mende / Mɛnde",
    ["Mossi"]="Mossi / Moore",
    ["Nobiin"]="Nobiin / Nòbíin",
    ["Nupe"]="Nupe / Nupe",
    ["Senufo"]="Senufo / Senari",
    ["Temne"]="Temne / Themne",
    ["Zarma"]="Zarma / Zarma ciine",
    ["Zaghawa"]="Zaghawa / Beria",


["Achumawi"]="Achumawi",
["Adang"]="Adang",
["Ahtna"]="Ahtna",
["Aja"]="Aja",
["Aklanon"]="Aklanon",
["Anyin"]="Anyin",
["Arbëresh"]="Arbëresh",
["Arikara"]="Arikara",
["Atakapa"]="Atakapa",
["Babuza"]="Babuza",
["Bafut"]="Bafut",
["Burgenland Croatian"]="Burgenland Croatian",
["Cahuilla"]="Cahuilla",
["Chimariko"]="Chimariko",
["Cocopa"]="Cocopa",
["Dusun"]="Dusun",
["Fante"]="Fante",
["Ga"]="Ga",
["Gheg Albanian"]="Gheg Albanian",
["Hani"]="Hani",
["Ingrian"]="Ingrian",
["Kabiye"]="Kabiye",
["Kankanaey"]="Kankanaey",
["Karuk"]="Karuk",
["Klamath-Modoc"]="Klamath-Modoc",
["Kven"]="Kven",
["Lahu"]="Lahu",
["Lozi"]="Lozi",
["Manobo"]="Manobo",
["Maranao"]="Maranao",
["Mbundu"]="Mbundu",
["Megleno-Romanian"]="Megleno-Romanian",
["Mohave"]="Mohave",
["Paiwan"]="Paiwan",
["Pannonian Rusyn"]="Pannonian Rusyn",
["Quechan"]="Quechan",
["Rukai"]="Rukai",
["Sandawe"]="Sandawe",
["Saterfriesisch"]="Saterfriesisch",
["Silesian German"]="Silesian German",
["Sukuma"]="Sukuma",
["Tausug"]="Tausug",
["Teso"]="Teso",
["Tosk Albanian"]="Tosk Albanian",
["Veps"]="Veps",
["Võro"]="Võro",
["Wappo"]="Wappo",
["Yami"]="Yami",
["Yavapai"]="Yavapai",
["Zande"]="Zande",
    -- 50 additional languages (451-500)
    ["Abaza"]="Abaza",
    ["Adyghe"]="Adyghe",
    ["Kabardian"]="Kabardian",
    ["Ingush"]="Ingush",
    ["Lezgian"]="Lezgian",
    ["Lak"]="Lak",
    ["Dargwa"]="Dargwa",
    ["Tabasaran"]="Tabasaran",
    ["Aghul"]="Aghul",
    ["Rutul"]="Rutul",
    ["Tsakhur"]="Tsakhur",
    ["Udi"]="Udi",
    ["Archi"]="Archi",
    ["Tsez"]="Tsez",
    ["Andi"]="Andi",
    ["Akhvakh"]="Akhvakh",
    ["Tindi"]="Tindi",
    ["Karata"]="Karata",
    ["Botlikh"]="Botlikh",
    ["Godoberi"]="Godoberi",
    ["Bagvalal"]="Bagvalal",
    ["Chamalal"]="Chamalal",
    ["Hinuq"]="Hinuq",
    ["Khwarshi"]="Khwarshi",
    ["Bezhta"]="Bezhta",
    ["Krio"]="Krio",
    ["Kusaal"]="Kusaal",
    ["Nzema"]="Nzema",
    ["Ga-Adangbe"]="Ga-Adangbe",
    ["Gurenɛ"]="Gurenɛ",
    ["Loma"]="Loma",
    ["Vai"]="Vai",
    ["Susu"]="Susu",
    ["Kissi"]="Kissi",
    ["Kono"]="Kono",
    ["Limba"]="Limba",
    ["Mambila"]="Mambila",
    ["Jola"]="Jola",
    ["Serer"]="Serer",
    ["Manjak"]="Manjak",
    ["Balanta"]="Balanta",
    ["Badyara"]="Badyara",
    ["Noon"]="Noon",
    ["Safaliba"]="Safaliba",
    ["Wasa"]="Wasa",
    ["Gonja"]="Gonja",
    ["Konkomba"]="Konkomba",
    ["Bissa"]="Bissa",
    ["Tokelauan"]="Tokelauan",
    ["Rapa Nui"]="Rapa Nui",
    -- 50 additional languages (501-550)
    ["Awadhi"]="Awadhi",
    ["Bagri"]="Bagri",
    ["Bajjika"]="Bajjika",
    ["Bundeli"]="Bundeli",
    ["Chhattisgarhi"]="Chhattisgarhi",
    ["Garhwali"]="Garhwali",
    ["Haryanvi"]="Haryanvi",
    ["Kangri"]="Kangri",
    ["Kumaoni"]="Kumaoni",
    ["Magahi"]="Magahi",
    ["Marwari"]="Marwari",
    ["Mewari"]="Mewari",
    ["Rajasthani"]="Rajasthani",
    ["Saraiki"]="Saraiki",
    ["Saurashtra"]="Saurashtra",
    ["Apatani"]="Apatani",
    ["Ao"]="Ao",
    ["Angami"]="Angami",
    ["Lepcha"]="Lepcha",
    ["Limbu"]="Limbu",
    ["Sherpa"]="Sherpa",
    ["Tamang"]="Tamang",
    ["Tharu"]="Tharu",
    ["Khowar"]="Khowar",
    ["Shina"]="Shina",
    ["Pohnpeian"]="Pohnpeian",
    ["Kosraean"]="Kosraean",
    ["Yapese"]="Yapese",
    ["Nauruan"]="Nauruan",
    ["Mokilese"]="Mokilese",
    ["Pingelapese"]="Pingelapese",
    ["Woleaian"]="Woleaian",
    ["Ulithian"]="Ulithian",
    ["Tumbuka"]="Tumbuka",
    ["Yao"]="Yao",
    ["Sena"]="Sena",
    ["Lomwe"]="Lomwe",
    ["Makonde"]="Makonde",
    ["Ndau"]="Ndau",
    ["Nyungwe"]="Nyungwe",
    ["Chuwabu"]="Chuwabu",
    ["Zuni"]="Zuni",
    ["Keres"]="Keres",
    ["Tewa"]="Tewa",
    ["Wampanoag"]="Wampanoag",
    ["Chinook Jargon"]="Chinook Jargon",
    ["Yurok"]="Yurok",
    ["Washo"]="Washo",
    ["Halkomelem"]="Halkomelem",
    ["Nuu-chah-nulth"]="Nuu-chah-nulth",

    ["Awa Pit"]="Awa Pit",
    ["Barí"]="Barí",
    ["Chiquitano"]="Chiquitano",
    ["Guambiano"]="Guambiano",
    ["Mapoyo"]="Mapoyo",
    ["Panare"]="Panare",
    ["Pemon"]="Pemon",
    ["Piapoco"]="Piapoco",
    ["Puinave"]="Puinave",
    ["Siona"]="Siona",
    ["Tucano"]="Tucano",
    ["Warao"]="Warao",
    ["Wayuu"]="Wayuu",
    ["Xavante"]="Xavante",
    ["Xerente"]="Xerente",
    ["Yagua"]="Yagua",
    ["Yanomami"]="Yanomami",
    ["Yanesha"]="Yanesha",
    ["Yine"]="Yine",
    ["Shuar"]="Shuar",
    ["Arvanitika"]="Arvanitika",
    ["Bats"]="Bats",
    ["Dalecarlian"]="Dalecarlian",
    ["Fala"]="Fala",
    ["Gorani"]="Gorani",
    ["Kildin Sami"]="Kildin Sami",
    ["Lule Sami"]="Lule Sami",
    ["Meänkieli"]="Meänkieli",
    ["Northern Frisian"]="Northern Frisian",
    ["Laz"]="Laz",
    ["Balti"]="Balti",
    ["Burushaski"]="Burushaski",
    ["Gojri"]="Gojri",
    ["Karbi"]="Karbi",
    ["Kinnauri"]="Kinnauri",
    ["Ladakhi"]="Ladakhi",
    ["Mandeali"]="Mandeali",
    ["Pnar"]="Pnar",
    ["Rangpuri"]="Rangpuri",
    ["Rengma"]="Rengma",
    ["Sema"]="Sema",
    ["Tangkhul"]="Tangkhul",
    ["Toto"]="Toto",
    ["Wancho"]="Wancho",
    ["Zeme"]="Zeme",
    ["Chittagonian"]="Chittagonian",
    ["Sylheti"]="Sylheti",
    ["Rohingya"]="Rohingya",
    ["Mru"]="Mru",
    ["Chakma"]="Chakma",
    ["Marma"]="Marma",
    ["Rakhine"]="Rakhine",
    ["Palaung"]="Palaung",
    ["Wa"]="Wa",
    ["Boro"]="Boro",
    ["Bhili"]="Bhili",
    ["Korku"]="Korku",
    ["Koya"]="Koya",
    ["Kui"]="Kui",
    ["Kuvi"]="Kuvi",
    ["Kolami"]="Kolami",
    ["Parji"]="Parji",
    ["Kurukh"]="Kurukh",
    ["Malto"]="Malto",
    ["Badaga"]="Badaga",
    ["Toda"]="Toda",
    ["Irula"]="Irula",
    ["Paniya"]="Paniya",
    ["Kodava"]="Kodava",
    ["Mundari"]="Mundari",
    ["Ho"]="Ho",
    ["Kharia"]="Kharia",
    ["Bubi"]="Bubi",
    ["Gamo"]="Gamo",
    ["Gedeo"]="Gedeo",
    ["Hadiyya"]="Hadiyya",
    ["Haya"]="Haya",
    ["Iraqw"]="Iraqw",
    ["Kipsigis"]="Kipsigis",
    ["Luba-Katanga"]="Luba-Katanga",
    ["Maba"]="Maba",
    ["Nandi"]="Nandi",
    ["Nyamwezi"]="Nyamwezi",
    ["Rendille"]="Rendille",
    ["Arosi"]="Arosi",
    ["Drehu"]="Drehu",
    ["Kapingamarangi"]="Kapingamarangi",
    ["Mangareva"]="Mangareva",
    ["Nukuoro"]="Nukuoro",
    ["Rennellese"]="Rennellese",
    ["Tuvaluan"]="Tuvaluan",
    ["West Futuna"]="West Futuna",
    ["Niuafo’ou"]="Niuafo’ou",
    ["Pileni"]="Pileni",
    ["Tikopia"]="Tikopia",
    ["Sikaiana"]="Sikaiana",
    ["Anuta"]="Anuta",
    ["Takuu"]="Takuu",
    ["Vaeakau-Taumako"]="Vaeakau-Taumako",
    ["Nakanai"]="Nakanai",
    -- 300-language expansion (701-1000); orthographic fallback engine.
    ["Yuracaré"]="Yuracaré",
    ["Amahuaca"]="Amahuaca",
    ["Andoque"]="Andoque",
    ["Apinayé"]="Apinayé",
    ["Arhuaco"]="Arhuaco",
    ["Awa-Cuaiquer"]="Awa-Cuaiquer",
    ["Bora"]="Bora",
    ["Cacua"]="Cacua",
    ["Carib"]="Carib",
    ["Chamicuro"]="Chamicuro",
    ["Cholón"]="Cholón",
    ["Movima"]="Movima",
    ["Cofán"]="Cofán",
    ["Coreguaje"]="Coreguaje",
    ["Desano"]="Desano",
    ["Emberá"]="Emberá",
    ["Guahibo"]="Guahibo",
    ["Hixkaryana"]="Hixkaryana",
    ["Huitoto"]="Huitoto",
    ["Ikpeng"]="Ikpeng",
    ["Iquito"]="Iquito",
    ["Jaqaru"]="Jaqaru",
    ["Kawésqar"]="Kawésqar",
    ["Kichwa"]="Kichwa",
    ["Kokama-Kokamilla"]="Kokama-Kokamilla",
    ["Kulina"]="Kulina",
    ["Leko"]="Leko",
    ["Machiguenga"]="Machiguenga",
    ["Matsés"]="Matsés",
    ["Munduruku"]="Munduruku",
    ["Murui"]="Murui",
    ["Nambikwara"]="Nambikwara",
    ["Nomatsigenga"]="Nomatsigenga",
    ["Omagua"]="Omagua",
    ["Páez"]="Páez",
    ["Palenquero"]="Palenquero",
    ["Pankararu"]="Pankararu",
    ["Piro"]="Piro",
    ["Qawasqar"]="Qawasqar",
    ["Resígaro"]="Resígaro",
    ["Shipibo-Konibo"]="Shipibo-Konibo",
    ["Tacana"]="Tacana",
    ["Tariana"]="Tariana",
    ["Ticuna"]="Ticuna",
    ["Trumai"]="Trumai",
    ["Urarina"]="Urarina",
    ["Yaminawa"]="Yaminawa",
    ["Yukpa"]="Yukpa",
    ["Záparo"]="Záparo",
    ["Chinook"]="Chinook",
    ["Alemannic Walser"]="Alemannic Walser",
    ["Alsatian"]="Alsatian",
    ["Angloromani"]="Angloromani",
    ["Arbëreshë"]="Arbëreshë",
    ["Arvanitic"]="Arvanitic",
    ["Astur-Leonese"]="Astur-Leonese",
    ["Balkan Romani"]="Balkan Romani",
    ["Bergamasque"]="Bergamasque",
    ["Berrichon"]="Berrichon",
    ["Bourguignon"]="Bourguignon",
    ["Brescian"]="Brescian",
    ["Campidanian Sardinian"]="Campidanian Sardinian",
    ["Carpathian Rusyn"]="Carpathian Rusyn",
    ["Cimbrian"]="Cimbrian",
    ["Cisalpine"]="Cisalpine",
    ["Dalecarlian Swedish"]="Dalecarlian Swedish",
    ["Emilian"]="Emilian",
    ["Faetar"]="Faetar",
    ["Flemish"]="Flemish",
    ["Franco-Provençal"]="Franco-Provençal",
    ["Franco-Canadian French"]="Franco-Canadian French",
    ["Gallo-Italic"]="Gallo-Italic",
    ["Gallo-Romance"]="Gallo-Romance",
    ["Gardiol"]="Gardiol",
    ["Griko"]="Griko",
    ["Jèrriais"]="Jèrriais",
    ["Judeo-Italian"]="Judeo-Italian",
    ["Jutish"]="Jutish",
    ["Kashubian Slovincian"]="Kashubian Slovincian",
    ["Languedocien"]="Languedocien",
    ["Ligurian Genoese"]="Ligurian Genoese",
    ["Lombard Western"]="Lombard Western",
    ["Lorrain"]="Lorrain",
    ["Lusatian"]="Lusatian",
    ["Mòcheno Fersentaler"]="Mòcheno Fersentaler",
    ["Moldovan"]="Moldovan",
    ["Monegasque"]="Monegasque",
    ["Moselle Franconian"]="Moselle Franconian",
    ["Neapolitan-Calabrian"]="Neapolitan-Calabrian",
    ["Norman French"]="Norman French",
    ["Old Church Slavonic"]="Old Church Slavonic",
    ["Old English"]="Old English",
    ["Old Norse"]="Old Norse",
    ["Picard Walloon"]="Picard Walloon",
    ["Poitou-Saintongeais"]="Poitou-Saintongeais",
    ["Ponthieu"]="Ponthieu",
    ["Sassarese"]="Sassarese",
    ["Saterlandic"]="Saterlandic",
    ["Shetlandic"]="Shetlandic",
    ["South Estonian"]="South Estonian",
    ["Southern Sami"]="Southern Sami",
    ["Tarantino"]="Tarantino",
    ["Tornedalen Finnish"]="Tornedalen Finnish",
    ["Trentino"]="Trentino",
    ["Valdôtain"]="Valdôtain",
    ["West Frisian Hindeloopen"]="West Frisian Hindeloopen",
    ["Yola"]="Yola",
    ["Zazaki Northern"]="Zazaki Northern",
    ["Zazaki Southern"]="Zazaki Southern",
    ["Zarphatic Judeo-French"]="Zarphatic Judeo-French",
    ["Zemgalian"]="Zemgalian",
    ["Aari"]="Aari",
    ["Abui"]="Abui",
    ["Achang"]="Achang",
    ["Adi"]="Adi",
    ["Aghwan"]="Aghwan",
    ["Aklanon Inabaknon"]="Aklanon Inabaknon",
    ["Alutor"]="Alutor",
    ["Amdo Tibetan"]="Amdo Tibetan",
    ["Anong"]="Anong",
    ["Arakanese"]="Arakanese",
    ["Armenian Hamshen"]="Armenian Hamshen",
    ["Assamese Goalpariya"]="Assamese Goalpariya",
    ["Atong"]="Atong",
    ["Bai"]="Bai",
    ["Balti Shina"]="Balti Shina",
    ["Banggai"]="Banggai",
    ["Banjarese Hulu"]="Banjarese Hulu",
    ["Bargam"]="Bargam",
    ["Bashkir Mishar"]="Bashkir Mishar",
    ["Batsbi"]="Batsbi",
    ["Bawm"]="Bawm",
    ["Bena"]="Bena",
    ["Bhadrawahi"]="Bhadrawahi",
    ["Bhatri"]="Bhatri",
    ["Bikol Central"]="Bikol Central",
    ["Bima"]="Bima",
    ["Bishnupriya Manipuri"]="Bishnupriya Manipuri",
    ["Bodo Parja"]="Bodo Parja",
    ["Brahui Sarawani"]="Brahui Sarawani",
    ["Brokpa"]="Brokpa",
    ["Bunak"]="Bunak",
    ["Burmese Tavoyan"]="Burmese Tavoyan",
    ["Burushaski Hunza"]="Burushaski Hunza",
    ["Cao Lan"]="Cao Lan",
    ["Chak"]="Chak",
    ["Chambeali"]="Chambeali",
    ["Chantyal"]="Chantyal",
    ["Chavchuven"]="Chavchuven",
    ["Chepang"]="Chepang",
    ["Chin Falam"]="Chin Falam",
    ["Chin Hakha"]="Chin Hakha",
    ["Chin Mizo"]="Chin Mizo",
    ["Chin Tedim"]="Chin Tedim",
    ["Chiru"]="Chiru",
    ["Chokri"]="Chokri",
    ["Chothe"]="Chothe",
    ["Churahi"]="Churahi",
    ["Dafla"]="Dafla",
    ["Daga"]="Daga",
    ["Daju"]="Daju",
    ["Darai"]="Darai",
    ["Darma"]="Darma",
    ["Deori"]="Deori",
    ["Dhimal"]="Dhimal",
    ["Dimasa"]="Dimasa",
    ["Dirang Monpa"]="Dirang Monpa",
    ["Dulong"]="Dulong",
    ["Eastern Tamang"]="Eastern Tamang",
    ["Eastern Kayah"]="Eastern Kayah",
    ["Ersu"]="Ersu",
    ["Galo"]="Galo",
    ["Gangte"]="Gangte",
    ["Garo A·we"]="Garo A·we",
    ["Gurung"]="Gurung",
    ["Hajong"]="Hajong",
    ["Halbi"]="Halbi",
    ["Hani Bisu"]="Hani Bisu",
    ["Harauti"]="Harauti",
    ["Hmar"]="Hmar",
    ["Hrangkhol"]="Hrangkhol",
    ["Idu Mishmi"]="Idu Mishmi",
    ["Jirel"]="Jirel",
    ["Juang"]="Juang",
    ["Kachari"]="Kachari",
    ["Kachin Jinghpaw"]="Kachin Jinghpaw",
    ["Kagate"]="Kagate",
    ["Kalasha"]="Kalasha",
    ["Kamang"]="Kamang",
    ["Kani"]="Kani",
    ["Karbi Amri"]="Karbi Amri",
    ["Abidji"]="Abidji",
    ["Afade"]="Afade",
    ["Aghem"]="Aghem",
    ["Aja-Gbe"]="Aja-Gbe",
    ["Alaba"]="Alaba",
    ["Alur"]="Alur",
    ["Amba"]="Amba",
    ["Anii"]="Anii",
    ["Arbore"]="Arbore",
    ["Asa"]="Asa",
    ["Baka"]="Baka",
    ["Bakossi"]="Bakossi",
    ["Bamileke"]="Bamileke",
    ["Banda"]="Banda",
    ["Bangi"]="Bangi",
    ["Banyun"]="Banyun",
    ["Bariba"]="Bariba",
    ["Bassa Vah"]="Bassa Vah",
    ["Bafaw-Balong"]="Bafaw-Balong",
    ["Babanki"]="Babanki",
    ["Bakweri"]="Bakweri",
    ["Bandi"]="Bandi",
    ["Bété Gagnoa"]="Bété Gagnoa",
    ["Biafada"]="Biafada",
    ["Bilen"]="Bilen",
    ["Birwa"]="Birwa",
    ["Bisa"]="Bisa",
    ["Boko"]="Boko",
    ["Boma"]="Boma",
    ["Bomwali"]="Bomwali",
    ["Bondei"]="Bondei",
    ["Bongo"]="Bongo",
    ["Bube"]="Bube",
    ["Buduma"]="Buduma",
    ["Bulu"]="Bulu",
    ["Chaha"]="Chaha",
    ["Daba"]="Daba",
    ["Dahalo"]="Dahalo",
    ["Daju Darfur"]="Daju Darfur",
    ["Dazaga"]="Dazaga",
    ["Dendi"]="Dendi",
    ["Didinga"]="Didinga",
    ["Dizi"]="Dizi",
    ["Doyayo"]="Doyayo",
    ["Dugun"]="Dugun",
    ["Ega"]="Ega",
    ["Ejagham"]="Ejagham",
    ["Ekajuk"]="Ekajuk",
    ["Ekpeye"]="Ekpeye",
    ["Engenni"]="Engenni",
    ["Enwan"]="Enwan",
    ["Esan"]="Esan",
    ["Ewondo"]="Ewondo",
    ["Fali"]="Fali",
    ["Fang"]="Fang",
    ["Fipa"]="Fipa",
    ["Gbagyi"]="Gbagyi",
    ["Gbaya"]="Gbaya",
    ["Gikyode"]="Gikyode",
    ["Gola"]="Gola",
    ["Gude"]="Gude",
    ["Gumuz"]="Gumuz",
    ["Gurma"]="Gurma",
    ["Gusii"]="Gusii",
    ["Gwere"]="Gwere",
    ["Hamar"]="Hamar",
    ["Hehe"]="Hehe",
    ["Hemba"]="Hemba",
    ["Holoholo"]="Holoholo",
    ["Ik"]="Ik",
    ["Isoko"]="Isoko",
    ["Jju"]="Jju",
    ["Jukun"]="Jukun",
    ["Kabwa"]="Kabwa",
    ["Kafa"]="Kafa",
    ["Kakwa"]="Kakwa",
    ["Kamuku"]="Kamuku",
    ["Kanembu"]="Kanembu",
    ["Karamojong"]="Karamojong",
    ["Karekare"]="Karekare",
    ["Kera"]="Kera",
    ["Kerewe"]="Kerewe",
    ["Kisi"]="Kisi",
    ["Konso"]="Konso",
    ["Kuria"]="Kuria",
    ["Lega"]="Lega",
    ["Lendu"]="Lendu",
    ["Anuta Tikopia"]="Anuta Tikopia",
    ["Bislama Rural"]="Bislama Rural",
    ["East Futuna"]="East Futuna",
    ["East Uvean"]="East Uvean",
    ["Fagauvea"]="Fagauvea",
    ["Futunan"]="Futunan",
    ["Iaai"]="Iaai",
    ["Ifira-Mele"]="Ifira-Mele",
    ["Kapingamarangi Pohnpeic"]="Kapingamarangi Pohnpeic",
    ["Lau"]="Lau",
    ["Lifu"]="Lifu",
    ["Mele-Fila"]="Mele-Fila",
    ["Mota"]="Mota",
    ["Nukuoro Polynesian"]="Nukuoro Polynesian",
    ["Pijin"]="Pijin",
    ["Raga"]="Raga",
    ["Rennell-Bellona"]="Rennell-Bellona",
    ["Sa'a"]="Sa'a",
    ["Sikaiana Polynesian"]="Sikaiana Polynesian",
    ["Söl"]="Söl",
    ["Tahitian Austral"]="Tahitian Austral",
    ["Tongan Niuafo'ou"]="Tongan Niuafo'ou",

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
    local p, f = { ui="English", defLang="English", nlen="Eighth (240)", npitch="C4", out="Japanese X-SAMPA", autoins=1, wlyr=1, vib=0, dyn=1, smart=1 }, io.open(prefPath(), "r")
    if f then for ln in f:lines() do local k, v = ln:match("^([^=]+)=(.*)$"); if k then p[k] = (k=="autoins" or k=="wlyr" or k=="vib" or k=="dyn" or k=="smart") and (tonumber(v) or p[k]) or v end end; f:close() end
    return p
end

local function savePrefs(p) local f = io.open(prefPath(), "w"); if f then for k, v in pairs(p) do f:write(k .. "=" .. tostring(v) .. "\n") end; f:close() end end
local function dictPath() return (os.getenv("TEMP") or os.getenv("TMP") or ".") .. "\\kotoba_omni_dictionary.txt" end
local function loadDictionaryText()
    local f = io.open(dictPath(), "r")
    if not f then return "# One entry per line: Language|word=phonemes\n# Use *|word=phonemes for every language.\n# Use / between note syllables. Example: English|hello=h e / l o\n" end
    local t = f:read("*a") or ""; f:close(); return t
end
local function saveDictionaryText(t)
    local f = io.open(dictPath(), "w")
    if f then f:write(t or ""); f:close(); return true end
    return false
end
local function parseDictionary(t)
    customPronunciations = {}
    for line in (t or ""):gmatch("[^\r\n]+") do
        local entry = line:match("^%s*([^#].-)%s*$")
        if entry then
            local lhs, ph = entry:match("^(.-)=(.-)$")
            if lhs and ph and ph:match("%S") then
                local lang, word = lhs:match("^(.-)|(.+)$")
                if not lang then lang, word = "*", lhs end
                lang, word = lang:match("^%s*(.-)%s*$"), word:match("^%s*(.-)%s*$")
                if word ~= "" then customPronunciations[lang:lower() .. "|" .. word:lower()] = ph:match("^%s*(.-)%s*$") end
            end
        end
    end
end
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

-- v10.6 multilingual target routing:
-- English keeps its direct Mandarin G2P; Hangul now uses native syllable
-- decomposition for every non-Japanese target; Spanish uses direct syllable
-- analysis for every non-Japanese target. Their tagged source inventories are
-- adapted here to the selected English/Korean/Chinese/Spanish voicebank map.
local sysMaps = {
    -- These are target-bank inventories, not source-language translations.
    -- Every source engine is normalized through this table when the user
    -- selects English, Korean, Spanish, or Chinese X-SAMPA.
    -- English ARPAbet-like X-SAMPA inventory. Keep multi-symbol values as
    -- whitespace-separated phonemes; convertSystem expands them safely.
    ["English X-SAMPA"] = {
        a="A:", i="i:", M="u:", e="e", o="O:",
        ["N\\"]="N", ["4"]="r", ["p\\"]="f", C="h", J="n j",
        ts="t s", dz="d z", tS="tS", dZ="dZ", S="S", Z="Z",
        j="j", w="w", h="h", b="b", d="d", g="g", k="k", m="m", n="n", p="p", s="s", t="t", z="z",
        Q="Sil", N="N", l="l", r="r", f="f", x="h", v="v", B="b", D="d", G="g", T="T", pH="p", tH="t", kH="k", tsH="ts", tSH="tS", SHR="S"
    },
    ["English X-SAMPA (FOR V4 AND LATER VOICEBANKS)"] = {
        a="V", i="i:", M="U", e="e", o="O:",
        ["N\\"]="N", ["4"]="r", ["p\\"]="f", C="h", J="n j",
        ts="t s", dz="d z", tS="tS", dZ="dZ", S="S", Z="Z",
        j="j", w="w", h="h", b="b", d="d", g="g", k="k", m="m", n="n", p="p", s="s", t="t", z="z",
        Q="Sil", N="N", l="l", r="r", f="f", x="h", v="v", B="b", D="d", G="g", T="T", pH="p", tH="t", kH="k", tsH="ts", tSH="tS", SHR="S"
    },
    ["Korean X-SAMPA"] = {
        a="a", i="i", M="u", e="e", o="o",
        ["N\\"]="Np", ["4"]="r", ["p\\"]="f", C="h", J="n j",
        ts="t s", dz="z", tS="ch", dZ="c", S="sh", Z="c",
        j="j", w="w", h="h", b="b", d="d", g="g", k="k", m="m", n="n", p="p", s="s", t="t", z="z", N="Np", pH="p", tH="t", kH="k", tsH="ts", tSH="ch", SHR="sh"
    },
    -- Mandarin-oriented Chinese voicebanks distinguish aspiration with _h.
    -- The old compound spellings were inconsistent with the bank inventory;
    -- use explicit X-SAMPA consonants and aspiration markers instead.
    ["Chinese X-SAMPA"] = {
        -- Mandarin initials/finals from the supplied phoneme guide. This table
        -- accepts the intermediate phones emitted by every source-language
        -- engine, plus complete Mandarin finals assembled below.
        a="a", i="i", M="u", e="7", o="o", y="y", v="y",
        ["N\\"]="N", ["4"]="z`", ["p\\"]="f", C="x", J="n",
        ts="ts", dz="ts", tS="ts`_h", dZ="ts`", S="s`", SHR="s`", Z="s`",
        j="j", w="w", h="x", b="p", d="t", g="k", k="k_h",
        m="m", n="n", p="p_h", s="s", t="t_h", z="ts", N="N",
        l="l", r="z`", f="f", B="p", D="t", G="k", x="x",
        pH="p_h", tH="t_h", kH="k_h", tsH="ts_h", tSH="ts`_h",
        -- Complete finals used by the supplied Mandarin chart.
        aI="aI", ei="ei", AU="AU", ["@U"]="@U", ia="ia", ["iE_r"]="iE_r",
        iAU="iAU", ["i@U"]="i@U", ua="ua", uo="uo", uaI="uaI", uei="uei",
        ["a_n"]="a_n", ["@_n"]="@_n", ["i_n"]="i_n", ["iE_n"]="iE_n",
        ["ua_n"]="ua_n", ["u@_n"]="u@_n", ["y_n"]="y_n", ["y{_n"]="y{_n",
        AN="AN", ["@N"]="@N", iN="iN", iAN="iAN", uAN="uAN", ["u@N"]="u@N",
        UN="UN", iUN="iUN", yE_r="yE_r"
    },
    ["Spanish X-SAMPA"] = {
        a="a", i="i", M="u", e="e", o="o",
        ["N\\"]="N", ["4"]="r", ["p\\"]="f", C="x", J="J",
        ts="t s", dz="d", tS="tS", dZ="dZ", S="s", Z="j\\",
        j="j", w="w", h="x", b="b", d="d", g="g", k="k", m="m", n="n", p="p", s="s", t="t", z="s", N="N", l="l", r="r", f="f", x="x", pH="p", tH="t", kH="k", tsH="ts", tSH="tS", SHR="s"
    }
}

local sysDefV = {
    ["English X-SAMPA"]       = "@",
    ["English X-SAMPA (FOR V4 AND LATER VOICEBANKS)"] = "@",
    ["Korean X-SAMPA"]        = "M",
    ["Chinese X-SAMPA"]       = "a",
    ["Spanish X-SAMPA"]       = "a"
}

local function convertSystem(qList, sys, isJpn)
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

    -- 1b. Universal Non-Japanese Syllable Cleanup (applies to ALL non-Japanese X-SAMPA dropdowns)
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
        if (sys == "Chinese X-SAMPA" and ph:sub(1, 4) == "@CN@") then
            out[#out+1] = ph:sub(5)
        elseif (ph:sub(1, 4) == "@KR@" or ph:sub(1, 4) == "@ES@") then
            local sourceTag = ph:sub(1, 4)
            -- A native source engine may already have produced the exact target
            -- inventory. Preserve it verbatim (after validating allowed symbols).
            if (sourceTag == "@KR@" and sys == "Korean X-SAMPA")
                or (sourceTag == "@ES@" and sys == "Spanish X-SAMPA") then
                local allowed
                if sys == "Korean X-SAMPA" then
                allowed={a=1,ja=1,["7"]=1,j7=1,o=1,jo=1,u=1,u7=1,ju=1,M=1,i=1,e=1,je=1,oa=1,ue=1,ui=1,Mi=1,
                    g=1,["g'"]=1,n=1,d=1,["d'"]=1,r=1,l=1,m=1,b=1,["b'"]=1,s=1,["s'"]=1,sh=1,["sh'"]=1,N=1,c=1,["c'"]=1,ch=1,k=1,t=1,p=1,h=1,
                    gp=1,np=1,dp=1,rp=1,mp=1,bp=1,Np=1}
            else
                allowed={a=1,e=1,i=1,o=1,u=1,I=1,U=1,j=1,w=1,p=1,t=1,k=1,b=1,d=1,g=1,B=1,D=1,G=1,tS=1,f=1,T=1,s=1,x=1,m=1,n=1,J=1,l=1,r=1,rr=1,L=1,["j\\"]=1}
            end
            local clean,hasVowel={},false
            local vowelTokens={a=1,e=1,i=1,o=1,u=1,I=1,U=1,M=1,["7"]=1,ja=1,je=1,j7=1,jo=1,ju=1,oa=1,u7=1,ue=1,ui=1,Mi=1}
            for token in ph:sub(5):gmatch("%S+") do
                if allowed[token] then
                    clean[#clean+1]=token
                    if vowelTokens[token] then hasVowel=true end
                end
            end
                if #clean==0 or not hasVowel then clean={"a"} end
                out[#out+1]=table.concat(clean," ")
            else
                -- Convert native Korean/Spanish phones into the plugin's compact
                -- intermediate inventory, then through the selected target map.
                -- This retains Hangul batchim and Spanish allophones long enough
                -- to make target-specific choices (notably Mandarin aspiration).
                local sourcePhones = {}
                local koreanMap = {
                    a="a",ja="j a",["7"]="e",j7="j e",o="o",jo="j o",u="M",u7="M e",
                    M="M",i="i",e="e",je="j e",oa="o a",ue="M e",ui="M i",ju="j M",Mi="M i",
                    g="g",["g'"]="g",n="n",d="d",["d'"]="d",r="4",l="4",m="m",b="b",["b'"]="b",
                    s="s",["s'"]="s",sh="S",["sh'"]="S",N="N",c="ts",["c'"]="ts",ch="tS",
                    k="k",t="t",p="p",h="h",gp="k",np="n",dp="t",rp="4",mp="m",bp="p",Np="N"
                }
                local spanishMap = {
                    a="a",e="e",i="i",o="o",u="M",I="i",U="M",j="j",w="w",
                    p="p",t="t",k="k",b="b",B="b",d="d",D="d",g="g",G="g",
                    f="f",T="t",s="s",x="C",m="m",n="n",J="J",l="l",r="4",rr="4",
                    tS="tS",["j\\"]="j"
                }
                local srcMap = sourceTag == "@KR@" and koreanMap or spanishMap
                for token in ph:sub(5):gmatch("%S+") do
                    local mapped = srcMap[token]
                    if mapped then for part in mapped:gmatch("%S+") do sourcePhones[#sourcePhones+1]=part end end
                end
                local targetPhones, ti = {}, 1
                while ti <= #sourcePhones do
                    local token, nxt = sourcePhones[ti], sourcePhones[ti+1]
                    local seq = sys == "Chinese X-SAMPA" and ({["j M"]="v",["a i"]="aI",["e i"]="ei",["a u"]="AU",["o u"]="@U",["a n"]="a_n",["e n"]="@_n",["i n"]="i_n",["a N"]="AN",["e N"]="@N",["i N"]="iN",["u N"]="UN"})[token.." "..tostring(nxt)] or nil
                    if seq then targetPhones[#targetPhones+1]=seq; ti=ti+2
                    elseif mp[token] then targetPhones[#targetPhones+1]=mp[token]; ti=ti+1
                    else ti=ti+1 end
                end
                local clean, hasVowel = {}, false
                for _, token in ipairs(targetPhones) do
                    for part in token:gmatch("%S+") do
                        if clean[#clean] ~= part then clean[#clean+1]=part end
                        if part:match("[aeiouAEIOUMQ@7Vv]") then hasVowel=true end
                    end
                end
                if not hasVowel then clean[#clean+1]=sysDefV[sys] or "a" end
                out[#out+1]=table.concat(clean," ")
            end
        else
        local tk, tokens = {}, {}
        for t in ph:gmatch("%S+") do tokens[#tokens+1] = t end
        local ti = 1
        while ti <= #tokens do
            local t, nxt = tokens[ti], tokens[ti+1]
            -- Reassemble common diphthongs and nasal finals emitted as separate
            -- intermediate phones. These correspond to the final inventory in
            -- the supplied Mandarin chart and improve every source language.
            local cn3 = sys == "Chinese X-SAMPA" and tokens[ti+2] or nil
            local cnSeq3 = sys == "Chinese X-SAMPA" and ({
                ["i a u"]="iAU", ["i o u"]="i@U", ["u a i"]="uaI",
                ["u a n"]="ua_n", ["i a n"]="iE_n", ["i e n"]="iE_n",
                ["i a N\\"]="iAN", ["u a N\\"]="uAN", ["i u N\\"]="iUN"
            })[t .. " " .. tostring(nxt) .. " " .. tostring(cn3)] or nil
            local cnSeq2 = sys == "Chinese X-SAMPA" and ({
                ["a i"]="aI", ["e i"]="ei", ["a u"]="AU", ["a o"]="AU", ["o u"]="@U",
                ["i a"]="ia", ["i e"]="iE_r", ["i o"]="i@U",
                ["u a"]="ua", ["u o"]="uo", ["u e"]="uei", ["u i"]="uei",
                ["a n"]="a_n", ["e n"]="@_n", ["i n"]="i_n", ["i e n"]="iE_n",
                ["a N\\"]="AN", ["e N\\"]="@N", ["i N\\"]="iN",
                ["u N\\"]="UN", ["u a N\\"]="uAN", ["i a N\\"]="iAN",
                ["u o N\\"]="UN", ["j M"]="v"
            })[t .. " " .. tostring(nxt)] or nil
            if cnSeq3 then
                tk[#tk+1] = cnSeq3
                ti = ti + 3
            elseif cnSeq2 then
                tk[#tk+1] = cnSeq2
                ti = ti + 2
            -- Mandarin ü is represented internally as the glide-vowel pair j M.
            -- Preserve it as the Chinese front-rounded vowel instead of /j u/.
            elseif sys == "Chinese X-SAMPA" and t == "j" and nxt == "M" then
                tk[#tk+1] = "v"
                ti = ti + 2
            elseif mp[t] then
                tk[#tk+1] = mp[t]
                ti = ti + 1
            elseif t:sub(-1) == "'" then
                local base = t:sub(1, -2)
                local mapped = mp[base]
                if mapped then
                    if sys == "Korean X-SAMPA" or sys == "Spanish X-SAMPA" or sys == "Chinese X-SAMPA" then
                        tk[#tk+1] = mapped
                    else
                        tk[#tk+1] = mapped .. " j"
                    end
                end
                ti = ti + 1
            else
                -- Never pass through an unmapped Japanese-only symbol into a
                -- non-Japanese voicebank. The vowel fallback below keeps notes valid.
                ti = ti + 1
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

        -- 4. Guarantee every note contains at least one valid vowel so VOCALOID never drops a note
        local hasVowel = false
        for _, sym in ipairs(clean) do
            if sym:match("[aeiouAEIOUMQ@7Vv]") then hasVowel = true; break end
        end
        if not hasVowel then
            clean[#clean+1] = sysDefV[sys] or "a"
        end

        -- 4b. Convert trailing Korean consonants into official Batchim (받침) symbols
        if sys == "Korean X-SAMPA" and #clean >= 2 then
            local batchim = { k="gp", g="gp", n="np", t="dp", d="dp", s="dp", r="rp", l="rp", m="mp", p="bp", b="bp", N="Np" }
            local last = clean[#clean]
            if not last:match("[aeiou7M]") and batchim[last] then
                clean[#clean] = batchim[last]
            end
        end

                -- 4c. Simplify illegal final consonant clusters for Spanish voicebanks (e.g. "s t" -> "s")
        if sys == "Spanish X-SAMPA" and #clean >= 3 then
            local vIdx = 0
            for idx = #clean, 1, -1 do
                if clean[idx]:match("[aeiou]") then vIdx = idx; break end
            end
            if vIdx > 0 and (#clean - vIdx) >= 2 then
                while #clean > vIdx + 1 do table.remove(clean) end
            end
        end
        -- 4d. Velar 'n' assimilation for English X-SAMPA
        if sys:find("^English X%-SAMPA") and #clean >= 2 then
            local joined = table.concat(clean, " "):gsub("n ([kg])", "N %1")
            clean = {}
            for s in joined:gmatch("%S+") do clean[#clean+1] = s end
        end

        out[#out+1] = table.concat(clean, " ")
        end
    end
    return out
end

local locK = {"t","sec1","lyr","srch","am","eu","as","af","sec2","sys","sty","len","pit","def","ui","ins","wlyr","vib","dyn","prev","rst","rstMsg","abt"}
local locD = {
    English = {"✦ KOTOBA OMNIVERSE v14.0 // 1000 LANGS [%s] ✦","━━━ 🎤 LYRIC & LANGUAGE ENGINE ━━━","▸ Lyrics  (%d notes | '-' Hold | [ISO])","🔎 Quick Search  (Name, Native, or ISO)","🌎 Americas  (177)","🌍 Europe  (213)","🌏 Asia & Pacific  (364)","🌍 Africa & Middle East  (246)","━━━ 🎛️ SYNTHESIS & PREFERENCES ━━━","🗣️ Phoneme System","🎭 Vocal Style","⏱️ Auto-Note Length","🎵 Starting Pitch  (e.g. C4, F#3)","⭐ Default Language  (Saved)","🌐 UI / Idioma / Langue / Sprache / Lingua / Wika / 界面 / 言語 / 언어","✨ Auto-insert missing notes","📝 Write readable syllables to note lyrics (makes the shit understandable for basic humans)","〰️ Auto-vibrato on long notes","🎚️ Auto-dynamics (velocity)","🔍 Preview Phonemes Only (Review Before Applying)","🔄 Reset Preferences to Default","All Kotoba OMNIVERSE preferences have been reset to default!","ℹ️ Show About & Quick Guide"},
    ["Español"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000 IDIOMAS [%s] ✦","━━━ 🎤 MOTOR DE LETRAS E IDIOMAS ━━━","▸ Letra  (%d notas | '-' Alargar | [ISO])","🔎 Búsqueda Rápida  (Nombre o ISO)","🌎 América  (177)","🌍 Europa  (213)","🌏 Asia y Pacífico  (364)","🌍 África y Medio Oriente  (246)","━━━ 🎛️ SÍNTESIS Y PREFERENCIAS ━━━","🗣️ Sistema de Fonemas","🎭 Estilo Vocal","⏱️ Duración Auto-Nota","🎵 Tono Inicial  (ej. C4, F#3)","⭐ Idioma Predeterminado  (Guardado)","🌐 Idioma de Interfaz / UI Language","✨ Auto-insertar notas faltantes","📝 Escribir sílabas legibles en las notas","〰️ Auto-vibrato en notas largas","🎚️ Auto-dinámica (velocidad)","🔍 Vista Previa de Fonemas (No Editar Notas)","🔄 Restablecer Preferencias por Defecto","¡Todas las preferencias de Kotoba OMNIVERSE se han restablecido!","ℹ️ Mostrar Acerca de y Guía Rápida"},
    ["中文"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000种语言 [%s] ✦","━━━ 🎤 歌词与多语言引擎 ━━━","▸ 歌词输入  (%d 音符 | '-' 延音 | [ISO])","🔎 快速搜索语言  (语言名 / 原文 / ISO)","🌎 美洲地区  (177)","🌍 欧洲地区  (213)","🌏 亚洲及太平洋  (364)","🌍 非洲及中东  (246)","━━━ 🎛️ 合成参数与偏好设置 ━━━","🗣️ 音素输出系统","🎭 演唱风格","⏱️ 自动插入音符长度","🎵 起始音高  (例如 C4, F#3)","⭐ 默认语言  (自动保存)","🌐 界面语言 / UI Language","✨ 自动插入缺失音符","📝 将可读音节写入音符歌词","〰️ 长音自动添加颤音","🎚️ 自动力度曲线 (Dynamics)","🔍 仅预览音素（不修改音符）","🔄 重置所有偏好设置为默认","Kotoba OMNIVERSE 的所有偏好设置已重置为默认值！","ℹ️ 显示关于与快速指南"},
    ["日本語"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000言語 [%s] ✦","━━━ 🎤 歌詞＆多言語エンジン ━━━","▸ 歌詞入力  (%d ノート | '-' 伸ばす | [ISO])","🔎 クイック言語検索  (言語名 / 原語 / ISO)","🌎 アメリカ大陸  (177)","🌍 ヨーロッパ  (213)","🌏 アジア・太平洋  (364)","🌍 アフリカ・中東  (246)","━━━ 🎛️ 合成設定＆プリファレンス ━━━","🗣️ 音素システム","🎭 ボーカルスタイル","⏱️ 自動挿入ノート長","🎵 開始音程  (例: C4, F#3)","⭐ デフォルト言語  (保存済)","🌐 表示言語 / UI Language","✨ 不足ノートを自動挿入","📝 読みやすい音節をノート歌詞に書き込む","〰️ ロングノートに自動ビブラート","🎚️ 自動ダイナミクス (ベロシティ)","🔍 音素のみプレビュー（ノートを編集しない）","🔄 設定をデフォルトにリセット","Kotoba OMNIVERSE のすべての設定が初期値にリセットされました！","ℹ️ バージョン情報とクイックガイドを表示"},
    ["한국어"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000개 언어 [%s] ✦","━━━ 🎤 가사 및 다국어 엔진 ━━━","▸ 가사 입력  (%d 노트 | '-' 장음 | [ISO])","🔎 빠른 언어 검색  (언어명 / 원어 / ISO)","🌎 아메리카  (177)","🌍 유럽  (213)","🌏 아시아 및 태평양  (364)","🌍 아프리카 및 중동  (246)","━━━ 🎛️ 합성 옵션 및 환경설정 ━━━","🗣️ 음소 시스템","🎭 보컬 스타일","⏱️ 자동 삽입 노트 길이","🎵 시작 음정  (예: C4, F#3)","⭐ 기본 언어  (저장됨)","🌐 인터페이스 언어 / UI Language","✨ 부족한 노트 자동 삽입","📝 읽기 쉬운 음절을 노트 가사에 기록","〰️ 긴 노트에 자동 비브라토","🎚️ 자동 다이내믹스 (벨로시티)","🔍 음소 미리보기만 실행 (노트 수정 안 함)","🔄 환경설정 기본값으로 초기화","모든 Kotoba OMNIVERSE 환경설정이 기본값으로 초기화되었습니다!","ℹ️ 정보 및 빠른 가이드 표시"},
    ["Français"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000 LANGUES [%s] ✦","━━━ 🎤 MOTEUR DE PAROLES ET LANGUES ━━━","▸ Paroles  (%d notes | '-' Tenir | [ISO])","🔎 Recherche Rapide  (Nom, Natif ou ISO)","🌎 Amériques  (177)","🌍 Europe  (213)","🌏 Asie et Pacifique  (364)","🌍 Afrique et Moyen-Orient  (246)","━━━ 🎛️ SYNTHÈSE ET PRÉFÉRENCES ━━━","🗣️ Système de Phonèmes","🎭 Style Vocal","⏱️ Durée Auto des Notes","🎵 Hauteur Initiale  (ex. C4, F#3)","⭐ Langue par Défaut  (Sauvegardée)","🌐 Langue de l'Interface / UI Language","✨ Insérer auto. les notes manquantes","📝 Écrire les syllabes lisibles sur les notes","〰️ Auto-vibrato sur les notes longues","🎚️ Auto-dynamique (vélocité)","🔍 Aperçu des Phonèmes (Ne Pas Modifier les Notes)","🔄 Réinitialiser les Préférences par Défaut","Toutes les préférences de Kotoba OMNIVERSE ont été réinitialisées !","ℹ️ Afficher À Propos & Guide Rapide"},
    ["Deutsch"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000 SPRACHEN [%s] ✦","━━━ 🎤 TEXT- & SPRACH-ENGINE ━━━","▸ Liedtext  (%d Noten | '-' Halten | [ISO])","🔎 Schnellsuche  (Name, Nativ oder ISO)","🌎 Amerika  (177)","🌍 Europa  (213)","🌏 Asien & Pazifik  (364)","🌍 Afrika & Naher Osten  (246)","━━━ 🎛️ SYNTHESE & EINSTELLUNGEN ━━━","🗣️ Phonem-System","🎭 Gesangsstil","⏱️ Auto-Notenlänge","🎵 Starttonhöhe  (z. B. C4, F#3)","⭐ Standardsprache  (Gespeichert)","🌐 UI-Sprache / UI Language","✨ Fehlende Noten auto. einfügen","📝 Lesbare Silben in Notentext schreiben","〰️ Auto-Vibrato bei langen Noten","🎚️ Auto-Dynamik (Anschlagstärke)","🔍 Nur Phonem-Vorschau (Noten nicht bearbeiten)","🔄 Einstellungen auf Standard zurücksetzen","Alle Kotoba OMNIVERSE-Einstellungen wurden zurückgesetzt!","ℹ️ Über & Kurzanleitung anzeigen"},
    ["Filipino"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000 WIKA [%s] ✦","━━━ 🎤 MAKINA NG LIRIKO AT WIKA ━━━","▸ Liriko  (%d nota | '-' Pahabain | [ISO])","🔎 Mabilisang Hanap  (Pangalan o ISO)","🌎 Amerika  (177)","🌍 Europa  (213)","🌏 Asya at Pasipiko  (364)","🌍 Aprika at Gitnang Silangan  (246)","━━━ 🎛️ SINTESIS AT MGA PREPERENSYA ━━━","🗣️ Sistema ng Phoneme","🎭 Estilo ng Boses","⏱️ Auto-Haba ng Nota","🎵 Panimulang Tono  (hal. C4, F#3)","⭐ Default na Wika  (Naka-save)","🌐 Wika ng Interface / UI Language","✨ Auto-dagdag ng kulang na nota","📝 Isulat ang nababasang pantig sa mga nota","〰️ Auto-vibrato sa mahahabang nota","🎚️ Auto-dynamics (velocity)","🔍 I-preview Lang ang Phonemes (Huwag Baguhin ang Nota)","🔄 I-reset ang Mga Preperensya sa Default","Na-reset na sa default ang lahat ng preperensya ng Kotoba OMNIVERSE!","ℹ️ Ipakita ang Tungkol Dito at Gabay"},
     ["Italiano"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000 LINGUE [%s] ✦","━━━ 🎤 MOTORE TESTI E LINGUE ━━━","▸ Testo  (%d note | '-' Tieni | [ISO])","🔎 Ricerca Rapida  (Nome, Nativo o ISO)","🌎 Americhe  (177)","🌍 Europa  (213)","🌏 Asia e Pacifico  (364)","🌍 Africa e Medio Oriente  (246)","━━━ 🎛️ SINTESI E PREFERENZE ━━━","🗣️ Sistema Fonemi","🎭 Stile Vocale","⏱️ Durata Auto-Nota","🎵 Altezza Iniziale  (es. C4, F#3)","⭐ Lingua Predefinita  (Salvata)","🌐 Lingua Interfaccia / UI Language","✨ Inserisci auto. note mancanti","📝 Scrivi sillabe leggibili sulle note","〰️ Auto-vibrato sulle note lunghe","🎚️ Auto-dinamica (velocity)","🔍 Solo Anteprima Fonemi (Non Modificare le Note)","🔄 Ripristina Preferenze Predefinite","Tutte le preferenze di Kotoba OMNIVERSE sono state ripristinate!","ℹ️ Mostra Info e Guida Rapida"},
    ["Português"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000 IDIOMAS [%s] ✦","━━━ 🎤 MOTOR DE LETRAS E IDIOMAS ━━━","▸ Letra  (%d notas | '-' Estender | [ISO])","🔎 Busca Rápida  (Nome, Nativo ou ISO)","🌎 Américas  (177)","🌍 Europa  (213)","🌏 Ásia e Pacífico  (364)","🌍 África e Oriente Médio  (246)","━━━ 🎛️ SÍNTESE E PREFERÊNCIAS ━━━","🗣️ Sistema de Fonemas","🎭 Estilo Vocal","⏱️ Duração Auto-Nota","🎵 Tom Inicial  (ex. C4, F#3)","⭐ Idioma Padrão  (Salvo)","🌐 Idioma da Interface / UI Language","✨ Auto-inserir notas faltantes","📝 Escrever sílabas legíveis nas notas","〰️ Auto-vibrato em notas longas","🎚️ Auto-dinâmica (velocidade)","🔍 Apenas Pré-visualizar Fonemas (Não Editar Notas)","🔄 Redefinir Preferências para o Padrão","Todas as preferências do Kotoba OMNIVERSE foram redefinidas para o padrão!","ℹ️ Mostrar Sobre e Guia Rápido"},
    ["繁體中文"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000種語言 [%s] ✦","━━━ 🎤 歌詞與多語言引擎 ━━━","▸ 歌詞輸入  (%d 音符 | '-' 延音 | [ISO])","🔎 快速搜尋語言  (語言名 / 原文 / ISO)","🌎 美洲地區  (177)","🌍 歐洲地區  (213)","🌏 亞洲及太平洋  (364)","🌍 非洲及中東  (246)","━━━ 🎛️ 合成參數與偏好設定 ━━━","🗣️ 音素輸出系統","🎭 演唱風格","⏱️ 自動插入音符長度","🎵 起始音高  (例如 C4, F#3)","⭐ 預設語言  (自動儲存)","🌐 介面語言 / UI Language","✨ 自動插入缺失音符","📝 將可讀音節寫入音符歌詞","〰️ 長音自動添加顫音","🎚️ 自動力度曲線 (Dynamics)","🔍 僅預覽音素（不修改音符）","🔄 重設所有偏好設定為預設值","Kotoba OMNIVERSE 的所有偏好設定已重設為預設值！","ℹ️ 顯示關於與快速指南"},
    ["粵語"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000種語言 [%s] ✦","━━━ 🎤 歌詞同多語言引擎 ━━━","▸ 輸入歌詞  (%d 粒音符 | '-' 拖長 | [ISO])","🔎 快速搵語言  (語言名 / 原文 / ISO)","🌎 美洲地區  (177)","🌍 歐洲地區  (213)","🌏 亞洲及太平洋  (364)","🌍 非洲及中東  (246)","━━━ 🎛️ 合成設定同偏好 ━━━","🗣️ 音素輸出系統","🎭 唱腔風格","⏱️ 自動插入音符長度","🎵 起始音高  (例如 C4, F#3)","⭐ 預設語言  (已儲存)","🌐 介面語言 / UI Language","✨ 自動補返唔夠嘅音符","📝 將易讀音節寫入音符歌詞","〰️ 長音自動加顫音","🎚️ 自動力度曲線 (Dynamics)","🔍 淨係預覽音素（唔改音符）","🔄 重設所有偏好設定做預設值","Kotoba OMNIVERSE 嘅所有偏好設定已經重設做預設值！","ℹ️ 顯示關於同快速指南"},
    ["العربية"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000 لغة [%s] ✦","━━━ 🎤 محرك الكلمات واللغات ━━━","▸ الكلمات  (%d نوتات | '-' مد الصوت | [ISO])","🔎 بحث سريع  (الاسم أو الرمز ISO)","🌎 الأمريكتان  (177)","🌍 أوروبا  (213)","🌏 آسيا والمحيط الهادئ  (364)","🌍 إفريقيا والشرق الأوسط  (246)","━━━ 🎛️ التوليف والتفضيلات ━━━","🗣️ نظام الفونيمات","🎭 أسلوب الغناء","⏱️ الطول التلقائي للنوتة","🎵 الطبقة الصوتية الابتدائية  (مثل C4, F#3)","⭐ اللغة الافتراضية  (محفوظة)","🌐 لغة الواجهة / UI Language","✨ إضافة النوتات الناقصة تلقائياً","📝 كتابة المقاطع المقروءة في كلمات النوتات","〰️ اهتزاز تلقائي (Vibrato) للنوتات الطويلة","🎚️ ديناميكية تلقائية (السرعة)","🔍 معاينة الفونيمات فقط (دون تعديل النوتات)","🔄 إعادة ضبط التفضيلات إلى الافتراضي","تمت إعادة ضبط جميع تفضيلات Kotoba OMNIVERSE إلى الوضع الافتراضي!","ℹ️ عرض حول البرنامج والدليل السريع"},
    ["Русский"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000 ЯЗЫКОВ [%s] ✦","━━━ 🎤 ДВИЖОК ТЕКСТА И ЯЗЫКОВ ━━━","▸ Текст песни  (%d нот | '-' Тянуть | [ISO])","🔎 Быстрый поиск  (Название или ISO)","🌎 Америка  (177)","🌍 Европа  (213)","🌏 Азия и Океания  (364)","🌍 Африка и Ближний Восток  (246)","━━━ 🎛️ СИНТЕЗ И НАСТРОЙКИ ━━━","🗣️ Система фонем","🎭 Стиль вокала","⏱️ Длина авто-нот","🎵 Начальная нота  (напр. C4, F#3)","⭐ Язык по умолчанию  (Сохранён)","🌐 Язык интерфейса / UI Language","✨ Авто-вставка недостающих нот","📝 Записывать читаемые слоги в ноты","〰️ Авто-вибрато на длинных нотах","🎚️ Авто-динамика (velocity)","🔍 Только предпросмотр фонем (не менять ноты)","🔄 Сбросить настройки по умолчанию","Все настройки Kotoba OMNIVERSE сброшены до значений по умолчанию!","ℹ️ Показать О программе и Краткое руководство"},
    ["ไทย"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000 ภาษา [%s] ✦","━━━ 🎤 ระบบเนื้อร้องและภาษา ━━━","▸ เนื้อร้อง  (%d โน้ต | '-' ลากเสียง | [ISO])","🔎 ค้นหาภาษาด่วน  (ชื่อภาษา หรือ ISO)","🌎 อเมริกา  (177)","🌍 ยุโรป  (213)","🌏 เอเชียและแปซิฟิก  (364)","🌍 แอฟริกาและตะวันออกกลาง  (246)","━━━ 🎛️ การสังเคราะห์เสียงและการตั้งค่า ━━━","🗣️ ระบบหน่วยเสียง (Phoneme)","🎭 สไตล์เสียงร้อง","⏱️ ความยาวโน้ตอัตโนมัติ","🎵 ระดับเสียงเริ่มต้น  (เช่น C4, F#3)","⭐ ภาษาเริ่มต้น  (บันทึกแล้ว)","🌐 ภาษาหน้าจอ / UI Language","✨ เพิ่มโน้ตที่ขาดอัตโนมัติ","📝 เขียนพยางค์ที่อ่านง่ายลงในโน้ต","〰️ ใส่ลูกคอ (Vibrato) อัตโนมัติบนโน้ตยาว","🎚️ ไดนามิกอัตโนมัติ (Velocity)","🔍 แสดงตัวอย่างหน่วยเสียงเท่านั้น (ไม่แก้ไขโน้ต)","🔄 รีเซ็ตการตั้งค่าเป็นค่าเริ่มต้น","รีเซ็ตการตั้งค่าทั้งหมดของ Kotoba OMNIVERSE เป็นค่าเริ่มต้นแล้ว!","ℹ️ แสดงเกี่ยวกับโปรแกรมและคู่มือย่อ"},
    ["Tiếng Việt"] = {"✦ KOTOBA OMNIVERSE v14.0 // 1000 NGÔN NGỮ [%s] ✦","━━━ 🎤 BỘ XỬ LÝ LỜI BÀI HÁT & NGÔN NGỮ ━━━","▸ Lời bài hát  (%d nốt | '-' Kéo dài | [ISO])","🔎 Tìm nhanh ngôn ngữ  (Tên hoặc ISO)","🌎 Châu Mỹ  (177)","🌍 Châu Âu  (213)","🌏 Châu Á & Thái Bình Dương  (364)","🌍 Châu Phi & Trung Đông  (246)","━━━ 🎛️ TỔNG HỢP & TÙY CHỈNH ━━━","🗣️ Hệ thống âm vị (Phoneme)","🎭 Phong cách giọng hát","⏱️ Độ dài nốt tự động","🎵 Cao độ bắt đầu  (vd: C4, F#3)","⭐ Ngôn ngữ mặc định  (Đã lưu)","🌐 Ngôn ngữ giao diện / UI Language","✨ Tự động chèn nốt còn thiếu","📝 Ghi âm tiết dễ đọc vào lời nốt nhạc","〰️ Tự động ngân (Vibrato) cho nốt dài","🎚️ Tự động sắc thái (Velocity)","🔍 Chỉ xem trước âm vị (Không sửa nốt)","🔄 Đặt lại tùy chỉnh về mặc định","Tất cả tùy chỉnh của Kotoba OMNIVERSE đã được đặt lại về mặc định!","ℹ️ Hiện Giới thiệu & Hướng dẫn nhanh"}
}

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

local function phonemeGuideText(sys)
    local common = {
        "PHONEME PRONUNCIATION GUIDE",
        "English approximations are guides, not exact equivalences. Actual realization depends on the voicebank.",
        "",
        "VOWELS",
        "a = father (open a); e = bed; i = machine; o = Spanish/Italian-style pure o; u / M = food (M is system-specific).",
        "@ / 7 = the unstressed vowel in about; I = bit; U = book; V = strut; A = father/cat depending on system; O = thought.",
        "a: / A: / e: / i: / o: / O: / u: = lengthened vowel; ja/je/j7/jo/ju = y-glide plus the following vowel.",
        "",
        "CONSONANTS",
        "p b t d k g = familiar stop consonants; m n = as in man; f v = as in fine/vine; s z = sip/zip; h = hat.",
        "S / sh = sh in ship; Z = s in measure; tS / ch = ch in chin; dZ = j in jam; ts = ts in cats; dz = ds in adds.",
        "j = y in yes; w = we; l = light l; r / 4 = tapped or approximant r (4 is often the quick American butter flap).",
        "N / N\\ = ng in sing; J = ny in canyon; C = German ich-like sound; x = Scottish loch / Spanish jota.",
        "p_h / t_h / k_h / ts_h / tS_h = the consonant with a strong puff of air (aspiration).",
        "s` / z` / s\\ = tongue curled or retracted sh/s-like sounds; rr = rolled r; L = palatal l (lli-like).",
        "gp / np / dp / rp / mp / bp = Korean-style final consonant (batchim) codes; Sil / Q = silence.",
        "",
        "SYSTEM SELECTED: " .. tostring(sys),
        "Japanese X-SAMPA: typical Japanese vowel set a i M e o; consonants include k g s z t d n h b p m y r w, plus affricates and palatalized combinations. The exact accepted aliases depend on the installed bank.",
        "English X-SAMPA: includes English vowel contrasts and consonants; symbols such as @, I, U, V, A:, O:, N, 4, tS, dZ, S and Z are common in this plugin's mappings.",
        "English X-SAMPA (V4+): similar English inventory with version-specific vowel values (for example U and V).",
        "Korean X-SAMPA: uses Korean vowel/consonant mappings and batchim endings; gp/np/dp/rp/mp/bp represent final consonants in this plugin.",
        "Chinese X-SAMPA: Mandarin-oriented mapping; aspiration is marked with _h (p_h, t_h, k_h, ts_h, tS_h), and retroflex sounds use symbols such as s` and z`.",
        "Spanish X-SAMPA: five-vowel system a e i o u; r/rr distinguish tap and trill; x represents the jota sound; j\\ is a voiced palatal fricative approximation.",
        "",
        "IMPORTANT: VOCALOID phoneme inventories are voicebank- and language-specific. This guide covers the five output systems offered by Kotoba OMNIVERSE, not every proprietary alias ever used by every third-party bank. Check your voicebank's phoneme list/manual for exact support."
    }
    return table.concat(common, "\n")
end

function main(pp)
    VSSeekToBeginNote()
    local all, sel, hasR, r, n = {}, {}, pp and pp.beginPosTick and pp.endPosTick and (pp.endPosTick > pp.beginPosTick), VSGetNextNoteEx()
    while r == 1 do
        all[#all+1] = n
        if n.selected == 1 or (hasR and n.posTick >= pp.beginPosTick and n.posTick < pp.endPosTick) then sel[#sel+1] = n end
        r, n = VSGetNextNoteEx()
    end

    local tgt, pf, L = (#sel > 0) and sel or all, loadPrefs(), {}
    local dictionaryText = loadDictionaryText(); parseDictionary(dictionaryText)
    local rawL = locD[pf.ui] or locD.English
    for i, k in ipairs(locK) do L[k] = rawL[i] end

    local allT = {}
    for k in pairs(langDisp) do if k ~= "English" then allT[#allT+1] = k end end
    table.sort(allT)
    local allL = "English," .. table.concat(allT, ",")

        local drops = {
        {id="am", cap=L.am, list="-- Select --,Abenaki,Achuar,Achumawi,Aguaruna,Ahtna,Algonquin,Amahuaca,Andoque,Apinayé,Arawak,Arhuaco,Arikara,Ashaninka,Atakapa,Atikamekw,Awa Pit,Awa-Cuaiquer,Aymara,Barí,Blackfoot,Bora,Bribri,Cabécar,Cacua,Caddo,Cahuilla,Carib,Cayuga,Chamicuro,Cherokee,Cheyenne,Chibcha,Chimariko,Chinantec,Chinook,Chinook Jargon,Chippewa,Chiquitano,Chitimacha,Choctaw,Cholón,Chontal,Cocama,Cocopa,Cofán,Comanche,Coreguaje,Cree,Cupeño,Desano,Emberá,English,ES: Caribbean,ES: LatAm,ES: Rioplatense,FR: Can. Sung,FR: Canadian,Guahibo,Guambiano,Guarani,Haitian Creole,Halkomelem,Hixkaryana,Hopi,Huastec,Huichol,Huitoto,Hupa,Ikpeng,Inga,Inuktitut,Inupiaq,Inuvialuktun,Iquito,Jamaican Patois,Jaqaru,K'iche',Kaqchikel,Karuk,Kawésqar,Kekchi,Keres,Kichwa,Kiliwa,Klamath-Modoc,Kokama-Kokamilla,Kulina,Kuna,Lakota,Leko,Lushootseed,Machiguenga,Mam,Mapoyo,Mapudungun,Matsés,Mazatec,Mi'kmaq,Miskito,Mixe,Mixtec,Mohave,Mohawk,Movima,Munduruku,Murui,Muscogee,Nahuatl,Nambikwara,Navajo,Nawat,Nomatsigenga,Nuu-chah-nulth,Ojibwe,Omagua,Oneida,Otomi,Páez,Palenquero,Panare,Pankararu,Papiamento,Pemon,Piapoco,Pima,Piro,Potawatomi,PT: Brazil,Puinave,Purépecha,Q'anjob'al,Qawasqar,Quechan,Quechua,Rapa Nui,Resígaro,Seneca,Seri,Shipibo-Konibo,Shuar,Siona,Sranan Tongo,Tacana,Tariana,Tewa,Ticuna,Tlingit,Totonac,Trumai,Tucano,Tupi,Tz'utujil,Tzeltal,Tzotzil,Urarina,Wampanoag,Wappo,Warao,Washo,Wayuu,Wichí,Xavante,Xerente,Yagua,Yaminawa,Yanesha,Yanomami,Yavapai,Yine,Yucatec Maya,Yukpa,Yupik,Yuracaré,Yurok,Záparo,Zapotec,Zuni"},
        {id="eu", cap=L.eu, list="-- Select --,Abkhaz,Albanian,Alemannic,Alemannic Walser,Alsatian,Angloromani,Aragonese,Aranese,Arbëresh,Arbëreshë,Aromanian,Arpitan,Arvanitic,Arvanitika,Astur-Leonese,Asturian,Avar,Balkan Romani,Basque,Bats,Bavarian,BE: Taraskievica,Belarusian,Bergamasque,Berrichon,Bolognese,Bosnian,Bourguignon,Brescian,Breton,Bulgarian,Burgenland Croatian,Campidanese,Campidanian Sardinian,Cantabrian,Carpathian Rusyn,Catalan,Cimbrian,Cisalpine,Cornish,Corsican,Croatian,Czech,Dalecarlian,Dalecarlian Swedish,Dalmatian,Danish,DE: Austrian,DE: Standard,DE: Swiss,Dutch,Emilian,Emilian-Romagnol,EN: British,Erzya,ES: Castilian,Esperanto,Estonian,Extremaduran,Faetar,Fala,Faroese,Finnish,Flemish,FR: Spoken,FR: Sung,Franco-Canadian French,Franco-Provençal,Frisian,Friulian,Gagauz,Galician,Gallo,Gallo-Italic,Gallo-Romance,Gardiol,Gascon,Genoese,Georgian,Gheg Albanian,Gorani,Greek,Griko,Hill Mari,Hungarian,Icelandic,Inari Sami,Ingrian,Irish,Istriot,Istro-Romanian,Italian,Jèrriais,Judeo-Italian,Judeo-Spanish,Jutish,Kalmyk,Karelian,Kashubian,Kashubian Slovincian,Kildin Sami,Komi,Kven,Ladin,Languedocien,Latgalian,Latin,Latvian,Laz,Ligurian,Ligurian Genoese,Lithuanian,Livonian,Livvi,Lombard,Lombard Western,Lorrain,Low German,Lower Sorbian,Lule Sami,Lusatian,Luxembourgish,Macedonian,Maltese,Manx,Meadow Mari,Meänkieli,Megleno-Romanian,Mirandese,Mòcheno,Mòcheno Fersentaler,Moksha,Moldovan,Monegasque,Moselle Franconian,Neapolitan,Neapolitan-Calabrian,Nones,Norman,Norman French,Northern Frisian,Northern Sami,Norwegian,Occitan,Old Church Slavonic,Old English,Old Norse,Old Prussian,Ossetian,Pannonian Rusyn,Pennsylvania Dutch,Picard,Picard Walloon,Piedmontese,Pite Sami,Poitou-Saintongeais,Polish,Ponthieu,Provençal,PT: Portugal,Romani,Romanian,Romansh,Russian,Rusyn,Samogitian,Sardinian,Sassarese,Saterfriesisch,Saterland Frisian,Saterlandic,Scottish Gaelic,Serbian,Shetlandic,Shtokavian,Sicilian,Silesian,Silesian German,Skolt Sami,Slavic: Auto,Slovak,Slovenian,South Estonian,Southern Sami,Swedish,Swiss German,Tarantino,Töitschu,Tornedalen Finnish,Tosk Albanian,Trentino,Udmurt,Ukrainian,Upper Sorbian,Valdôtain,Valencian,Vallader,Venetian,Veps,Voro,Võro,Walloon,Welsh,West Flemish,West Frisian Hindeloopen,Yiddish,Yola,Zarphatic,Zarphatic Judeo-French,Zazaki Northern,Zazaki Southern,Zemgalian,Zimbrish"},
        {id="as", cap=L.as, list="-- Select --,Aari,Abaza,Abui,Acehnese,Achang,Adang,Adi,Adyghe,Aghul,Aghwan,Ainu,Akhvakh,Aklanon,Aklanon Inabaknon,Altai,Alutor,Amdo Tibetan,Amis,Andi,Angami,Anong,Anuta,Anuta Tikopia,Ao,Apatani,Arakanese,Archi,Armenian Hamshen,Arosi,Assamese,Assamese Goalpariya,Atayal,Atong,Awadhi,Babuza,Badaga,Bagri,Bai,Bajjika,Balinese,Balochi,Balti,Balti Shina,Banggai,Banjarese,Banjarese Hulu,Bargam,Bashkir Mishar,Batak,Batsbi,Bawm,Bena,Bengali,Bezhta,Bhadrawahi,Bhatri,Bhili,Bhojpuri,Bikol,Bikol Central,Bima,Bishnupriya Manipuri,Bislama,Bislama Rural,Bodo,Bodo Parja,Bontoc,Boro,Botlikh,Brahui,Brahui Sarawani,Brokpa,Buginese,Bunak,Bundeli,Bunun,Burmese,Burmese Tavoyan,Burushaski,Burushaski Hunza,Buryat,Cantonese,Cao Lan,Cebuano,Chak,Chakma,Chamalal,Chambeali,Chamorro,Chantyal,Chavacano,Chavchuven,Chepang,Chhattisgarhi,Chin Falam,Chin Hakha,Chin Mizo,Chin Tedim,Chiru,Chittagonian,Chokri,Chothe,Chukchi,Churahi,Chuukese,Dafla,Daga,Daju,Darai,Dargwa,Darma,Deori,Dhimal,Dimasa,Dirang Monpa,Dogri,Drehu,Dulong,Dungan,Dusun,Dzongkha,East Futuna,East Uvean,Eastern Kayah,Eastern Tamang,EN: Australian,Ersu,Evenki,Fagauvea,Fijian,Filipino,Futunan,Galo,Gan,Gangte,Garhwali,Garo,Garo A·we,Gilbertese,Godoberi,Gojri,Gondi,Gujarati,Gurung,Hajong,Hakka,Halbi,Hani,Hani Bisu,Harauti,Haryanvi,Hawaiian,Hiligaynon,Hindi,Hinuq,Hiri Motu,Hmar,Hmong,Ho,Hokkien,Hrangkhol,Iaai,Iban,Ibanag,Idu Mishmi,Ifira-Mele,Ilocano,Indonesian,Ingush,Irula,Japanese,Javanese,Jingpho,Jirel,Juang,Kabardian,Kachari,Kachin Jinghpaw,Kagate,Kalasha,Kamang,Kangri,Kani,Kankanaey,Kannada,Kapampangan,Kapingamarangi,Kapingamarangi Pohnpeic,Karakalpak,Karata,Karbi,Karbi Amri,Karen,Kashmiri,Katu,Kazakh,Khamti,Kharia,Khasi,Khmer,Khowar,Khwarshi,Kinaray-a,Kinnauri,KO: North Korean,Kodava,Kokborok,Kolami,Konkani,Korean,Korku,Kosraean,Koya,Kui,Kumaoni,Kurukh,Kuvi,Kyrgyz,Ladakhi,Lahu,Lak,Lao,Lau,Lepcha,Lezgian,Lifu,Limbu,Lisu,Madurese,Magahi,Maithili,Makassarese,Malay,Malayalam,Malto,Mandarin,Mandeali,Mangareva,Manobo,Maori,Maranao,Marathi,Marma,Marshallese,Marwari,Meitei,Mele-Fila,Mentawai,Mewari,Minangkabau,Mizo,Mokilese,Mongolian,Mota,Mru,Mundari,Nakanai,Nanai,Nauruan,Nepali,Newar,Nias,Niuafo’ou,Niuean,Northern Thai,Nukuoro,Nukuoro Polynesian,Odia,Okinawan,Paiwan,Palauan,Palaung,Palembang,Pangasinan,Paniya,Parji,Pijin,Pileni,Pingelapese,Pnar,Pohnpeian,Punjabi,Raga,Rajasthani,Rakhine,Rangpuri,Rejang,Rengma,Rennell-Bellona,Rennellese,Rohingya,Rotokas,Rotuman,Rukai,Rutul,Sa'a,Samoan,Santali,Saraiki,Saurashtra,Sema,Shan,Sherpa,Shina,Sikaiana,Sikaiana Polynesian,Sikkimese,Sindhi,Sinhala,Söl,Southern Thai,Sundanese,Sylheti,Tabasaran,Tagbanwa,Tahitian,Tahitian Austral,Tajik,Takuu,Tamang,Tamil,Tangkhul,Tatar,Tausug,Telugu,Teochew,Tetum,Thai,Tharu,Tibetan,Tikopia,Tindi,Toda,Tok Pisin,Tokelauan,Tongan,Tongan Niuafo'ou,Toto,Tsakhur,Tsez,Tulu,Turkmen,Tuvaluan,Tuvan,Udi,Ulithian,Urdu,Uyghur,Uzbek,Vaeakau-Taumako,VI: Hanoi,VI: Saigon,Wa,Wancho,Waray,West Futuna,Woleaian,Wu,Xiang,Yaeyama,Yakan,Yami,Yapese,Zeme"},
        {id="af", cap=L.af, list="-- Select --,Abidji,Acholi,Afade,Afar,Afrikaans,Aghem,Aja,Aja-Gbe,Akan,Alaba,Alur,Amba,Amharic,Anii,Anuak,Anyin,AR: Egyptian,AR: Gulf,AR: Levantine,AR: Maghrebi,AR: MSA,Arbore,Armenian,Asa,Azerbaijani,Babanki,Badyara,Bafaw-Balong,Bafia,Bafut,Bagvalal,Baka,Bakossi,Bakweri,Balanta,Bambara,Bamileke,Banda,Bandi,Bangi,Banyun,Bariba,Bashkir,Bassa,Bassa Vah,Beja,Bemba,Bete,Bété Gagnoa,Biafada,Bilen,Birwa,Bisa,Bissa,Boko,Boma,Bomwali,Bondei,Bongo,Bube,Bubi,Buduma,Bulu,Bura,Chaga,Chaha,Chechen,Chichewa,Chokwe,Chuvash,Chuwabu,Daba,Dagaare,Dagbani,Dahalo,Daju Darfur,Dangme,Dazaga,Dendi,Dholuo,Didinga,Dinka,Dizi,Doyayo,Dugun,Edo,Efik,Ega,Ejagham,Ekajuk,Ekpeye,Engenni,Enwan,Esan,Ewe,Ewondo,Fali,Fang,Fante,Fipa,Fon,Fula,Fulfulde,Ga,Ga-Adangbe,Gamo,Gbagyi,Gbaya,Gedeo,Gikuyu,Gikyode,Gola,Gonja,Gude,Gumuz,Gurene,Gurenɛ,Gurma,Gusii,Gwere,Hadiyya,Hamar,Hausa,Haya,Hebrew,Hehe,Hemba,Herero,Holoholo,Idoma,Igbo,Ik,Iraqw,Isoko,Jju,Jola,Jukun,Kabiye,Kabwa,Kabyle,Kafa,Kakwa,Kalenjin,Kamba,Kamuku,Kanembu,Kanuri,Karamojong,Karekare,Kera,Kerewe,Kimbundu,Kimeru,Kinyarwanda,Kipsigis,Kirundi,Kisi,Kissi,Kongo,Konkomba,Kono,Konso,Kpelle,Krio,Kurdish,Kuria,Kusaal,Lango,Lega,Lendu,Limba,Lingala,Lobi,Loma,Lomwe,Lozi,Luba-Kasai,Luba-Katanga,Luganda,Lugbara,Maasai,Maba,Makhuwa,Makonde,Malagasy,Maldivian,Mambila,Mandinka,Manjak,Mbundu,Mende,Mossi,Nandi,Ndau,Ndebele,Ndonga,Nigerian Fulfulde,Nobiin,Noon,Nuer,Nupe,Nyakyusa,Nyamwezi,Nyungwe,Nzema,Oromo,Oshiwambo,Pashto,Persian,Rendille,Safaliba,Sakha,Sandawe,Sango,Sena,Senufo,Serer,Sesotho,Shona,Somali,Sukuma,Susu,Swahili,Swati,Syriac,Tamazight,Temne,Teso,Tigrinya,Tiv,Tsonga,Tswana,Tumbuka,Turkish,Vai,Venda,Wasa,Wolof,Xhosa,Yao,Yoruba,Zaghawa,Zande,Zarma,Zaza,Zulu"}
    }

    math.randomseed(os.time() + math.floor(os.clock() * 100000))
    math.random(); math.random(); math.random()
    local quotes = {
        "\"Kotoba - Vocaloid, but you can say anything.\"",
        "\"Kotoba means \"Word\" in japanese lmao\"",
        "\"PLEASE READ THE ABOUT AND GUIDE!!\"",
        "\"if you don't like Xin Hua you're satan's firstborn\"",
        "\"Why are you even using this\"",
        "\"I'm supposed to be making UTAU ports uhhh\"",
        "\"I probably forgot to take my pills today\"",
        "\"Fun Fact: I've gotten hit by a UPS truck before.\"",
        '"150 languages and you\'re still making Miku sing English"',
        '"i fucking hate lua"',
        '"This was originally supposed to be multiple converters spread out thru multiple lua files but i got fat and lazy"',
        '"I might make an autotune lmao?"',
        '"I speak like 5 different human languages and lua is NOT ONE OF THEM JESUS CHRIST"',
        '"fun fact: this project has 3000+ lines of code with almost 30000 characters."',
        '"yamaha is so ass"',
        '"Phoneme lock is enabled so FUCKING VOCALOID doesn\'t ruin everything"',
        '"*barks at you*"',
        '"memesquad talkloids are not funny"',
        '"IF A PHONEME OR WORD SOUNDS WEIRD THEN JUST EDIT IT YOURSELF"',
        '"my sleep schedule is the equivalent of a dead horse with its eyes open."'
    }
       -- 1. Auto-read existing lyrics from target notes (if they contain real lyrics beyond default "a")
    local preLyr, hasCustomLyr = {}, false
    for _, note in ipairs(tgt) do
        local lyr = (note.lyric or ""):match("^%s*(.-)%s*$")
        if lyr ~= "" then
            preLyr[#preLyr+1] = lyr
            if lyr ~= "a" and lyr ~= "あ" then hasCustomLyr = true end
        end
    end
    local initTxt = hasCustomLyr and table.concat(preLyr, " ") or ""

    VSDlgSetDialogTitle(string.format(L.t, pf.defLang))
    VSDlgAddField({name="uilang",caption=L.ui,initialVal=dropStr("English,Español,Português,Français,Deutsch,Italiano,Русский,Filipino,Tiếng Việt,ไทย,中文,繁體中文,粵語,日本語,한국어,العربية",pf.ui),type=4})
    VSDlgAddField({name="sec1",caption=L.sec1,initialVal="━━━━━━━━━━━━━━━━━━━━",type=3})
    VSDlgAddField({name="txt",caption=string.format(L.lyr,#tgt),initialVal=initTxt,type=3})
    VSDlgAddField({name="dict",caption="📖 Custom Pronunciation Dictionary (Language|word=phonemes, use / between syllables)",initialVal=dictionaryText,type=3})
    VSDlgAddField({name="smart",caption="🧩 Smart Syllable Distribution (auto-create missing notes for selected lyrics)",initialVal=pf.smart or 1,type=1})
    VSDlgAddField({name="search",caption=L.srch,initialVal="",type=3})
    for _, d in ipairs(drops) do VSDlgAddField({name=d.id,caption=d.cap,initialVal=toDisp(d.list),type=4}) end
    VSDlgAddField({name="sec2",caption=L.sec2,initialVal="━━━━━━━━━━━━━━━━━━━━",type=3})
    VSDlgAddField({name="out",caption=L.sys,initialVal=dropStr("Japanese X-SAMPA,English X-SAMPA,English X-SAMPA (FOR V4 AND LATER VOICEBANKS),Korean X-SAMPA,Chinese X-SAMPA,Spanish X-SAMPA",pf.out),type=4})
    VSDlgAddField({name="nlen",caption=L.len,initialVal=dropStr("Eighth (240),Quarter (480),Sixteenth (120),Half (960)",pf.nlen),type=4})
    VSDlgAddField({name="npitch",caption=L.pit,initialVal=pf.npitch,type=3})
    VSDlgAddField({name="deflang",caption=L.def,initialVal=toDisp(allL,pf.defLang),type=4})
    VSDlgAddField({name="autoins",caption=L.ins,initialVal=pf.autoins,type=1})
    VSDlgAddField({name="wlyr",caption=L.wlyr,initialVal=pf.wlyr,type=1})
	VSDlgAddField({name="vib",caption=L.vib,initialVal=pf.vib,type=1})
    VSDlgAddField({name="dyn",caption=L.dyn,initialVal=pf.dyn,type=1})
    VSDlgAddField({name="preview",caption=L.prev,initialVal=0,type=1})
    VSDlgAddField({name="guide",caption="📚 Show Pronunciation Guide (all Kotoba output phoneme systems)",initialVal=0,type=1})
    VSDlgAddField({name="about",caption=L.abt,initialVal=0,type=1})
    VSDlgAddField({name="reset",caption=L.rst,initialVal=0,type=1})
    VSDlgAddField({name="quote",caption="VSUTAU says...",initialVal=quotes[math.random(#quotes)],type=4})

    if VSDlgDoModal() ~= 1 then return 0 end
    local res, text = VSDlgGetStringValue("txt")
    local _, newDictionary = VSDlgGetStringValue("dict")
    if newDictionary ~= nil then dictionaryText = newDictionary; saveDictionaryText(dictionaryText); parseDictionary(dictionaryText) end
    local _, smartDistribution = VSDlgGetBoolValue("smart")
    if smartDistribution ~= nil then pf.smart = smartDistribution end
    local _, ui = VSDlgGetStringValue("uilang"); if ui then pf.ui = ui end
    local _, o = VSDlgGetStringValue("out"); if o then pf.out = o end
    local _, dl = VSDlgGetStringValue("deflang"); if dl then pf.defLang = fromDisp(dl) or dl end
    local _, l = VSDlgGetStringValue("nlen"); if l then pf.nlen = l end
    local _, pt = VSDlgGetStringValue("npitch"); if pt and pt ~= "" then pf.npitch = pt end
        for _, k in ipairs({"autoins", "wlyr", "vib", "dyn"}) do
        local _, v = VSDlgGetBoolValue(k); if v ~= nil then pf[k] = v end
    end
	
    for _, k in ipairs({"autoins", "vib", "dyn"}) do
        local _, v = VSDlgGetBoolValue(k); if v ~= nil then pf[k] = v end
    end

        local _, doReset = VSDlgGetBoolValue("reset")
    if doReset == 1 then
        pf = { ui="English", defLang="English", nlen="Eighth (240)", npitch="C4", out="Japanese X-SAMPA", autoins=1, wlyr=1, vib=0, dyn=1, smart=1 }
        savePrefs(pf)
        VSMessageBox(L.rstMsg, 0)
        return 0
    end
    savePrefs(pf)

    local _, showAbt = VSDlgGetBoolValue("about")
    if showAbt == 1 then
                local abtTexts = {
            English = "Welcome to Kotoba OMNIVERSE!\n\n--------------------------------------\n\nBy VSUTAU and Gemini.\n\nBefore you ask, YES, THIS WAS PARTLY VIBE CODED.\n\nI do not support AI for commercial usage or song making. This is why I am not selling or profiting from this tool. The only reason I used Gemini was because I cannot code in Lua.\n\n---------------------------------------\n\nKotoba OMNIVERSE is a tool used to enter lyrics in 1000 language options and have the words converted to Japanese X-SAMPA phonemes.\n\nFirst, select or search a language (categorized by region) and enter your lyrics into the text box. If you don't have any notes selected, it inserts into the first notes in the project; select specific notes to target them instead. If there are no notes in the project, it will automatically add them for you (toggleable in Synthesis & Preferences).\n\nHave a voicebank that's not Japanese, like Oliver, Maika, or Luo Tianyi? You can scroll down to the Phoneme System and select the type of X-SAMPA the voicebank uses. Then type the words in and convert them as one would normally.\n\nNot sure about the phonemes? Select Preview Phonemes to review the output. The Phoneme Preview displays the generated output one note per line alongside a pronunciation guide with the closest English sound for each symbol. You can also maintain custom dictionary entries as Language|word=phonemes, and mixed writing systems (Japanese, Korean, Chinese, Arabic, Hebrew, Hindi, Thai, Cyrillic, Greek, Armenian, and Georgian) are detected word by word. Smart Syllable Distribution automatically creates additional notes after your selected notes when the lyrics generate more syllables than you selected, without dropping or combining phonemes.\n\n---------------------------------------\n\nThis was really hard to make, even though it was vibe coded. Gemini isn't very good with LUA and I've added several languages and features, and as someone who's never used LUA before, it was extremely hard to sort through the code. There were several errors in the 5 day making of this, and there's still probably several bugs. Genuinely, if I were able to make this by hand, I absolutely would've. I'm very sorry. And no, for those who use them, I do not use AI in making my UTAU ports.\n\n---------------------------------------\n\nThank you for using Omniverse! I'll be updating this in the future. Adding more languages, new features, and maybe even a RULE BASED autopatch function in another script...? Stay moe guys",
            ["Español"] = "¡Bienvenido a Kotoba OMNIVERSE!\n\n--------------------------------------\n\nPor VSUTAU y Gemini.\n\nAntes de que preguntes, SÍ, ESTO FUE HECHO PARCIALMENTE CON VIBE CODING.\n\nNo apoyo el uso de la IA para fines comerciales ni para hacer canciones. Por eso no vendo ni saco ganancias de esta herramienta. La única razón por la que usé Gemini fue porque no sé programar en Lua.\n\n---------------------------------------\n\nKotoba OMNIVERSE es una herramienta para escribir letras en más de 200 idiomas diferentes y convertir las palabras a fonemas X-SAMPA japoneses.\n\nPrimero, selecciona o busca un idioma (categorizado por región) e ingresa tu letra en el cuadro de texto. Si no tienes notas seleccionadas, se insertará en las primeras notas del proyecto; selecciona notas específicas para editarlas en su lugar. Si no hay notas en el proyecto, las agregará automáticamente por ti (se puede activar/desactivar en Síntesis y Preferencias).\n\n¿Tienes un voicebank que no es japonés, como Oliver, Maika o Luo Tianyi? Puedes bajar hasta Sistema de Fonemas y seleccionar el tipo de X-SAMPA que usa el voicebank. Luego escribe las palabras y conviértelas como lo harías normalmente.\n\n¿No estás seguro de los fonemas? ¡Marca la casilla Vista Previa de Fonemas y te mostrará los fonemas que estás a punto de insertar! Luego podrás elegir si agregarlos o no.\n\n---------------------------------------\n\nEsto fue muy difícil de hacer, incluso usando vibe coding. Gemini no es muy bueno con LUA y yo agregué varios idiomas y funciones; como alguien que nunca había usado LUA antes, fue extremadamente difícil revisar todo el código. Hubo varios errores durante los 5 días que tomó hacerlo, y probablemente todavía queden varios bugs. Sinceramente, si hubiera podido hacerlo a mano, lo habría hecho sin dudarlo. Lo siento mucho. Y no, para quienes los usan, no uso IA para hacer mis ports de UTAU.\n\n---------------------------------------\n\n¡Gracias por usar Omniverse! Lo iré actualizando en el futuro. Agregando más idiomas, nuevas funciones, y tal vez incluso una función de autopatch BASADA EN REGLAS en otro script...? Stay moe chicos",
            ["中文"] = "欢迎使用 Kotoba OMNIVERSE！\n\n--------------------------------------\n\n制作：VSUTAU 与 Gemini。\n\n在你问之前：是的，这个插件部分是通过 VIBE CODING 制作的。\n\n我不支持将 AI 用于商业用途或歌曲制作，这也是我完全免费发布、不以此工具牟利的原因。我使用 Gemini 的唯一原因是我不会写 Lua 代码。\n\n---------------------------------------\n\nKotoba OMNIVERSE 是一款支持输入 200 多种不同语言的歌词，并将其转换为日语 X-SAMPA 音素的工具。\n\n首先，选择或搜索一种语言（按地区分类），然后在文本框中输入你的歌词。如果你没有选中任何音符，它会从工程开头的音符开始填入；如果选中了特定音符，则会替换这些音符。如果工程里没有任何音符，它会自动为你添加（可在“合成参数与偏好设置”中开关）。\n\n使用的是非日语声库，比如 Oliver、Maika 或洛天依？你可以向下滚动到“音素输出系统”，选择该声库对应的 X-SAMPA 类型，然后像平时一样输入歌词并转换即可。\n\n不确定生成的音素是否准确？勾选“仅预览音素”复选框，它就会先向你展示即将输入的音素！之后你可以自由选择是否插入。\n\n---------------------------------------\n\n即便使用了 vibe coding，制作这个插件依然非常困难。Gemini 并不擅长写 LUA，而我又自己添加了好几种语言和新功能；作为一个从未接触过 LUA 的人，梳理这些代码真的非常痛苦。在制作这插件的 5 天里出了无数报错，现在可能也还有不少 bug。说真的，如果我有能力纯手写出来，我绝对会这么做的，非常抱歉。另外，对于使用我制作的 UTAU 移植声库的人：我在制作 UTAU 移植时完全不使用 AI。\n\n---------------------------------------\n\n感谢使用 Omniverse！我以后还会继续更新，加入更多语言、新功能，甚至可能在另一个脚本里做一个基于规则（RULE BASED）的自动拆音功能……？大家继续保持萌萌哒 (Stay moe guys)",
            ["日本語"] = "Kotoba OMNIVERSE へようこそ！\n\n--------------------------------------\n\n制作：VSUTAU & Gemini\n\n聞かれる前に言っておくと、はい、これは一部バイブコーディング（VIBE CODED）で作られています。\n\n私は商用利用や楽曲制作における AI の使用を支持していません。だからこそ、このツールを販売したり利益を得たりはしていません。Gemini を使った唯一の理由は、私が Lua を書けないからです。\n\n---------------------------------------\n\nKotoba OMNIVERSE は、200以上の言語で歌詞を入力し、単語を日本語 X-SAMPA 音素に変換できるツールです。\n\nまず、言語を選択または検索（地域別に分類）し、テキストボックスに歌詞を入力してください。ノートを選択していない場合はプロジェクトの先頭のノートから挿入され、特定のノートを選択している場合はそのノートに適用されます。プロジェクトにノートがない場合は自動的にノートが追加されます（「合成設定＆プリファレンス」で切り替え可能）。\n\nOliver、Maika、洛天依（Luo Tianyi）など、日本語以外のボイスバンクをお使いですか？下の「音素システム」までスクロールして、その音源が使用する X-SAMPA の種類を選択してください。あとは普段通りに単語を入力して変換するだけです。\n\n音素が不安な場合は？「音素のみプレビュー」にチェックを入れると、入力される予定の音素を事前に確認できます！そのあとで挿入するかどうかを選べます。\n\n---------------------------------------\n\nバイブコーディングとはいえ、これを作るのは本当に大変でした。Gemini は LUA があまり得意ではなく、そこに私自身でいくつもの言語や機能を追加したうえ、LUA を触ったことが一度もなかったので、コードを整理するのは至難の業でした。制作した5日間で何度もエラーが出ましたし、今でもまだバグが残っていると思います。本当に、自分の手で作れるなら絶対にそうしていました。ごめんなさい。それと、私の UTAU 移植音源を使ってくれている方へ：UTAU 移植の制作には一切 AI を使っていません。\n\n---------------------------------------\n\nOmniverse を使ってくれてありがとう！今後もアップデートしていく予定です。言語の追加や新機能、もしかしたら別スクリプトで「ルールベース」の自動パッチ機能も作るかも……？みんな Stay moe でね！",
            ["한국어"] = "Kotoba OMNIVERSE에 오신 것을 환영합니다!\n\n--------------------------------------\n\n제작: VSUTAU & Gemini.\n\n물어보시기 전에 미리 말씀드리자면, 네, 이 플러그인은 부분적으로 바이브 코딩(VIBE CODED)으로 제작되었습니다.\n\n저는 상업적 용도나 작곡에 AI를 사용하는 것을 지지하지 않습니다. 이 도구를 판매하거나 수익을 창출하지 않는 이유도 그 때문입니다. Gemini를 사용한 유일한 이유는 제가 Lua 코딩을 할 줄 모르기 때문입니다.\n\n---------------------------------------\n\nKotoba OMNIVERSE는 200개 이상의 언어로 가사를 입력하고 단어를 일본어 X-SAMPA 음소로 변환해 주는 도구입니다.\n\n먼저 지역별로 분류된 언어를 선택하거나 검색한 뒤 텍스트 상자에 가사를 입력하세요. 선택한 노트가 없으면 프로젝트의 첫 번째 노트부터 삽입되며, 특정 노트를 선택하면 해당 노트에 적용됩니다. 프로젝트에 노트가 하나도 없으면 자동으로 노트를 추가해 줍니다(합성 옵션 및 환경설정에서 켜고 끌 수 있습니다).\n\nOliver, Maika, 뤄톈이(Luo Tianyi)처럼 일본어가 아닌 보이스뱅크를 사용 중이신가요? 아래의 '음소 시스템'으로 스크롤하여 해당 보이스뱅크가 사용하는 X-SAMPA 유형을 선택하세요. 그런 다음 평소처럼 단어를 입력하고 변환하면 됩니다.\n\n음소가 어떻게 나올지 확실하지 않으신가요? '음소 미리보기만 실행' 체크박스를 선택하면 입력될 음소를 미리 보여줍니다! 확인 후 삽입할지 말지 선택할 수 있습니다.\n\n---------------------------------------\n\n바이브 코딩으로 만들긴 했지만 정말 만들기 힘들었습니다. Gemini는 LUA를 그다지 잘 다루지 못하는 데다 제가 여러 언어와 기능을 직접 추가했고, LUA를 한 번도 써본 적이 없는 입장에서 코드를 정리하는 건 극도로 어려웠습니다. 5일 동안 제작하면서 수많은 오류가 있었고, 지금도 아마 버그가 꽤 남아 있을 겁니다. 진심으로 제 손으로 직접 만들 수 있었다면 무조건 그렇게 했을 겁니다. 정말 죄송합니다. 그리고 제 UTAU 이식 음원을 쓰시는 분들께 말씀드리자면, UTAU 이식 제작에는 AI를 전혀 사용하지 않습니다.\n\n---------------------------------------\n\nOmniverse를 사용해 주셔서 감사합니다! 앞으로도 계속 업데이트할 예정입니다. 더 많은 언어와 새로운 기능, 그리고 어쩌면 다른 스크립트로 규칙 기반(RULE BASED) 오토패치 기능까지 추가할지도요...? 다들 Stay moe 하세요!",
            ["Français"] = "Bienvenue dans Kotoba OMNIVERSE !\n\n--------------------------------------\n\nPar VSUTAU et Gemini.\n\nAvant que vous ne posiez la question : OUI, CECI A ÉTÉ EN PARTIE CODÉ AU FEELING (VIBE CODED).\n\nJe ne soutiens pas l'IA à des fins commerciales ni pour créer des chansons. C'est pourquoi je ne vends pas cet outil et n'en tire aucun profit. La seule raison pour laquelle j'ai utilisé Gemini est que je ne sais pas coder en Lua.\n\n---------------------------------------\n\nKotoba OMNIVERSE est un outil permettant d'entrer des paroles dans plus de 200 langues différentes et de convertir les mots en phonèmes X-SAMPA japonais.\n\nTout d'abord, sélectionnez ou recherchez une langue (classée par région) et entrez vos paroles dans la zone de texte. Si aucune note n'est sélectionnée, le texte s'insère dans les premières notes du projet ; sélectionnez des notes spécifiques pour les cibler à la place. S'il n'y a aucune note dans le projet, le plugin en ajoutera automatiquement pour vous (activable/désactivable dans Synthèse et Préférences).\n\nVous utilisez une voicebank qui n'est pas japonaise, comme Oliver, Maika ou Luo Tianyi ? Descendez jusqu'à Système de Phonèmes et sélectionnez le type de X-SAMPA utilisé par votre voicebank. Tapez ensuite vos mots et convertissez-les normalement.\n\nVous n'êtes pas sûr des phonèmes ? Cochez la case Aperçu des Phonèmes et le plugin vous affichera les phonèmes sur le point d'être insérés ! Vous pourrez ensuite choisir de les ajouter ou non.\n\n---------------------------------------\n\nCela a été très difficile à créer, même en vibe coding. Gemini n'est pas très doué avec LUA et j'ai ajouté plusieurs langues et fonctionnalités ; en tant que personne n'ayant jamais utilisé LUA auparavant, trier tout ce code a été extrêmement dur. Il y a eu pas mal d'erreurs pendant les 5 jours de création, et il reste probablement encore plusieurs bugs. Sincèrement, si j'avais été capable de le coder à la main, je l'aurais fait sans hésiter. Je suis vraiment désolé. Et non, pour ceux qui les utilisent, je n'utilise pas d'IA pour faire mes ports UTAU.\n\n---------------------------------------\n\nMerci d'utiliser Omniverse ! Je le mettrai à jour à l'avenir. Ajout de nouvelles langues, de nouvelles fonctionnalités, et peut-être même une fonction d'autopatch BASÉE SUR DES RÈGLES dans un autre script... ? Stay moe les gars",
            ["Deutsch"] = "Willkommen bei Kotoba OMNIVERSE!\n\n--------------------------------------\n\nVon VSUTAU und Gemini.\n\nBevor du fragst: JA, DAS HIER WURDE TEILWEISE PER VIBE CODING ERSTELLT.\n\nIch unterstütze keine KI für kommerzielle Zwecke oder zum Schreiben von Songs. Deshalb verkaufe ich dieses Tool nicht und verdiene nichts daran. Der einzige Grund, warum ich Gemini benutzt habe, ist, dass ich kein Lua programmieren kann.\n\n---------------------------------------\n\nKotoba OMNIVERSE ist ein Tool, mit dem du Liedtexte in über 200 verschiedenen Sprachen eingeben und die Wörter in japanische X-SAMPA-Phoneme umwandeln kannst.\n\nWähle oder suche zuerst eine Sprache (nach Regionen sortiert) und gib deinen Text in das Textfeld ein. Wenn du keine Noten ausgewählt hast, wird der Text in die ersten Noten des Projekts eingefügt; wähle bestimmte Noten aus, um stattdessen diese zu bearbeiten. Falls noch keine Noten im Projekt vorhanden sind, werden sie automatisch für dich hinzugefügt (umschaltbar unter Synthese & Einstellungen).\n\nDu nutzt eine Voicebank, die nicht Japanisch ist, wie Oliver, Maika oder Luo Tianyi? Scrolle runter zu Phonem-System und wähle die X-SAMPA-Art aus, die deine Voicebank verwendet. Gib dann die Wörter ganz normal ein und wandle sie um.\n\nUnsicher wegen der Phoneme? Setze den Haken bei Nur Phonem-Vorschau, und dir werden die Phoneme angezeigt, die gleich eingefügt werden! Danach kannst du entscheiden, ob du sie übernehmen möchtest oder nicht.\n\n---------------------------------------\n\nEs war wirklich schwer, das hier zu bauen, selbst mit Vibe Coding. Gemini ist nicht besonders gut in LUA, und ich habe noch etliche Sprachen und Features hinzugefügt – als jemand, der noch nie zuvor LUA benutzt hat, war es extrem anstrengend, sich durch den Code zu wühlen. In den 5 Tagen der Entwicklung gab es jede Menge Fehler, und wahrscheinlich stecken immer noch einige Bugs drin. Ganz ehrlich: Wenn ich das von Hand hätte programmieren können, hätte ich es absolut getan. Es tut mir sehr leid. Und nein, für alle, die sie benutzen: Ich verwende keine KI für meine UTAU-Ports.\n\n---------------------------------------\n\nDanke, dass du Omniverse nutzt! Ich werde das Plugin in Zukunft weiter updaten – mit mehr Sprachen, neuen Features und vielleicht sogar einer REGELBASIERTEN Autopatch-Funktion in einem anderen Skript...? Stay moe Leute",
            ["Filipino"] = "Maligayang pagdating sa Kotoba OMNIVERSE!\n\n--------------------------------------\n\nGawa nina VSUTAU at Gemini.\n\nBago ka magtanong, OO, ITO AY BAHAGING GINAWA SA PAMAMAGITAN NG VIBE CODING.\n\nHindi ko sinusuportahan ang AI para sa komersyal na paggamit o paggawa ng kanta. Kaya hindi ko ito ibinebenta at hindi ako kumikita mula sa tool na ito. Ang tanging dahilan kung bakit ko ginamit ang Gemini ay dahil hindi ako marunong mag-code sa Lua.\n\n---------------------------------------\n\nAng Kotoba OMNIVERSE ay isang tool para maglagay ng liriko sa mahigit 200 iba't ibang wika at i-convert ang mga salita sa Japanese X-SAMPA phonemes.\n\nUna, pumili o maghanap ng wika (naka-grupo ayon sa rehiyon) at ilagay ang iyong liriko sa text box. Kung wala kang piniling nota, ilalagay nito ang liriko sa mga unang nota ng proyekto; pumili ng mga partikular na nota kung iyon ang gusto mong palitan. Kung walang nota sa proyekto, kusang magdadagdag ito para sa iyo (maaaring i-on/off sa Sintesis at Mga Preperensya).\n\nMay voicebank ka bang hindi Japanese, tulad nina Oliver, Maika, o Luo Tianyi? Mag-scroll pababa sa Sistema ng Phoneme at piliin ang uri ng X-SAMPA na gamit ng voicebank. Pagkatapos, i-type lang ang mga salita at i-convert gaya ng dati.\n\nHindi sigurado sa phonemes? Piliin ang kahon ng I-preview Lang ang Phonemes at ipapakita nito sa iyo ang mga phoneme na ilalagay mo na! Maaari mong piliin kung idaragdag ito o hindi.\n\n---------------------------------------\n\nSobrang hirap gawin nito, kahit na vibe coded lang. Hindi ganoon kagaling ang Gemini sa LUA at nagdagdag pa ako ng maraming wika at features, at bilang isang taong hindi pa nakakagamit ng LUA dati, sobrang hirap ayusin ng code. Maraming naging error sa loob ng 5 araw na paggawa nito, at malamang marami pa ring natitirang bugs. Sa totoo lang, kung kaya ko lang itong gawin nang mano-mano, ginawa ko na talaga. Pasensya na talaga. At hindi, para sa mga gumagamit nito, hindi ako gumagamit ng AI sa paggawa ng aking mga UTAU ports.\n\n---------------------------------------\n\nSalamat sa paggamit ng Omniverse! Mag-a-update pa ako nito sa hinaharap. Magdadagdag ng mas maraming wika, mga bagong feature, at baka pati isang RULE BASED autopatch function sa isa pang script...? Stay moe guys",
            ["Italiano"] = "Benvenuto in Kotoba OMNIVERSE!\n\n--------------------------------------\n\nDi VSUTAU e Gemini.\n\nPrima che tu lo chieda: SÌ, QUESTO È STATO FATTO IN PARTE CON IL VIBE CODING.\n\nNon supporto l'IA per uso commerciale o per creare canzoni. Ecco perché non vendo questo strumento e non ci guadagno nulla. L'unico motivo per cui ho usato Gemini è che non so programmare in Lua.\n\n---------------------------------------\n\nKotoba OMNIVERSE è uno strumento per inserire testi in oltre 200 lingue diverse e convertire le parole in fonemi X-SAMPA giapponesi.\n\nPer prima cosa, seleziona o cerca una lingua (divisa per regione) e inserisci il testo nella casella. Se non hai selezionato alcuna nota, il testo verrà inserito nelle prime note del progetto; seleziona note specifiche per modificare solo quelle. Se non ci sono note nel progetto, le aggiungerà automaticamente per te (attivabile/disattivabile in Sintesi e Preferenze).\n\nHai una voicebank non giapponese, come Oliver, Maika o Luo Tianyi? Scorri fino a Sistema Fonemi e seleziona il tipo di X-SAMPA usato dalla voicebank. Poi scrivi le parole e convertile come faresti normalmente.\n\nNon sei sicuro dei fonemi? Spunta la casella Solo Anteprima Fonemi e ti mostrerà i fonemi che stai per inserire! Potrai poi scegliere se aggiungerli o meno.\n\n---------------------------------------\n\nÈ stato davvero difficile da realizzare, anche se fatto in vibe coding. Gemini non è molto bravo con LUA e ho aggiunto diverse lingue e funzioni; per qualcuno che non aveva mai usato LUA prima, è stato estremamente complicato districarsi nel codice. Ci sono stati parecchi errori nei 5 giorni di sviluppo, e probabilmente ci sono ancora diversi bug. Sinceramente, se fossi stato in grado di farlo a mano, l'avrei fatto senza dubbio. Mi dispiace molto. E no, per chi li usa, non uso l'IA per creare i miei port UTAU.\n\n---------------------------------------\n\nGrazie per aver usato Omniverse! Lo aggiornerò in futuro, aggiungendo altre lingue, nuove funzioni e magari anche una funzione di autopatch BASATA SU REGOLE in un altro script...? Stay moe ragazzi",
            ["Português"] = "Bem-vindo ao Kotoba OMNIVERSE!\n\n--------------------------------------\n\nPor VSUTAU e Gemini.\n\nAntes que você pergunte: SIM, ISTO FOI FEITO PARCIALMENTE COM VIBE CODING.\n\nNão apoio o uso de IA para fins comerciais nem para fazer músicas. É por isso que não estou vendendo nem lucrando com esta ferramenta. O único motivo pelo qual usei o Gemini foi porque eu não sei programar em Lua.\n\n---------------------------------------\n\nKotoba OMNIVERSE é uma ferramenta usada para inserir letras em mais de 200 idiomas diferentes e converter as palavras para fonemas X-SAMPA japoneses.\n\nPrimeiro, selecione ou pesquise um idioma (categorizado por região) e digite sua letra na caixa de texto. Se você não tiver nenhuma nota selecionada, ele insere nas primeiras notas do projeto; selecione notas específicas para editá-las em vez disso. Se não houver notas no projeto, ele adicionará automaticamente para você (configurável em Síntese e Preferências).\n\nTem um voicebank que não é japonês, como Oliver, Maika ou Luo Tianyi? Você pode rolar para baixo até Sistema de Fonemas e selecionar o tipo de X-SAMPA que o voicebank usa. Depois, digite as palavras e converta normalmente.\n\nNão tem certeza sobre os fonemas? Marque a caixa Apenas Pré-visualizar Fonemas e ele mostrará os fonemas que você está prestes a inserir! Depois você pode escolher se quer adicioná-los ou não.\n\n---------------------------------------\n\nFoi muito difícil fazer isso, mesmo sendo vibe coded. O Gemini não é muito bom com LUA e eu adicionei vários idiomas e recursos; como alguém que nunca usou LUA antes, foi extremamente difícil organizar o código. Houve vários erros nos 5 dias fazendo isso, e provavelmente ainda existem vários bugs. Sinceramente, se eu fosse capaz de fazer isso à mão, eu com certeza teria feito. Peço muitas desculpas. E não, para quem os utiliza, eu não uso IA para fazer meus ports de UTAU.\n\n---------------------------------------\n\nObrigado por usar o Omniverse! Vou atualizá-lo no futuro. Adicionando mais idiomas, novos recursos e talvez até uma função de autopatch BASEADA EM REGRAS em outro script...? Stay moe pessoal",
            ["繁體中文"] = "歡迎使用 Kotoba OMNIVERSE！\n\n--------------------------------------\n\n製作：VSUTAU 與 Gemini。\n\n在你詢問之前：是的，這個外掛程式部分是透過 VIBE CODING 製作的。\n\n我不支持將 AI 用於商業用途或歌曲製作，這也是我完全免費公開、不以此工具營利的原因。我使用 Gemini 的唯一原因是因為我不會寫 Lua 程式碼。\n\n---------------------------------------\n\nKotoba OMNIVERSE 是一款用來輸入 200 多種不同語言的歌詞，並將單字轉換為日語 X-SAMPA 音素的工具。\n\n首先，選擇或搜尋一種語言（依地區分類），然後在文字框中輸入你的歌詞。如果你沒有選取任何音符，它會從專案開頭的音符開始填入；若選取了特定音符，則會套用到這些音符上。如果專案中沒有任何音符，它會自動為你新增（可在「合成參數與偏好設定」中開關）。\n\n使用的是非日語聲庫，例如 Oliver、Maika 或洛天依？你可以往下捲動到「音素輸出系統」，選擇該聲庫所使用的 X-SAMPA 類型，然後像平常一樣輸入單字並轉換即可。\n\n不確定音素是否準確？勾選「僅預覽音素」核取方塊，它就會顯示你即將輸入的音素！之後你可以自由決定是否要加入。\n\n---------------------------------------\n\n即使是用 vibe coding 做的，製作這個工具依然非常困難。Gemini 並不是很擅長寫 LUA，而我又自己加了好幾種語言和功能；作為一個從來沒用過 LUA 的人，整理這些程式碼真的超級痛苦。在製作的這 5 天裡出現了非常多錯誤，現在可能也還有不少 bug。說真的，如果我有能力純手寫出來的話，我絕對會這麼做的，真的非常抱歉。另外，對於使用我製作的 UTAU 移植聲庫的人：我在製作 UTAU 移植時完全不使用 AI。\n\n---------------------------------------\n\n感謝使用 Omniverse！未來我還會繼續更新，加入更多語言、新功能，甚至可能在另一個腳本裡加入基於規則（RULE BASED）的自動拆音功能……？大家 Stay moe 喔！",
            ["粵語"] = "歡迎使用 Kotoba OMNIVERSE！\n\n--------------------------------------\n\n製作：VSUTAU 同 Gemini。\n\n喺你問之前：係呀，呢個插件有一部分係用 VIBE CODING 寫出嚟嘅。\n\n我唔支持將 AI 用喺商業用途或者作歌上面，呢個亦都係點解我唔賣錢、唔靠呢個工具賺錢嘅原因。我用 Gemini 嘅唯一原因係因為我唔識寫 Lua。\n\n---------------------------------------\n\nKotoba OMNIVERSE 係一個用嚟輸入超過 200 種唔同語言歌詞，並將啲字轉成日文 X-SAMPA 音素嘅工具。\n\n首先，揀選或者搜尋一種語言（按地區分類），然後喺文字框輸入你嘅歌詞。如果你冇揀到任何音符，佢會直接填入去成個工程最開頭嗰幾粒音符；如果你揀咗特定音符，就會淨係改嗰幾粒。如果成個工程一粒音符都冇，佢會自動幫你加返（可以喺「合成設定同偏好」度開關）。\n\n用緊非日文聲庫，例如 Oliver、Maika 或者洛天依？你可以碌落去下面嘅「音素輸出系統」，揀返嗰個聲庫用緊邊種 X-SAMPA，然後平時點打字就點轉。\n\n唔肯定啲音素啱唔啱？剔選「淨係預覽音素」個格仔，佢就會話你知你陣間會輸入啲乜嘢音素！之後你可以自己決定加唔加落去。\n\n---------------------------------------\n\n就算係用 vibe coding，整呢個插件都真係好難。Gemini 其實唔係好擅長寫 LUA，而我又自己加咗幾種語言同功能落去；作為一個從來冇用過 LUA 嘅人，要去執順呢堆 code 真係極度困難。整呢個插件嗰 5 日入面出過好多次錯，依家好可能仲有唔少 bug。講真，如果我有能力自己手寫出嚟，我絕對會自己寫，真係好唔好意思。同埋，俾有用開我整嘅 UTAU 移植聲庫嘅朋友：我整 UTAU 移植係完全唔會用 AI 嘅。\n\n---------------------------------------\n\n多謝你用 Omniverse！我遲啲會繼續更新，加更多語言、新功能，甚至可能喺另一個 script 整一個基於規則（RULE BASED）嘅自動執音功能……？大家繼續 Stay moe 呀！",
            ["العربية"] = "مرحباً بك في Kotoba OMNIVERSE!\n\n--------------------------------------\n\nمن تطوير VSUTAU و Gemini.\n\nقبل أن تسأل: نعم، تم إنشاء هذا البرنامج جزئياً باستخدام VIBE CODING.\n\nأنا لا أدعم استخدام الذكاء الاصطناعي للأغراض التجارية أو لصنع الأغاني، ولهذا السبب لا أبيع هذه الأداة ولا أتربح منها. السبب الوحيد لاستخدامي Gemini هو أنني لا أجيد البرمجة بلغة Lua.\n\n---------------------------------------\n\nKotoba OMNIVERSE هي أداة تُستخدم لإدخال كلمات الأغاني بأكثر من 200 لغة مختلفة وتحويل الكلمات إلى فونيمات X-SAMPA اليابانية.\n\nأولاً، اختر لغة أو ابحث عنها (مصنفة حسب المنطقة) وأدخل كلماتك في مربع النص. إذا لم تقم بتحديد أي نوتات، فسيتم إدخالها في أول نوتات المشروع؛ حدد نوتات معينة لاستهدافها بدلاً من ذلك. إذا لم تكن هناك نوتات في المشروع، فسيقوم بإضافتها تلقائياً نيابةً عنك (يمكن تفعيل ذلك أو إيقافه في قسم التوليف والتفضيلات).\n\nهل لديك بنك صوتي غير ياباني، مثل Oliver أو Maika أو Luo Tianyi؟ يمكنك التمرير لأسفل إلى نظام الفونيمات واختيار نوع X-SAMPA الذي يستخدمه البنك الصوتي، ثم كتابة الكلمات وتحويلها كالمعتاد.\n\nغير متأكد من الفونيمات؟ حدد مربع معاينة الفونيمات وسيعرض لك الفونيمات التي أنت على وشك إدخالها! يمكنك بعد ذلك اختيار إضافتها أم لا.\n\n---------------------------------------\n\nكان من الصعب جداً صنع هذا البرنامج، حتى مع استخدام vibe coding. فإن Gemini ليس بارعاً جداً في لغة LUA وقد قمت بإضافة عدة لغات وميزات بنفسي، وبصفتي شخصاً لم يستخدم LUA من قبل، كان من الصعب للغاية فرز الكود وترتيبه. حدثت عدة أخطاء خلال الأيام الخمسة من صنعه، ولا يزال هناك على الأرجح عدة أخطاء برمجية (bugs). بصدق، لو كنت قادراً على صنع هذا يدوياً، لفعلت ذلك بكل تأكيد. أنا آسف جداً. ولا، لمن يستخدمونها، أنا لا أستخدم الذكاء الاصطناعي في صنع نسخ UTAU الخاصة بي.\n\n---------------------------------------\n\nشكراً لاستخدامك Omniverse! سأقوم بتحديثه في المستقبل، وإضافة المزيد من اللغات، وميزات جديدة، وربما حتى وظيفة تصحيح تلقائي قائمة على القواعد (RULE BASED) في سكربت آخر...؟ ابقوا moe يا رفاق",
            ["Русский"] = "Добро пожаловать в Kotoba OMNIVERSE!\n\n--------------------------------------\n\nОт VSUTAU и Gemini.\n\nСразу отвечу, пока вы не спросили: ДА, ЭТО БЫЛО ЧАСТИЧНО СДЕЛАНО С ПОМОЩЬЮ ВАЙБ-КОДИНГА (VIBE CODED).\n\nЯ не поддерживаю использование ИИ в коммерческих целях или для создания песен. Именно поэтому я не продаю этот инструмент и не получаю с него прибыль. Единственная причина, по которой я использовал Gemini — я не умею программировать на Lua.\n\n---------------------------------------\n\nKotoba OMNIVERSE — это инструмент, позволяющий вводить текст песен на более чем 200 разных языках и преобразовывать слова в японские фонемы X-SAMPA.\n\nСначала выберите или найдите нужный язык (они разделены по регионам) и введите текст в текстовое поле. Если ноты не выделены, текст вставится в первые ноты проекта; чтобы применить его к определённым нотам, просто выделите их. Если в проекте вообще нет нот, плагин добавит их автоматически (это можно включить или отключить в разделе «Синтез и настройки»).\n\nУ вас неяпонский войсбанк, например Oliver, Maika или Luo Tianyi? Прокрутите вниз до пункта «Система фонем» и выберите тип X-SAMPA, который использует ваш войсбанк. Затем просто введите слова и конвертируйте их как обычно.\n\nНе уверены в фонемах? Поставьте галочку «Только предпросмотр фонем», и плагин покажет фонемы перед вставкой! После этого вы сможете решить, добавлять их или нет.\n\n---------------------------------------\n\nСделать этот плагин было действительно тяжело, даже с вайб-кодингом. Gemini не очень хорош в LUA, а я сам добавил туда кучу языков и функций — для человека, который никогда раньше не работал с LUA, разбираться в этом коде было невероятно сложно. За 5 дней разработки вылезло множество ошибок, и, скорее всего, багов там ещё хватает. Честно, если бы я мог написать всё это вручную, я бы обязательно так и сделал. Мне правда очень жаль. И нет, для тех, кто ими пользуется — я не использую ИИ при создании своих портов для UTAU.\n\n---------------------------------------\n\nСпасибо, что пользуетесь Omniverse! В будущем я буду его обновлять: добавлю ещё больше языков, новые функции и, возможно, даже функцию автопатча НА ОСНОВЕ ПРАВИЛ (RULE BASED) в отдельном скрипте...? Stay moe, ребята!",
            ["ไทย"] = "ยินดีต้อนรับสู่ Kotoba OMNIVERSE!\n\n--------------------------------------\n\nโดย VSUTAU และ Gemini\n\nก่อนที่คุณจะถาม: ใช่ ปลั๊กอินนี้ส่วนหนึ่งสร้างขึ้นด้วยการ VIBE CODED\n\nฉันไม่สนับสนุนการใช้ AI เพื่อการค้าหรือการแต่งเพลง นั่นคือเหตุผลที่ฉันไม่ขายหรือหาผลกำไรจากเครื่องมือนี้ เหตุผลเดียวที่ฉันใช้ Gemini ก็เพราะฉันเขียนโค้ดภาษา Lua ไม่เป็น\n\n---------------------------------------\n\nKotoba OMNIVERSE เป็นเครื่องมือสำหรับป้อนเนื้อเพลงได้มากกว่า 200 ภาษา และแปลงคำเหล่านั้นเป็นหน่วยเสียง (Phonemes) X-SAMPA แบบญี่ปุ่น\n\nขั้นแรก ให้เลือกหรือค้นหาภาษา (แบ่งตามภูมิภาค) แล้วพิมพ์เนื้อเพลงลงในกล่องข้อความ หากคุณไม่ได้เลือกโน้ตไว้ ระบบจะแทรกลงในโน้ตแรกๆ ของโปรเจกต์ แต่หากคุณเลือกโน้ตเฉพาะเจาะจงไว้ ระบบจะแก้ไขเฉพาะโน้ตเหล่านั้นแทน และถ้าในโปรเจกต์ยังไม่มีโน้ตเลย ระบบจะเพิ่มโน้ตให้คุณโดยอัตโนมัติ (สามารถเปิด/ปิดได้ในส่วน การสังเคราะห์เสียงและการตั้งค่า)\n\nมีวอยซ์แบงก์ที่ไม่ใช่ภาษาญี่ปุ่นอย่าง Oliver, Maika หรือ Luo Tianyi ใช่ไหม? คุณสามารถเลื่อนลงไปที่ ระบบหน่วยเสียง (Phoneme) แล้วเลือกประเภทของ X-SAMPA ที่วอยซ์แบงก์นั้นใช้ จากนั้นพิมพ์คำและแปลงเสียงได้ตามปกติเลย\n\nไม่แน่ใจเรื่องหน่วยเสียงใช่ไหม? ติ๊กถูกที่ช่อง แสดงตัวอย่างหน่วยเสียงเท่านั้น แล้วระบบจะแสดงหน่วยเสียงที่คุณกำลังจะใส่ให้ดูก่อน! จากนั้นคุณค่อยเลือกได้ว่าจะเพิ่มลงไปหรือไม่\n\n---------------------------------------\n\nการสร้างปลั๊กอินนี้มันยากมากๆ ต่อให้จะใช้วิธี vibe coded ก็ตาม Gemini ไม่ค่อยเก่งภาษา LUA เท่าไหร่ แถมฉันยังเพิ่มภาษาและฟีเจอร์ต่างๆ เข้าไปเองอีก และในฐานะคนที่ไม่เคยใช้ LUA มาก่อน การไล่จัดระเบียบโค้ดทั้งหมดนี้มันยากสุดๆ ตลอด 5 วันที่ทำปลั๊กอินนี้มีเออเรอร์เกิดขึ้นเพียบ และตอนนี้ก็น่าจะยังมีบั๊กเหลืออยูีกหลายจุด พูดจากใจเลยว่าถ้าฉันสามารถเขียนทั้งหมดนี้ด้วยตัวเองได้ ฉันทำไปแล้วแน่นอน ขอโทษจริงๆ นะ และสำหรับคนที่ใช้พอร์ต UTAU ของฉัน: ไม่นะ ฉันไม่ได้ใช้ AI ในการทำพอร์ต UTAU เลย\n\n---------------------------------------\n\nขอบคุณที่ใช้งาน Omniverse! ฉันจะอัปเดตมันอีกในอนาคต ทั้งเพิ่มภาษาให้มากขึ้น ฟีเจอร์ใหม่ๆ และบางทีอาจจะทำฟังก์ชัน autopatch แบบใช้กฎ (RULE BASED) ในอีกสคริปต์หนึ่งด้วย...? Stay moe นะทุกคน",
            ["Tiếng Việt"] = "Chào mừng bạn đến với Kotoba OMNIVERSE!\n\n--------------------------------------\n\nThực hiện bởi VSUTAU và Gemini.\n\nTrước khi bạn hỏi: ĐÚNG VẬY, PLUGIN NÀY ĐƯỢC LÀM MỘT PHẦN BẰNG VIBE CODING.\n\nTôi không ủng hộ việc sử dụng AI cho mục đích thương mại hay sáng tác nhạc. Đó là lý do tôi không bán hay kiếm lợi nhuận từ công cụ này. Lý do duy nhất tôi dùng Gemini là vì tôi không biết lập trình Lua.\n\n---------------------------------------\n\nKotoba OMNIVERSE là công cụ giúp bạn nhập lời bài hát bằng hơn 200 ngôn ngữ khác nhau và chuyển đổi các từ đó thành âm vị (phonemes) X-SAMPA tiếng Nhật.\n\nĐầu tiên, hãy chọn hoặc tìm một ngôn ngữ (được phân loại theo khu vực) và nhập lời bài hát vào ô văn bản. Nếu bạn không chọn nốt nào, lời sẽ được chèn vào các nốt đầu tiên trong dự án; hãy chọn các nốt cụ thể nếu bạn muốn chèn vào đúng vị trí đó. Nếu dự án chưa có nốt nào, plugin sẽ tự động thêm nốt giúp bạn (có thể bật/tắt trong phần Tổng hợp & Tùy chỉnh).\n\nBạn đang dùng voicebank không phải tiếng Nhật như Oliver, Maika hay Lạc Thiên Y (Luo Tianyi)? Hãy cuộn xuống mục Hệ thống âm vị (Phoneme) và chọn loại X-SAMPA mà voicebank đó sử dụng. Sau đó chỉ cần gõ lời và chuyển đổi như bình thường.\n\nChưa chắc chắn về các âm vị? Hãy tích vào ô Chỉ xem trước âm vị và plugin sẽ hiển thị trước các âm vị sắp được chèn! Sau đó bạn có thể chọn có thêm chúng vào hay không.\n\n---------------------------------------\n\nViệc làm ra plugin này thực sự rất khó, kể cả khi dùng vibe coding. Gemini không giỏi LUA cho lắm mà tôi lại tự thêm khá nhiều ngôn ngữ và tính năng; với một người chưa từng đụng vào LUA bao giờ, việc ngồi lọc và sắp xếp đống code này cực kỳ vất vả. Đã có vô số lỗi xảy ra trong suốt 5 ngày làm ra nó, và có lẽ hiện tại vẫn còn kha khá bug. Thật lòng mà nói, nếu tôi có khả năng tự tay viết hết chỗ này, chắc chắn tôi đã làm rồi. Tôi thực sự xin lỗi. Và không, dành cho những ai đang dùng chúng: tôi không dùng AI để làm các bản port UTAU của mình.\n\n---------------------------------------\n\nCảm ơn bạn đã sử dụng Omniverse! Tôi sẽ còn cập nhật thêm trong tương lai: bổ sung thêm nhiều ngôn ngữ, tính năng mới, và biết đâu sẽ có cả một chức năng autopatch DỰA TRÊN QUY TẮC (RULE BASED) ở một script khác...? Stay moe nhé mọi người"
        }

        VSMessageBox(abtTexts[pf.ui] or abtTexts.English, 0)
    end

    if not res or text == "" then return 0 end
    local _, sq = VSDlgGetStringValue("search")
    local curMode = findLang(sq, allL) or pf.defLang
    if not findLang(sq, allL) then
        for _, d in ipairs(drops) do
            local _, v = VSDlgGetStringValue(d.id)
            local key = fromDisp(v)
            if key then curMode = key; break end
        end
    end

    local step, pitch, tokens, rawQ, q = tonumber(pf.nlen:match("%((%d+)%)")) or 240, parsePitch(pf.npitch), {}, {}, {}
    for w in text:gmatch("%S+") do tokens[#tokens+1] = w end
    for idx = 1, #tokens do
        local w = tokens[idx]; local tag = w:match("^%[([%u_]+)%]$")
        if tag and tagMap[tag] then curMode = tagMap[tag]
        elseif w == "-" then if #rawQ > 0 then rawQ[#rawQ+1] = "-" end
        else
            local detectedMode = detectScriptLanguage(w, curMode)
            if detectedMode == curMode then
                local latinGuess = detectLatinLanguage(w)
                if latinGuess then curMode = latinGuess; detectedMode = latinGuess end
            end
            for _, p in ipairs(convertWord(w, detectedMode, tokens[idx+1], pf.out)) do rawQ[#rawQ+1] = p end
        end
    end

    for _, item in ipairs(rawQ) do
        if item == "-" and #q > 0 then
            local p = q[#q]
            local marker = (p:sub(1,4)=="@CN@" and "@CN@") or (p:sub(1,4)=="@KR@" and "@KR@") or (p:sub(1,4)=="@ES@" and "@ES@") or ""
            if marker ~= "" then
                p = p:sub(5)
                if marker == "@CN@" then
                    -- Chinese finals are single phoneme symbols, including nasal finals.
                    q[#q+1] = marker .. (p:match("(%S+)$") or "a")
                else
                    local lastVowel
                    local vowelSet={a=1,e=1,i=1,o=1,u=1,M=1,["7"]=1,je=1,ja=1,j7=1,jo=1,ju=1,oa=1,u7=1,ue=1,ui=1,Mi=1,I=1,U=1}
                    for token in p:gmatch("%S+") do if vowelSet[token] then lastVowel=token end end
                    q[#q+1]=marker..(lastVowel or "a")
                end
            else
                local b, c = p:match("^(.- [aiMeo]) ([^aiMeo].*)$")
                if not b then b, c = p:match("^([aiMeo]) ([^aiMeo].*)$") end
                if b and c then q[#q] = b; q[#q+1] = (b:match("([aiMeo])$") or "a") .. " " .. c
                else q[#q+1] = p:match("([aiMeo])[^aiMeo]*$") or "a" end
            end
        else q[#q+1] = item end
    end
    if pf.out ~= "Japanese X-SAMPA" then q = convertSystem(q, pf.out, curMode == "Japanese") end

    -- Smart syllable distribution: preserve every generated syllable. When the
    -- user has selected notes and there are not enough, automatically insert
    -- the additional notes after the final selected target note. Never pack or
    -- discard syllables to force them into the existing selection.
    local hasHoldMarker = false
    for _, item in ipairs(rawQ) do if item == "-" then hasHoldMarker = true; break end end

    local _, isPreview = VSDlgGetBoolValue("preview")
    local _, showGuide = VSDlgGetBoolValue("guide")
    if showGuide == 1 then
        VSMessageBox(phonemeGuideText(pf.out), 0)
    end
    local diff = #q - #tgt
    local allowOverflow = (pf.autoins == 1)
    if smartDistribution == 1 and #sel > 0 and not hasHoldMarker and #q > #tgt then
        allowOverflow = true
    end

    -- Original phoneme preview behavior: list each generated note, then ask
    -- whether to apply. The pronunciation guide is an independent optional view.
    if isPreview == 1 or (#tgt > 0 and diff ~= 0) then
        local statusLine = "Exact match! (" .. #q .. " notes)"
        if #tgt == 0 then
            statusLine = "Empty track: Will insert " .. #q .. " new notes."
        elseif diff > 0 and smartDistribution == 1 and #sel > 0 and not hasHoldMarker then
            statusLine = string.format("AUTO-INSERT: %d selected notes + %d new notes = %d syllables", #tgt, diff, #q)
        elseif diff > 0 then
            statusLine = string.format("MISMATCH: %d target notes vs %d syllables (+%d overflow)", #tgt, #q, diff)
        elseif diff < 0 then
            statusLine = string.format("MISMATCH: %d target notes vs %d syllables (%d notes will stay unchanged)", #tgt, #q, math.abs(diff))
        end

        local lines = {
            "Language: " .. curMode .. "  |  System: " .. pf.out,
            statusLine,
            "━━━━━━━━━━━━━━━━━━━━"
        }
        for i = 1, #q do
            local tag = ""
            if #tgt > 0 and i > #tgt then tag = "  [+NEW NOTE]"
            elseif rawQ[i] == "-" then tag = "  (Hold)" end
            lines[#lines+1] = string.format("Note %d:  [%s]%s", i, q[i], tag)
        end
        lines[#lines+1] = "━━━━━━━━━━━━━━━━━━━━"

        if #tgt > 0 and diff > 0 and not (smartDistribution == 1 and #sel > 0 and not hasHoldMarker) then
            lines[#lines+1] = string.format("Overflow detected (+%d extra syllables):", diff)
            lines[#lines+1] = "YES = Auto-insert the extra " .. diff .. " note(s) at the end"
            lines[#lines+1] = "NO = Trim extra syllables (only edit your " .. #tgt .. " notes)"
            lines[#lines+1] = "CANCEL = Abort & edit lyrics"
            local ans = VSMessageBox(table.concat(lines, "\n"), 3)
            if ans == 6 then
                allowOverflow = true
            elseif ans == 7 then
                allowOverflow = false
            else
                return 0
            end
        else
            lines[#lines+1] = "Apply these phonemes to the piano roll now?"
            if VSMessageBox(table.concat(lines, "\n"), 1) ~= 1 then
                return 0
            end
        end
    end

    -- 2. Update existing target notes
    local upd = math.min(#tgt, #q)
    for i = 1, upd do
        tgt[i].phonemes = q[i]; tgt[i].phLock = 1
        if pf.wlyr == 1 then tgt[i].lyric = phToLyric(q[i], rawQ[i] == "-") end
        if pf.vib == 1 and tgt[i].durTick >= 480 then tgt[i].vibratoType = 1; tgt[i].vibratoLength = 60 end
        if pf.dyn == 1 then tgt[i].velocity = (rawQ[i] == "-" or tgt[i].durTick < 240) and 54 or 76 end
        VSUpdateNoteEx(tgt[i])
    end

    -- 3. Insert overflow or brand-new notes if allowed
    if allowOverflow and #q > upd then
        local st = (upd > 0) and (tgt[upd].posTick + tgt[upd].durTick) or ((pp and pp.beginPosTick) or 0)
        if upd > 0 then pitch = tgt[upd].noteNum end
        for i = upd + 1, #q do
            local uv = (pf.vib == 1 and step >= 480)
            local lyrOut = (pf.wlyr == 1) and phToLyric(q[i], rawQ[i] == "-") or "a"
            VSInsertNoteEx({
                posTick = st + (i - upd - 1) * step,
                durTick = step,
                noteNum = pitch,
                velocity = (pf.dyn == 1 and (rawQ[i] == "-" or step < 240)) and 54 or 76,
                lyric = lyrOut,
                phonemes = q[i],
                phLock = 1,
                accent = 50,
                bendDepth = 8,
                bendLength = 0,
                decay = 50,
                fallPort = 0,
                opening = 127,
                risePort = 0,
                vibratoLength = uv and 60 or 0,
                vibratoType = uv and 1 or 0
            })
        end
    end
    return 0
end
