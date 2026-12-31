{-# OPTIONS_GHC -O0 #-}
module BuiltinPictures.Primitives (picOfPrimitive) where

import PreludeL
import Control.CUI

-- | Built-in engine RTP primitive & town/facility ASCII art (PictureID 0..999).
--   IDs:
--     0   : Blank mask
--     1   : Treasure chest (closed)
--     2   : Treasure chest (opened)
--     51  : Event picture frame
--     101 : Castle (city)
--     102 : Tavern
--     103 : Inn
--     104 : Trading Post
--     105 : Temple
--     106 : Edge of Town
--     107 : Training Grounds
--     108 : Total Annihilation
picOfPrimitive :: Int -> Craphic
picOfPrimitive 0   = fromTexts 'X' $ replicate 100 (replicate 100 ' ')
picOfPrimitive 1   = treasureChest
picOfPrimitive 2   = treasure
picOfPrimitive 51  = fromTextsA '#' 'w' frame51
picOfPrimitive 101 = city2
picOfPrimitive 102 = tavern
picOfPrimitive 103 = inn
picOfPrimitive 104 = tradingPost
picOfPrimitive 105 = temple
picOfPrimitive 106 = edgeOfTown
picOfPrimitive 107 = trainingGrounds
picOfPrimitive 108 = totalAnnihilationBg
picOfPrimitive _   = mempty

frame51 :: [String]
frame51 =
  ["###########################################################################"   --   1
  ,"###########################################################################"   --   2
  ,"###########################################################################"   --   3
  ,"###########################################################################"   --   4
  ,"###########################################################################"   --   5
  ,"###########################################################################"   --   6
  ,"###########################################################################"   --   7
  ,"###########################################################################"   --   8
  ,"#############+-----------------------------------------------+#############"   --   9
  ,"#############|                                               |#############"   --   10
  ,"#############|                                               |#############"   --   11
  ,"#############|                                               |#############"   --   12
  ,"#############|                                               |#############"   --   13
  ,"#############|                                               |#############"   --   14
  ,"#############|                                               |#############"   --   15
  ,"#############|                                               |#############"   --   16
  ,"#############|                                               |#############"   --   17
  ,"#############|                                               |#############"   --   18
  ,"#############|                                               |#############"   --   19
  ,"#############|                                               |#############"   --   20
  ,"#############|                                               |#############"   --   21
  ,"#############|                                               |#############"   --   22
  ,"#############|                                               |#############"   --   23
  ,"#############|                                               |#############"   --   24
  ,"#############|                                               |#############"   --   25
  ,"#############|                                               |#############"   --   26
  ,"#############|                                               |#############"   --   27
  ,"#############|                                               |#############"   --   28
  ,"#############+-----------------------------------------------+#############"   --   29
  ,"###########################################################################"   --   30
  ,"###########################################################################"   --   31
  ,"###########################################################################"   --   32
  ,"###########################################################################"   --   33
  ,"###########################################################################"   --   34
  ,"###########################################################################"   --   35
  ,"###########################################################################"   --   36
  ,"###########################################################################"   --   37
  ,"###########################################################################"   --   38
  ,"###########################################################################"   --   39
  ,"###########################################################################"   --   40
  ,"###########################################################################"]  --   41


city2 :: Craphic
city2 = fromTextsA ' ' 'B'
  ["O_.?                                                                              =?????dHWWWlt"   --    1
  ,"Z..(:~                                                                            (????dMMSzSwd"   --    2
  ,"3..(x:                .(,                                                         .????XMXRddH9"   --    3
  ,"..._1;                ~(>                                                         _~~+dM@XWqSWZ"   --    4
  ,"o_..(c              ;jK$v<:                                               (ROwwwrrvrrwWMXWkq0WH"   --    5
  ,"_1i__1              +dHYTz&                                               JHywuzXzzzudM#tXWH9Wr"   --    6
  ,"<._1+(+++?++++<      Xk>+J(<                                           ...dMHZzuzuuXXHMXdX9krdr"   --    7
  ,">x-.(zz====l====?+   XH>dR_~                                        ((((((NWHWrzzzuzXMNX0drXzdX"   --    8
  ,"><j:.(z1z1==v<<~~?   XH>?C((                                       ~drOrrd#WWHROwwXwHMSO0dwdHgH"   --    9
  ,"z+j~`-Z===+_:~-  . ` Xy>+1<.                                       (HZrrrdMMMHWwOrwX#8kdAWHHHkt"   --   10
  ,"?(l_.(Xy====z&_~_-...zu>~(_`                                  ;<j++gNRrrwWHWOWXkZOdM#AXmHHW0HKw"   --   11
  ,".._~.(uXy=???zW+::_~_uX>:((`                                  __dz=dM#tOwMKXwWuWXyW#MHHWkMSybKr"   --   12
  ,".....(ZuXc=??=?Uy+;:_XXC<+(`                                  ~(HI=WW9wwdNKWHHWmHMHMHHudWHkwkRd"   --   13
  ,".....(WWZUx=????Zk=+;XU><<(...._                          ;zzOOdNdd#wXHMM#WWWHHkXHMWWHXdqHWXHkW"   --   14
  ,"-_..-(uuZZXx?=1??vWz?Zu>~(~_~Ju+                          <zCttWSkWNHHVXdHWHXRdKdHNdWHudH@MMHwS"   --   15
  ,"<6i-.duZZZZWz??dmx14eXX&us-_(yuz<:;                       jwVzw#WXWSXHVdMHXKXKdHXWNIXqHHXXdKWXQ"   --   16
  ,"<<+<.dZZXZZuWsz?zWHkdHXuuI.?dHWW6<;;;                    :wXZ1d9wwUwU9GWHWdHdWyXQMMkWdSkWXXWHHH"   --   17
  ,"v1+~~qmmmmmQQQkyz?dOvHkXZI`.uZXZZZZZX<<                  (zzGOHUw0kGgHHSHHZQdHHWWHMM@QkgHgqHHHM"   --   18
  ,"<?1<~XHHHHHUUC?9WkAxz?UdWI..vrwXZZZZ0wk~~                (wzrj#udwXXWWWkHHHWyXWHXHM6WgHHHMHkXKk"   --   19
  ,".~..~XWXVOlzO>(~.._7WkAzWR.,UBYYSZZZCXWJ/                jwuXdRUZwwXUVIzHkXHXKXHwpqVWHWWH#zWHNk"   --   20
  ,"~.~._WVXyllOrI(_+_`.(_-?4X&.11><jZZZ<d0XI:             (_wZuXMAXUwwQAgWHWpXHdKdHdWHUWNwdHNwWkNV"   --   21
  ,"-.~~~<<zC1zOOz(_+_`.+_``< (7TXA;(ZZk:j6k2~            :dOKXXUudXRKWXXHHHXbXHWyyyyXHzXH0JH#UXkNI"   --   22
  ,"I-..~_~~__<~~(d__`.+.```+_-.-z-!?XH3~(+XI~  ~($(XzzzwvwwIUXwXXXWSSUVdNM8XyyUWUUXVWHOdHZdHNOdHMn"   --   23
  ,"U0I~~_~___~~_zd_...l_.`.j>(.<u(~>W#zXW7dI:  :JwdHrwOzzdzkzXZZzrtrrrrduWkwVfXffffVWKOdHHkHHUHMMN"   --   24
  ,"wZz~~~.~~~_~(rd<?_(O2...zo(`(l>`_Z0j_>&<+yXXXWXHHkkwXOWWWU0UXurwwwyrHuUSyf0VwCdkXWKOVMMMZXWMNMH"   --   25
  ,"wwz_~~~~~~~(Wydl>_zd$..(OR<.tXo.-WHdXR?$WXVWHbWWWkHkwzdZSjyWWWkWWMNwwHHMXHk<w>dWfWHXwWWZZZZMMNW"   --   26
  ,"wkz~~~<~~_~(fkdO<(tdw-.IrHI.tZC.-VSZnk((XppWWkHWHkWWdwXZ0=WWWWHH998UuZXWkkkkXmdWWWUZZwzZXWHWHNH"   --   27
  ,"<?<~(+OtwwIzpkdwx(zdko-zvZO-OOwo.dWXWXwSuwkZW9WWHHHQkHWH9AQkQKUUXzMMHHHMH@@@@HHHWkWWkWqHWHMHM@@"   --   28
  ,"(JX0XKSCQdkAOWdZt<rwWHHUUVvWNMNpHHHyWXdwkXHHWWW8HWHMHkddWAkkkmJzvCTMHWWWfbHHHfppbHNHMMMMMMMMHH@"   --   29
  ,"M0UUWHWXXWNQQkHmmnwkOOOv(_,(MNMHHHWWyXXyVfffffffpfpppWMMNNMHwdgZzdM@kzOwwXXWXWWWWWMMMMHMMHHMHHH"   --   30
  ,"                                                                                               "   --   31
  ,"                                                                                               "   --   32
  ,"                                                                                               "   --   33
  ,"                                                                                               "   --   34
  ,"                                                                                               "   --   35
  ,"                                                                                               "   --   36
  ,"                                                                                               "   --   37
  ,"                                                                                               "   --   38
  ,"                                                                                               "   --   39
  ,"                                                                                               "]  --   40
--  123456789012345678901234567890123456789012345678901234567890123456789012345
--           1         2         3         4         5         6         7
--

tavern :: Craphic
tavern = fromTextsA ' ' 'B'
  [" . ;?-                                                  ,     ;;,,::. .  "   --    1
  ,"..   +*?:..                                            ,   .-;: ;=~,,:~;;"   --    2
  ,".:,  .,vw*.,,                                            .::~~~:+~,,;~+::"   --    3
  ," ,..:;+oZdXz;,                                          ,-~-=--:,,.;:;~;="   --    4
  ,".;-;+z=zOOwur~:.                                      .-,=~vv-;;;?+= ,-=+"   --    5
  ,",;--=+?+~-;, ,;-~:                                  ,-==;v?rz-~;++?=~?, ;"   --    6
  ,"::+,:,,-=+?+-*zzr?:                                :+~=+;v+z*;--z-z~+++; "   --    7
  ,";:--~-=*rtv*=vztw*-;                             ,;=*?=*rOwuwr=+*?-++==.;"   --    8
  ,":::.,,:-=zvz?tv;ZX:-:                            ++?zzowtz?=;.   ,=?+-;~~"   --    9
  ,"~=z, .,-*oM@@#kOoW**~                            =+?rZOtv+=.       ;=~?=+"   --   10
  ,"=??~+=+=?O@@@@HuXkoo-                          ..~?vXwtvr=;  .;:    .z*++"   --   11
  ,"--?vt*+v*vdW#MdOZuOw+.                        .,,??Xwr?vz:   ;-:.    -?-:"   --   12
  ,"-~*zwv?v*z?roOO?zHkW~.                        ::,+udwOzO*,  -+-:    :?+++"   --   13
  ,"-~+~?:==;;.;+??-+WMH?,                        +: *Xoz*tz;, .~?=;.  .-v+~~"   --   14
  ,"-+: -+?+?tz+-, .?HXd+.;~-                     ?:;rZXwOtv;. ,+?=-=*+;::~;:"   --   15
  ,"~?;;?rvtoztrv=;rtkXX=-wZr?.                   =:,*Zwrout-. :+=tuoz=+**+=?"   --   16
  ,"-~,=zvtOwo+*~.=o*Ovw=*uktz:                   ;;.+ZZXwuO=:.??*Ht*z*zrOz-:"   --   17
  ,"== ,?+?zv-,. .?v-rzo;;-o;+~.                  :; *kZduZZ=; ~?v#HXwttwd~-~"   --   18
  ,"++.   ,. -*=;+ro+z*v++~?,                     :- +XZOXXO~: ~*r@@#uoZ#W==~"   --   19
  ,"++:;??vtooOoOuXXZkXuoz=,;ro*-                 ,; =XkuZuo;, -=z@@MuHW@@v+~"   --   20
  ,"~~wZkddHWWM##Wkwr?~=+-+ -twwv                  . ~XO?-ov=?.;~v###W@@@@Mz;"   --   21
  ,"::twOwZHWWZOr+?~?~+*=:+ ;?ot?.               +vroOot?;Ztzuu,.=HdkZXH@#v?="   --   22
  ,"=ztwXuOtz~-~~=~-v~*t+-+ =?vtz:                ~rotOO+.XukkZOOouOvvokOr++="   --   23
  ,"=?t*~~=-;-~~=+ ~*=zr=;~ ;-=?+                  :~?rottkoowuXZHHHwOOwdO=-="   --   24
  ,"  =~-;;;~~--+*::++**; .    :.                   :=?+==++++=??*zz*Oktoz+;;"   --   25
  ," ::,;;~;-~~+?+:;z+=-                          . ;,=z,          .:rXkZd=;;"   --   26
  ,";;::, --:=~??=,;*;,                .    . ...  ,  ,-r*            ,?wH~:;"   --   27
  ,",-;;, ~~.===+~,;-            .,.       .,:-~~-:. :, :*~     .:       ,-;-"   --   28
  ,".-:,:,-=,=+-=: ..           ,~-::,,,,.     ,,::.     ;;      ,,       -:~"   --   29
  ,",: ,;,:= ;~:                ;----~~~~;::.  ,~?*z?~.  ,   :.      ,;.  ::."]  --   30
--  1234567890123456789012345678901234567890123456789012345678901234567890123
--           1         2         3         4         5         6         7
--

inn :: Craphic
inn = fromTextsA ' ' 'B'
  ["                 ...,.                                    ..    ::,.     "   --    1
  ,"                        .,,,                            ..      ,;;:.    "   --    2
  ,"                              ....                      ,.  :;,          "   --    3
  ,"                                        .,,.               .;-=++-.      "   --    4
  ,"       .                                     .,,,                 ..     "   --    5
  ,"                                                                 ..,,::;:"   --    6
  ,"       ..,         .     .                              . ,:,::...:--;;-;"   --    7
  ,"    .  .           ,.  ,       ,:,.. .                  ;;-~;,;vv-;..;---"   --    8
  ,"           .  .  ... ,,::     .-;;:,.,..          .,..  --~-,vZrO@kv:.~=~"   --    9
  ,"          .. , ,...  ,,,;;    -;;-;;:,.           .,.   ~~~.*W*#@M@@t;:=~"   --   10
  ,"           ,,--,,     . :;    ~----;:,...          ,,.  ==--kHd@@X@@w-:=="   --   11
  ,"            .;*+,             =~~---:,...          .,,  ?*tX@MW@@d@@X;~?+"   --   12
  ,"      ,,:-==~+tO+;,,:;:;--;;~-+===~-:, ..         :.:;  OkHd##W@@W@@u;:+="   --   13
  ,"  .;-      -*zt*+-:,..   ;~;,:===~~;,.            ;,--  kdkZ#Md@@H@@w--*?"   --   14
  ,"   ,: .,;-;vwtv*z::;.,   ;:-::+~~~~;,...          ?=;-  XkkuWWH@@W@@X~?v?"   --   15
  ,"     .,,-+?rZZXXrv+-~=~+;;:=:,+=~~~-,...        ;?Oz--  XZXuM#W@@W@@X+=v?"   --   16
  ,".,,:..,-+=okMkXX?**wOo?+~?-=: =~-;;:.         ;=*rwr~~  wXOudkXZZZuv+;,~~"   --   17
  ,"   :;;zz*zroMMXt=;.=tZMO==~?:               ;~+*zzv*~-  tuouOwuwXuz+=    "   --   18
  ,".,.::?vrOXdW@@Ht?=;tdW@X-+-~,            .:;=++=++z*--  ttorrtroOv~~=    "   --   19
  ,",,. ,=OZdW@@@@@kuv+OW@@k-,:~.         :tt,-~~;--=vr?-~  ZH##HdHkz,.--    "   --   20
  ,"   :,rXHHZM@@@@@@OrXt#@X::;=          =wOtOrOXdkXz?o--  ZHdW@@@@Wv;   :. "   --   21
  ,",..--vXH#uH@@@@@@drZo##X;;;;      ,..,=t=ovv?++~=- r;;  Xko+Oz=vO;       "   --   22
  ,"   : zuwdkZ@M@MWut?tzXMw:;z;=   .:-.. -z=rvrz*-~=~.+;;  *~--==, .        "   --   23
  ,"   ,:?v=*;.XOMHdO~.?;-O?,=? ~:;,....,.;*;?****=~=~ -;-  *~~-;,           "   --   24
  ,"   . ~o+:~v?tZXkdHXOZuOttr??+?+++~++~=~+       .-~ :;:..;                "   --   25
  ,"  .-,+Oz=wWWWHWZuvv?=:,  .:;;-;--;::::,,        :-  :,:-::?rttv-::,..    "   --   26
  ,".-~=++-==..      :--~??ztOwZdHHZO*;,,,..,....   ;-    :*W@@@HO*??+=-;:,. "   --   27
  ,"       .-*tukHWdZovzvOXkWM##MMMM#@#Wdo;.:?rOrz*+- :vuH@@Wutz*z*??+=;;:,, "   --   28
  ,",,:;;~=?*rwXXkXuov??=+??*towZWM@@@@@duXuwo*.  ;vuW@@Hur+-~~~=??++~---;,. "   --   29
  ,".,,,:;;~+*oZZwoo*?=~;;:::-~+?zzv*+~:.      ,?owoz?-    .,:--~-=???=:,,,.."]  --   30
--  1234567890123456789012345678901234567890123456789012345678901234567890123
--           1         2         3         4         5         6         7
--

tradingPost :: Craphic
tradingPost = fromTextsA ' ' 'B'
  ["==~   .,                ;    ,..    ;;;.;:--;-;  ~+*~~=~~~-,     :+*??+~;"   --    1
  ,"??*?=:   ...            ,;          :;,   ..    =?+: , .,      -?vzv+:   "   --    2
  ,"*?*z*??-  .:.                          .,::,:::.:,   ,,,,.   ,;;=~:.     "   --    3
  ,"z+?*vzvz*-  .         .   .....,::;;:;;-~==~-~=~===+=~-++=,    ??=;--;:: "   --    4
  ,"r+++v?*zz?+        .::                   .    ,.   ;=+;    .  +z*?zvv***="   --    5
  ,"~-++t?+t*??  ,   ,::                                 -+*?; ; -OtowO?OOrvz"   --    6
  ,". ~-*++Oz~z     ;:                                     ~rt=~.odXdWkzXZ?*~"   --    7
  ,"z,o+, *=+?r .: --:                                     ,-to*=HkZ@@@MZu?v "   --    8
  ,"o-HO**u- +? ,;;==-:                                   ,:,;+rXHOW@@@@ut-=:"   --    9
  ,"o,WX?wkovrt ,=~.;.                                   : , -,uWukwZwu~;**?-"   --   10
  ,"o-Hw=kutzOO ;+~,;.                                 :Z#w  -:k@M@#@ZvZHZuov"   --   11
  ,"o-du~ZOrvoo ;?+: --~,                              -OkW:;+.k@#@#@@#MdXwr?"   --   12
  ,"o-XX+uwvowo :o+~-*+HW:                            -;=ukZHO wu r#@@@@W@utz"   --   13
  ,"v=ow-vuvzrt+ +~o*~-+v,                           +r?d@HM##,*?=?ZZHdkwZr=."   --   14
  ,"v;Or *o?~=-?=?=?+~;vz~v                          ?-ZXXw?*M?=*z+Xv  ,,,   "   --   15
  ,"v+w* +zvd?;+?XOzwv~*t**                         ;~ r=;? :ZX=+z*wHz=~::;;,"   --   16
  ,"  -- =++@*vM-ZZ*Z+::  ?                         *::?ztMo-u+ ==?zoXov=+=??"   --   17
  ,"?=z~ =*-@v H;?W+?~:,:.*                         t *~=vZurZtoOtv==tOur*~- "   --   18
  ,"*+r= +v~HX;word*++tk@O*,:;                      z;?,~?rz;~*rOZkHW#@@MWddZ"   --   19
  ,"=*r+ =r-wX=rHHXv zk@@k+~ :.                       -. .-:;  .,::;;-~*?~~~ "   --   20
  ,"-vv~ =*,*X=-kMOO,=OZ#H+= ,,  .                    *~  z:~: ,,..          "   --   21
  ,".=~- ~=-=u* wwoO;~zoOO=-:                         :,  ~.~,.:-,:,,  ::    "   --   22
  ," ;,, =; .v? r*=v+ -z*?--*:                        :-  : ;, :;,;,;,.;-    "   --   23
  ,";?:  -*  =* z?=+* - +?=~ *;.               .,:;--;~;, ,,:. :;::,:,.;;    "   --   24
  ,",+.   =z  * -+--? =  ~*=; +*-~===~~-;--;:,      -v+ : =O=  .:,:,,,,:;    "   --   25
  ,":~     ?? +  ?:;?=++~, .:-;==~=+=+=+?**z*zz*?++=~~~-~=+o~ . ,,,.,,.,:    "   --   26
  ,"      ; *~-=-?+=;  .;~===~~~=~~~~=+++++*+??**?*+==+==~;;;  ,,, .,,.,:    "   --   27
  ,"      ,  z+~   .;~~=====-~~~-~===+++=+??+?***?**-  ..        .,. , ,,    "   --   28
  ,"          +?--~~--~-~=~~~~=-=++??+++=?++++??*+?zv=,. .  .      .,,  ,    "   --   29
  ,"    ,..,.  ::--;:;;-~~~---;~~~~-~~~+~===++~+*?+***-. ,.           .      "]  --   30
--  1234567890123456789012345678901234567890123456789012345678901234567890123
--           1         2         3         4         5         6         7
--

temple :: Craphic
temple = fromTextsA ' ' 'B'
  [".,,,:,:;:     . ,:=.,                               :;~;: .     ;;:::::::"   --    1
  ,",....,. :;,  ,. : ; ,                .              ;.-.,.,:  :;:. ,,,,,:"   --    2
  ," ..  .   ;;-.,..: ;:;. ,    .    ... ..,.   .    : .-;; :,.:.--;   ...,:."   --    3
  ,".        .-~~,,,, .;-..~,  ,       .,.       ,  ,?,,~~. ,,,:-~-.        ."   --    4
  ,"          :=~; ... ,:..=:  ...  .:;:,:;:. .., , -+,.;; ,.: ~~+;          "   --    5
  ,"           ~~- :-: ..::~~ ,...,;:,..,..,;;,..,, ~v-::, :;- -~=           "   --    6
  ,"         . ;~;.~+-. .:~=~ ; ,-;:;=+***+=-:;-, ; ~~=:,,,~?=,;=~ .         "   --    7
  ,"           .=:,+*z=,;:-++.~ ;;-?rZWW#WMZo?-;; =:?v-:-,=zz?,,~,           "   --    8
  ,"          . =:,?z*?+~:~~+.+,;=vH##@@@@##@Hv=-.*:+==:~*z*vz,,~...         "   --    9
  ,"          . ~:,?~::v?:-,:~?;~zHMM@@#MM@@MMHv~;+=-:-:?r-:~?,:=.,          "   --   10
  ,"          , ~.:- ,,**:=::?z-~zWk@#@d#d@M@Z#v=-z+;-=:*z,, -,,- ,          "   --   11
  ,"          , - ,; .,~*,r+--=;~zkWW@@@M@@@WHdz~;=--+t:?+,. ::.; : .        "   --   12
  ,",         . :.-: .,:=;zz=~-;-+tHMH#@#@#HWHO?~;-=?rr-+;;; ,=,: .         ,"   --   13
  ,"=.           .;  ,::--;~z?;:-+roOk#dWH#doOtz=;-?*?;~=:,,  -,   .       ,+"   --   14
  ,"~,    ..,: ,.,- .,;;-~ :??=:-?rr*rOovOtw*ztz+:=??;.~~:::. ~:.: ::,:    :="   --   15
  ,":.    :.,: :.,- .,::-~,,--;:-?z*+rtv*tvOv+zv+-:~=:,~-,::: -,,; ,,,:    ,;"   --   16
  ,".     :,:: ;,,- .,, :-,;--,:~+?+=vz*?z*rv=+*?~::-;:~;.,:. -,,; .,::    .:"   --   17
  ,"      ,.,  :..; :;::;-..:;.;=+=-=*?+~+**z+-=?~;~-,,-;;:-- ;,::,.::..    ."   --   18
  ,"     . ,; ,:,;; ;;,::;;:;;.~~~-;=+==~~+=*+;;~=;--:-~;:;=- ,-: , :, ,     "   --   19
  ,"     , ,: : :=: ,;:;:-;,;;:;-;;:~~~~--=;+=-:;-;-~:--;;,~;, =: : :, ,     "   --   20
  ,"     ..:; ; ;=  ,-,:,:;:;:.:;:::-::,..;,~~-:::;-~;-~-::=-, +;.: ;, ,   . "   --   21
  ,"       .: : :~  :-,,;;,,;:,:,:r:-,. . :,-~O;.,;;;,:;-:,-:, ~:,: .,       "   --   22
  ,"       ,. ,.,-  .; ,:,,.;.,.  r.-.    . :,o,..,:-:::;,,;,, -,:: ,:.      "   --   23
  ,"             .     .,   ,   -zrrtrrrrvrrtrvv+  .:,. ,. .   ,     .       "   --   24
  ,"          .        .,:  .. .v++*************t,.,,,,;:..,   ..  . .       "   --   25
  ,"             ~.  . ,,~~=+??*Oz?:;:::::::;:+vwz**?+=~::.,.  =,    .       "   --   26
  ,"          .  =-~++?*zzvrroOOrXX-;:::::::;-wZwOOorvzz**??++=?  .  .       "   --   27
  ,"            .;-=++**zvoZM@@@d@@;,....,,,,-W@d@@@@kuorz??+=~-,..          "   --   28
  ,"   .,::;;--~~==+?*zrwud#@@@o+r= ..,,....  ;v*?k@@@@WkXOrz*??++~~-;;;::,  "   --   29
  ,",,::::;;---~~==+?*zvvrtOwO?;=zrowwXXwOtrvvzvr+-OXXwtvvvrz*?++==~~---;;;;:"]  --   30
--  1234567890123456789012345678901234567890123456789012345678901234567890123
--           1         2         3         4         5         6         7
--

edgeOfTown :: Craphic
edgeOfTown = fromTextsA ' ' 'B'
  ["                                                                         "   --    1
  ,"                                                                         "   --    2
  ,"                                                                         "   --    3
  ,"                                                                         "   --    4
  ,"            ~ -+,=*z.                                                    "   --    5
  ,"       ;+*:?v vt-?rkr=                       .:tr,                       "   --    6
  ," ~     -+=+z=?vv+zvXww+                      .?dz,         zotr:  ,=     "   --    7
  ," uO=   ==~+=:?zzzrrZOuur-                     .,.          +rOuutrv?     "   --    8
  ,"*uZ*=t-=?=-+*+zzzroWHwoO*                                  ;?rtOt?v~ ;   "   --    9
  ,"XuXvvHw-r*?*v*zvvvrdkXOwz                               +*vtrwworoOOot:. "   --   10
  ,"+zuOwZX~dt+vvzrvvorHddZkt                                ;-~=;;=*vrorrv:."   --   11
  ,"kwtzouHwdo;*?.r*zorWdZXZr                                 .;++-+==?z= ..,"   --   12
  ,"uuWuXtOtZZ+XkXotvotMHdZkr                         ~:    :voOttwOr?-=vr*: "   --   13
  ,"OukwkuHXOo-dHdOZtvtWWHdZt                         ?rov=-;;---.;*r?rtorwv,"   --   14
  ,"uZXvZukdHZ?*ouXZvttHdkdkr                         ~vrOt=~- :-; ;= :=**=,:"   --   15
  ,"otZXZuOZXukuOZuO?OtMdddko                           =?tort-*v~,;-..::;+=v"   --   16
  ,"wXkwdwwHXZW#kWdZztrWkHddXz+.                    =?rrz~v?z?;vrr  -;=zrwXXw"   --   17
  ,"wOuoZwXHk##@HHdZ=vO#HHHHXvt**.              -;    .:,~~-;z?*zwvO?ouXZXZOO"   --   18
  ,"OuZZuXdHWv;?kWHuzto#ZddkZtr?z*     .=?*?*vtZuXw*.,:-;~;-tv=~=*ooZddtuwott"   --   19
  ,"uoukuukHw, .~MdXroO#dHHdZOOz*O~   +wwwwOzzoXXXkdo~.--*r**;-OXot?rtwtooOov"   --   20
  ,"uudXkdZkz , =dHX*tw@dHkdHoo*?z?++;ouOuXzv~-+OZkXwtOz~=.=XwWuw:-=?r=+Oot+;"   --   21
  ,"uuHZZXHWz-t=?d#uvroWZkHHdor?+**? *owOdZk-  -zwZZuo=~:.+~oduto .--=t+?~?=:"   --   22
  ,"rOwuuZdM*;v-*WHtzzzwoowtOkO+*+*~ OwOOXkZ:  :vkwOr~+;.r===*tuv;;+zov -.. :"   --   23
  ,"OOouuwXH;-z~*Wktrv*kkkuuut+~=~r+*zrOwduX;  ,*Xuo= ~;~+ ~=rvwrtvr-=+; .,.,"   --   24
  ,"OOOuXXZu??z=*XO+=?+wOrzvvvttoOoOoovzruXXOttvoXr~ .=~=-,,-+=+= ;*+;~,-+++="   --   25
  ,"+=?**rorvtOuXXXdkdddkkkdWHWWWWHMMMWWZOrr*tv*-: ,=*? :,,-*??+; .=? :;.::, "   --   26
  ,"=++=-?*vz*zzvtXZkdkdHHHMWHHWWWWHWM##@@MWkkZwwuuXZO+?zzvwXoor?zz*-  ,?+:. "   --   27
  ,"-==?*z??+??vttwZkZkHZHkXkddHHHdHHWHMMMMWMM#WWMHduwuuwovvrOorvrr+. .::;.  "   --   28
  ,"--=~+?*vvrttoOwuwuuoZZdkkddkkZZdZZHMWHdWMWWHWHHdkXXXOrzvvz??+~====~~:  ;,"   --   29
  ,"+??*?+++*vzvvrrv*?*tzOrttotzorvrttrtttrotOtooOOuuOototoovr**?+++++++-;;;;"]  --   30
--  1234567890123456789012345678901234567890123456789012345678901234567890123
--           1         2         3         4         5         6         7
--

trainingGrounds :: Craphic
trainingGrounds = fromTextsA ' ' 'B'
  ["                                                                         "   --    1
  ,"                 -~                                                      "   --    2
  ,"                 *z~-                                                    "   --    3
  ,"                 z=+*+*~                                                 "   --    4
  ,"                 z~oOozZOv*-                                             "   --    5
  ,"                 z=uXXuwXuuv~                                            "   --    6
  ,"                 z+zov#r**~--                                            "   --    7
  ,"                 v      +uz~-                                            "   --    8
  ,"                 z                                                       "   --    9
  ,"             ?zz *                                                       "   --   10
  ,"    ztr=rOO~rZXo~z                                                       "   --   11
  ,"+  *ot*;Xow;tuXO.~                                                       "   --   12
  ,":;+ruXrruwuowwwz,=      +z                                               "   --   13
  ,":.=tO+vOXZXwZOXz.*z*uw*zXu-                                              "   --   14
  ,";;?wr;:*XOtXkkWz;--toozvo*-                                              "   --   15
  ,";;,-=-;twv;=uuH?--.vooOrZ?~                                              "   --   16
  ,",;:,,,:;+=:?ko+=:. ,towtZ?~                                      ?       "   --   17
  ,";:~++-=;,,,;~?-~;,+?zoutZ*=                                   o  ?*      "   --   18
  ,".,-~=;=-~~++--;,.=XwZt:;z~+                                   wvz+z      "   --   19
  ," ;;-::~~=~==~===~,rOXt~-:==z                   rr*            vtovz      "   --   20
  ,".:,;:;;~-=-~;~=~;,vZdt=+~=~zvz*roz             kz?            vv*vv      "   --   21
  ,".~+-:--=;+~+;=+~, ,~ut=++=-:-=-ru~         Or tuowtz    oww   ttrotOr    "   --   22
  ,":-~-:;~?:+?+~+z;-.,~+z=?+=~-~--;v+         uzwXHO-rouduOk@d  ttrzvvr+ wuu"   --   23
  ,":;-~;;-?~*+~-~+-- ,--z??~~;:-~--; *w OOOOOwHOooZr,Xuk#uXXHkoZ?vowowu-ZuZ?"   --   24
  ,";;;::~~~-+?=-=~:; ,:-z?=;-;:::=++- +OOuuwwud*oZWo=dkdWwHkWXtz+OXXzvw-wXk="   --   25
  ,",:--;~-=-=-~~~-:, ,:~?-. ;;;~;+wZd; zwrtowzu+OXko~dXdOOMdwXH?zrOZrvw=XHMz"   --   26
  ,":;-;;-~-~-~~;;::. .,;=;.,,,:-~=zXkOwuXuuuutOzwuZ*t#duOXwo*oHrwZtOorrv-.  "   --   27
  ,".:;,:;:::::,      . :-::;-=?**vOddZZkkkkkkZZrXZXOtMkWdWuZt+#XoXrotwo=:rkw"   --   28
  ,"    .,,,:;;-~~==zrouZkHW@@@@@@@@@@@@@@@@@@HvrXu#rZ#ZHOZXuO+O?rw-wOwt==zzu"   --   29
  ," ~~ztooouXdWWM@@@@@@@@@###MMMMMWMM#MMM####W#@Mdz=wtZM@@@MWXoOor*vO-=?~r?~"   --   30
  ,"uHM###@#MM#MMWWWMMMM##M#MMMMMM##MMM##@#####@@XOXkWHoZHkkkZdWkW@@duuXuXXuO"   --   31
  ,"dHHHHHWWHWWMWMMMWWWHHWWMMMM#MMMMWMM####M#MM#@@@@@@@@@@#@@@@##MMMM#@##MMWd"   --   32
  ,"HHWMHHHWWWWHHdkdHHWWMMMWMMM#MMMMMMMMWWW#MM##MMMMMWWMMMMWWWWHWMMMMM#MMWHHH"   --   33
  ,"kHdkXddHddddHHHHWWHWMMMMMHMMMWM####W###MMMWMMMMMMMWWWWHMMWWMMMMMWHHHHHdHW"]  --   34
--  1234567890123456789012345678901234567890123456789012345678901234567890123
--           1         2         3         4         5         6         7
--

totalAnnihilationBg :: Craphic
totalAnnihilationBg = fromTextsA ' ' 'B'
  ["                                                                         "   --    1
  ,"                                                                         "   --    2
  ,"                                                                         "   --    3
  ,"                                                                         "   --    4
  ,"                                              :~+*?~:                    "   --    5
  ,"                                             :+wM@#u?;.                  "   --    6
  ,"                                            ,~o@@@@@u+,                  "   --    7
  ,"                                            :+X@@@@@H+:                  "   --    8
  ,"                                            ,~v#@@@@t=,                  "   --    9
  ,"                                             :=zouOv=:                   "   --   10
  ,"                                              ,:---:,                    "   --   11
  ,"                                                                         "   --   12
  ,"                                                                         "   --   13
  ,"                                                                         "   --   14
  ,"                                                                         "   --   15
  ,"                                                                         "   --   16
  ,"                                                                         "   --   17
  ,"                                  ;vor;.                                 "   --   18
  ,"                    -?+:        ,:zzvzv-;.        .:,                    "   --   19
  ,"                   ~vz*z*,     .=+~+v+;+*,      .,~tz,       ,+=-        "   --   20
  ,"       :+o=       ;+?z?~z?,    .=+?=*++**,    .;=?r*v=.     .:kv?        "   --   21
  ,"       :?or,=     ~+=z?-~t:     .:++?**;,...  ,vv~?zv+=+   ,r;v+=:;      "   --   22
  ,"     ,~;?;:-u     ;+*vz~vv:  .....,+?*:,,,,,.,,+r=*vz++;   ,z;z+?:-      "   --   23
  ,"     .;.+zO =     :?zvr~vz:,,,:;;-;*?z---;;:::;zr~zvv+~, .  .;k?=        "   --   24
  ,"  .     +*X; .,:,.:+vvv==r;----~=+=++v?++=~-~~~r=~rvr?~,,::,:~u+~,::;;:, "   --   25
  ," ,,,,,::~?u~---~=~-=zrz==o=??***vrv==?rvvz**zv*o==vvr*~~==~~~+Z+~~~~~~-; "   --   26
  ,".::;-~~=~+X+++?zvz?=?zz?+wvoOwuXXu?=v??uXXZZZuuO?++?z=zrvzvvrvZ=+*?+++=~:"   --   27
  ,".;-~+???~+Xvwrowuuv+~~==~rHM##@@@u~?*z+X@@@@@#Mv*?++?*ukZZZuZwX+*vz*???+-"   --   28
  ,"-+zzzz?~:-=wkkHHdw~-~~+=+*ZkdW#ko=:~~=~?OdMMHkt+~~;:~zuW@MWddO;;::vttrrv?"   --   29
  ,"**z**++*z*zvz*?+~-*rowwuXwuXXuo*~=*vroOwuuXZZXXuwtz?=-+*rOuZuOotvz+=*vrvv"   --   30
  ,"=??+=~~-~-~=+**zrttootototv**?+?*vrrtooooootoootttvvz*+~~~=+???zvvvvvz**="   --   31
  ,",:;:;-~~==+?*+?***???=+++=~~-~=+?**zzzvzz*??*zv*zv*?z*+++==---~-~~==++++="   --   32
  ,";---====+==++====~~-------~~~~~~~++++????=?+?+=+==???+++++==~;--;:;-;;;-;"   --   33
  ,":;;:,,:,,:,..,:,::::-;-;;:-;~~~~;;:--~~~~;-~-~~~~~-;;;:-;;;;;--;-;::::,, "]  --   34
--  1234567890123456789012345678901234567890123456789012345678901234567890123
--           1         2         3         4         5         6         7
--

-- ========================================================================

treasureChest :: Craphic
treasureChest = fromTextsSGR ' '
  ["                                                                           "   --   1
  ,"                                                                           "   --   2
  ,"                                                                           "   --   3
  ,"                                                                           "   --   4
  ,"                                                                           "   --   5
  ,"                                                                           "   --   6
  ,"                                                                           "   --   7
  ,"                                                                           "   --   8
  ,"                                                                           "   --   9
  ,"                                                                           "   --   10
  ,"                                                                           "   --   11
  ,"                                                                           "   --   12
  ,"                                                                           "   --   13
  ,"                                                                           "   --   14
  ,"                                                                           "   --   15
  ,"                                                                           "   --   16
  ,"                                                                           "   --   17
  ,"                                                                           "   --   18
  ,"                                                                           "   --   19
  ,"                                                                           "   --   20
  ,"                                                                           "   --   21
  ,"                                                                           "   --   22
  ,"                                MM@MHHbkk+?4bbWHh_7                        "   --   23
  ,"                    MNggK7TH@@Hm+JWHWfWpfWW,,yWWWW,d                       "   --   24
  ,"                  NNN#HHHHa-?pHWfhYdkfWWfWWW2dpWWpb_                       "   --   25
  ,"                  #H#MHHHHMN,,WfWpk1dHHppWpbN-jkWkM~,                      "   --   26
  ,"                 MMHH#H@HHH@N??pbHq[-WHNAJjZ9-,1uggl(                      "   --   27
  ,"                 M#MMMkMMMMM#[.WH9Y9..JdW3JWM-(HHpbr-                      "   --   28
  ,"                 MHMMHHN#MNNH8?1QggH_(HMNW+WH<WWkWW$(                      "   --   29
  ,"                 #MHMMMMMM##MH+jkWbW:(MHWHWWH_ZHHHW]-                      "   --   30
  ,"                 #HHMMNNMMM#MMHdKHpW<(HbWVVWHdwHNkWHM                      "   --   31
  ,"                 #H#MHMMHHHHHXjdWWWHe(HkfWHWH0xMMHHSd                      "   --   32
  ,"                 M#H#HMHMH@@@VWdQHkHzWNHpWHMM(RSm2C~J                      "   --   33
  ,"                   ##M@MMM@@M0HdMNHHjXHBkg?7>((NggggggH                    "   --   34
  ,"                     NKMMMMMM0HdMMkd9RQQ.gN      NNNN                      "   --   35
  ,"                        NNMHM#WHdmg  gggg                                  "   --   36
  ,"                          Ngggggggggggggmgm                                "   --   37
  ,"                               NNgggggHHggggg                              "   --   38
  ,"                                                                           "   --   39
  ,"                                                                           "]  --   40
  ------------------------------------------------------------------------------------
  ["                                                                           "   --   1
  ,"                                                                           "   --   2
  ,"                                                                           "   --   3
  ,"                                                                           "   --   4
  ,"                                                                           "   --   5
  ,"                                                                           "   --   6
  ,"                                                                           "   --   7
  ,"                                                                           "   --   8
  ,"                                                                           "   --   9
  ,"                                                                           "   --   10
  ,"                                                                           "   --   11
  ,"                                                                           "   --   12
  ,"                                                                           "   --   13
  ,"                                                                           "   --   14
  ,"                                                                           "   --   15
  ,"                                                                           "   --   16
  ,"                                                                           "   --   17
  ,"                                                                           "   --   18
  ,"                                                                           "   --   19
  ,"                                                                           "   --   20
  ,"                                                                           "   --   21
  ,"                                                                           "   --   22
  ,"                                ###################                        "   --   23
  ,"                    ################################                       "   --   24
  ,"                  ##################################                       "   --   25
  ,"                  ##################################B                      "   --   26
  ,"                 ####################################                      "   --   27
  ,"                 ####################################                      "   --   28
  ,"                 ####################################                      "   --   29
  ,"                 ####################################                      "   --   30
  ,"                 ####################################                      "   --   31
  ,"                 ####################################                      "   --   32
  ,"                 BB#############################BBBBB                      "   --   33
  ,"                   BB#######################BBBBBBBBBBB                    "   --   34
  ,"                     BB##################BB      BBBB                      "   --   35
  ,"                        BB###########BBBB                                  "   --   36
  ,"                          BBBBBBBBBBBBBBBBB                                "   --   37
  ,"                               BBBBBBBBBBBBBB                              "   --   38
  ,"                                                                           "   --   39
  ,"                                                                           "]  --   40
--  123456789012345678901234567890123456789012345678901234567890123456789012345
--           1         2         3         4         5         6         7


treasure :: Craphic
treasure = fromTexts ' '
  ["                                                                           "   --   1
  ,"                                                                           "   --   2
  ,"                                                                           "   --   3
  ,"                                                                           "   --   4
  ,"                                                                           "   --   5
  ,"                                                                           "   --   6
  ,"                                                                           "   --   7
  ,"                                                                           "   --   8
  ,"                                                                           "   --   9
  ,"                                                                           "   --   10
  ,"                                                                           "   --   11
  ,"                                                                           "   --   12
  ,"                                                                           "   --   13
  ,"                                                                           "   --   14
  ,"                                                                           "   --   15
  ,"                                                                           "   --   16
  ,"                                                                           "   --   17
  ,"                                                                           "   --   18
  ,"                                                                           "   --   19
  ,"                                                                           "   --   20
  ,"                                                                           "   --   21
  ,"                                                                           "   --   22
  ,"                                                                           "   --   23
  ,"                                                                           "   --   24
  ,"                                                                           "   --   25
  ,"                                                                           "   --   26
  ,"                                         .JMN...                           "   --   27
  ,"                                        ..MMMMMMNn,                        "   --   28
  ,"                                     .MMMMMMMMMHUd#                        "   --   29
  ,"                                     .NM#MMMMMB#XyR                        "   --   30
  ,"                            (Wk..  ` .MM@MMMMMNkM#H,                       "   --   31
  ,"                             (HHW&+ggmMMHMMMMMMM#dkr                       "   --   32
  ,"                          ..JJMMNMMNMMMNNMMMMMMMQgKX:                      "   --   33
  ,"                   qgHMMMMMNNMHMMMNMMNMNHMMNmQe    ?M@Wm-                  "   --   34
  ,"                  7TNMMMMMMMMMNWHHMMMMMMMMMMMNNmNk:w?SdMN,                 "   --   35
  ,"              7HY^ 7'= dNKoJMMBVMMMNMMMNNMNMMNKYWMMMMHMMM'4Nm              "   --   36
  ,"                    dMNMMNWN#5MMMHWHMMNMNNMMNMMNMMMNMMmJ, ....             "   --   37
  ,"                `         ''! jNgMMMNMMMmMMNMMMMMHN#B77?                   "   --   38
  ,"                            JMMMMMMMMMMHMMMHMMM                            "   --   39
  ,"                             _TMM=?MMMNQ}`     gMN+                        "   --   40
  ,"                                   (WM#'`      7''`                        "]  --   41
--  123456789012345678901234567890123456789012345678901234567890123456789012345
--           1         2         3         4         5         6         7


