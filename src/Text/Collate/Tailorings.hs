{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE OverloadedStrings #-}
module Text.Collate.Tailorings
 ( ducetCollation
 , tailorings
 , tailoredCollations )
where

import Text.Collate.Lang
import Text.Collate.TH
import Text.Collate.Collation (suppressContractions, insertElements,
                               Collation, CollationElement(..))

-- | The DUCET collation defined in allkeys.txt.
ducetCollation :: Collation
ducetCollation = $(genCollation "data/allkeys.txt")

applyCJKOverrides :: [Int] -> Collation -> Collation
applyCJKOverrides cps coll = foldr addElt coll (zip cps [0x8000..])
 where
  addElt (cp, weight) = insertElements [cp]
                         [CollationElement False weight 0x0020 0x0002 0x0000]

-- | Like 'tailorings', but with each tailoring already applied to
-- 'ducetCollation'.  Since this is a top-level value, each merged
-- collation is computed at most once, the first time it is used.
tailoredCollations :: [(Lang, Collation)]
tailoredCollations = [(lang, ducetCollation <> tailoring)
                     | (lang, tailoring) <- tailorings]

-- | An association list matching 'Lang's with tailored 'Collation's.
tailorings :: [(Lang, Collation)]
tailorings =
  [("af", $(genCollation "data/tailorings/af.txt"))
  ,("ar", $(genCollation "data/tailorings/ar.txt"))
  ,("as", $(genCollation "data/tailorings/as.txt"))
  ,("az", $(genCollation "data/tailorings/az.txt"))
  ,("be", $(genCollation "data/tailorings/be.txt"))
  ,("bn", $(genCollation "data/tailorings/bn.txt"))
  ,("ca", $(genCollation "data/tailorings/ca.txt"))
  ,("cs", $(genCollation "data/tailorings/cs.txt"))
  ,("cu", suppressContractions [0x0418, 0x0438] $
            $(genCollation "data/tailorings/cu.txt"))
  ,("cy", $(genCollation "data/tailorings/cy.txt"))
  ,("da", $(genCollation "data/tailorings/da.txt"))
  ,("de_AT_u_co_phonebk", $(genCollation "data/tailorings/de_at_ph.txt"))
  ,("de_u_co_phonebk", $(genCollation "data/tailorings/de_phone.txt"))
  ,("dsb", $(genCollation "data/tailorings/dsb.txt"))
  ,("ee", $(genCollation "data/tailorings/ee.txt"))
  ,("eo", $(genCollation "data/tailorings/eo.txt"))
  ,("es", $(genCollation "data/tailorings/es.txt"))
  ,("es_u_co_trad", $(genCollation "data/tailorings/es_trad.txt"))
  ,("et", $(genCollation "data/tailorings/et.txt"))
  ,("fa", $(genCollation "data/tailorings/fa.txt"))
  ,("fi", $(genCollation "data/tailorings/fi.txt"))
  ,("fi_u_co_phonebk", $(genCollation "data/tailorings/fi_phone.txt"))
  ,("fil", $(genCollation "data/tailorings/fil.txt"))
  ,("fo", $(genCollation "data/tailorings/fo.txt"))
  ,("fr_CA", $(genCollation "data/tailorings/fr_ca.txt"))
  ,("gu", $(genCollation "data/tailorings/gu.txt"))
  ,("ha", $(genCollation "data/tailorings/ha.txt"))
  ,("haw", $(genCollation "data/tailorings/haw.txt"))
  ,("he", $(genCollation "data/tailorings/he.txt"))
  ,("hi", $(genCollation "data/tailorings/hi.txt"))
  ,("hr", $(genCollation "data/tailorings/hr.txt"))
  ,("hu", $(genCollation "data/tailorings/hu.txt"))
  ,("hy", $(genCollation "data/tailorings/hy.txt"))
  ,("ig", $(genCollation "data/tailorings/ig.txt"))
  ,("is", $(genCollation "data/tailorings/is.txt"))
  ,("ja", applyCJKOverrides
            ($(genCJKOverrides "data/cjk/JISX0208.txt")) $
            $(genCollation "data/tailorings/ja.txt"))
  ,("kk", $(genCollation "data/tailorings/kk.txt"))
  ,("kl", $(genCollation "data/tailorings/kl.txt"))
  ,("kn", $(genCollation "data/tailorings/kn.txt"))
  ,("ko", $(genCollation "data/tailorings/ko.txt"))
  ,("kok", $(genCollation "data/tailorings/kok.txt"))
  ,("lkt", $(genCollation "data/tailorings/lkt.txt"))
  ,("ln", $(genCollation "data/tailorings/ln.txt"))
  ,("lt", $(genCollation "data/tailorings/lt.txt"))
  ,("lv", $(genCollation "data/tailorings/lv.txt"))
  ,("mk", suppressContractions [0x0418, 0x0438] $
           $(genCollation "data/tailorings/mk.txt"))
  ,("ml", $(genCollation "data/tailorings/ml.txt"))
  ,("mr", $(genCollation "data/tailorings/mr.txt"))
  ,("mt", $(genCollation "data/tailorings/mt.txt"))
  ,("nb", $(genCollation "data/tailorings/nb.txt"))
  ,("nn", $(genCollation "data/tailorings/nn.txt"))
  ,("nso", $(genCollation "data/tailorings/nso.txt"))
  ,("om", $(genCollation "data/tailorings/om.txt"))
  ,("or", $(genCollation "data/tailorings/or.txt"))
  ,("pa", $(genCollation "data/tailorings/pa.txt"))
  ,("pl", $(genCollation "data/tailorings/pl.txt"))
  ,("ro", $(genCollation "data/tailorings/ro.txt"))
  ,("sa", $(genCollation "data/tailorings/sa.txt"))
  ,("se", $(genCollation "data/tailorings/se.txt"))
  ,("si", $(genCollation "data/tailorings/si.txt"))
  ,("si_u_co_dict", $(genCollation "data/tailorings/si_dict.txt"))
  ,("sk", $(genCollation "data/tailorings/sk.txt"))
  ,("sl", $(genCollation "data/tailorings/sl.txt"))
  ,("sq", $(genCollation "data/tailorings/sq.txt"))
  ,("sr", suppressContractions [0x0418, 0x0438] $
            $(genCollation "data/tailorings/sr.txt"))
  ,("sv", $(genCollation "data/tailorings/sv.txt"))
  ,("sv_u_co_reformed", $(genCollation "data/tailorings/sv_refo.txt"))
  ,("ta", $(genCollation "data/tailorings/ta.txt"))
  ,("te", $(genCollation "data/tailorings/te.txt"))
  ,("th", $(genCollation "data/tailorings/th.txt"))
  ,("tn", $(genCollation "data/tailorings/tn.txt"))
  ,("to", $(genCollation "data/tailorings/to.txt"))
  ,("tr", $(genCollation "data/tailorings/tr.txt"))
  ,("ug_Cyrl", $(genCollation "data/tailorings/ug_cyrl.txt"))
  ,("uk", $(genCollation "data/tailorings/uk.txt"))
  ,("ur", $(genCollation "data/tailorings/ur.txt"))
  ,("vi", $(genCollation "data/tailorings/vi.txt"))
  ,("vo", $(genCollation "data/tailorings/vo.txt"))
  ,("wae", $(genCollation "data/tailorings/wae.txt"))
  ,("wo", $(genCollation "data/tailorings/wo.txt"))
  ,("yo", $(genCollation "data/tailorings/yo.txt"))
  ,("zh", $(genCollation "data/tailorings/zh.txt"))
  ,("zh_u_co_big5han", applyCJKOverrides
                    ($(genCJKOverrides "data/cjk/Big5.txt")) $
                    $(genCollation "data/tailorings/zh_big5.txt"))
  ,("zh_u_co_gb2312", applyCJKOverrides
                      ($(genCJKOverrides "data/cjk/GB2312.txt")) $
                      $(genCollation "data/tailorings/zh_gb.txt"))
  ,("zh_u_co_pinyin", applyCJKOverrides
                      ($(genCJKOverrides "data/cjk/Pinyin.txt")) $
                       $(genCollation "data/tailorings/zh_pin.txt"))
  ,("zh_u_co_stroke", applyCJKOverrides
                        ($(genCJKOverrides "data/cjk/Stroke.txt")) $
                        $(genCollation "data/tailorings/zh_strk.txt"))
  ,("zh_u_co_zhuyin", applyCJKOverrides
                       ($(genCJKOverrides "data/cjk/Zhuyin.txt")) $
                      $(genCollation "data/tailorings/zh_zhu.txt"))
  ]
