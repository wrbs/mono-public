(abstract_algebra (
  (provides ((abstract_algebra v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/abstract_algebra/archive/c4494f49e9c21b81aa1a85e020ccd74054d29b57.tar.gz))
        (hashes (
          sha256=6c30ff2304165631c93774f797d24be9c7e9446d455ed03dde3dabb6d3f6d323)))))))))

(accessor (
  (provides ((accessor v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/accessor/archive/92e26c741384a5e955086c9ee56e3ac2ed58f251.tar.gz))
        (hashes (
          sha256=7d78f283f3540781331b48e7256f186f60ce811de4e0c37addd474fa74358f07)))))))))

(accessor_async (
  (provides ((accessor_async v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/accessor_async/archive/a1d67a098f390efdb5a5014a4940fbb83bef6b08.tar.gz))
        (hashes (
          sha256=9c1084806e0ba3868aff647a05b1a8d8c13019101ce045774a6fe4f97aeb3f05)))))))))

(accessor_base (
  (provides ((accessor_base v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/accessor_base/archive/8b492cb5f150a83e41f47644d25ea8c16ec6f153.tar.gz))
        (hashes (
          sha256=cf9ac91e9a30bb25d9f5f35be62ce037e0e1a395d25fd9aef2390e54d4ce63b2)))))))))

(accessor_core (
  (provides ((accessor_core v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/accessor_core/archive/af6ac593d1d311c74eca0a1febbe1dd79924dce3.tar.gz))
        (hashes (
          sha256=afd04b7195bbdfe61dab4e5760538f8a113735946d67a70386b1458414a4a2c6)))))))))

(am_running_how_js (
  (provides ((am_running_how_js v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/am_running_how_js/archive/59c43a895d1b64b70d7a9adb026e98385810187f.tar.gz))
        (hashes (
          sha256=a8ddd4afc388225e7cccd713ca7fcb3de1cda5b30d99632458e9c49eec955dac)))))))))

(am_running_test (
  (provides ((am_running_test v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/am_running_test/archive/2ebd88491772728a1f3015821946dc802fcc6988.tar.gz))
        (hashes (
          sha256=7f1cd5bd52bf72644f5596fef06423c7f8ed9072a175b77586e66769d656174a)))))))))

(angstrom (
  (provides (
    (angstrom       0.16.1+ox1)
    (angstrom-async 0.16.1)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/inhabitedtype/angstrom/archive/0.16.1.tar.gz))
        (hashes (
          md5=a9e096b4b2b8e4e3bb17d472bbccaad0
          sha256=143536fb4d049574c539b9990840615e078ed3dd94e1d24888293f68349a100b)))))))
  (extra (
    (angstrom-local-args.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/angstrom/angstrom.0.16.1+ox1/files/angstrom-local-args.patch))
      (hashes (
        sha256=86d4cc6c2f055e019b6d76be7494f163b7cc54899c6a8d064660209cd06bf375))))
    (angstrom-portability.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/angstrom/angstrom.0.16.1+ox1/files/angstrom-portability.patch))
      (hashes (
        sha256=416aa3854587d9dda595ec249a25d9eab48f12ab4435fe3985ff29b954f23c28))))
    (angstrom.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/angstrom/angstrom.0.16.1+ox1/files/angstrom.patch))
      (hashes (
        sha256=aae6c77baa7d95c460add8ccc09a224b148cfa8d6c30c6f4e224ebd0baef4b81))))
    (dune.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/angstrom/angstrom.0.16.1+ox1/files/dune.patch))
      (hashes (
        sha256=8e57274a7aff52a5843103f574fc1ef08293e27699e2608dae3cb7041b67f5a7))))
    (test.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/angstrom/angstrom.0.16.1+ox1/files/test.patch))
      (hashes (
        sha256=b7bb9c8483306250d6d859fe855daeb4049c33b818b768da3a5d5da738c95cb1))))))
  (patches (
    angstrom.patch
    angstrom-portability.patch
    angstrom-local-args.patch
    dune.patch
    test.patch))))

(assert_false (
  (provides ((assert_false v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/assert_false/archive/6c1ca99a2011441aa06d61bc677b9f9116a40da9.tar.gz))
        (hashes (
          sha256=f1f34fde57f451549975fc4da277778d42473956c18b9d49f7ed5548d0cdcd69)))))))))

(astring (
  (provides ((astring 0.8.5+dune)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/dune-universe/astring/archive/v0.8.5+dune.tar.gz))
        (hashes (
          sha256=11327c202fd0115f3a2bf7710c9c603b979a32ba9b16c1a64ba155857233acc8)))))))))

(async (
  (provides ((async v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async/archive/bc26b0d712074459253ae92d76be6b933808505d.tar.gz))
        (hashes (
          sha256=ab2f84155afe92b7dcd7c49f03b48c52b1805110542c6e230b6bcfc97e855745)))))))))

(async_durable (
  (provides ((async_durable v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_durable/archive/8ca32fff98cfc73afbcc48588df16709983d25e6.tar.gz))
        (hashes (
          sha256=ff377a4e6a6685d187e44c1fbc9cd8d8a28e311e65f60fde59bde549cf53ede4)))))))))

(async_extra (
  (provides ((async_extra v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_extra/archive/c2e17bbabcd579c14beb12ee28cdbbf08d868003.tar.gz))
        (hashes (
          sha256=1ec4bd7581dd14aebd0370ec37760d09c1addd344321972926e7ccc1a208100a)))))))))

(async_find (
  (provides ((async_find v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_find/archive/7c894a72924fe27461a15ffe53f1eb9d70bf8699.tar.gz))
        (hashes (
          sha256=ca5619f58473489985b8b2e2f6d97cf1bab2ce28cdb670e6105b9de68ed94ec7)))))))))

(async_inotify (
  (provides ((async_inotify v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_inotify/archive/9cfae64e4457971bf0cfbafea81415885dd218ad.tar.gz))
        (hashes (
          sha256=ca250ebf0fb4dd878e7b5f4fd65b73f991604686ef378013740b413f842bd2eb)))))))))

(async_interactive (
  (provides ((async_interactive v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_interactive/archive/30027079f2038afb933350449e700c6f440e1197.tar.gz))
        (hashes (
          sha256=3ba4258fb51fb6e9f315f6c3f8ff9a28f91280621877b12285835adc6030cd15)))))))))

(async_iterator (
  (provides ((async_iterator v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_iterator/archive/4ffa71ba56c75c1c9955734e66c2717137bb1435.tar.gz))
        (hashes (
          sha256=85f68f331ff60df8e9f38bfdcd3e5bebebce29cace90131af6dad8e85837d60b)))))))))

(async_js (
  (provides ((async_js v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_js/archive/ad81320503bfb5d750ecbaa2dd88bc9b1ebfd526.tar.gz))
        (hashes (
          sha256=8e0ec5b50384cdc1eb564debbbd2e51939dbb81970da2d24d08564fb630d449b)))))))))

(async_kernel (
  (provides ((async_kernel v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_kernel/archive/8c0c62a6440000206640609d133220ecf494238d.tar.gz))
        (hashes (
          sha256=87293a9c06be28ba21f00324264755c37748c735220d5216ce6f32d400470e1f)))))))))

(async_log (
  (provides ((async_log v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_log/archive/7f26e5b9def412425b0dac3b40a73a6b126e81aa.tar.gz))
        (hashes (
          sha256=2d8ce48ba205c96b5425db8c130616957b5f02a6e5f4ba81b6f8c670fd9f4761)))))))))

(async_rpc_kernel (
  (provides ((async_rpc_kernel v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_rpc_kernel/archive/004d5288de2cbd2e6b3b137f7419423ecfbfa1aa.tar.gz))
        (hashes (
          sha256=d0f9ea9cce6e0c4c414f633dccf9f9af8a760a55870a1872cfced5d75d89ef8d)))))))))

(async_rpc_websocket (
  (provides ((async_rpc_websocket v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_rpc_websocket/archive/cc9423f52d0ab3780d0ef7d4d25bc3c3b5c4dd92.tar.gz))
        (hashes (
          sha256=903cf0264c951dc9fefdbd93bb5c1fe2624c6d8f109db4a8408fcf5ba8fdfee5)))))))))

(async_sendfile (
  (provides ((async_sendfile v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_sendfile/archive/ffa8d046c785118eae006323b066a23df8ef6632.tar.gz))
        (hashes (
          sha256=085fa2caaa8227d17542e63ff371eb4bebadea75a742507d0662dd2ba50f9f54)))))))))

(async_shell (
  (provides ((async_shell v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_shell/archive/7848a44df5e0fa834c0d6e7336e7c086d575d5c9.tar.gz))
        (hashes (
          sha256=7c48385dee96c5d84242f818ae3e33b3a51c4d346067409dda6f73dd03a204e4)))))))))

(async_ssl (
  (provides ((async_ssl v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_ssl/archive/05863ad0f48dce9cd57f444ba8c758b846c1335b.tar.gz))
        (hashes (
          sha256=00a2ebc7d90fe5f28e79e76e1eae3bd640b74d0460c5b9f7a158fd0b14675928)))))))))

(async_udp (
  (provides ((async_udp v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_udp/archive/5834e7e1c57afa6001b76afb4064d8b659b47a72.tar.gz))
        (hashes (
          sha256=eedf6d8585f4bf977eb89688d4a19d0181af11a6f7876df36b3653f8cd7d4c4d)))))))))

(async_unix (
  (provides ((async_unix v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_unix/archive/851550ba4dd6806ba5dde862b1821a998cd6a712.tar.gz))
        (hashes (
          sha256=f5aeb090431546d75c6d443d7c3d1ec98fcd287c848aafd203768071447a532c)))))))))

(async_websocket (
  (provides ((async_websocket v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/async_websocket/archive/c64464c0aa850dad01d3db061263d1acc28bd914.tar.gz))
        (hashes (
          sha256=da51976a5c6772fb79f26bca4f62eccc8dc733a9b91dd2d7e86c841b52f07d46)))))))))

(await (
  (provides ((await v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/await/archive/ed1bfd24f1ef308d844ba499499fd3aab515c1ba.tar.gz))
        (hashes (
          sha256=6ae7ecfb84ac2f052319073307671520dbaf1bb6671918622127bfc3098f23aa)))))))))

(await_in_async (
  (provides ((await_in_async v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/await_in_async/archive/cd590d214da5487fac4e078931cef028bd170fd2.tar.gz))
        (hashes (
          sha256=e6c9991f9fc07bd1baa7d28b3ab57b64c82616730384ae23c132b20e6a0ce2eb)))))))))

(babel (
  (provides ((babel v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/babel/archive/1dee605ffe55e0389dd1e77a2fd0abed67f2a20d.tar.gz))
        (hashes (
          sha256=1edb9b43448a461705438078da0535f21392205f6fb2ae406d621f09c2e70126)))))))))

(base (
  (provides ((base v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/base/archive/b83813de4fac3a666503269dcb0719c2b2744994.tar.gz))
        (hashes (
          sha256=3ae3f8a98a07a38b57e5e3ee8e765d95435ff8c5e40c294d2dfa1b2d8bf98654)))))))))

(base_bigstring (
  (provides ((base_bigstring v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/base_bigstring/archive/24913a93b0d1c537a873bc457ff5d7b3c5159642.tar.gz))
        (hashes (
          sha256=fcb930031256cecd94609a73bfd892f34dad49539ee823a7d6ce1bf3b80f304e)))))))))

(base_internalhash_types (
  (provides ((base_internalhash_types v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/base_internalhash_types/archive/8cfd9d5e505cbb08f2d5355a9900ad76da2b3713.tar.gz))
        (hashes (
          sha256=3d7fc13ffdafe6c519b26aa6a7cbb0601972bfeb382633980037f9decee12aa6)))))))))

(base_lite (
  (provides ((base_lite v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/base_lite/archive/b75d2ddb30593e61a31ae9749f527842c85035c6.tar.gz))
        (hashes (
          sha256=8368f6de09af7635484f1a33b2f4f035ac1f3153cd379d507d00b03c5155062f)))))))))

(base_quickcheck (
  (provides ((base_quickcheck v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/base_quickcheck/archive/8a467356a6754c8ddf3d31894805b916398cc8ca.tar.gz))
        (hashes (
          sha256=ed8277eec6de819ce3b8e557001022c9658ca5159ea2aefe9f72cf81eef4eb8c)))))))))

(base_stubs (
  (provides ((base_stubs v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/base_stubs/archive/13173cbff7367e6c99aab16614694bdd33a84236.tar.gz))
        (hashes (
          sha256=e05290ec05056fae796f2337d0b83a0d5c4e40f71d77c3b3a2ae8dcfaad70fa8)))))))))

(base_test (
  (provides ((base_test v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/base_test/archive/eb46488bdf53c20046dc143dae1f89380d4611d7.tar.gz))
        (hashes (
          sha256=27aa756008a2e3ea807738e8746ec2bc2407e3347e34983fc699e31b16f96022)))))))))

(base_trie (
  (provides ((base_trie v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/base_trie/archive/aafdc66a3e4fba46811dfceea00fcf1d2cbf1508.tar.gz))
        (hashes (
          sha256=3f7647dec5376c37303ad806f648bebb05f3df29c0a1695ac71ab9b8aaf8708c)))))))))

(base_yojson (
  (provides ((base_yojson v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/base_yojson/archive/061aecabd11daac18e67de54cd375856173b964c.tar.gz))
        (hashes (
          sha256=61476183ff4286c70abba120f0fee62d73a2eb6d525e18e54d2e6b0d30d21c1a)))))))))

(basement (
  (provides ((basement v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/basement/archive/16634379405defb741e903cb5011c76eb885bcb1.tar.gz))
        (hashes (
          sha256=a0ebf647cf3331acfc746d2d659f29a5f623970de3b9fc59d38d92c0aadd79e8)))))))
  (extra ((
    fix-macos-include-order.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/basement/basement.v0.18~preview.133.03+642/files/fix-macos-include-order.patch))
      (hashes (
        sha256=d7a23063258cc486291972fe2628b35fc1dc09effcd71eb8414ffd6bae742cf1))))))
  (patches (fix-macos-include-order.patch))))

(basement_test (
  (provides ((basement_test v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/basement_test/archive/aa0773e87ec0d69eb2e49a3f10a877a0163656ca.tar.gz))
        (hashes (
          sha256=4d0718f2b80d12c343b6af8e5474357da6af06dec7e985a9af51090ae5caede3)))))))))

(bidirectional_map (
  (provides ((bidirectional_map v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bidirectional_map/archive/666dc396495799921ccb0e388d8f5e84dc086543.tar.gz))
        (hashes (
          sha256=b7f533556c463e31a289ee70c0725f97b74bb96ca9a0b3addafd31527aeec006)))))))))

(big_percent (
  (provides ((big_percent v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/big_percent/archive/b57f36428fb2a10a56ebbab8a34145e40d3a49b4.tar.gz))
        (hashes (
          sha256=6da7f0d0eeedb29e8756e2723c27de6cf521a1aa956413278bb538f27224de09)))))))))

(bigdecimal (
  (provides ((bigdecimal v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bigdecimal/archive/33969d40ebe30233705af74f4f8f9f65df13245e.tar.gz))
        (hashes (
          sha256=aa93c025df041df49d815df4dfebfa68ab6ecbe9791cc8a8eb973e15d2e17c0f)))))))))

(bignum (
  (provides ((bignum v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bignum/archive/4aeef43d3dba99a15d01b3cb275c58361c4d23d1.tar.gz))
        (hashes (
          sha256=ef45b8a39b542880651b98501a3ac305b6bfd32e1073df698a76523d32b0f12e)))))))))

(bigstringaf (
  (provides ((bigstringaf 0.10.0+ox)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/inhabitedtype/bigstringaf/archive/0.10.0.tar.gz))
        (hashes (
          sha512=b51c756925d7016ffd7eac49e69393a1897391ca2685a8c30c7b6e3917b4d66c9400b49e8986d0f03329197b95ad52e096ff83dea5e03571cb5bc3d9a5170602
          sha256=ed92f5b05fbc11b9defcec734d59b1068f3717a9ae4f9705c16c7f7ac3729f28
          md5=be0a44416840852777651150757a0a3b)))))))
  (extra (
    (bigstringaf.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/bigstringaf/bigstringaf.0.10.0+ox/files/bigstringaf.patch))
      (hashes (
        sha256=1e2edf289287ca3f8aee126623c5d59c06c5b31e7564361a1e8271966b883747))))
    (test.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/bigstringaf/bigstringaf.0.10.0+ox/files/test.patch))
      (hashes (
        sha256=7516563c8aed3f9be512616c29e2b5b56671ce8873612dfc0a51b85faac3700a))))))
  (patches (bigstringaf.patch test.patch))))

(bin_prot (
  (provides ((bin_prot v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bin_prot/archive/fb69f2aa49e258122495f1cf9a091127d06aae20.tar.gz))
        (hashes (
          sha256=0f7cdd55ae6e1c7f8d8ed3ba57702d885b8a0e21c1d27f27457a75ee0c4a2f69)))))))))

(binable_and_sexpable (
  (provides ((binable_and_sexpable v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/binable_and_sexpable/archive/694b648cc96c999b04e19a2c28f781365760cfa6.tar.gz))
        (hashes (
          sha256=8d2b676cc0fd74ee9fd8adc87533470b147001ed3c7288db6456bfd541791d1a)))))))))

(bitset (
  (provides ((bitset v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bitset/archive/b452303961102200281f120a69b1bf59e9a04f50.tar.gz))
        (hashes (
          sha256=2a2c8ee25824c1e81bb82f172d1bf00605734621d01c4c2bd9bf1a5f2206bfd9)))))))))

(bonsai (
  (provides ((bonsai v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai/archive/4fb0fab29b46c7e96fc4cd628e339475f961aae9.tar.gz))
        (hashes (
          sha256=5bdc095f75b283a08b3ab006a00ad44a98abf2ae96f6580d5c203756f435d489)))))))))

(bonsai_bench (
  (provides ((bonsai_bench v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai_bench/archive/ae1e70b5bed75754852d3fac886b439487399b90.tar.gz))
        (hashes (
          sha256=afe241693c0f72044ead09ffac231db0a492a1c486be2e64c325476c9d35494a)))))))))

(bonsai_concrete (
  (provides ((bonsai_concrete v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai_concrete/archive/6e9d3d1dca094bc0b34aa5861c088e6012aae3ee.tar.gz))
        (hashes (
          sha256=7111ed417e08ecdd718263306230ff1bb8e51a9eda4438f37d1c7432ca5bd832)))))))))

(bonsai_examples (
  (provides ((bonsai_examples v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai_examples/archive/4c9f493de019e7dd7e0637d2b0860ce07aa43a19.tar.gz))
        (hashes (
          sha256=ee437c314326bedc09004dcd19624b90e0dc2341f5a83ae0ac65fa5fd81a5715)))))))))

(bonsai_term (
  (provides ((bonsai_term v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai_term/archive/5f9c0eb8de7d162060ca8f3598c01582fd55760a.tar.gz))
        (hashes (
          sha256=95649df19df9a837a6d9a5e20f29a7905572c87630959515bb4bb67c42e40ed0)))))))))

(bonsai_term_components (
  (provides ((bonsai_term_components v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai_term_components/archive/738bc4e9f8f2ba244e4120d15c5993aa332fffaa.tar.gz))
        (hashes (
          sha256=3f418051d21788fdec3989e06a53a79662422c121938faa7ac4d1b959e7ad7a2)))))))))

(bonsai_term_devtools_kernel (
  (provides ((bonsai_term_devtools_kernel v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai_term_devtools_kernel/archive/b6ac6aebbf24da7edb199915c218fc8ae032db41.tar.gz))
        (hashes (
          sha256=c443c2207ffeac87bd21dfff5e4967bbefd97b762646a4820bb3cd9c26ad327e)))))))))

(bonsai_term_examples (
  (provides ((bonsai_term_examples v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai_term_examples/archive/fb98cbc8ea75fc774def9a4992bdbcb1fed56a2a.tar.gz))
        (hashes (
          sha256=80bc35ee66df368a29927f7e57ddb931d25edc282de357fd5694574e24bf9254)))))))))

(bonsai_term_test (
  (provides ((bonsai_term_test v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai_term_test/archive/499f604b84b74f3c03210aa6fa5f772c912a41e5.tar.gz))
        (hashes (
          sha256=08de516c4337ef7b196e1f82d78a89b7e520bcb49b4aa13e49ae4ba5b6f3c194)))))))))

(bonsai_test (
  (provides ((bonsai_test v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai_test/archive/6c1c85924d3ec2e0f167eed466f6cf3b638e2971.tar.gz))
        (hashes (
          sha256=834a3819ac8a80a8e9a3c2ca52ab41974e5de8507201c110e477ad6a754c0734)))))))))

(bonsai_web (
  (provides ((bonsai_web v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai_web/archive/c185cc5a1e5739ea55c398145adad381fc92301d.tar.gz))
        (hashes (
          sha256=41940124091339935c9eda5ef838d080c31b400b31eff0905ec88cd79e439c7a)))))))))

(bonsai_web_components (
  (provides ((bonsai_web_components v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai_web_components/archive/64bc980972d6e5701f57dcf32f527a47cbbf60e9.tar.gz))
        (hashes (
          sha256=463ce0729d847fc784b5aac61a9cd532b0be012198b453c37e1e62ab33d947c4)))))))))

(bonsai_web_test (
  (provides ((bonsai_web_test v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/bonsai_web_test/archive/14891b6e211fcc31df6919b0b6f584930f4c2f2c.tar.gz))
        (hashes (
          sha256=1eb5484dfff09ed8dec0ac3e9f843d3f823d9e7611442e0ac9a8bad477cee0e1)))))))))

(browser (
  (provides ((browser v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/browser/archive/80a6f3e7c11866901341a35b8a684ae3e84a69c6.tar.gz))
        (hashes (
          sha256=12936970e4712147d930596b29993010e191aca5f784bdc680a782a811e5a9ab)))))))))

(camlp-streams (
  (provides ((camlp-streams 5.0.1)))
  (source ((
    base (
      Http (
        (urls (https://github.com/ocaml/camlp-streams/archive/v5.0.1.tar.gz))
        (hashes (
          md5=afc874b25f7a1f13e8f5cfc1182b51a7
          sha512=2efa8dd4a636217c8d49bac1e4e7e5558fc2f45cfea66514140a59fd99dd08d61fb9f1e17804997ff648b71b13820a5d4a1eb70fed9d848aa2abd6e41f853c86)))))))))

(capitalization (
  (provides ((capitalization v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/capitalization/archive/b7d9cf2b53f6391ddcdef30e274219ffabdaa571.tar.gz))
        (hashes (
          sha256=0970135a5d1289103feaff0c39b54eddf123dda1cda87a5ea82c86e8fcf6610f)))))))))

(capsule (
  (provides ((capsule v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/capsule/archive/2a5df6c0d27c7bc527861f1c7e7c266b7fae4b93.tar.gz))
        (hashes (
          sha256=86e55e5c6f7a05c1d199ef30d95e18e22ff09dc5bc569422d786ddff64c58291)))))))))

(capsule0 (
  (provides ((capsule0 v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/capsule0/archive/17c574f0431793c7a78b42435a62d989f3845905.tar.gz))
        (hashes (
          sha256=5d5c33857cb760357c506b964fe27d93d4866539043383b9f940af7ecb974268)))))))))

(checkseum (
  (provides ((checkseum 0.5.4)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/checkseum/releases/download/v0.5.4/checkseum-0.5.4.tbz))
        (hashes (
          sha256=09f96d50dbd74e87ca46a0be5efbe53f5f88dab0054f3d0ff9040f80e916a7f0
          sha512=32bff7652c90cce7e7ee54b65c175abd8cfed345a4c82970ec5c2388d100a840d4ccd607059d65b1f452520653f0fd0b416176be0abb0f734a7e8f2e3f665df8)))))))))

(cinaps (
  (provides ((cinaps v0.15.1)))
  (source ((
    base (
      Http (
        (urls (https://github.com/ocaml-ppx/cinaps/archive/v0.15.1.tar.gz))
        (hashes (
          sha256=1be18e70f5d8a6b03566c3619b62836a26094fc7208fde46ab7b32ee64116170
          sha512=ca53a9da8aa71ce7cddf7e24778e9c4d3f3e5784209da85a5a6b2d5af83cd8ad769fbe3009d2757ebf4a25ca39d76af00ebc693b1b01c3b53c8775ea479123a5)))))))))

(cmarkit (
  (provides ((cmarkit 0.3.0+ox)))
  (source ((
    base (
      Http (
        (urls (
          https://erratique.ch/software/cmarkit/releases/cmarkit-0.3.0.tbz))
        (hashes (
          sha512=42fa920e84f2b7d45f5cf1251d3308daa7becff2590f7ce84186cb22335415b02cc9bc44179095bf0d37624fb5a0e66d1c96fcc1b12f1106f567247a71c79039)))))))
  (extra ((
    oxcaml-cmarkit.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/cmarkit/cmarkit.0.3.0+ox/files/oxcaml-cmarkit.patch))
      (hashes (
        sha256=ca7b257b1c8c2aa384486be4749dd632593e77d7867318f539bba2e44de8a0b2))))))
  (patches (oxcaml-cmarkit.patch))))

(cmdliner (
  (provides ((cmdliner 2.1.1+dune)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/dune-universe/cmdliner/releases/download/v2.1.1%2Bdune/cmdliner-2.1.1.dune.tbz))
        (hashes (
          sha256=ff11b7206e0a8469b73b9f419cf59bb386a3b2cd815366fcc5cbaf3283952fd6
          sha512=4e9534d0d2896cc80ae0e3aaa9a64b09044be16f0c571118d8f4367009b912f6d3ebeeeddab2ac4567ec9339d365f9f97802858acf86753e90e500301d019f77)))))))))

(cohttp_async_websocket (
  (provides ((cohttp_async_websocket v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/cohttp_async_websocket/archive/839ee7a11b534183693ba650525b3dd3bf881632.tar.gz))
        (hashes (
          sha256=a9d05b461ca2ca740ff80fabd8e75b3aae2e295523f069caf0e0344c6b4563aa)))))))))

(cohttp_static_handler (
  (provides ((cohttp_static_handler v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/cohttp_static_handler/archive/ddf5a31d89982a4fcaf8644ac13a3cbfb6caa557.tar.gz))
        (hashes (
          sha256=2034abc05c41bf2853a86fbe574979cc63efc38eefdd859118d1613cc5a0643b)))))))))

(command_nodejs (
  (provides ((command_nodejs v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/command_nodejs/archive/e7fac352fd7a1b31dd576e949a1edb698d82611d.tar.gz))
        (hashes (
          sha256=847cbb42741627848e55a56836377737251d72d25cb155887154c8b06080553d)))))))))

(command_rpc (
  (provides ((command_rpc v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/command_rpc/archive/49e381e5bea8c86036207536c7cf847a901e4983.tar.gz))
        (hashes (
          sha256=794e01b60461141bebefb3c69ceee5504a63b2da7306d976d45c84047dd2a8ca)))))))))

(concurrent (
  (provides ((concurrent v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/concurrent/archive/dcf72aa5f90f757418757c32e022e8e28dae5239.tar.gz))
        (hashes (
          sha256=f43b32d4027f8417d93049fd72ba6e743294d3ef47eb3bb4f45a488080934719)))))))))

(concurrent_kernel (
  (provides ((concurrent_kernel v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/concurrent_kernel/archive/5aced629dc92e4b09078fd05739c761bf82f5d93.tar.gz))
        (hashes (
          sha256=492055b46804c44885aaeba30729781e6508c34dd54423eff2025996832c301c)))))))))

(content_security_policy (
  (provides ((content_security_policy v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/content_security_policy/archive/f6dca3e91863b168f89d551da55717ffe431b4c9.tar.gz))
        (hashes (
          sha256=e212d09cee05987081a21ac33d6c10b63f200ca00a8213a88a308ee8a6b5b189)))))))))

(core (
  (provides ((core v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/core/archive/9918bf7fca27de89eb5fd2b7e03f12a126000caa.tar.gz))
        (hashes (
          sha256=a880b2657382202a733272dbb540cd71a76d25e4f57f163c1b1e54a025b54b01)))))))))

(core_bench (
  (provides ((core_bench v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/core_bench/archive/748f0828a32c20a17fe00765ba0745a3cf4aa268.tar.gz))
        (hashes (
          sha256=31ede221997d09286f023a06a94222356afbe86f77c0295e2c6e1522facb629e)))))))))

(core_extended (
  (provides ((core_extended v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/core_extended/archive/e58907e0c057eabc6a38b8d4073809e5b75feffd.tar.gz))
        (hashes (
          sha256=2c743ff593562ebab320c6720e72682b9c8185aa5b3e297cc532218f6b6aa080)))))))))

(core_kernel (
  (provides ((core_kernel v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/core_kernel/archive/6fd0050fae9e4fb2d6621dd5bfeeb6a54a4043e6.tar.gz))
        (hashes (
          sha256=67e4c5fc537e1683d15762710799e8f3e1b9817675e916b521b6e0c0c83a0e4c)))))))))

(core_profiler (
  (provides ((core_profiler v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/core_profiler/archive/210938d5b71909644ba3a2a37073a49e89aa7667.tar.gz))
        (hashes (
          sha256=f01ab762b90b6dec96fe20c47cc6a8ffc14e4273fc8dad8215790f83e5a9f8e2)))))))))

(core_test (
  (provides ((core_test v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/core_test/archive/049221f65476857886bda5e6b4c1048bb08f05cd.tar.gz))
        (hashes (
          sha256=99a8a595c041153feadf5f30f1c9db1d7c3fe71d40b48e3e059d38ed4ce918e4)))))))))

(core_unix (
  (provides ((core_unix v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/core_unix/archive/8bb84c35f20eff20ef897500a64aedd311486df1.tar.gz))
        (hashes (
          sha256=02289ac411cb776bb8e377326efbd82d35f0c5b92b25590d8454749669d6f516)))))))))

(cppo (
  (provides ((cppo 1.8.0)))
  (source ((
    base (
      Http (
        (urls (https://github.com/ocaml-community/cppo/archive/v1.8.0.tar.gz))
        (hashes (
          md5=a197cb393b84f6b30e0ff55080ac429b
          sha512=3840725b767a0300bdc48f11d26d798bdcae0a764ed6798df3a08dfc8cc76fe124b14a19d47c9b5ea8e229d68b0311510afce77c0e4d9131fbda5116dc2689a2)))))))))

(cryptokit (
  (provides ((cryptokit 1.16.1)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/xavierleroy/cryptokit/archive/release1161.tar.gz))
        (hashes (
          md5=18591fc3f467bc33681be2cede36b8f1
          sha512=28913a7c35ae951a4c464287acc511ee1bdc9d03b5928e2243c5ae5cbb8b10afe8e84d7a73ba6478ed62657d01fdb6f02472739255c33de3671c4130b659da52)))))))))

(csexp (
  (provides ((csexp 1.5.2)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocaml-dune/csexp/releases/download/1.5.2/csexp-1.5.2.tbz))
        (hashes (
          sha256=1a14dd04bb4379a41990248550628c77913a9c07f3c35c1370b6960e697787ff
          sha512=be281018bcfc20d4db14894ef51c4b836d6338d2fdfe22e63d46f405f8dea7349e16f1c0ecd65f73d4c85a2a80e618cdbb8c9dafcbb9f229f04f1adca5b1973c)))))))))

(css_values (
  (provides ((css_values v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/css_values/archive/17bd2ecc643af3a3ebc903a11ae77eaecf565280.tar.gz))
        (hashes (
          sha256=f709721e806f76f47282c1ba4fdce5d25f1210cf983c7e65d6047e64c0817460)))))))))

(csvfields (
  (provides ((csvfields v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/csvfields/archive/58f5f46809dc3f664678e6e1b1c9cc5608487bbf.tar.gz))
        (hashes (
          sha256=cde8c31d6b5afebc6ef89e8ce64571afa99575a4ac2f5fc1ab35a33773139653)))))))))

(curl_async (
  (provides ((curl_async v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/curl_async/archive/787af14731e986be59ae42d26316ee794f180630.tar.gz))
        (hashes (
          sha256=61a10b42da176a57807bebc8c9034995992424de3a86fb3e8691c7e521878fb8)))))))))

(current_exe (
  (provides ((current_exe v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/current_exe/archive/db10fe17808e6b0f49f91cf5a1dcd43357cca64c.tar.gz))
        (hashes (
          sha256=b514be2da2fe344e2552e9ab74d1dc938680aaa943796ef2926c4d1b13a0eebd)))))))))

(decompress (
  (provides ((decompress 1.6.1)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/decompress/releases/download/v1.6.1/decompress-1.6.1.tbz))
        (hashes (
          sha256=c9898cbc98535d5dd1d4d75492ec27c1105b8f6cce5f79da5d34053fda40c585
          sha512=1312f2b47ac7a1842a37d62811d252a467b6eff17bbdff168af9198ef8e344a74aeceddbbf2b43fb2053e114057cc625b416b03b03347087054e3e2e529c9ad1)))))))))

(dedent (
  (provides ((dedent v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/dedent/archive/14b0af17009162bcf806f5873d24ea780ee75604.tar.gz))
        (hashes (
          sha256=da8d8144f56915ff5493372899dbd938ec310044ededee750d46cc40f2423330)))))))))

(delimited_non_csv (
  (provides ((delimited_non_csv v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/delimited_non_csv/archive/becef09ef2482ba31d6642e7c0ad70cc63ba5646.tar.gz))
        (hashes (
          sha256=24760bc6936d13fe693659d43745a1dceab185a2cba83374a618b05d047343ed)))))))))

(delimited_parsing (
  (provides ((delimited_parsing v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/delimited_parsing/archive/03967fbdd9d167740ef5a8eb5bd7a3e02c62af5e.tar.gz))
        (hashes (
          sha256=9cda53f59688f9223c0cd41535a9681fd95d2e854b5d8d071c8e68cf5f0e8439)))))))))

(digestif (
  (provides ((digestif 1.3.1+ox)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/digestif/releases/download/v1.3.1/digestif-1.3.1.tbz))
        (hashes (
          sha256=3927949a56d435ac2106cdb8394400bff989d44567eba9038e47db266cc88466
          sha512=436dcd82081aa03b6d3424629950dbc64212c6281e241dad5e39812d58f2e5ddd52e0138840ad92e172baffbae81d1d34df8f5d893b83c734ac53cd95cad2707)))))))
  (extra ((
    oxcaml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/digestif/digestif.1.3.1+ox/files/oxcaml.patch))
      (hashes (
        sha256=8c4ff5181bbce5eacf8ddc07e87d203727aa1fdc9a87d46c0f1645ac833238d9))))))
  (patches (oxcaml.patch))))

(directed_acyclic_graph (
  (provides ((directed_acyclic_graph v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/directed_acyclic_graph/archive/66923a6078b0073cf1213b2964eca4988bdc3a95.tar.gz))
        (hashes (
          sha256=1b6ffdfd3c6ba66ff472037632d5356269ee0b1f9b461e0f5c6faae2b6561eaa)))))))))

(domain-name (
  (provides ((domain-name 0.5.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/hannesm/domain-name/releases/download/v0.5.0/domain-name-0.5.0.tbz))
        (hashes (
          sha256=9ec7ae2c22772c150b84cfa3f21d9bf25fae14a796f31e20df52d86f46499d89
          sha512=923acab434ebb197f44075711030fd1b7f61783e20cc6f74387ce0acf1bc5f48eb8a8a5e29d3440e7c249ab00673e250ddfdc7e53d71c5a1613f1dbb557c0ae1)))))))))

(dune-compiledb (
  (provides ((dune-compiledb 0.6.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/edwintorok/dune-compiledb/releases/download/0.6.0/dune-compiledb-0.6.0.tbz))
        (hashes (
          sha256=f5e74fd4c2af89df731f53832d8388592d44fed9f50d6d82ba8f71ea1e8ff9ff
          sha512=74e50c759ef50ce13d0f1a424f91176f1327349d6c1b97d0a20c848417920c1490ff7d5a8cabc541b1409a6a6e488f807e34c3cf7ac0d9866938bd43eab08de8)))))))))

(dune_ (
  (provides (
    (dune            3.22.2+ox)
    (dune-build-info 3.20.2)
    (dune-rpc        3.22.2+ox)
    (dyn             3.22.2+ox)
    (fs-io           3.22.2+ox)
    (ocamlc-loc      3.22.2+ox)
    (ordering        3.22.2+ox)
    (stdune          3.22.2+ox)
    (top-closure     3.22.2+ox)
    (xdg             3.20.2)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocaml/dune/releases/download/3.22.2/dune-3.22.2.tbz))
        (hashes (
          sha256=c2ccf8bc6b17afa47c450297357496303aa7c8680e329b79d98c68e35013a118
          sha512=26d3df56a509c6e8937a9333944303bdd8800a41e1b869c3adfb76d1e1fe615b6ec41491d596bd5982e338dcf70b97c18f963f37bfbf2bd581cbd356f3d5f4e5)))))))
  (extra ((
    oxcaml-dune.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/stdune/stdune.3.22.2+ox/files/oxcaml-dune.patch))
      (hashes (
        sha256=a0aa8cc6650611cd0209d1e5e9a0a6461191094e37fbe4862a218a9c1a1019f7))))))
  (patches (oxcaml-dune.patch))
  (prepare_commands ((rm -rf vendor/csexp vendor/pp)))))

(effect_test_helpers (
  (provides ((effect_test_helpers v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/effect_test_helpers/archive/ae04d88e3ad5f70fb465b04aa4a565aac3d43920.tar.gz))
        (hashes (
          sha256=3063a874f2d81fe480ab5afcd80e1db50a2f128bbdff52150a4561daa6968566)))))))))

(either (
  (provides ((either 1.0.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/either/releases/download/1.0.0/either-1.0.0.tbz))
        (hashes (
          sha256=bf674de3312dee7b7215f07df1e8a96eb3d679164b8a918cdd95b8d97e505884
          sha512=147854c09f897dd028b18a9f19acea8666107aaa7b1aab3c92f568af531364f57298edcaf3897d74246d3857d52e9bfb7ad0fc39220d988d9f14694ca1d5e9ed)))))))))

(email_message (
  (provides ((email_message v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/email_message/archive/152b17a193c13f0102be712e759a9c27c96cbded.tar.gz))
        (hashes (
          sha256=001f31398dc6950537ee24243b844ef4bdcf9e6bb6c5a766c274e7f73a9a547b)))))))))

(env_config (
  (provides ((env_config v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/env_config/archive/451632646eaec33bf63802c892c3b250b9051839.tar.gz))
        (hashes (
          sha256=0b7800617c60d8faef7a94a3e3f47ecd24d98927c2b294187b2195ccb7296974)))))))))

(eqaf (
  (provides ((eqaf 0.10)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/eqaf/releases/download/v0.10/eqaf-0.10.tbz))
        (hashes (
          sha256=67d1369c57c4d2d14a10d02632d45e355224abeb98aec08979c0bae5843092ee
          sha512=7f75b5d5667e3605f8d95e2d6fda40953129033e6a342ee2c98ee4135c2428e1db87547971868605ab989374757c47c21c5397d4c3da578952d716826a156979)))))))))

(expect_test_helpers_async (
  (provides ((expect_test_helpers_async v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/expect_test_helpers_async/archive/8182d50e5e43eb65ba824c30803b24a510894d92.tar.gz))
        (hashes (
          sha256=d9a82b4995fa7c0f861d03567515ca59d8b7f508989fd2f1e32c8b8de65e63ac)))))))))

(expect_test_helpers_base (
  (provides ((expect_test_helpers_base v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/expect_test_helpers_base/archive/177d66e9b9eff8c3afa71af8f7f512ae7f7f1928.tar.gz))
        (hashes (
          sha256=dbe1c9b6747df25ddea6a3e0840f8ee54771d44534e68b26931788477fe6d949)))))))))

(expect_test_helpers_core (
  (provides ((expect_test_helpers_core v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/expect_test_helpers_core/archive/4509deec94ed8e0e8fe149dde446c1c1ba460eaf.tar.gz))
        (hashes (
          sha256=20929febffe9139ed6a3f89bfe0922012b6dc516dee75010de6e48b593fa1845)))))))))

(expect_test_patterns (
  (provides ((expect_test_patterns v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/expect_test_patterns/archive/10518a5cc739a59367521288f2989cd682029cfc.tar.gz))
        (hashes (
          sha256=c87fd775146263f133c3ac1a78d4e3f0d805056252045e5faeda3030b1e022aa)))))))))

(expectable (
  (provides ((expectable v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/expectable/archive/36cafe381df2dcbf5142f82dd7939ba2873f9090.tar.gz))
        (hashes (
          sha256=537346fe21ae29848aa84a686f7f8060701794146b2e26d3e9697a2d5282bc1b)))))))))

(expectree (
  (provides ((expectree v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/expectree/archive/feb430bade693d2c133cf7eb6975ffee818ecd5d.tar.gz))
        (hashes (
          sha256=5bdd6283841aa9dd2924925d888084e1cbd7e091674903c31eac32bd3a78bcd7)))))))))

(ezjsonm (
  (provides ((ezjsonm 1.3.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/ezjsonm/releases/download/v1.3.0/ezjsonm-1.3.0.tbz))
        (hashes (
          sha256=08633e0f0e767a8ae81935ca7e74f1693b85a79c4502d568eedff5170f0cd77b
          sha512=b731036384115603af9187464695418d27b7cf6f763c8dbc0812db62a7657cac1b6019d3b205b1c95ae81b7dab0bd4037390d977ee8c122bef29a9ddef771e18)))))))))

(faraday (
  (provides ((faraday 0.8.2+ox1)))
  (source ((
    base (
      Http (
        (urls (https://github.com/inhabitedtype/faraday/archive/0.8.2.tar.gz))
        (hashes (
          sha256=720ea90b39fd3ea7de6e8722330a25514e67306e94d4af41ad48d8a7cfa035c6
          md5=307dccc4ea67ff0eeff394701d05bbe7)))))))
  (extra (
    (faraday-0.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/faraday/faraday.0.8.2+ox1/files/faraday-0.patch))
      (hashes (
        sha256=747a3001ac9a616825b8fddf1ce8357ec325b9ca6ae245170c286d317ade5c37))))
    (faraday-1.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/faraday/faraday.0.8.2+ox1/files/faraday-1.patch))
      (hashes (
        sha256=e656f14d9c3f78fe066a34b8a903dc5fcd85fa396058634f46372d34eb127f44))))
    (faraday-2.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/faraday/faraday.0.8.2+ox1/files/faraday-2.patch))
      (hashes (
        sha256=0064328a420f66527cca71f3889dec228551fd3a5f702859f98d5887442bf154))))))
  (patches (faraday-0.patch faraday-1.patch faraday-2.patch))))

(fastdom (
  (provides ((fastdom v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/fastdom/archive/1ad08a911e26daf9ea7e490fcad830ffc7aa01c6.tar.gz))
        (hashes (
          sha256=54dcb991c37844f3ec42f65744f1dd0704d7f998717bb5c4bda41fcf2527dd71)))))))))

(fieldslib (
  (provides ((fieldslib v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/fieldslib/archive/1ade082757c2499ed7bb391233f57c7e326ddbed.tar.gz))
        (hashes (
          sha256=42b9c072360f47c15dd49f88204ebbce64bcba7cc3356885e8b372b4e63f8fee)))))))))

(file_path (
  (provides ((file_path v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/file_path/archive/27abcffa06b0f117deb39817958730500ab737a6.tar.gz))
        (hashes (
          sha256=52e068f9a336a5a25219b8188bf95406a6e354b107f206ee3bb74aefd14f1ce1)))))))))

(file_path_test (
  (provides ((file_path_test v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/file_path_test/archive/3f6522cd31646ab1a5a3a2ae57c8194b68b68df9.tar.gz))
        (hashes (
          sha256=111d68c0d77c4b45222411ed2033fee7f38604d620310f904c57a3e924a1da35)))))))))

(filesystem (
  (provides ((filesystem v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/filesystem/archive/1f9e19cd97a2443d53e593c2fb104578db0b003f.tar.gz))
        (hashes (
          sha256=0575298c615a56adf8e1f519870e655624904addd598db1d248dfed95a388396)))))))))

(fix (
  (provides ((fix 20250919)))
  (source ((
    base (
      Http (
        (urls (
          https://gitlab.inria.fr/fpottier/fix/-/archive/20250919/archive.tar.gz))
        (hashes (
          md5=af7099d1cf24654bd379953b8e3d063f
          sha512=147bde60a96191f5f0090842df37a12509d78cf6e9dda482fbd000f61215c3d12115854fc331ae39009f26948d6d527187adade160e7ab27a6c4f0d8b324490a)))))))))

(fixed_list (
  (provides ((fixed_list v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/fixed_list/archive/2abd74d9645c6a599b611af7ce2f87a56e07c476.tar.gz))
        (hashes (
          sha256=285d93fb5fb5d46fd9c7c7259e2a5fa2d1ff2e1c75dc7df1e1d860cef969ed8f)))))))))

(flexible_sexp (
  (provides ((flexible_sexp v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/flexible_sexp/archive/baceee0f8c1764bbae26f89c348f98d3f0193019.tar.gz))
        (hashes (
          sha256=739937ee1940f3535e1df5d8be4bf44eaaa44273957fde56153bcba01a827212)))))))))

(float_array (
  (provides ((float_array v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/float_array/archive/a540a023c7a13c307e5171739d6566987920b002.tar.gz))
        (hashes (
          sha256=2ac6bc32dc81882db92abf517423b07dafb9bb9b740e5159035efefa780963b0)))))))))

(fmt (
  (provides ((fmt 0.11.0+dune)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/dune-universe/fmt/releases/download/v0.11.0%2Bdune/fmt-0.11.0.dune.tbz))
        (hashes (
          sha256=1df182f0851793f2a250ac6d957d188eb5c37d658a7bfd29a6498bce022fec30
          sha512=d1a91b65752977f2492abf39f43d121559d50da822e6c1f3b641240e203db45dca6b1e2bc6c4adbf39d59e81ad80d61963ac7ce17ac7ba8317e433967a99d00f)))))))))

(font_awesome_icons (
  (provides ((font_awesome_icons v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/font_awesome_icons/archive/e9b7ad034a42efc3ed754305066619351b7a9987.tar.gz))
        (hashes (
          sha256=2737bbea7eddca322b7150c5f4c0d22005313705713cc11571ce8abc5336aedb)))))))))

(fpath (
  (provides ((fpath 0.7.3+dune)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/dune-universe/fpath/archive/v0.7.3+dune.tar.gz))
        (hashes (
          sha256=792ecf88d2a311596106e30775864629558ed0c2d0501590fda55f363dbb6ebc)))))))))

(fuzzy_match (
  (provides ((fuzzy_match v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/fuzzy_match/archive/40ca81294d6910d245ee640c5a4f780dd20038c2.tar.gz))
        (hashes (
          sha256=69802766f8c6d2a687b5de0e304e101315f134ec00b8ea2c834a9b1d4c5ad9fd)))))))))

(fzf (
  (provides ((fzf v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/fzf/archive/155d46ef3e39febe401e6e6136fed5d35cd573ee.tar.gz))
        (hashes (
          sha256=470fd1035b412792e46bad2be3bf8767b3461806416a43cb00760b13e30e3a33)))))))))

(gen (
  (provides ((gen 1.1)))
  (source ((
    base (
      Http (
        (urls (https://github.com/c-cube/gen/archive/v1.1.tar.gz))
        (hashes (
          md5=fa8066511b693815fe659fd022f4c6bc
          sha512=71a4b5c3666a7c11935398a78feea7383f61d2c549dfb96e324d40783ffa87b5ec492c5ec468803aabfb9b48e7d0ebaa30b24d2b974540afc7cca5feea3121c1)))))))))

(gen_js_api (
  (provides (
    (gen_js_api 1.1.7+ox)
    (ojs        1.1.7+ox)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/LexiFi/gen_js_api/archive/refs/tags/v1.1.7.tar.gz))
        (hashes (
          md5=2babb5abd031a57fa521966c506aa8c2
          sha512=95ad2c5c3be39f0ef1de57a0bf316b4c692ea2dbe73330594321bf75f691785cacc36ccf249160e60aad20ae96eccc64ea18b380022c9371a11cff325b9f7a8b)))))))
  (extra (
    (dune.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/gen_js_api/gen_js_api.1.1.7+ox/files/dune.patch
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ojs/ojs.1.1.7+ox/files/dune.patch))
      (hashes (
        sha256=486d4235a5baa84b63b867ceaa9000b8c7fa6c9429999ab247e4ba3401da214e))))
    (gen-js-api+ppx-driver+gen_js_api_ppx_driver.ml.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/gen_js_api/gen_js_api.1.1.7+ox/files/gen-js-api+ppx-driver+gen_js_api_ppx_driver.ml.patch
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ojs/ojs.1.1.7+ox/files/gen-js-api+ppx-driver+gen_js_api_ppx_driver.ml.patch))
      (hashes (
        sha256=4bcca59531d1c30227f153728b653a03cfca4048fe0dd6e14c0702fde8739e12))))
    (gen-js-api+ppx-lib+gen_js_api_ppx.ml.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/gen_js_api/gen_js_api.1.1.7+ox/files/gen-js-api+ppx-lib+gen_js_api_ppx.ml.patch
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ojs/ojs.1.1.7+ox/files/gen-js-api+ppx-lib+gen_js_api_ppx.ml.patch))
      (hashes (
        sha256=a1c923d1fee31820a5a3ef633988b546de58ac1d43ea0007417e4c8f01df7402))))
    (gen-js-api+unsafe_multidomain_alert.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/gen_js_api/gen_js_api.1.1.7+ox/files/gen-js-api+unsafe_multidomain_alert.patch
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ojs/ojs.1.1.7+ox/files/gen-js-api+unsafe_multidomain_alert.patch))
      (hashes (
        sha256=41fd51a6dd20b44bc07451e4635623554c4aa80e5e5f9472faf4161c7a7b0a7a))))
    (gen-js-api-ast.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/gen_js_api/gen_js_api.1.1.7+ox/files/gen-js-api-ast.patch
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ojs/ojs.1.1.7+ox/files/gen-js-api-ast.patch))
      (hashes (
        sha256=969f7ae0ac3a269f5fecffc659a875d7ba458364aa85da2e9bfa8cd3a214ae2f))))))
  (patches (
    gen-js-api+ppx-driver+gen_js_api_ppx_driver.ml.patch
    gen-js-api+ppx-lib+gen_js_api_ppx.ml.patch
    gen-js-api+unsafe_multidomain_alert.patch
    gen-js-api-ast.patch
    dune.patch))))

(grace (
  (provides ((grace 0.4.1)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/johnyob/grace/releases/download/0.4.1/grace-0.4.1.tbz))
        (hashes (
          sha256=d49754224206de44855590848b3a5a6cc1d5c46cf99a4e5810ca3041d436a28e
          sha512=2984b5a6284bf8bbd05419cf850c15c34bc19c19f0c8928b83cc1be1c0bfc84aafef6d992e7435c2f48ba361a6f3aab679abd02f0e6472361c8cec7d497bc405)))))))))

(handled_effect (
  (provides ((handled_effect v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/handled_effect/archive/2b639955e0d402c37eecb7ed44459523d7bef42f.tar.gz))
        (hashes (
          sha256=0dda02d91623e61bd2ee1cf33dbe8c74401da57dbf92d4006f2482c2cbb85b4d)))))))))

(hardcaml (
  (provides ((hardcaml v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml/archive/6ad6682cbfb75b25cb1bc026b87e081440b84473.tar.gz))
        (hashes (
          sha256=0696036af7c67fed6b1eb758fe7c12c2587490795e8c0a69bd72d45492f00650)))))))))

(hardcaml_agents_docs (
  (provides ((hardcaml_agents_docs v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_agents_docs/archive/3203fcc63534eea2cbe1ba8888b30b94438f2348.tar.gz))
        (hashes (
          sha256=1a001a9812b74a61795bf889d0e01418aaf5a2b13fe3338fd9ba241fdf6a8491)))))))))

(hardcaml_axi (
  (provides ((hardcaml_axi v0.18~preview.130.106+341)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_axi/archive/d4d8f7f85767ccec8fc487f4210d49ab573ff672.tar.gz))
        (hashes (
          sha256=785814ed64dba285193896ba2eeb90970e2dc2953cb0585a3bb73fbd7b82751f)))))))))

(hardcaml_c (
  (provides ((hardcaml_c v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_c/archive/902d894b294c5662519db8023bcc6a09918be593.tar.gz))
        (hashes (
          sha256=01621d95822a1c6d9bd144d92f88a22cd510269daccac57d4c08b73f501d1661)))))))))

(hardcaml_circuits (
  (provides ((hardcaml_circuits v0.18~preview.130.106+341)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_circuits/archive/e925ca6408b8b89ad181e8d8e3920d9b087367e9.tar.gz))
        (hashes (
          sha256=c588432a99bcae6d5d3cd7838ee9109c51bfdd588eb897fe2c287ab8672e1754)))))))))

(hardcaml_computation_dsl (
  (provides ((hardcaml_computation_dsl v0.18~preview.130.106+341)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_computation_dsl/archive/b95881e5d97c999f9e5b28b23a7c5aa3c9dd5edd.tar.gz))
        (hashes (
          sha256=9311d63dc4f82586e4dedaa812ec886836fc574f84a8fe38651e278b567be8aa)))))))))

(hardcaml_event_driven_sim (
  (provides ((hardcaml_event_driven_sim v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_event_driven_sim/archive/c92e5cf58baed457df980bd1f2e808723376c929.tar.gz))
        (hashes (
          sha256=f8e8cab23fb36c6401ea765e7a14f525a7f7faff9959ec28d9410eb6bde113bd)))))))))

(hardcaml_fixed_point (
  (provides ((hardcaml_fixed_point v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_fixed_point/archive/ac2ab088924fa40e5ccc96e40c9c9319004caab6.tar.gz))
        (hashes (
          sha256=fa67ad354a9999e85e0c13eee0a313bb6871be2b40e7fae94e45e6908fbce39c)))))))))

(hardcaml_handshake (
  (provides ((hardcaml_handshake v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_handshake/archive/e5018d211bf414f2e9c567589bb001ed4da98661.tar.gz))
        (hashes (
          sha256=02e5ffd0f1acf210859f61b6bdc599b28f733f4436e4147346c05a192e667c22)))))))))

(hardcaml_hobby_boards_demos (
  (provides ((hardcaml_hobby_boards_demos v0.18~preview.130.106+341)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_hobby_boards_demos/archive/e303c8c49d65dca331403044d094c94a03799bc1.tar.gz))
        (hashes (
          sha256=0ef7a2134d5ea431a2c518a8310cc7360f0a50dd19a552bcef3d68ce76f366a3)))))))))

(hardcaml_hobby_boards_kernel (
  (provides ((hardcaml_hobby_boards_kernel v0.18~preview.130.106+341)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_hobby_boards_kernel/archive/1a311f872307d80c315574b2ee91aaac341c2e0f.tar.gz))
        (hashes (
          sha256=56240196d80f7343e24d1183f2e158a3b5c5aee426f84b2e2960e2f2246f148a)))))))))

(hardcaml_lws (
  (provides ((hardcaml_lws v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_lws/archive/a774aec53d13e85c632cdc9d32b33c5422f3582b.tar.gz))
        (hashes (
          sha256=a2f8cd0ada776b345c392844043eb4d9db8f1c9f6984422be3e31d44adae1d81)))))))))

(hardcaml_of_verilog (
  (provides ((hardcaml_of_verilog v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_of_verilog/archive/70fdc3db1be756182df1c92d23adaee4e53faef1.tar.gz))
        (hashes (
          sha256=12a9ae4b04104eede378be7a7675f45c905fd0f94c155fe940e2f8dbfb7741b4)))))))))

(hardcaml_packed_array (
  (provides ((hardcaml_packed_array v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_packed_array/archive/132820f78b369f95eee445343d106ceaa671a5c1.tar.gz))
        (hashes (
          sha256=f77ce9b50f57ac3e10407bddbbaba50b55d9774a81c997e468e07cd571540eb1)))))))))

(hardcaml_paper_demo (
  (provides ((hardcaml_paper_demo v0.18~preview.130.106+341)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_paper_demo/archive/24b58e698582a8cf1307ae7fda6fe7f511bea840.tar.gz))
        (hashes (
          sha256=25989f206cd183eac4eda2f771b179ddf9d01d49497272beb0cf348aeaf4cf32)))))))))

(hardcaml_persuade (
  (provides ((hardcaml_persuade v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_persuade/archive/4447a8ff76bae66966d07072adbb3048dcc695f3.tar.gz))
        (hashes (
          sha256=6e4688edf0d3afa31aace118e1ae0f7a943d6c74bde9167aac7423f265e750b4)))))))))

(hardcaml_step_testbench (
  (provides ((hardcaml_step_testbench v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_step_testbench/archive/66e0faace8edb2360172493bb6995c6faa937384.tar.gz))
        (hashes (
          sha256=c7184bd3c4137c621ca6874881dfa39febcdea7e16adf3f3b9fcddf7eb452c34)))))))))

(hardcaml_template_project (
  (provides ((hardcaml_template_project v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_template_project/archive/3743e2071d8c3b8f9f9ff8ff4a9f0b6c43af0db9.tar.gz))
        (hashes (
          sha256=db172af1d7c1ec7f40d441d3ceae133c6f28712c53b5f83f3725e2743effde33)))))))))

(hardcaml_test_harness (
  (provides ((hardcaml_test_harness v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_test_harness/archive/169bb0ca93cdc6b04f5c841b30b409a8bc03b302.tar.gz))
        (hashes (
          sha256=fa0ef2dae75ece1a088600e552fc9ac1b4d81612f507664e03e8465fa0595b6f)))))))))

(hardcaml_tools_config (
  (provides ((hardcaml_tools_config v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_tools_config/archive/69f3189f23a99b39b47c767864e7e995019bcdd7.tar.gz))
        (hashes (
          sha256=3d4e563463b2a99b890d38554bd2fa094cc1b72030c0d445973d04d1802798db)))))))))

(hardcaml_verify (
  (provides ((hardcaml_verify v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_verify/archive/1d0c094b7bacc12bf920006377dbb85f27016f2e.tar.gz))
        (hashes (
          sha256=147779b770c830dadc6f65abf80a8b1117146ea3fe24358f55c2454e3dcfa77f)))))))))

(hardcaml_verilator (
  (provides ((hardcaml_verilator v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_verilator/archive/b1a0a7fec89ad4592ab9b329a0c2ac4c93ab502c.tar.gz))
        (hashes (
          sha256=17a76ccfbef1d20b3ee0242076a0a62c798d992d4127ba1a9d7b965df536d670)))))))))

(hardcaml_waveterm (
  (provides ((hardcaml_waveterm v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_waveterm/archive/53bd6b0be7598d1b011d649bd01859aab441c130.tar.gz))
        (hashes (
          sha256=574df2083aceac67663b956fdf13551ab08e483ac0ec05495a4d2118b5ce9a40)))))))))

(hardcaml_xilinx (
  (provides ((hardcaml_xilinx v0.18~preview.130.106+341)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_xilinx/archive/6f4eb4477f03071d99ceb7f01f16e58cb147c316.tar.gz))
        (hashes (
          sha256=536aeae1184da01cfb4587ad16076e0bc64558a5b589a6da37f68bc8cb5dcddd)))))))))

(hardcaml_xilinx_components (
  (provides ((hardcaml_xilinx_components v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_xilinx_components/archive/b41bc53e0e5e79b7d7bc05d8b953529b429a5afc.tar.gz))
        (hashes (
          sha256=0b8294b486d79f76b94eb614ebc58e32b3ff596066061b7098e2e20140a82df5)))))))))

(hardcaml_xilinx_reports (
  (provides ((hardcaml_xilinx_reports v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hardcaml_xilinx_reports/archive/760a05e2e4bd699f5ad7bb7c38994f5396e63f68.tar.gz))
        (hashes (
          sha256=5539de0b0dbd98ea7ff5a7848345e3020085ad4ea5b030ed5b97eef777110fd8)))))))))

(hex_encode (
  (provides ((hex_encode v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hex_encode/archive/a02ea1dd9c90cbe5541a3838e07e56706079e80e.tar.gz))
        (hashes (
          sha256=09222b97bede8c5f9646e8b8f539210c058cb346918d44e62b2c905855b3e50b)))))))))

(hg_lib (
  (provides ((hg_lib v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/hg_lib/archive/9283c81eb0b5c91f360decb4d43a655ffa440fa3.tar.gz))
        (hashes (
          sha256=421ad5bfc8ace77312cb872439b580097d5dcc6b677daf03b401848ec6fe9dc2)))))))))

(higher_kinded (
  (provides ((higher_kinded v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/higher_kinded/archive/061334a47ac724d023e111fffbe7183cef87516e.tar.gz))
        (hashes (
          sha256=b3cabff40103be301bacc11a6707b14fdd40cd1dc15aed18692083d80935454a)))))))))

(immediate (
  (provides ((immediate v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/immediate/archive/745f82b18ffbca119e68a50ef2d4c49fe1dd09ab.tar.gz))
        (hashes (
          sha256=cdad2ae3e153cff89d35f62e260f532efb56fee3191b019d1287a5624f07fe49)))))))))

(incr_dom (
  (provides ((incr_dom v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/incr_dom/archive/706984101be1e0576499b9a7ade0af358c1a1751.tar.gz))
        (hashes (
          sha256=f18d1f0cf4827994a5e1ab7d601c3c11a2bbf5d915e6d522dabb91c63575ccd3)))))))))

(incr_dom_interactive (
  (provides ((incr_dom_interactive v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/incr_dom_interactive/archive/5278d8c7537e2d3d3bb6bc2271a0271277a328fb.tar.gz))
        (hashes (
          sha256=85ef8634a5b03cdbff25e6c7b961ea562fbb0af4d464819bc9ecec16e315222c)))))))))

(incr_dom_partial_render (
  (provides ((incr_dom_partial_render v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/incr_dom_partial_render/archive/c60edef3f2046836b43d62479e699a0cc5178932.tar.gz))
        (hashes (
          sha256=89e2329029f453f30857d6ef67ec346c96aee6dd98181498d860df40174261c2)))))))))

(incr_dom_sexp_form (
  (provides ((incr_dom_sexp_form v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/incr_dom_sexp_form/archive/6cb9ad175dcc809a670ff1078073a88fcb598dab.tar.gz))
        (hashes (
          sha256=de6ead81de47bfd8a04da4a73d3ffbf4649968a7524cdc9218388be84603e16a)))))))))

(incr_map (
  (provides ((incr_map v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/incr_map/archive/3735ae14020483468aea457381e7b22b25d27b39.tar.gz))
        (hashes (
          sha256=e0f640b145f48ed6f940eaa6f68d381c188718d9abb0ae0b6df6f789848b9c8e)))))))))

(incr_select (
  (provides ((incr_select v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/incr_select/archive/d62c3a527fdf2fd6f9c534435af4412cc3213479.tar.gz))
        (hashes (
          sha256=c6cd551a75d9ab4a10d6b715fdd4c5b062eb0004d585d319d2d2608aeb128c4e)))))))))

(incremental (
  (provides ((incremental v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/incremental/archive/c05bf35c19095235c1317585f007d005a78cd723.tar.gz))
        (hashes (
          sha256=74ec81e398f46a7557909338b7435920c9cc2e48ae7589e9e0dba2b13d226d82)))))))
  (extra ((
    macos.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/incremental/incremental.v0.18~preview.133.03+642/files/macos.patch))
      (hashes (
        sha256=78d61c8c8730923c407f13fe033eee823e82e2d40611714f57230f594861e1fd))))))
  (patches (macos.patch))))

(indentation_buffer (
  (provides ((indentation_buffer v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/indentation_buffer/archive/51983f99f80b7df7cfadfe397b1f0e8a7686157c.tar.gz))
        (hashes (
          sha256=63b9404a9648faede70b08658789db8e3130dd0e4e792f669e73cc8b9ad6cbcc)))))))))

(insertion_ordered_map (
  (provides ((insertion_ordered_map v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/insertion_ordered_map/archive/b6af3ec5d111b507eec2361156ed446f0c3e926c.tar.gz))
        (hashes (
          sha256=05942cf2947803fa90f9c95c681f0c1e080a5ee2fe2c2a998a578815d86cf3e6)))))))))

(int_repr (
  (provides ((int_repr v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/int_repr/archive/9c75c7fcb56388a202c345832dde4c5a2ca33fc6.tar.gz))
        (hashes (
          sha256=c76771169dcb259c522f33e90c179b56c04f09886df02cf9f25022e072cb4e49)))))))))

(io (
  (provides ((io v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/io/archive/854c66332ed73e98fcf8f18f199a323624ee47c0.tar.gz))
        (hashes (
          sha256=b91efc895ad7b177b3d93e15acbb0d79d3dcfb37ef5e3fbe43038db90afee75a)))))))
  (extra ((
    macos.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/io/io.v0.18~preview.133.03+642/files/macos.patch))
      (hashes (
        sha256=35c0a703b87e433f40982fdab475dbe88da2f938fd5ac8afbf1d7ff3854a17ac))))))
  (patches (macos.patch))))

(iter (
  (provides ((iter 1.9)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/c-cube/iter/releases/download/v1.9/iter-1.9.tbz))
        (hashes (
          sha256=dba9e5bb152e0d0db0054c36b2a9476747a284a7738f15f1195a3e2035c7e968
          sha512=6c8e0fd57ebca9db642ef6105cb23353fb4f4aa2a37b49ceb61adc9881d0d42e0212326efddea183fae7e27313321680036c3932863004b1853b5fbf37c521de)))))))))

(jane-street-headers (
  (provides ((jane-street-headers v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/jane-street-headers/archive/f9495480c1c13cacd6adf610395607c31ef2b32c.tar.gz))
        (hashes (
          sha256=d4fb5579ed43b74edbeea23cb5b82740fcaf2d6b7d03ccd41ff63df982bebeae)))))))))

(jane_rope (
  (provides ((jane_rope v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/jane_rope/archive/d15fe5463d0f74e8fd7c213623f98f4657bb5a49.tar.gz))
        (hashes (
          sha256=25594e87787c3ddadd1a9b4cd05086d675e5ba0b06e83c0a8f9ab02525bb5fe6)))))))))

(jane_term_types (
  (provides ((jane_term_types v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/jane_term_types/archive/f5e05a27ede9f71baccb193fe1b0d6665ac89fca.tar.gz))
        (hashes (
          sha256=9c612b386de194c7be03985d0c5646ff5196eba6d799885c6682a4fb8399b090)))))))))

(janestreet_cpuid (
  (provides ((janestreet_cpuid v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/janestreet_cpuid/archive/92f3a90becf9c5147101265ff00aae933b49aaf1.tar.gz))
        (hashes (
          sha256=fd2701ef99cdbe2fbc1fdee43af7beb2583507c6c38230475d1a2d93f77d22bc)))))))))

(janestreet_crc (
  (provides ((janestreet_crc v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/janestreet_crc/archive/4c0074d0a62d8b3aefcd039758c3e1f6b5162772.tar.gz))
        (hashes (
          sha256=d6a9f9e5e1309e31db99d934da6ace10d1f4dd5f2b4d495ec607ddff32a5f158)))))))))

(janestreet_csv (
  (provides ((janestreet_csv v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/janestreet_csv/archive/c126cff4edcc23274992c9933b448afc2ebc895f.tar.gz))
        (hashes (
          sha256=a3d4d63dcdd54ac9dfa3d6ce39a7cc5da17bf7e020f55aee282a4da21e7c881c)))))))))

(janestreet_lru_cache (
  (provides ((janestreet_lru_cache v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/janestreet_lru_cache/archive/42375d457f79cd4d65745c7a91dc3a5f32ad3097.tar.gz))
        (hashes (
          sha256=102c4fb320de351dc642c4c5fec2d505fd4b78875ba72f7f736916a31275a679)))))))))

(janestreet_shims (
  (provides ((janestreet_shims v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/janestreet_shims/archive/ffc284aa033eaedb405fa759be0abe6a87214d28.tar.gz))
        (hashes (
          sha256=25a1f4761364aa783c4f3e6b246bb638bde7c03bd0be847ca67dfd8b601b156c)))))))))

(js_of_ocaml (
  (provides (
    (js_of_ocaml          6.4.1+ox)
    (js_of_ocaml-compiler 6.4.1+ox)
    (js_of_ocaml-ppx      6.4.1+ox)
    (js_of_ocaml-runtime  6.4.1+ox)))
  (source (
    (base (
      Http (
        (urls (
          https://github.com/oxcaml/oxcaml/archive/a66ab3de9bd2d7a79db19fc8f680857f9458c424.tar.gz))
        (hashes (
          sha256=8327e654c2b58f9b8d957d1276d05b58347110c460487143d5bf50934bafa5ba)))))
    (subpath external/js_of_ocaml)))
  (extra ((
    runtime-compat.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/js_of_ocaml-compiler/js_of_ocaml-compiler.6.4.1+ox/files/runtime-compat.patch))
      (hashes (
        sha256=3737bdf6bc5bd07e6e2c3e6af5d783a87d3df8aca619be8f8245b3a6d1f04c72))))))
  (patches (runtime-compat.patch))))

(js_of_ocaml_patches (
  (provides ((js_of_ocaml_patches v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/js_of_ocaml_patches/archive/10115179f6b7f9758f85b7d686fb195a3bdde1b7.tar.gz))
        (hashes (
          sha256=c37ab11c539d274cb57e745e45f11de3f29621593f857993fe8271d31bac0db3)))))))))

(jsonaf (
  (provides ((jsonaf v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/jsonaf/archive/b666b142ffe04c4affa5ee6a06af41c7b3308efe.tar.gz))
        (hashes (
          sha256=ed0936b69263ab857943282009acbbbe5fc6ea6610a2d2a2809b5dacca8c3947)))))))))

(jsonm (
  (provides ((jsonm 1.0.2+dune)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/dune-universe/jsonm/releases/download/v1.0.2%2Bdune/jsonm-1.0.2.dune.tbz))
        (hashes (
          sha256=43e70a4b10a3de38512c7e350d7f6508c806f9937a44c67ad9cdb1c97b28f479
          sha512=432f7ad66045f285f337c91660fc04bec1773243cd22e108aa682ad7c960b340c35f6685818d2c39f6213fa475b4805272cdef1b3e62e88b4c4b534077ddf3b3)))))))))

(jst-config (
  (provides ((jst-config v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/jst-config/archive/71056c2cb4726c8489952b92bbf756bf805068d7.tar.gz))
        (hashes (
          sha256=e0443e6aeb1d198265ed08cbe0f0ec2d878b481910fa9130076040483785429e)))))))))

(kdf (
  (provides ((kdf 1.1.2)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/robur-coop/kdf/releases/download/v1.1.2/kdf-1.1.2.tbz))
        (hashes (
          sha256=a327e1daab2d367d75b2fba85f5e827886295225f94c09e68e24a2e2a7508100
          sha512=1f644f6a3dc734d981e1867ad6b5662c0d5e10b71b02029f7998cb54aaf037f2e03e9b5f1562e98862ba3d492d5b78b898d126fab46ed030653adbb43ff509dd)))))))))

(lambdasoup (
  (provides ((lambdasoup 1.1.1)))
  (source ((
    base (
      Http (
        (urls (https://github.com/aantron/lambdasoup/archive/1.1.1.tar.gz))
        (hashes (
          sha256=05d97f38e534a431176ed8d3dbe6dfb7bdcf7770109193c5a69dff53e38f10fe)))))))))

(legacy_diffable (
  (provides ((legacy_diffable v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/legacy_diffable/archive/e13041edb1596dd70178cf711e6ed2997e209ede.tar.gz))
        (hashes (
          sha256=3e83c5a3120603b34c95d6fd9d7c871e6a1fddc1976233077851d0ffe2543f90)))))))))

(line-up-words (
  (provides ((line-up-words v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/line-up-words/archive/107f09ea4c931f0bc1ff065c95a75ad18e6840a4.tar.gz))
        (hashes (
          sha256=031ea3df12f453ec60a9ca58edc87248cd5b7e314310f7b99d0de2764ac0540e)))))))))

(logs (
  (provides ((logs 0.10.0+dune)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/dune-universe/logs/releases/download/v0.10.0%2Bdune/logs-0.10.0.dune.tbz))
        (hashes (
          sha256=4b96a00c0f1f58972634d3f63e83c15de70cf5b6fbd2345b26059b20f093d97e
          sha512=62d6c40317b0c33e566b0135b22c5ab2be3be0efd0163b1686a316795428e1c07378b46ef6d9f01c80d173f68d4b74a5a83766ff93f285cf2a95ddd644d7067d)))))))))

(lsp_rpc (
  (provides ((lsp_rpc v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/lsp_rpc/archive/c7cac4d8db7808efe99897df2edc410b5d713f14.tar.gz))
        (hashes (
          sha256=61b05d04f2eceb0617c7e157cd3528dc2c8c70efc476e802b25b12f7a3db6ab1)))))))))

(lwt (
  (provides ((lwt 6.0.0+ox)))
  (source ((
    base (
      Http (
        (urls (https://github.com/ocsigen/lwt/archive/refs/tags/6.0.0.tar.gz))
        (hashes (
          md5=8bfdd7b36a40fc715c48b3a9edccf324
          sha512=6d2f4866e06601f9e7e43ac6378f05a3ea915c94548d5a6c96e2fb2adc2c6cff233ffa56862ca7be809c2d2114ed9335c22fb7d768adf7fae5460bb52de3f938)))))))
  (extra ((
    oxcaml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/lwt/lwt.6.0.0+ox/files/oxcaml.patch))
      (hashes (
        sha256=b59d8de3348cd496921d115514ee16942e2bde53a3ecbc4c468ba051e64f5a94))))))
  (patches (oxcaml.patch))))

(man_in_the_middle_debugger (
  (provides ((man_in_the_middle_debugger v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/man_in_the_middle_debugger/archive/c08f9e7e6d7b386db0f2a193c71a606fd518e077.tar.gz))
        (hashes (
          sha256=f139523eb3f90e29e93902c9b302a99241e7122648ff0215ac8c3164313c42ae)))))))))

(markup.ml (
  (provides ((markup 1.0.3)))
  (source ((
    base (
      Http (
        (urls (https://github.com/aantron/markup.ml/archive/1.0.3.tar.gz))
        (hashes (
          sha256=9526fd06a0afc37d7ae6e2528787142d52b124238ffb0e7e8e83bdd383806eb5
          md5=3609724f5408dff41b1cb43107bc24ef)))))))))

(maybe_pushback (
  (provides ((maybe_pushback v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/maybe_pushback/archive/fe40f27aeb1d35808c08273fd201ac340058b63b.tar.gz))
        (hashes (
          sha256=9b007c260478e4357da5aaf11abf360497df0dd32e7ded7d6de555bd468ab477)))))))))

(memtrace (
  (provides ((memtrace v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/memtrace/archive/77ddc1fa6df1afa6d352149bcc72406f679687b3.tar.gz))
        (hashes (
          sha256=410ad1b67f2b6f5cc22aac274856809e2193a624424b878c22ff71ea4552dc4c)))))))))

(menhir (
  (provides (
    (menhir    20260209)
    (menhirCST 20260209)
    (menhirGLR 20260209)
    (menhirLib 20260209)
    (menhirSdk 20260209)))
  (source ((
    base (
      Http (
        (urls (
          https://gitlab.inria.fr/fpottier/menhir/-/archive/20260209/archive.tar.gz))
        (hashes (
          md5=e993231085db95ab011ffe0cd606d9dd
          sha512=aafad186f328ae8dd4cc69af0f30c1a0b208cf5148a7a94c150099be03838503c5ec12918de26cd7f794b5a72f114bc1bae8d81058bd0ea10372a3b06818687e)))))))))

(merlin (
  (provides ((merlin-lib 5.6.1-504+ox)))
  (source (
    (base (
      Http (
        (urls (
          https://github.com/oxcaml/oxcaml/archive/refs/tags/5.4.0-ox9.tar.gz))
        (hashes (
          sha256=051aebee65ee2182aaec8b1911a5d6485df0688a8e982ecd6e87280c2092ad3c)))))
    (subpath external/merlin)))
  (extra ((
    merlin-minus39-standalone.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/merlin-lib/merlin-lib.5.6.1-504+ox/files/merlin-minus39-standalone.patch))
      (hashes (
        sha256=695511015af5f89077690f7c43e0f046f6ba7f3750aeff3d226003439d425aea))))))
  (patches (merlin-minus39-standalone.patch))
  (prepare_commands ((
    rm
    -f
    src/ocaml/preprocess/parser_raw.ml
    src/ocaml/preprocess/parser_raw.mli
    src/ocaml/preprocess/parser_recover.ml
    src/ocaml/preprocess/parser_explain.ml
    src/ocaml/preprocess/parser_printer.ml
    src/ocaml/preprocess/menhirLib.ml
    src/ocaml/preprocess/menhirLib.mli
    src/sherlodoc/type_parser.ml
    src/sherlodoc/type_parser.mli)))))

(mirage-crypto (
  (provides ((mirage-crypto 2.4.1)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/mirage-crypto/releases/download/v2.4.1/mirage-crypto-2.4.1.tbz))
        (hashes (
          sha256=332886c365c6035077e3ce676a63da8f7500c15a1628b3c07e139b0e551f1f6f
          sha512=cb8f4de93241cde0582bcd0283766c681a02dbcb9f3b4786eb0656c651f42ba2db467ff63bff79c5eacfd410e410d77dc31bfc51049c39e1e86685ec0a884c1f)))))))))

(mlt_parser (
  (provides ((mlt_parser v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/mlt_parser/archive/5e06f3ccea7948f587acc9500c1cb0e8fa7581b6.tar.gz))
        (hashes (
          sha256=7b8e0d5009d4407cd39260e75c9e6170c3c473b02ce853e7abc57fc75081ff63)))))))))

(mmap (
  (provides ((mmap v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/mmap/archive/752a4058bbf9344694004252b1402833fb20dede.tar.gz))
        (hashes (
          sha256=96d4f15dcf823986751495ba4b1a65f6607ed70468a38d1c737d11bb0ba1597c)))))))))

(n_ary (
  (provides ((n_ary v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/n_ary/archive/471f3dd06f4466de80c0c4ce64878a10cc9fefa1.tar.gz))
        (hashes (
          sha256=4a1fc9d72d7609cef3cae6b9550ce128a2b8b3313ace2544249de9e61294bb01)))))))))

(native_witness (
  (provides ((native_witness v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/native_witness/archive/fd8906ef2266ad1c57372e78c5ff59a3f3bd7274.tar.gz))
        (hashes (
          sha256=951b9cef44d41efcd6611f1fb7f6d76dc03810b006d4b19f7d0496fbf2e11a3e)))))))))

(netlib (
  (provides ((netlib v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/netlib/archive/514112b9ca77c50503a9ad3d71b3a80f5df1501e.tar.gz))
        (hashes (
          sha256=140f17079fe7cee0d16a7742dc72f855d083205f6d68ba3cb362a9502a04b391)))))))))

(nonempty_interval_lib (
  (provides ((nonempty_interval_lib v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/nonempty_interval_lib/archive/3d15ca26540f7d97a060fa2abdbb748a17d9a2de.tar.gz))
        (hashes (
          sha256=f586d1090630963a8821a74066fdccee5a2140eeadcfb2e576ee6c9919ef0e42)))))))))

(nonempty_list_type (
  (provides ((nonempty_list_type v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/nonempty_list_type/archive/dfc5f5f76cf9a629518e1d3945392c344a869874.tar.gz))
        (hashes (
          sha256=86e4e8b38bf55955f853e8f09ddf5d805e9bafb4e2ede6511fe82f1be7f285fe)))))))))

(notty-community (
  (provides ((notty-community 0.2.4+ox3)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocaml-community/notty-community/releases/download/v0.2.4/notty-community-0.2.4.tar.gz))
        (hashes (
          md5=b8cb51edb37d28d9d53e98ac52848677
          sha512=8922a190a412790285603ba7ab37f9f58202d9406ebc9e6d3329189eac7fda5c25316264c27b6f7decb8f25f0d78801873b9f16c40e90f020e2c06ab9d058686)))))))
  (extra (
    (dune.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/dune.patch))
      (hashes (
        sha256=0c8ff250019a910256f1f4993de5c52bbaa8c6a38723fa5462d1acd12d38ec8c))))
    (lwt.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/lwt.patch))
      (hashes (
        sha256=fe6ee41138d48e9a752a391d6a113f38e1b385bc5fb925e6b0d623969045e6df))))
    (notty-add_href_support.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-add_href_support.patch))
      (hashes (
        sha256=2c0fafcbcbd5994774c1bedee1ce25d3d71990d7c149ce4248d1aab1277ede7b))))
    (notty-ctrl_backspace.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-ctrl_backspace.patch))
      (hashes (
        sha256=7ca07dabd2ecc8b44b6ac444961deec52eb248557ff286477df5251eda357e34))))
    (notty-default_color.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-default_color.patch))
      (hashes (
        sha256=6fd41656ba6c55498122898b845efd430b4aa695b5ba8b0b788c42d394254f56))))
    (notty-defensively-ignore-corrupted-x10-vscode-mouse-codes.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-defensively-ignore-corrupted-x10-vscode-mouse-codes.patch))
      (hashes (
        sha256=a087414c543e480eee1d3bb45349b693e6018943a90cb3e952e93ab4b2035b31))))
    (notty-different_kinds_of_cursors.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-different_kinds_of_cursors.patch))
      (hashes (
        sha256=1ce4625287de1ed7852cecdfa9c5daeaf166238b52f7f98f621a5c2cec1a8b65))))
    (notty-disable_unsafe_multidomain.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-disable_unsafe_multidomain.patch))
      (hashes (
        sha256=80af0d0d1772a9d7181a24e87d707907086850eaf2c1cbe28eb8305172646c61))))
    (notty-do_not_send_clear_eol_on_full_lines.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-do_not_send_clear_eol_on_full_lines.patch))
      (hashes (
        sha256=1d66250374a5208bb7c2a3ca14177dcf87da430c3c4300c1c6e44b6b77673bea))))
    (notty-dynamic_mouse_reporting.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-dynamic_mouse_reporting.patch))
      (hashes (
        sha256=a6a51e9351bde5317bbb9e9bcd6c524ca2b5e2e18eb29b87d299782186fd8103))))
    (notty-expose-Text.graphemes.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-expose-Text.graphemes.patch))
      (hashes (
        sha256=2ac7a79b9e9ed1c2c61799902b91d310fd171358bd614bd2b6e5bbd838eac2f3))))
    (notty-expose_fast_tty_width.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-expose_fast_tty_width.patch))
      (hashes (
        sha256=fdc57d05f2b1ecba561e777f32b6fb21c84f74e61b948106ea9ee48e6c9fb045))))
    (notty-expose_operation_intermediate_representation.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-expose_operation_intermediate_representation.patch))
      (hashes (
        sha256=6788fbf3fc8f93d9bc68b01c8262af60c2850730e2a28db3f5806cf95166eb7e))))
    (notty-hover_events.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-hover_events.patch))
      (hashes (
        sha256=30e3bab1d558a84844e88c93b18ca38e3001ed82bac41a6d32d34bf1622cb954))))
    (notty-line_based_diffing_and_patching.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-line_based_diffing_and_patching.patch))
      (hashes (
        sha256=62376e21d09a85b37fe80423083826dfd12b71dae15226c1fffd42aa12548d97))))
    (notty-portabilize_notty_unix.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-portabilize_notty_unix.patch))
      (hashes (
        sha256=3ea480fafc7777b2f060b366afa9198072705aeae7b4505311efd289a887bf1a))))
    (notty-reset-cursor-on-release.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-reset-cursor-on-release.patch))
      (hashes (
        sha256=bef646ee860a485825e5d4a303210bbc23a9f98fa06da3fd627c01cf1bf31575))))
    (notty-set_save_and_restore_title.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-set_save_and_restore_title.patch))
      (hashes (
        sha256=bbb4bf0e73bcfa795c93495a7149f7ee8f54b6c33d666d9d79dfefdd51ddec5b))))
    (notty-synchronized_output.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-synchronized_output.patch))
      (hashes (
        sha256=e78bf6ec740279bc822db4490ed6679a19e7910028837c262fcb48a99d42fd92))))
    (notty-tail_recursive_concatm.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-tail_recursive_concatm.patch))
      (hashes (
        sha256=a08cf622b43eff3f96a67e0566eb3acc504fb488a0325a0c4778d502b6e35eff))))
    (notty-use_correct_newline_escape_code_and_stop_clearing_the_last_text_element_of_a_line.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-use_correct_newline_escape_code_and_stop_clearing_the_last_text_element_of_a_line.patch))
      (hashes (
        sha256=d801821c1b8cd4b249c962c5c102a8c09db5368bc7c5938feccadf3eaf9ebb16))))
    (notty-use_newline_instead_of_cursor_nextline_for_emacs_support.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-use_newline_instead_of_cursor_nextline_for_emacs_support.patch))
      (hashes (
        sha256=53c678d537954fff1217f6a3e4f89b85455a82502aaedc640cae731cfd0585fe))))
    (notty-vs16_makes_characters_look_like_emojis.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/notty-community/notty-community.0.2.4+ox3/files/notty-vs16_makes_characters_look_like_emojis.patch))
      (hashes (
        sha256=c13b73bacc99d6288e217296c7de29953a4a2648ab966419382ecba8f03b920e))))))
  (patches (
    notty-disable_unsafe_multidomain.patch
    notty-use_correct_newline_escape_code_and_stop_clearing_the_last_text_element_of_a_line.patch
    notty-different_kinds_of_cursors.patch
    notty-use_newline_instead_of_cursor_nextline_for_emacs_support.patch
    notty-expose_fast_tty_width.patch
    notty-do_not_send_clear_eol_on_full_lines.patch
    notty-ctrl_backspace.patch
    notty-reset-cursor-on-release.patch
    notty-line_based_diffing_and_patching.patch
    notty-defensively-ignore-corrupted-x10-vscode-mouse-codes.patch
    notty-portabilize_notty_unix.patch
    notty-add_href_support.patch
    notty-default_color.patch
    notty-set_save_and_restore_title.patch
    notty-synchronized_output.patch
    notty-expose-Text.graphemes.patch
    notty-vs16_makes_characters_look_like_emojis.patch
    notty-expose_operation_intermediate_representation.patch
    notty-dynamic_mouse_reporting.patch
    notty-hover_events.patch
    notty-tail_recursive_concatm.patch
    dune.patch
    lwt.patch))))

(notty_async (
  (provides ((notty_async v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/notty_async/archive/de5fba79a731a270561b731a98506951f25319fa.tar.gz))
        (hashes (
          sha256=259daff1405ad23511cf5aa6b636cb87578e2a8fc60d5a26100e127faadb514d)))))))))

(num (
  (provides ((num 1.4+dune2)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/dune-universe/num/releases/download/v1.4%2Bdune2/num-v1.4.dune2.tbz))
        (hashes (
          sha256=ec52dcab09b6b638d1a2048e733ec402ee687e89383c3a62d7c0e12f8ed661ad
          sha512=7d6035bd96a71d248c31662b877330656cd29040f45a143695bfa96765b91cea2f4c04b6ff78fdfa5876c1032c3baf4fd22c679b0ae09858d93cf46c1474b5cb)))))))))

(numeric_string (
  (provides ((numeric_string v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/numeric_string/archive/ec3b62e82a578428bdd2d55ded542adc01c5df79.tar.gz))
        (hashes (
          sha256=203ac62f3957d4cf4cbae321ef604713827c3f6d3ce2cbd2654d91bc91404b68)))))))))

(ocaml-base64 (
  (provides ((base64 3.5.2+ox)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/ocaml-base64/releases/download/v3.5.2/base64-3.5.2.tbz))
        (hashes (
          sha256=b3f5ce301aa72c7032ef90be2332d72ff3962922c00ee2aec6bcade187a2f59b
          sha512=82148a1fefec9493aaeac032c8d46b9548369d7fd90a57865e009a32c8a0eef950f0f8dbb52b74bb46880a590a0b49f2daa7ab4857233734aee8e383f5a164ec)))))))
  (extra (
    (base64-local-args.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/base64/base64.3.5.2+ox/files/base64-local-args.patch))
      (hashes (
        sha256=fa16c5a482624232ac17caa62e7d3eb8d13cdf70b6faeca4e75dead0b9c0adaf))))
    (base64-portability.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/base64/base64.3.5.2+ox/files/base64-portability.patch))
      (hashes (
        sha256=5debf7b1f87eefb79199f53578502ab1f84d01fe36a27ba34dfb6a76efead22b))))))
  (patches (base64-portability.patch base64-local-args.patch))))

(ocaml-cohttp (
  (provides (
    (cohttp       5.3.0)
    (cohttp-async 5.3.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/ocaml-cohttp/releases/download/v5.3.0/cohttp-5.3.0.tbz))
        (hashes (
          sha256=b3bd91c704e5ea510e924b83ab2ede1fc46a2cce448b0f8cef4883b9a16eeddd
          sha512=529930d9b1f38737d91f47cb94f8bae381df87ea941cb8e75ee798354763bdf5091f4f3be31d0ba14b9944dc68203a3d98e235c38c66e7e176a114be9ff4acf3)))))))))

(ocaml-compiler-libs (
  (provides ((ocaml-compiler-libs v0.17.0+ox1)))
  (source (
    (base (
      Http (
        (urls (
          https://github.com/oxcaml/oxcaml/archive/9ef2add23e96c4bac737844a8f087c8e622ec2dc.tar.gz))
        (hashes (
          sha256=a4c0d7cc4e1faf1ee2657754a92594bde3c791e241d5ef823420cf36d3a49d89)))))
    (subpath external/ocaml-compiler-libs)))
  (extra ((
    version.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ocaml-compiler-libs/ocaml-compiler-libs.v0.17.0+ox1/files/version.patch))
      (hashes (
        sha256=778adb73fffd8d9f4e988814644727a6baa01c080f5eb8f748f0b4ec428209ad))))))
  (patches (version.patch))))

(ocaml-conduit (
  (provides (
    (conduit       8.0.0)
    (conduit-async 8.0.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/ocaml-conduit/releases/download/v8.0.0/conduit-8.0.0.tbz))
        (hashes (
          sha256=0a63d910865b5473893a170cda51f61388f488ecf4c4b2ed7fe9ec4e2cf66f61
          sha512=63c73616c5a4a6436aa9a1c8d2771d70e15789c639aaec6b9a95622aee0b364f18278e88ed769fbae84fefb817bef1c9c81fe41e969f03db99612295a159b536)))))))))

(ocaml-cstruct (
  (provides ((cstruct 6.3.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/ocaml-cstruct/releases/download/v6.3.0/cstruct-6.3.0.tbz))
        (hashes (
          sha256=956b249ddfb55fd23584c1767af28f6487033d364888217a14275d898ebd7754
          sha512=71a503c7017f2d143ec8af2b8f132d1f59a0526ee4602b9a3e307e904bc18867755f87f445e4a49d995c7ca0002adfc2e3dae2f5fa6e22fb71fe85db774dede1)))))))))

(ocaml-ctypes (
  (provides (
    (ctypes         0.24.0+ox)
    (ctypes-foreign 0.24.0+ox)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/yallop/ocaml-ctypes/archive/refs/tags/0.24.0.tar.gz))
        (hashes (
          md5=064316aaf508a9db203f114bb8401dee
          sha256=249c5604c8554659761a7282db4ad200aa8c0fdc408cdb53102bd70feeb51955)))))))
  (extra ((
    bigarray.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ctypes/ctypes.0.24.0+ox/files/bigarray.patch
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ctypes-foreign/ctypes-foreign.0.24.0+ox/files/bigarray.patch))
      (hashes (
        sha256=fc2d9f0af9d5cf924759158114636b13b054d4066ac43cac7ee0548be0cc6a9c))))))
  (patches (bigarray.patch))))

(ocaml-embed-file (
  (provides ((ocaml-embed-file v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ocaml-embed-file/archive/02a9f7589c2bc5794eb7923b56759472dffb4e8c.tar.gz))
        (hashes (
          sha256=d922e3b2502dfcee1251b7d362b7e050618e3379f8a8cecd1d1e379268090f57)))))))))

(ocaml-hex (
  (provides ((hex 1.5.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/ocaml-hex/releases/download/v1.5.0/hex-1.5.0.tbz))
        (hashes (
          sha256=2e67eeca1b03049307a30831b5cd694bcb2d3e7f2a6b4fb597fbdb647351b4dc
          sha512=baa09b47a90f0a54ad2becfb272f0674219e4fc0c03559deff26aaf13ccd59258b31bf98e56c44a5a8fa03437e3eba2bf5f0cd76e52d184d26cfb1170c490462)))))))))

(ocaml-inotify (
  (provides ((inotify 2.6)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/whitequark/ocaml-inotify/releases/download/v2.6/inotify-2.6.tbz))
        (hashes (
          sha256=1d103e7dd32fddd0f1201b2d2f6c5b762548277bc173beef7b072f30ea89ccc4
          sha512=660a44e3083f76f0342a6214ba9df4e18b42cc5da833cae3200345e5f0c5c353a3d67dace21ba00d3365d6866a82c90e5b732c9f8e3d9e38687239d6d0fe41f5)))))))))

(ocaml-integers (
  (provides ((integers 0.8.0)))
  (source ((
    base (
      Http (
        (urls (https://github.com/yallop/ocaml-integers/archive/0.8.0.tar.gz))
        (hashes (
          sha256=04a1a6d5cc1ecfd3f354a83caed27e59995bb26adec64d88193ccc36268929fa
          md5=5155b252a1143ebe7f895003a7103f5e)))))))))

(ocaml-ipaddr (
  (provides (
    (ipaddr      5.6.2)
    (ipaddr-sexp 5.6.2)
    (macaddr     5.6.2)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/ocaml-ipaddr/releases/download/v5.6.2/ipaddr-5.6.2.tbz))
        (hashes (
          sha256=08a3fa6e6411490b6661e5b10229ea9ec6b8c3738e9f6b255859b13f145be136
          sha512=719f32fd5a5c854ff5af2c668d20f9c4de4659a3d7d03d260e537ab402d9dd85a5350e611bfc3b8df10f6be02b5941d55a96cd2b4dccc0ad2710c95a51373bd8)))))))))

(ocaml-lsp (
  (provides (
    (jsonrpc          1.24.0+ox)
    (lsp              1.24.0+ox)
    (ocaml-lsp-server 1.24.0+ox)))
  (source ((
    base (
      Http (
        (urls (https://github.com/oxcaml/ocaml-lsp/archive/5.4.0-ox9.tar.gz))
        (hashes (
          sha256=4325a7df52130d2fc749381612dc4176da76f977c175ef7a3aa30a98db3982bb)))))))))

(ocaml-magic-mime (
  (provides ((magic-mime 1.3.1)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/ocaml-magic-mime/releases/download/v1.3.1/magic-mime-1.3.1.tbz))
        (hashes (
          sha256=e0234d03625dba1efac58e57e387672d75a5e9a621ff49acfe0f609c00f13b08
          sha512=607f7469caa2e800a92e3c5248125108fad5e0513f4230a37ed774c86112eacdae0ee533c5c78ec2752e939e83e2201dd4ee02cbbff92ae32e25683710d7b365)))))))))

(ocaml-probes (
  (provides ((ocaml-probes v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ocaml-probes/archive/ba948452b6550ead7cb992d6648ac42cc2e0e86c.tar.gz))
        (hashes (
          sha256=5b484ae2c541508cab79e2688b6497dda32adfd12b2b765794872a75cfa34b93)))))))))

(ocaml-re (
  (provides ((re 1.14.0+ox1)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocaml/ocaml-re/archive/cb63cdf6d355d7eff97c88c0cf90dd567a0faf06.tar.gz))
        (hashes (
          sha256=9c2312f58a941393a40b389d07bb82ea51d2464c1ca76d65b36fceff222bf364)))))))
  (extra (
    (re+lib+ast.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+ast.ml.patch))
      (hashes (
        sha256=2bedd552999d255df78697aedba52d385d7cbd91da4643a576edea7f30773b1d))))
    (re+lib+ast.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+ast.mli.patch))
      (hashes (
        sha256=760e82e5d280c1299bb9d35a5d5150f7e8494e7a688d716b99dcfa296119c5ce))))
    (re+lib+automata.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+automata.ml.patch))
      (hashes (
        sha256=349a37a67abf5ab3ce7b7dcedd224ef95d5d829a894722df9e4354d3dfeaa174))))
    (re+lib+automata.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+automata.mli.patch))
      (hashes (
        sha256=24dcad339352687e8eb8fc34a9cf6986533eb2f39f7e88d45d739b01f0461852))))
    (re+lib+bit_vector.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+bit_vector.mli.patch))
      (hashes (
        sha256=1d51ba85dba2d2b1255ae4535e9f13a5f8c879689e24cafc5d600f644cc1c35d))))
    (re+lib+category.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+category.mli.patch))
      (hashes (
        sha256=1153a33076ee54c4f92f54a51868cd50ff5344d8e7a0cd409717e82c92e72b4b))))
    (re+lib+color_map.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+color_map.mli.patch))
      (hashes (
        sha256=6b9d229b472b8fb8f44ba93f5c7d310613a8650efb3113990333803999c978c1))))
    (re+lib+compile.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+compile.ml.patch))
      (hashes (
        sha256=b125e28894c2d33010f904f8d31ec42624564d2d89f9b18e63fc65554f13ac83))))
    (re+lib+compile.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+compile.mli.patch))
      (hashes (
        sha256=1dcc4f24f7237200b8e156241f162aac567c33d2463fa59cb5caef6aea5e74ac))))
    (re+lib+core.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+core.mli.patch))
      (hashes (
        sha256=ca06a185e0bc6b11d61fdf91b1862262728e3e46c2a18ec14e9c6bfa39921a85))))
    (re+lib+cset.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+cset.ml.patch))
      (hashes (
        sha256=798764c70219a81f179ed05c4a08c6c3a0b6d91f662a4e1a6e3702929bccfcea))))
    (re+lib+cset.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+cset.mli.patch))
      (hashes (
        sha256=eae907501236762e0bfcb81cedaec5dacb32ce7c854998e3963cdc10a73cd4b7))))
    (re+lib+dense_map.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+dense_map.ml.patch))
      (hashes (
        sha256=f656572ce04660eeee35a99fe825aa762f1df9a6abe2ea36bb6cc8e69bdf0543))))
    (re+lib+dense_map.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+dense_map.mli.patch))
      (hashes (
        sha256=f2f59d1efa3475cc830e27e271e5604fa21ee4bbefcdd3a7004a431c8d2f82a4))))
    (re+lib+emacs.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+emacs.mli.patch))
      (hashes (
        sha256=43740791b3f06137bf062c2225167af8c952c5a8ed4a8cb6067569cb63f06f80))))
    (re+lib+fmt.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+fmt.mli.patch))
      (hashes (
        sha256=b8fa15ca9f38fb391a0fdb945c6cecb92afe18c70271017afb1e084dfa064b80))))
    (re+lib+glob.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+glob.mli.patch))
      (hashes (
        sha256=10a4f6bbf4089eca476e3dfeac1d89938d666977453dbf2ca235b2e00bd6a01b))))
    (re+lib+group.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+group.mli.patch))
      (hashes (
        sha256=139f86a032e94bce0a9e02f4cfc12e77599c47201714db250c419dd971820258))))
    (re+lib+hash_set.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+hash_set.ml.patch))
      (hashes (
        sha256=f5242e561f7a30a1860ea8aa3794707279677a348d208688788be5c404c424ec))))
    (re+lib+hash_set.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+hash_set.mli.patch))
      (hashes (
        sha256=d251fdfa57a2cebfd9c5cff286b5f6ae39cdd1643eb8bfd13dadbae13e5f9d2d))))
    (re+lib+iarray.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+iarray.ml.patch))
      (hashes (
        sha256=f027af9153e3389d83f713be5707819f149d016d2d94910665afb7bcbeb4775c))))
    (re+lib+import.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+import.ml.patch))
      (hashes (
        sha256=d686b3aae444da1dccf0d8606e49a4bdb4e4441cad669d9034cb64f955723cec))))
    (re+lib+mark_infos.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+mark_infos.ml.patch))
      (hashes (
        sha256=56c21e6fbbffa4d075dca85e3806d9ad4e1184bf1560a02f2c711af6f382942e))))
    (re+lib+mark_infos.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+mark_infos.mli.patch))
      (hashes (
        sha256=fc82c6d1ae57186f5c0ce21bfbeef69495b98f2a095b6599e5ad3ef79594ad98))))
    (re+lib+parse_buffer.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+parse_buffer.mli.patch))
      (hashes (
        sha256=8e4028bf7205590732513b8c16557a9c5913f7f4c8b73ada96491f1958417e71))))
    (re+lib+pcre.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+pcre.ml.patch))
      (hashes (
        sha256=87d24cbf8ed09ec166f16675c5ae29f1e22a02f6886a0a539595370df2cd87e5))))
    (re+lib+pcre.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+pcre.mli.patch))
      (hashes (
        sha256=45f9cf0f4a423d6577d0b2e04cceb11cf672c9c8985995444dd22a28888e4a01))))
    (re+lib+perl.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+perl.mli.patch))
      (hashes (
        sha256=88ad29c736dd3ec386811ed3f9ecc72ac01eddf582a9b7569aea2964725a0dd5))))
    (re+lib+pmark.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+pmark.ml.patch))
      (hashes (
        sha256=90e469a5d891d81511afe91271b0e62cc331c6f14e833c7cd14450416c257e92))))
    (re+lib+pmark.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+pmark.mli.patch))
      (hashes (
        sha256=b4ab8b02b29bf22b6c41dc237c402be24f776931d44536976081a43486eb9cc6))))
    (re+lib+posix.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+posix.mli.patch))
      (hashes (
        sha256=7919b3e3cfb63d5baac5b36740e287dee2dfeb2a382238d17cf76851ba0db25a))))
    (re+lib+posix_class.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+posix_class.mli.patch))
      (hashes (
        sha256=ce2bd4adcd8cf8ec3f841bf291c3ba9c5155ae485a6670956509ab59cf1f270f))))
    (re+lib+re.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+re.ml.patch))
      (hashes (
        sha256=760291022142a7174c1fee82a30a11d1715e82e83710f3092035f24a9c3bc87a))))
    (re+lib+replace.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+replace.mli.patch))
      (hashes (
        sha256=bb40364035045de319f9ebf186e77aa856f6128e14eaa0ad760dcbcd71a72bcc))))
    (re+lib+slice.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+slice.mli.patch))
      (hashes (
        sha256=e81ee39fc1eb5ca98d33a782cc5d5d15decc8c40b1cdb2a57d44e88e6b2ed91c))))
    (re+lib+view.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib+view.mli.patch))
      (hashes (
        sha256=2bca105404934893c997ade04298f2821fd9d586f179dd07d12065d07e0f0286))))
    (re+lib_test+expect+re_tests.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib_test+expect+re_tests.ml.patch))
      (hashes (
        sha256=21e7178d639651ec8d73b0d5f5402f9a5bf7f780511ce87bc77b82270d8c62a0))))
    (re+lib_test+expect+test_partial.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib_test+expect+test_partial.ml.patch))
      (hashes (
        sha256=341dd6dfc5da158304cfc35fe48831e29122c1be969041a27cf5321a66249564))))
    (re+lib_test+expect+test_pcre.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib_test+expect+test_pcre.ml.patch))
      (hashes (
        sha256=39b11b76365006294c1e61baaa6e70b7b80147a1701723f0a86c42c593d7a17a))))
    (re+lib_test+expect+test_pcre_split.ml.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib_test+expect+test_pcre_split.ml.patch))
      (hashes (
        sha256=b23b20764f678fc1eecf2c9291f0b49eb4381762ef82daa042f9f7b95e14247d))))
    (re+lib_test+expect+test_re.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib_test+expect+test_re.ml.patch))
      (hashes (
        sha256=92720e296aa80fc76f30a05392e7ef63e8395ab5ac8a10cd6021ca5a75043629))))
    (re+lib_test+re_private.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/re/re.1.14.0+ox1/files/re+lib_test+re_private.ml.patch))
      (hashes (
        sha256=73fa41e21e784b71b7b73bd07a24055a18cfa05aa05797c64bf7926b00039866))))))
  (patches (
    re+lib+ast.ml.patch
    re+lib+ast.mli.patch
    re+lib+automata.ml.patch
    re+lib+automata.mli.patch
    re+lib+bit_vector.mli.patch
    re+lib+category.mli.patch
    re+lib+color_map.mli.patch
    re+lib+compile.ml.patch
    re+lib+compile.mli.patch
    re+lib+core.mli.patch
    re+lib+cset.ml.patch
    re+lib+cset.mli.patch
    re+lib+dense_map.ml.patch
    re+lib+dense_map.mli.patch
    re+lib+emacs.mli.patch
    re+lib+fmt.mli.patch
    re+lib+glob.mli.patch
    re+lib+group.mli.patch
    re+lib+hash_set.ml.patch
    re+lib+hash_set.mli.patch
    re+lib+iarray.ml.patch
    re+lib+import.ml.patch
    re+lib+mark_infos.ml.patch
    re+lib+mark_infos.mli.patch
    re+lib+parse_buffer.mli.patch
    re+lib+pcre.ml.patch
    re+lib+pcre.mli.patch
    re+lib+perl.mli.patch
    re+lib+pmark.ml.patch
    re+lib+pmark.mli.patch
    re+lib+posix.mli.patch
    re+lib+posix_class.mli.patch
    re+lib+re.ml.patch
    re+lib+replace.mli.patch
    re+lib+slice.mli.patch
    re+lib+view.mli.patch
    re+lib_test+expect+re_tests.ml.patch
    re+lib_test+expect+test_partial.ml.patch
    re+lib_test+expect+test_pcre.ml.patch
    re+lib_test+expect+test_pcre_split.ml.patch
    re+lib_test+expect+test_re.ml.patch
    re+lib_test+re_private.ml.patch))))

(ocaml-syntax-shims (
  (provides ((ocaml-syntax-shims 1.0.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocaml-ppx/ocaml-syntax-shims/releases/download/1.0.0/ocaml-syntax-shims-1.0.0.tbz))
        (hashes (
          sha256=89b2e193e90a0c168b6ec5ddf6fef09033681bdcb64e11913c97440a2722e8c8
          sha512=75c4c6b0bfa1267a8a49a82ba494d08cf0823fc8350863d6d3d4971528cb09e5a2a29e2981d04c75e76ad0f49360b05a432c9efeff9a4fbc1ec6b28960399852)))))))))

(ocaml-uri (
  (provides (
    (uri      4.4.0)
    (uri-sexp 4.4.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/ocaml-uri/releases/download/v4.4.0/uri-4.4.0.tbz))
        (hashes (
          sha256=cdabaf6ef5cd2161e59cc7b74c6e4a68ecb80a9f4e96002e338e1b6bf17adec4
          sha512=88374143e0d8aaf6d40aa3cbd7593f9832e9c9727738c6e651498125150c83d5646e13b5737d5c3e81484dd041127f67f8acea13fdc0300ac4e46107559f8ae2)))))))))

(ocaml-version (
  (provides ((ocaml-version 4.1.6)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocurrent/ocaml-version/releases/download/v4.1.6/ocaml-version-4.1.6.tbz))
        (hashes (
          md5=9771c76b10fc1506ba4f0dcc81c118f7
          sha512=173b4cb9ba4ce1999c5d36e720f6df01c2eb8c3e724f4fa8536566049f447627e42a69dedb38468a2036b5e77eb98597ccfc77dc9d9077d2ed6cb58148cc3ae2)))))))))

(ocaml_intrinsics (
  (provides ((ocaml_intrinsics v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ocaml_intrinsics/archive/528caad5620d875626a8d6c6f45066cc8c46d995.tar.gz))
        (hashes (
          sha256=8fd5c9dcd0e08beee98e92789f6fc0188f7cfc22f7ea843fe9f71c6c1352506c)))))))))

(ocaml_intrinsics_kernel (
  (provides ((ocaml_intrinsics_kernel v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ocaml_intrinsics_kernel/archive/0eec8a41158e7f1a8efe07cc95286e1ada1fb96d.tar.gz))
        (hashes (
          sha256=f3630b286f099a7cc4ecc5e38e905838ac91cc8827f67231b14d94f790ad89fa)))))))))

(ocaml_parser (
  (provides ((ocaml_parser v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ocaml_parser/archive/e1e4820ee89303b7dcb29958b763d87ace326cce.tar.gz))
        (hashes (
          sha256=4942fb75014832e172810ce7e81428249646394bb1adf63481e507442f7ab74c)))))))))

(ocamlformat (
  (provides (
    (ocamlformat     0.29.0+ox)
    (ocamlformat-lib 0.29.0+ox)))
  (source ((
    base (
      Http (
        (urls (https://github.com/oxcaml/ocamlformat/archive/5.4.0-ox9.tar.gz))
        (hashes (
          sha256=784a1705aaa1d6d1d3f838f27e76b88c5ed0365d09241c2a75275642a9c88c09)))))))))

(ocamlgraph (
  (provides ((ocamlgraph 2.0.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/backtracking/ocamlgraph/releases/download/2.0.0/ocamlgraph-2.0.0.tbz))
        (hashes (
          sha256=20fe267797de5322088a4dfb52389b2ea051787952a8a4f6ed70fcb697482609
          sha512=c4973ac03bdff52d1c8a1ed01c81e0fbe2f76486995e57ff4e4a11bcc7b1793556139d52a81ff14ee8c8de52f1b40e4bd359e60a2ae626cc630ebe8bccefb3f1)))))))))

(ocp-indent (
  (provides ((ocp-indent 1.10.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/OCamlPro/ocp-indent/releases/download/1.10.0/ocp-indent-1.10.0.tbz))
        (hashes (
          sha256=e47c8476554f792ddcb9e73de9e86461266a56674e489d744498be610556c1b7
          sha512=8c3e6a05f0692772a14aa533aa436d15100ea28be6592f51174811689ce8c3b717c78803189e450574ae982ab4a062b01251e1e57b971ce95dbd3f41265515f2)))))))))

(ocplib-endian (
  (provides ((ocplib-endian 1.2)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/OCamlPro/ocplib-endian/archive/refs/tags/1.2.tar.gz))
        (hashes (
          md5=8d5492eeb7c6815ade72a7415ea30949
          sha512=2e70be5f3d6e377485c60664a0e235c3b9b24a8d6b6a03895d092c6e40d53810bfe1f292ee69e5181ce6daa8a582bfe3d59f3af889f417134f658812be5b8b85)))))))))

(ocurl (
  (provides ((curl 0.10.1)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ygrek/ocurl/releases/download/0.10.1/curl-0.10.1.tbz))
        (hashes (
          sha256=649981b67474b561f0aab45669b73b00c09fb89bc42db824b1550caa2d11f815
          sha512=213c3bc5b8321e338966cb5665b75cdfa3d21cd3376a45fa97bd0b040ac0e1d1ca190d1f7d5de1d07eb8c0f4d0def2ea2e6dd2fa0ef851b1a5f7423680f10975)))))))))

(odoc (
  (provides ((odoc-parser 3.2.2)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocaml/odoc/releases/download/3.2.2/odoc-3.2.2.tbz))
        (hashes (
          sha256=d7b9567ec9f2f99c4557999d78e268c97bcb5cab8770b5e74d694f5abd6dffae
          sha512=444aedb4bbf132c45a198f73dbd282048a1e76cd4df739f530334f4c575575784e5db49392c798b997db9ae5d429a40a3618de7ffe71e5a60fbb29c67d5a7da2)))))))))

(of_json (
  (provides ((of_json v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/of_json/archive/84737c0b853e57f046fce1d66f0356e613bf43ce.tar.gz))
        (hashes (
          sha256=e49022de341601be2199cd5a60996366a2db51323c0f20a36509ce0a2fe1a297)))))))))

(oklab (
  (provides ((oklab v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/oklab/archive/185c3eec76920f0daa5bedcd768bd84d1ecf4452.tar.gz))
        (hashes (
          sha256=5947ac1a35156164f5162591eadcb7916a1fe87c991ab5bf620f22ef64fa6663)))))))))

(omd (
  (provides ((omd 2.0.0~alpha4+ox)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocaml/opam-source-archives/raw/main/omd-2.0.0.alpha4.tbz))
        (hashes (
          sha256=93969697875b005b8225e6d3475d1296ec45e98680bbd21945c9a4bf6a62df1c
          sha512=cf86b7bf94581489f7dae5922a4c669691128b500f52a5b9acc3af2c062db8c5e992c9116cf2ac067f2b9777cdd1e027d8ca1152cb8c1606208c6401ea1d8662)))))))
  (extra (
    (omd-fix-infinite-recursion-bug.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/omd/omd.2.0.0~alpha4+ox/files/omd-fix-infinite-recursion-bug.patch))
      (hashes (
        sha256=f199ec394dce7fed915a3ad10fc6f9a7a54a285cc773d3ffe3ec569ce0ec7aad))))
    (omd-fix-link-parsed-as-text-bug.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/omd/omd.2.0.0~alpha4+ox/files/omd-fix-link-parsed-as-text-bug.patch))
      (hashes (
        sha256=6ad9c1a5269c5efd8dd27c81770c96980524578d06739f9bca189da17e5dbde2))))))
  (patches (
    omd-fix-infinite-recursion-bug.patch
    omd-fix-link-parsed-as-text-bug.patch))))

(optint (
  (provides ((optint 0.3.1)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mirage/optint/releases/download/v0.3.1/optint-0.3.1.tbz))
        (hashes (
          sha256=e0cd981dc4b3518129bee460cb5dc52c6142cf04b9c37303d29256081ae9ad5a
          sha512=8828b663094627d9dba7a5d3053036f931cced8275033726612ec1f9999c7b92ca6aaa1a8cf3456bb0d1bb68f8fd93748ccfa985c4c910d3e71f2c11c32c831b)))))))))

(ordinal_abbreviation (
  (provides ((ordinal_abbreviation v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ordinal_abbreviation/archive/b3354ac5d62b7ffb8372c9813b452a4e97ccaff5.tar.gz))
        (hashes (
          sha256=7eeb570bc002986ce11169e1a29fdcd55fcb1f2327f565aea3c9c67bbcad3482)))))))))

(owee (
  (provides ((owee 0.8)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/let-def/owee/releases/download/v0.8/owee-0.8.tbz))
        (hashes (
          sha256=064f6245f5995d5d2f4f1f9c6d2992e2fdbe3dde328216baec7cfabd4857940d
          sha512=c79cdaeedbd08ee58784e965a2865aff94d41013c4f978fd21ebd84df742402aeddaab2f1880bde0d0ff7311fe0565151882e6060590d751119ad0fd9d62a901)))))))))

(ox (
  (provides ((ox v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ox/archive/ae52acc3cf0f8391757c69532d25460d9375781c.tar.gz))
        (hashes (
          sha256=eb2eb1630c52e5d6e624b01abe82434970d5abefc3fcd63b92565b8930297828)))))))))

(oxcaml_intrinsics (
  (provides ((oxcaml_intrinsics v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/oxcaml_intrinsics/archive/978b5cd5c8fd967aa79b9298f202f29b9df98265.tar.gz))
        (hashes (
          sha256=43adcdb6c36acf77f943b9875f4bd484b38c2e2bce78bab21a22f729c1f49274)))))))))

(pam (
  (provides ((pam v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/pam/archive/46389748e42960eed6af2c6e8d977367275ba807.tar.gz))
        (hashes (
          sha256=7eb598464c227512c3605d468754f705cfa55cec4c1b842110065cceeffd59dd)))))))))

(parallel (
  (provides ((parallel v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/parallel/archive/550bb00ac87f232d67d5849fdb2582fa843cf5ed.tar.gz))
        (hashes (
          sha256=cb7c1995ded43c384157efef05c9886457a1b40e3c2e0097b987f0d82c276336)))))))))

(parsexp (
  (provides ((parsexp v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/parsexp/archive/5222f225732a291e86d98944351be60f53d082e3.tar.gz))
        (hashes (
          sha256=9897d6048388e36809997e7def1702148dda81a72a4eb534cb7704d4b04d158f)))))))))

(parsexp_io (
  (provides ((parsexp_io v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/parsexp_io/archive/9912e34c7a01293f9a36562a99f2ff9d0ae2b5c7.tar.gz))
        (hashes (
          sha256=85240efa7d13a52877c3fb74582fc4b0722a62b6ac83ae2d58d6e0eeddbcf7f5)))))))))

(parsexp_prefix (
  (provides ((parsexp_prefix v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/parsexp_prefix/archive/ee7b228eb605db138883f0145c1b79a14187f3bc.tar.gz))
        (hashes (
          sha256=d254e73ab84a7f6783dc0dc8905ef64da9af99f65206da9ed409bffaa82ebf30)))))))))

(parsexp_symbolic_automaton (
  (provides ((parsexp_symbolic_automaton v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/parsexp_symbolic_automaton/archive/e3048a479cc385d28b865afbe378c19f016c8692.tar.gz))
        (hashes (
          sha256=834ac062b5e5822eef4c74f1401b173c6429cd812cb360a9a7e7bd97091104f8)))))))))

(patdiff (
  (provides ((patdiff v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/patdiff/archive/9dad06d6b10d21fb75f43ce962a5ae4fa4153d57.tar.gz))
        (hashes (
          sha256=2af4b5e22e49adea2475a80263c48bb86e1e29f69131452149b1a4a08b3f20ef)))))))))

(patience_diff (
  (provides ((patience_diff v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/patience_diff/archive/1132250684f2846501d3c38e4613085b50d02fe6.tar.gz))
        (hashes (
          sha256=33fc73e92db506b2be3cc8f2c14ae3195f913146ed0bb9a7f967d2b66ae4d42e)))))))))

(pcre-ocaml (
  (provides ((pcre 8.0.5)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/mmottl/pcre-ocaml/releases/download/8.0.5/pcre-8.0.5.tbz))
        (hashes (
          sha256=ed9bcf88d781767ad6a7c0480aff09d5889f2fc500dda0d1620a1786d4e44490
          sha512=3b221f39641864d16ee72ab80cc984eb8cd3b4bad0caa649e4fe0b89eb04e5d05ed3986135826761773fbbd83f87b28acc4f329bb0242790a2c1ea18602857a1)))))))))

(pending_or_error (
  (provides ((pending_or_error v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/pending_or_error/archive/5e6d31576ccb36aeee0ae2097666d3b8bff8cb0b.tar.gz))
        (hashes (
          sha256=b0dcf24fa5f2a6653d3897b7810a433e3310b591e977a5a7a2a345d2caead65c)))))))))

(pipe_with_writer_error (
  (provides ((pipe_with_writer_error v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/pipe_with_writer_error/archive/3011b34bf24ed0bd9bdd90459d0f7469d239601f.tar.gz))
        (hashes (
          sha256=94c736c5c7b96857805eb48eb53695de8874e56a552d922fcd1a6747e879bd3a)))))))))

(polling_state_rpc (
  (provides ((polling_state_rpc v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/polling_state_rpc/archive/0918932e24d15645fc42f4cb2d7adaeccba48ede.tar.gz))
        (hashes (
          sha256=ecec7783048b53a8894cee958ff0aad7e8d69ef4575a34e3dfb594f701ffaaeb)))))))))

(portable (
  (provides ((portable v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/portable/archive/ef057cde58d3a28525fcd92f956d2c834aeecc77.tar.gz))
        (hashes (
          sha256=d4b8e3abf7b21d940f8af23c3c6c2c58f175c78b26a80254c113a954e97481ee)))))))))

(portable_intrusive_stack (
  (provides ((portable_intrusive_stack v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/portable_intrusive_stack/archive/bc9fdd5bc988c95f0628499c40526cb867e32ef2.tar.gz))
        (hashes (
          sha256=bfcaad1c270a49f1295bd91d08e1c1049a18d8497f163c9662c7f00bebe7c5d6)))))))))

(portable_lockfree_htbl (
  (provides ((portable_lockfree_htbl v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/portable_lockfree_htbl/archive/fc1c7c9a4bae53159ecf95b3a333373d7ebd3a0f.tar.gz))
        (hashes (
          sha256=52aeea92d7d6fa521237e7c70fa0a2e0daac9ffd1c3f81d0577bec65ff038370)))))))))

(portable_memo (
  (provides ((portable_memo v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/portable_memo/archive/dd86a12cbbbd48adb2afce399ea106bd76b9c932.tar.gz))
        (hashes (
          sha256=1f9c80b58215c7b19e686171fa06b3b0b47a38d9e1d785ef3222ba37ed2479e7)))))))))

(portable_mpmc_queue (
  (provides ((portable_mpmc_queue v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/portable_mpmc_queue/archive/52541cbdbf235d22b5dcef28f5c769a4abab193f.tar.gz))
        (hashes (
          sha256=f23db011232c2a1512d480745135502693440006bb95f877d65ca57f4ad42ba0)))))))))

(portable_ws_deque (
  (provides ((portable_ws_deque v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/portable_ws_deque/archive/0233ef1962c00de553b9e5ade53f81f5df32c214.tar.gz))
        (hashes (
          sha256=548130072ca90f07371197b2cf59923606e895db70d0633108ed48e68061a5a9)))))))))

(posixat (
  (provides ((posixat v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/posixat/archive/67e7c36d89b9d370618863bd357e9ac9de788339.tar.gz))
        (hashes (
          sha256=c394762ee4d82b6fd19e4c7ce76bb3f80eac3d366059f37d2196eb56fb823ed6)))))))
  (extra ((
    macos.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/posixat/posixat.v0.18~preview.133.03+642/files/macos.patch))
      (hashes (
        sha256=03e372c1bce3bcd018cac3aecdb9214e191274494a76cc0e8027b6818fb7acf2))))))
  (patches (macos.patch))))

(postgres_async (
  (provides ((postgres_async v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/postgres_async/archive/fb6853ae684d5e9b1e099f0a2276c6f6481a7d99.tar.gz))
        (hashes (
          sha256=ca82e0a82eb12c43f54cfe2a1c48f4f34dfe0fd5cdcbcb06db96eb14009e28bb)))))))))

(postgres_oids (
  (provides ((postgres_oids v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/postgres_oids/archive/60487b08f160d06d05f6a34d579a325d3c577dd8.tar.gz))
        (hashes (
          sha256=4c59f4d71f0382534c5c48e1f648abe208afc6b617c16f4e3d07a3be722eff8b)))))))))

(pp (
  (provides ((pp 2.0.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocaml-dune/pp/releases/download/2.0.0/pp-2.0.0.tbz))
        (hashes (
          sha256=8651351518b092b4a2def4e08171c276152f92fb6a84a8b19b6b929ccdb44419
          sha512=78cb68f35c0b975dd1e91bd83d5e33bcec1ee642431585d55864c483c70a032755dfcf21ec5697691e7e7554381ddb580639fd149e28ba6f74d04d2ee43d360d)))))))))

(ppx_accessor (
  (provides ((ppx_accessor v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_accessor/archive/1e8e81a7955bf8907f5c445a5757af4b0df733ef.tar.gz))
        (hashes (
          sha256=2aeb60cbe7c54d80c70523f618e9810e535deccd5ec6bd080fd9633451a86e37)))))))))

(ppx_anonymous_record (
  (provides ((ppx_anonymous_record v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_anonymous_record/archive/328a1df382842fc91d5cc654ac9189f6b445e697.tar.gz))
        (hashes (
          sha256=063ee030620f95b98c76cd1d643f4b3ef56a4c17a892befdde8091870eac87b2)))))))))

(ppx_array (
  (provides ((ppx_array v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_array/archive/f11c2dabf773de281cc4c031955f6359cc1c817a.tar.gz))
        (hashes (
          sha256=4f3bab6d68d7078c0705daecb88c55e2522027bc341e95bba19d6f015f04c15d)))))))))

(ppx_array_base (
  (provides ((ppx_array_base v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_array_base/archive/98e24a8ceeee21e1cf300a3556242dcc03c3a71f.tar.gz))
        (hashes (
          sha256=312572cfcb5bd0b8e837d152eb9501a54a25d3b8a191532748f7dbbfd968462c)))))))))

(ppx_assert (
  (provides ((ppx_assert v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_assert/archive/704e1de5939cfd226ca3ad0cc23ba7292375ac5c.tar.gz))
        (hashes (
          sha256=272301b1175a8184193471c323d52ad09c6d6920ce50740e787260323ec2e807)))))))))

(ppx_base (
  (provides ((ppx_base v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_base/archive/a13eea2fb6af92cce917b7867e305a57cc7ae737.tar.gz))
        (hashes (
          sha256=343c1b209c2ce3cc031fa6baddd025f5332c82abe85e6c5b81b57275acfa5b33)))))))))

(ppx_bench (
  (provides ((ppx_bench v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_bench/archive/28f4b896bdba07b0181759b7e5189e69bf315d0d.tar.gz))
        (hashes (
          sha256=b974394d18aa6973476b58b30f934c320bbeadf77c3fe71fbe385fae6fed1c83)))))))))

(ppx_bin_and_sexp_digest (
  (provides ((ppx_bin_and_sexp_digest v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_bin_and_sexp_digest/archive/7d481725f4021fe5213a8a7e1a51aa4af370e6f4.tar.gz))
        (hashes (
          sha256=00658bd4e97c05579a581accc2ae6c680b5eeede4d4c108ab8fb328e0cdaba03)))))))))

(ppx_bin_prot (
  (provides ((ppx_bin_prot v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_bin_prot/archive/d2c5501c2bd866f07c1614c8117045e17771c2f8.tar.gz))
        (hashes (
          sha256=82935ff55dbd2b0755385d559abfd6ef7f74aafae8fbdd5bfd89a6486b41145c)))))))))

(ppx_box (
  (provides ((ppx_box v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_box/archive/4ec3b550bf9c79963bd7d404418c59ac6e04ea16.tar.gz))
        (hashes (
          sha256=836fe6fd1a0fefd9143c043acb7eeec4bac3050d5271ac91b672495c11e42f0f)))))))))

(ppx_builtin (
  (provides ((ppx_builtin v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_builtin/archive/07e3874c90515a6686b4915cabdc55f7c3d27c7a.tar.gz))
        (hashes (
          sha256=10c1e27d147b1cad4d18efa7c8091ce76f192a7b601f534be9d02e02ac5c61e6)))))))))

(ppx_c_bindings (
  (provides ((ppx_c_bindings v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_c_bindings/archive/13664b19f5c661cb89cdf1e37c793cf253642fbb.tar.gz))
        (hashes (
          sha256=b3dd904a33f1b5ed75760b9943a9a8e2bd6f69c7df9de4dcf1581a248d6f6c11)))))))))

(ppx_compare (
  (provides ((ppx_compare v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_compare/archive/3ab57b7bbad63daeeac804253f911d4dc3f16d10.tar.gz))
        (hashes (
          sha256=b2b4ce6ca3eb51b5f4ef32054ac0a9848825427945ab6e64e7eb61e4de2517de)))))))))

(ppx_conv_func (
  (provides ((ppx_conv_func v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_conv_func/archive/9c67e392ade18f248cbc087bfb40f32de9bee486.tar.gz))
        (hashes (
          sha256=157299cd759bb9e56134e57a0bdd50d5ee8c4c2f484ca52574332c310bcd24cc)))))))))

(ppx_css (
  (provides ((ppx_css v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_css/archive/14abfe29225236b5ec41e8b272ded5348eb33537.tar.gz))
        (hashes (
          sha256=27a0494c5172d074aa73afd64ea277455b6b4f0cd19b781b636326b1374d04de)))))))))

(ppx_csv_conv (
  (provides ((ppx_csv_conv v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_csv_conv/archive/a5f15e1f03d28790945d31d360acd01c1a73d3b4.tar.gz))
        (hashes (
          sha256=2cd759fb8160fffee6c72ee088e0ace587e4ffa8d0f337d2fae2822670767b6b)))))))))

(ppx_custom_printf (
  (provides ((ppx_custom_printf v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_custom_printf/archive/d88aa7159fd0c6e71dd56a5e222ecbee7dbe2462.tar.gz))
        (hashes (
          sha256=af24267c4395f6ff92cc043023f636cec113d5a9ccb5e1ad77d5de95b8e3b0a8)))))))))

(ppx_debug_assert (
  (provides ((ppx_debug_assert v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_debug_assert/archive/00ff4e2d86cac1d2460413a72bd518cd05475f3a.tar.gz))
        (hashes (
          sha256=cbaf67efca809a4896a2d93f71693d2aaffdda1d0cefffd07bbdb380df53c926)))))))))

(ppx_delete_constructors_after_deriving (
  (provides ((ppx_delete_constructors_after_deriving v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_delete_constructors_after_deriving/archive/41ebff1d90b5e2c2454b5f6709c8f19739bf5ffe.tar.gz))
        (hashes (
          sha256=ad5e3a19272dea649bf3ea204dcf0c1c940e7360ec0c7f73357160730bf910dc)))))))))

(ppx_delta_types (
  (provides ((ppx_delta_types v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_delta_types/archive/ada599f5e2c2e9fec7fb30345e70cedbe7e3d20f.tar.gz))
        (hashes (
          sha256=29212b26d879f677ece8d928953c48b209f138491f99efb98586686909d687de)))))))))

(ppx_derive_at_runtime (
  (provides ((ppx_derive_at_runtime v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_derive_at_runtime/archive/72585404b0a6db83435a06dbd7f1d5b0f02b342a.tar.gz))
        (hashes (
          sha256=63ce0a3e66d63bedd54a10a8c3845e0d00bde44e34db652be3bf8429bec4c2fa)))))))))

(ppx_deriver_kit (
  (provides ((ppx_deriver_kit v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_deriver_kit/archive/2667f0c386ed44a4cb50751e7ced8a5a820bc6e3.tar.gz))
        (hashes (
          sha256=4be3d4108f3799c43a9c10e0eb015c7dfa0789bd5d4ac1e149a2b35df3cf80aa)))))))))

(ppx_derivers (
  (provides ((ppx_derivers 1.2.1)))
  (source ((
    base (
      Http (
        (urls (https://github.com/ocaml-ppx/ppx_derivers/archive/1.2.1.tar.gz))
        (hashes (
          sha256=b6595ee187dea792b31fc54a0e1524ab1e48bc6068d3066c45215a138cc73b95
          md5=5dc2bf130c1db3c731fe0fffc5648b41)))))))))

(ppx_diff (
  (provides ((ppx_diff v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_diff/archive/03743b0911753c045f4f1615c2e9b085b2442112.tar.gz))
        (hashes (
          sha256=954f1e049f7c6f130a87052c7eefbca5950c89d06af346edb537e61ce42b1858)))))))))

(ppx_disable_unused_warnings (
  (provides ((ppx_disable_unused_warnings v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_disable_unused_warnings/archive/f16ce47efe9f1f2d561b7395877bae6620c23ee2.tar.gz))
        (hashes (
          sha256=e8dcdfbceed01ab26a4e1b6f0c32b58df20af035f8c70c65497e5bf2c276f42d)))))))))

(ppx_embed_file (
  (provides ((ppx_embed_file v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_embed_file/archive/d739dddfb0b4dc12ed86be6186cfd99e8d96b298.tar.gz))
        (hashes (
          sha256=acb5685f61124ea690db508aca6579c30a699882b863fbca92cde0427f8d9808)))))))))

(ppx_enumerate (
  (provides ((ppx_enumerate v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_enumerate/archive/493768ddd07b24331aa52a383a40b7eeb78313df.tar.gz))
        (hashes (
          sha256=7968b44af66add6a9e07f6ad5c97660d0e3fd8bdfee7e1e82190f62b7eaed690)))))))))

(ppx_expect (
  (provides ((ppx_expect v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_expect/archive/7c0fb435bc69e1c11b1c65172592f008095e86e6.tar.gz))
        (hashes (
          sha256=8fbd0498cab73f573b4c569cd069d0dbf862fc5a6199398a7df81f21dd4970fa)))))))))

(ppx_fields_conv (
  (provides ((ppx_fields_conv v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_fields_conv/archive/026dea75ee282b17fa3ea4a0139460d360b3ca37.tar.gz))
        (hashes (
          sha256=f5853f64b5aa6da0a5e6c1ef043014bbc46068e2d9d96f47240e340c4666f864)))))))))

(ppx_fixed_literal (
  (provides ((ppx_fixed_literal v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_fixed_literal/archive/05366cf2d4af268a765b1aa87cf4fbc4777ca57c.tar.gz))
        (hashes (
          sha256=0d4c5723ea2a705c02187a4f88e78a3ad7f56bbfe079f92f04ed84badbc3815a)))))))))

(ppx_for_loop (
  (provides ((ppx_for_loop v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_for_loop/archive/8843aaf67f784d386eed537104c674739d9a197f.tar.gz))
        (hashes (
          sha256=64a07c3cc602f2bf0ad7db5fc7de5af99b91f9bcc81349a1fee53d49d3e78ab5)))))))))

(ppx_fuelproof (
  (provides ((ppx_fuelproof v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_fuelproof/archive/9ac9fc1fd672bc667b4b46ca8a3a6eb52b31f4da.tar.gz))
        (hashes (
          sha256=77d590a56f606db045a9435ddc1bf1f3ded353e8fa80d0b631a01b2517a7d1ca)))))))))

(ppx_globalize (
  (provides ((ppx_globalize v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_globalize/archive/9692556674ed75c8a0c40e654fa768aea2d45559.tar.gz))
        (hashes (
          sha256=878da65f33fa138e2d0b826bb29aa664afcf10c0252341dd58c9f052b1c182df)))))))))

(ppx_hardcaml (
  (provides ((ppx_hardcaml v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_hardcaml/archive/812678bf1669ced6623f90caabfcafb7892abb63.tar.gz))
        (hashes (
          sha256=9b26b3a79da65e64f6d2e984f8f5d770deaab237b1e7c09f6a240b0e48689062)))))))))

(ppx_hash (
  (provides ((ppx_hash v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_hash/archive/62c3e802a5e04c76972d25492c2330762339f552.tar.gz))
        (hashes (
          sha256=a9227f1d109b814f6ed88a489bf2e640a6bb5c76ec317c368067a5394081bd04)))))))))

(ppx_helpers (
  (provides ((ppx_helpers v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_helpers/archive/bc62e9b5802fa4b6192f9c64cd880f1159ddac86.tar.gz))
        (hashes (
          sha256=2e333cf9c54632526a0caf4deb9dc07d2ef867b1aa1c26cc62dfeaa0a33012fa)))))))))

(ppx_here (
  (provides ((ppx_here v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_here/archive/57f88923e5d121f37e66cb5e330074376f4e07ff.tar.gz))
        (hashes (
          sha256=5dd1df6d74c672d723ff4ea6bcbdb769d3a1201865a42fb93e2717b6ebeb3c4e)))))))))

(ppx_html (
  (provides ((ppx_html v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_html/archive/5861584cce6e57ed241f1b4e532d8ab3615bec37.tar.gz))
        (hashes (
          sha256=ee92eae725976159cb740ba7eaf8d4df48f09748d5dd3f9dd8562d3f52c1652e)))))))))

(ppx_ignore_instrumentation (
  (provides ((ppx_ignore_instrumentation v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_ignore_instrumentation/archive/88234bd0d831c2d3b1a6d71ed45e809a268166ec.tar.gz))
        (hashes (
          sha256=2b8a5189c5256b317f6324a1cb68e08045189b88a0394b68d0690c42ffb94f40)))))))))

(ppx_inline_functor (
  (provides ((ppx_inline_functor v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_inline_functor/archive/ea49e11c8f087c24df00c8f545552b79f4bd357d.tar.gz))
        (hashes (
          sha256=e47c6c7e285a04adee5342949a51b2e8386432bfe1a328448fab0fb28795480e)))))))))

(ppx_inline_test (
  (provides ((ppx_inline_test v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_inline_test/archive/b808775f5e02419bc3e00e8156d63b6b1fad1fd1.tar.gz))
        (hashes (
          sha256=adfac51ac1807418e00dbeee77c6d4f7d5e6155071461214220b0ee41f24e3b6)))))))))

(ppx_int63_literal (
  (provides ((ppx_int63_literal v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_int63_literal/archive/86e7042ca70f409854e63d82f020f921ba083307.tar.gz))
        (hashes (
          sha256=560b08d442ae6b32a30859481da6c73fc6f6ad9b88a71ab9dd30d7bb0440ae3d)))))))))

(ppx_jane (
  (provides ((ppx_jane v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_jane/archive/243588799748b6db6ae374bbfb9b4c3668834392.tar.gz))
        (hashes (
          sha256=4dc3830b468c832f4e8b16ddcfc876263ae1f57986a7df4f3e2b52e32f6f54db)))))))))

(ppx_js_style (
  (provides ((ppx_js_style v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_js_style/archive/79fa67f547d82da22d09c3915ceef02e809464fb.tar.gz))
        (hashes (
          sha256=a0a06400bf328006a4fbb7e6edf86acd60d100eb622ed56307202a2cecfc8bcb)))))))))

(ppx_jsonaf_conv (
  (provides ((ppx_jsonaf_conv v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_jsonaf_conv/archive/35d70d33ff85d954674bc890e4025716988edcae.tar.gz))
        (hashes (
          sha256=66cf0f7cb11e77ea7962e4e4d52d758898bb8bcedeab50c37470426f124e413d)))))))))

(ppx_let (
  (provides ((ppx_let v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_let/archive/302c221fb94c26b5bc9a5d20446b00c4fedcd4dc.tar.gz))
        (hashes (
          sha256=7feb1cb56608028190f6421bc3adf8a219df9b6bb6a42c92c7b9a368ec141cf2)))))))))

(ppx_let_mutable (
  (provides ((ppx_let_mutable v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_let_mutable/archive/e0876fed965040e46bf8e7439b4201e4696e7e5f.tar.gz))
        (hashes (
          sha256=ba631e9565cd4ee7f1755a2b8e22079af22bb790239096b4d5ad6743c7b1ed9f)))))))))

(ppx_loc (
  (provides ((ppx_loc v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_loc/archive/34aaadfa3a3335023bff56dd76734d16c4473331.tar.gz))
        (hashes (
          sha256=264e5d9c76934517f4ef034a4174978285c6ce3ac041f0888870c9a53e8b520e)))))))))

(ppx_log (
  (provides ((ppx_log v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_log/archive/053ebed45b783164866bee74404c65d5e00789c1.tar.gz))
        (hashes (
          sha256=b4322f282f056f75ea5c3d2f6b58759f984105d7760d76af1a06f7a4383977dc)))))))))

(ppx_module_timer (
  (provides ((ppx_module_timer v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_module_timer/archive/028b89e214af369a255c049241df5d27b3b17043.tar.gz))
        (hashes (
          sha256=ed1a68264f95d824a527555fa8e8e22c9ab8fd984d9d3d3d53a5172bb3716089)))))))))

(ppx_optcomp (
  (provides ((ppx_optcomp v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_optcomp/archive/7c77bcef4643bed36e2c2e63c176ea39bd2cbef0.tar.gz))
        (hashes (
          sha256=1bcaaf1483264f8f11ed86dfafa92dfcd330230932a8792ef51d7c544cda7379)))))))))

(ppx_optional (
  (provides ((ppx_optional v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_optional/archive/49b132a7ac2124fcdc8d4dafad66c0f18d64687d.tar.gz))
        (hashes (
          sha256=c1ab5a8a64fdc444742e6123fb1610937c36fb1117d91c7862eb49a30412c984)))))))))

(ppx_ox (
  (provides ((ppx_ox v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_ox/archive/53155d9b27773ce6869682668b1ad6d17965643b.tar.gz))
        (hashes (
          sha256=66b5d2b3447a6bb001639c51377cbcb3f2483ccd8bd829b26565dd8d2d8adbd3)))))))))

(ppx_pattern_bind (
  (provides ((ppx_pattern_bind v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_pattern_bind/archive/5e63ee57507d6772f0e4f3bdbe74a65d13972ca5.tar.gz))
        (hashes (
          sha256=67f0f15e1e1e020b240a4d80c9328ad77e93db88339d05104c0f2ee9fbcb1dfa)))))))))

(ppx_pipebang (
  (provides ((ppx_pipebang v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_pipebang/archive/fcf514045a60f6e005cf1a42134d17cb210d06d5.tar.gz))
        (hashes (
          sha256=2e1be81fcc31f5985fdab2834962f9360565e9005ddfef6f0d3c41445ef969a9)))))))))

(ppx_portable (
  (provides ((ppx_portable v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_portable/archive/25e2f5fa92c03dc415745a29c3ae68e5128921ad.tar.gz))
        (hashes (
          sha256=a52447a9f9ab8b9a8960554648771cff918c61b478687fd36e38413773d9e88b)))))))))

(ppx_quick_test (
  (provides ((ppx_quick_test v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_quick_test/archive/f351cc106a12f10097a1e41535eab127d28bc1f0.tar.gz))
        (hashes (
          sha256=bfaaebe4bec64633bd2f978072e9b6066267f34bb2d39d2e279e7313adf43acf)))))))))

(ppx_rope (
  (provides ((ppx_rope v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_rope/archive/3f630d660ba71843b24c88495292c9b6ab3f62b8.tar.gz))
        (hashes (
          sha256=0222f652ae1e94c3e0f0416288d28798d320c8a2120788c62cbb2e6ca8d5c137)))))))))

(ppx_sexp_conv (
  (provides ((ppx_sexp_conv v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_sexp_conv/archive/a8cbd5d920a15c8a3a7c848b2e869539f3f26bac.tar.gz))
        (hashes (
          sha256=e5f1462fd67a572496cedefb17afd07a57d264481ddaee3954957bc266f87dbb)))))))))

(ppx_sexp_digest (
  (provides ((ppx_sexp_digest v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_sexp_digest/archive/22d7dd2d0a48ea4b343f7a885e723408bb15f7e0.tar.gz))
        (hashes (
          sha256=6839ae0705968a32567633a63269513d5925b8514667106e82bf02390c77ab7f)))))))))

(ppx_sexp_message (
  (provides ((ppx_sexp_message v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_sexp_message/archive/118ba21aa09b22d0444da809e539e02b05b6c394.tar.gz))
        (hashes (
          sha256=ee2c1b5b79a8e1f2f09b2cadb76a7d802e5190b72322dcc62ba0c758ee4d07a0)))))))))

(ppx_sexp_value (
  (provides ((ppx_sexp_value v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_sexp_value/archive/8cb1388f46a81fa0b769659867c0bb982a06e080.tar.gz))
        (hashes (
          sha256=c45a519856ef280525e78c8d795065014fb618243eb7803609c06361365895b2)))))))))

(ppx_shorthand (
  (provides ((ppx_shorthand v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_shorthand/archive/83022f03cedfe89e1555666653e82dd7a22e81e1.tar.gz))
        (hashes (
          sha256=049af660bab0d85d56c884696e5a079916505af1fe40bea188c85cd2adb07d3d)))))))))

(ppx_simple_xml_conv (
  (provides ((ppx_simple_xml_conv v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_simple_xml_conv/archive/0ebe9baf23800ac4c14f98fe1472ca831567ec02.tar.gz))
        (hashes (
          sha256=3f5e74a3ba49b6d19c626f4b0fe6010dd89463297bf60d0aac9ef3b711a290b1)))))))))

(ppx_size (
  (provides ((ppx_size v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_size/archive/fdbdbe8d0b059597566c87e62431c7af1f4cef7b.tar.gz))
        (hashes (
          sha256=d19b8d6a8629d97287e9fe64ac83934c6e457506155fa6d8ac7eb848ee7a24e3)))))))))

(ppx_sorted (
  (provides ((ppx_sorted v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_sorted/archive/dbcd20d69d471cd1f82a06e07c4e9535e4760fd1.tar.gz))
        (hashes (
          sha256=6c6401722a774ba9b033802cde8e6163f3cd460e6bbd1e90a94b601178c03010)))))))))

(ppx_stable (
  (provides ((ppx_stable v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_stable/archive/8ca660fe6302f252a49a9e750b899260e3529a99.tar.gz))
        (hashes (
          sha256=25f2672e2eccb97d625b309f05e0c015ebe8afcc3369d943b4b66b3783b8d67d)))))))))

(ppx_stable_witness (
  (provides ((ppx_stable_witness v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_stable_witness/archive/092d09b894726bd29f9a2992c341681f8a3ed0b4.tar.gz))
        (hashes (
          sha256=3ec06929cc8e554c1d9b5a98ed08a0a2d00276b3c2ac9dc655fb298b72838cc1)))))))))

(ppx_string (
  (provides ((ppx_string v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_string/archive/61a576f19c9c677775f7cfb6646693e216d9ab45.tar.gz))
        (hashes (
          sha256=3d59b8d411db95266dab91ea2638216f5bed37ba56711c3fabc6285842724838)))))))))

(ppx_string_conv (
  (provides ((ppx_string_conv v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_string_conv/archive/a07cd4a762097d8bcf85b1602a8774960e78f748.tar.gz))
        (hashes (
          sha256=c845be5ad71abf0bfa054ee91967a562029442247c144bcf8f627f35efe7f25a)))))))))

(ppx_string_dedent (
  (provides ((ppx_string_dedent v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_string_dedent/archive/bf63119943145681dac56b0b5c4b354d7608654f.tar.gz))
        (hashes (
          sha256=be5272ce59f2118a0b88685fd644cf8936a645ba5c8f2a149f3227120928e5c8)))))))))

(ppx_template (
  (provides ((ppx_template v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_template/archive/bf2e63d942c862366d3d51df569f2d94f875572b.tar.gz))
        (hashes (
          sha256=8222ec96b5074d58a3a10d2da6b6f3a7f3aa3106a4b9a3da886f821c137c0c93)))))))))

(ppx_tested (
  (provides ((ppx_tested v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_tested/archive/a6668def9544bd08676ad159ef59e2f2ad6b7524.tar.gz))
        (hashes (
          sha256=07c94ace2e57e9bcdb65ad1011bc79361043d70fe8ff64abcd65d04d347e5b4f)))))))))

(ppx_trace_types (
  (provides ((ppx_trace_types v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_trace_types/archive/646d85b4091c82c19816718fb11cc3788962ae55.tar.gz))
        (hashes (
          sha256=40ab882b51bb9c36729f2ca41b97a06046cd85f415ab0437d874678ae61dac93)))))))))

(ppx_tydi (
  (provides ((ppx_tydi v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_tydi/archive/8c13d01a9dc50b28281caeb39d9a7cbfaaa63045.tar.gz))
        (hashes (
          sha256=d72546fb8ceb44cbaee8c10c14e74e77f682e0654f4666d1505a851e204481a9)))))))))

(ppx_typed_fields (
  (provides ((ppx_typed_fields v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_typed_fields/archive/cfe235a77910934c4d48ae22cca2bc593debf498.tar.gz))
        (hashes (
          sha256=5684f53b50395e13aa022886653ef92e5cd36a23e55f2ec8629768b823d57b82)))))))))

(ppx_typerep_conv (
  (provides ((ppx_typerep_conv v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_typerep_conv/archive/405e7e4ea4f5100b41bdd16a4d6732a79a7925fc.tar.gz))
        (hashes (
          sha256=d353a0235595e8afa94d688eea65bd7af2c4dfcb25f87f20b0415bb56bc5c89f)))))))))

(ppx_var_name (
  (provides ((ppx_var_name v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_var_name/archive/7d2a56282451e03f5b297411e22e96fb348a3b11.tar.gz))
        (hashes (
          sha256=14d289bceb79d5e30c8065d703ea3bae07400013b9e65a47525901c3fad150f0)))))))))

(ppx_variants_conv (
  (provides ((ppx_variants_conv v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_variants_conv/archive/d999f95aa8de85ba2c3eeb2362d1c4a7a6e8582d.tar.gz))
        (hashes (
          sha256=cfd2e20024c110640dd9967051d55f7f2084fa9eb30373ccc99cfe9dc8ba0940)))))))))

(ppx_with (
  (provides ((ppx_with v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_with/archive/8238a294f7eee7558bc2c8e9bf1ea53e0bbd8d0b.tar.gz))
        (hashes (
          sha256=ed08eed332cdf1279a09e7239d025a542f9b03a1263f52a9490af9b342436b31)))))))))

(ppx_xml_conv (
  (provides ((ppx_xml_conv v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_xml_conv/archive/34f8f11f40ff478e984b3ac88bd2ba4655d38c32.tar.gz))
        (hashes (
          sha256=1e57adf724469643b50e004dbaf203d0f97415c02335c3dc6f10a6ba7cfdc9cc)))))))))

(ppx_yojson_conv (
  (provides ((ppx_yojson_conv v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_yojson_conv/archive/208ce12b073220d1922d152ba2a9e92a2cfc2bd6.tar.gz))
        (hashes (
          sha256=e996b27127720e8f9666cf7082ce24269c51815d3d91d5961e305f283196f2b5)))))))))

(ppx_yojson_conv_lib (
  (provides ((ppx_yojson_conv_lib v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppx_yojson_conv_lib/archive/493400a13fb35987b141274dfc379b458214b529.tar.gz))
        (hashes (
          sha256=4e424619fd39f476e042321f077bf017745b85b106fa3ae21e97e6459c095190)))))))))

(ppxlib (
  (provides ((ppxlib 0.39.0+ox)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocaml-ppx/ppxlib/archive/1f788de67fd04d7e608376ac26ee57deeeb93fdd.tar.gz))
        (hashes (
          sha256=54afd640f863c2f39a6c844f6ceff63c8796e865da7db6d49c60019516fc00d4)))))))
  (extra (
    (dune.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/dune.patch))
      (hashes (
        sha256=77ecb43999937c4a9e91f33e5ec99a10b4c10c1c2b32434ef1d4bb0606c88e91))))
    (location_check.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/location_check.ml.patch))
      (hashes (
        sha256=29aa6beee5428730b9ca84f4d8d45d81d26bbbd7ff6225e2b00e6aa5224ba385))))
    (ppxlib+ast+ast.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+ast+ast.ml.patch))
      (hashes (
        sha256=be5a0df0f1778cb938d88ee4e9ea34983e4e4fd9d8ebf4863fc872fde9e68cc9))))
    (ppxlib+ast+ast_helper_lite.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+ast+ast_helper_lite.ml.patch))
      (hashes (
        sha256=98cb08a44fe06000d76b2e7ca807ef61485a9794538d8ee34325ed896cfe779c))))
    (ppxlib+ast+ast_helper_lite.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+ast+ast_helper_lite.mli.patch))
      (hashes (
        sha256=8989fcc1e5de094b4f3b2e43ea615c61db6a6427e68ca94f2ef71b89c7f7f761))))
    (ppxlib+ast+location_error.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+ast+location_error.ml.patch))
      (hashes (
        sha256=f580a62b67eb8b7640c9da92c2bd092d3b4399b791956958fc9106886a102f43))))
    (ppxlib+ast+location_error.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+ast+location_error.mli.patch))
      (hashes (
        sha256=1f8146d575a3c0e95170b309b90c78c05f56cd8b4547ce536ed3ed91d9ddd8c5))))
    (ppxlib+ast+supported_version+supported_version.ml.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+ast+supported_version+supported_version.ml.patch))
      (hashes (
        sha256=a7762cf03e1aeb12d3916da21e08874737a0324e7e3ebd4d13431e04641dec7d))))
    (ppxlib+ast+versions.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+ast+versions.ml.patch))
      (hashes (
        sha256=b0860295416b010107a99dbd14f094376c6b44109747f3436935ad861aeda19d))))
    (ppxlib+ast+versions.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+ast+versions.mli.patch))
      (hashes (
        sha256=3ea1dd81309fa433ef498a9e756f6a6f815cc3a919bfbe177ceb1e085ffdb055))))
    (ppxlib+astlib+ast_414.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+ast_414.ml.patch))
      (hashes (
        sha256=5e3fd6aedc4ed4e61984a161fde1ef2f9673450fff62b79b72eb00ab4bc6caa8))))
    (ppxlib+astlib+ast_500.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+ast_500.ml.patch))
      (hashes (
        sha256=6ffe4cfc1bf183a5414650dc175bbb5670a4a58c0a12571382d5f11665f8f3b1))))
    (ppxlib+astlib+ast_999.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+ast_999.ml.patch))
      (hashes (
        sha256=e289b02500d14dc609e06b155c9cfdb3d2c1d89d217a55b0ba2dc380bd37bece))))
    (ppxlib+astlib+ast_metadata.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+ast_metadata.mli.patch))
      (hashes (
        sha256=f57b43dba6f1abba33cf8c302e12448f4c7262d9831bcfe5545f83f201d90549))))
    (ppxlib+astlib+astlib.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+astlib.ml.patch))
      (hashes (
        sha256=b9f83028306b261539df789ce0149717954ac3440737c3baa6e9ce0bc0234a01))))
    (ppxlib+astlib+cinaps+astlib_cinaps_helpers.ml.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+cinaps+astlib_cinaps_helpers.ml.patch))
      (hashes (
        sha256=8a45c26531773e7bbc0ca0a195ac0ad7fc7b559fe97110f3adde66181e6f7781))))
    (ppxlib+astlib+config+gen.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+config+gen.ml.patch))
      (hashes (
        sha256=63e1849d90ca2a6c391a401b0e87ce853dbfc44488ba3b8d449af7a81b5ddbad))))
    (ppxlib+astlib+keyword.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+keyword.ml.patch))
      (hashes (
        sha256=df232e9d8b11d07dca14a6ab8d6e55909e1cf63b699f441d7fc3f5258a1b8188))))
    (ppxlib+astlib+keyword.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+keyword.mli.patch))
      (hashes (
        sha256=f04a03713ce1d0d8f79fb95d586904d629875eba663a374502a2e9e86e941055))))
    (ppxlib+astlib+location.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+location.ml.patch))
      (hashes (
        sha256=70fa944885e1115bc1aef73b57d1bb0cdf9570928bc064a318e7e921fec214b7))))
    (ppxlib+astlib+longident.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+longident.ml.patch))
      (hashes (
        sha256=c6445c0bcf6dc65e0e74bbf2e630b2f0bcf427f40eef42849a8bf26e9044fc21))))
    (ppxlib+astlib+longident.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+longident.mli.patch))
      (hashes (
        sha256=ef21a87e1b40827d57db266427cf7dc7a94bc3b17f80d3013f881b06cf82953a))))
    (ppxlib+astlib+longident_504.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+longident_504.ml.patch))
      (hashes (
        sha256=eb32c5f1edf33ea37cc3618aeb57b776b1edc1e3f872ba0c9131440e02e8b255))))
    (ppxlib+astlib+longident_504.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+longident_504.mli.patch))
      (hashes (
        sha256=a1d652b4bab2f1172324dfdee25a6fbdd79a702a58cb24da31fe3c47f39fde6d))))
    (ppxlib+astlib+migrate_500_999.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+migrate_500_999.ml.patch))
      (hashes (
        sha256=dad18f01661d5723231867c300df47e084aef60704677d0956524a7a9fad8aef))))
    (ppxlib+astlib+migrate_999_500.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+migrate_999_500.ml.patch))
      (hashes (
        sha256=49ea5b3b7a49191d915f28666f3bcc9e865218e82889d63733145b415f8270df))))
    (ppxlib+astlib+parse.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+parse.mli.patch))
      (hashes (
        sha256=48120552f6d9ac715f5c953d1182fb0d4f5aa294467b23e4f50ca4eeede9993a))))
    (ppxlib+astlib+pprintast.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+pprintast.ml.patch))
      (hashes (
        sha256=3c70c302711a0e05843a720df746d3d3aa8c06b63b89079e07834a8ee716d56f))))
    (ppxlib+astlib+pprintast.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+pprintast.mli.patch))
      (hashes (
        sha256=fa622981e0270f8233b4edaf7e6dde917d74664e53bf4d4b9aeff4c07a09e609))))
    (ppxlib+astlib+stdlib0.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+astlib+stdlib0.ml.patch))
      (hashes (
        sha256=b96db1df2b603c7c715529261993fdaa82e99972b014f63d8274b8bc1ff6ed80))))
    (ppxlib+doc+writing-ppxs.mld.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+doc+writing-ppxs.mld.patch))
      (hashes (
        sha256=ce1d3c2e9ede3a6dc24b4a1bf23a5758af651bf62f7f4ee856a9b6c36047c0ab))))
    (ppxlib+metaquot+ppxlib_metaquot.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+metaquot+ppxlib_metaquot.ml.patch))
      (hashes (
        sha256=ebb40136ba5da05445d2eac00270385920a2311224a42f487a0beb00b44ebdb0))))
    (ppxlib+runner_as_ppx+ppxlib_runner_as_ppx.ml.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+runner_as_ppx+ppxlib_runner_as_ppx.ml.patch))
      (hashes (
        sha256=2d3c5106d177079785e1a81fddc4a7d2aee0a00c576976aab6e45ff82d619931))))
    (ppxlib+src+ast_builder.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+ast_builder.ml.patch))
      (hashes (
        sha256=fbe97f75c28a9d427ea43deab8150a3e406e16fb3ef856a6fb5c9c01897de8de))))
    (ppxlib+src+ast_builder.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+ast_builder.mli.patch))
      (hashes (
        sha256=d4ab62334464d319b9f7e9e02bf4c789abb92582871e7fbfc2743c88edc5adb1))))
    (ppxlib+src+ast_builder_intf.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+ast_builder_intf.ml.patch))
      (hashes (
        sha256=1219a52e321b6261987957e69b9fa042ab9cbd515b80be501d6d31ac94fd3dfa))))
    (ppxlib+src+ast_pattern.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+ast_pattern.ml.patch))
      (hashes (
        sha256=dd3f87de76cf318f5b518b309ec0f4f22c1f7b91566504abc21609d3a69c3485))))
    (ppxlib+src+ast_pattern.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+ast_pattern.mli.patch))
      (hashes (
        sha256=1992443203c270151b6eee38a755010ef506dcc4f6c7ba2fac72065bcf4fc9cb))))
    (ppxlib+src+ast_traverse.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+ast_traverse.ml.patch))
      (hashes (
        sha256=81108554f6b21b9e2f5fa180f26291fd806a7ba9e640c03986d9070a7f736f88))))
    (ppxlib+src+attribute.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+attribute.ml.patch))
      (hashes (
        sha256=1a4da7fa5f8bc5537615d25cfd010097c04744852bece34c1a419b05ffec0fa1))))
    (ppxlib+src+attribute.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+attribute.mli.patch))
      (hashes (
        sha256=c7a7ccfb09b33a474b663becde168cf741e75d6564235490e8ce6a84a01b66a7))))
    (ppxlib+src+cinaps+ppxlib_cinaps_helpers.ml.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+cinaps+ppxlib_cinaps_helpers.ml.patch))
      (hashes (
        sha256=3d8434915c02f4e84e566cc08a3db42e1e6a861993bbed05c14a49bb98edf856))))
    (ppxlib+src+code_matcher.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+code_matcher.ml.patch))
      (hashes (
        sha256=36a6bdb2640161932ec8588ed5bc9d22c025c54e2da7bc7fa8688e57d94c607f))))
    (ppxlib+src+code_matcher.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+code_matcher.mli.patch))
      (hashes (
        sha256=0014b9354e5a24c24d382db6afcae70c70a852768c82f10f6ca4cb5ca05a1249))))
    (ppxlib+src+common.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+common.ml.patch))
      (hashes (
        sha256=54f2c049ebb89aca3962ad0cf5151679a61494bd2569c63a26965f59c6217c2d))))
    (ppxlib+src+common.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+common.mli.patch))
      (hashes (
        sha256=69769c220fc43d0b00d7033c6d1eb390df47538dac604aba15f6f51a1a504064))))
    (ppxlib+src+context_free.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+context_free.ml.patch))
      (hashes (
        sha256=7126310fa7e3cec4b4d16f86e79696b760161350d5593dbc36766a63de70ee71))))
    (ppxlib+src+context_free.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+context_free.mli.patch))
      (hashes (
        sha256=c41b9d84f8540a02d0e3743a1ec8cf686e4de09e052e2cfd6aae4b5c03e457ca))))
    (ppxlib+src+deriving.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+deriving.ml.patch))
      (hashes (
        sha256=37cbe0b81bbc045f411a95d8c05133075e0b748ca2d382c8f70439fda4bc2b40))))
    (ppxlib+src+deriving.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+deriving.mli.patch))
      (hashes (
        sha256=9092776cae8d31e1670061b18751383167477004d8e5f43ca9d09e4976ef52b3))))
    (ppxlib+src+driver.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+driver.ml.patch))
      (hashes (
        sha256=c5a6b9c5e4db4ba802f9a420683558f8cc5a70a2dad6a8faf6365c4d8dde8d57))))
    (ppxlib+src+driver.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+driver.mli.patch))
      (hashes (
        sha256=a4133aec7762551037c3829bbb0b421cb442614ed81b8904575b57a9e37439b3))))
    (ppxlib+src+extension.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+extension.ml.patch))
      (hashes (
        sha256=6cc2cef37dda53b5ff5b7b7dd714d4a6604b4048db3aea82413e5ce51fe3bcfc))))
    (ppxlib+src+gen+gen_ast_builder.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+gen+gen_ast_builder.ml.patch))
      (hashes (
        sha256=ac68b651aa66061c202c076e4e009b14fd580748ceebced4b1096b1e9fa3ebb4))))
    (ppxlib+src+gen+gen_ast_pattern.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+gen+gen_ast_pattern.ml.patch))
      (hashes (
        sha256=b9b763a2f04c239231748c895b84e5f6ae6af4fae6727b041a5282bbcdd38317))))
    (ppxlib+src+gen+import.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+gen+import.ml.patch))
      (hashes (
        sha256=b2575d43085af97ed5ec9f4a2dfc25727ee99143552a1ea8bb7a178118e92b61))))
    (ppxlib+src+ignore_unused_warning.ml.patch
     ((urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+ignore_unused_warning.ml.patch))
      (hashes (
        sha256=292bc60e7e628d839e5dcaaee1dbcfe60b65e51de6b7f588005d8ab4c65c1af6))))
    (ppxlib+src+location.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+location.ml.patch))
      (hashes (
        sha256=2773f5b33af2bb7537ad45567fd85df72a5b1090d6fc678bc9cd974de2fbb168))))
    (ppxlib+src+location.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+location.mli.patch))
      (hashes (
        sha256=c437419eb0cd3b2227c84b5860034fc8fb3fa2a5c82ef4f4a524af02ed079aee))))
    (ppxlib+src+longident.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+longident.ml.patch))
      (hashes (
        sha256=964ae120abdea8a2c48b79f0919b01afc3dab4f545d4ffd9a19e380a911e2779))))
    (ppxlib+src+longident.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+longident.mli.patch))
      (hashes (
        sha256=456029ca0b7338b3a7af76ac2788a44c346e5d7ec5885789e8c9f3459c823876))))
    (ppxlib+src+name.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+name.ml.patch))
      (hashes (
        sha256=712ac6c6d3017c585ccafe3cb1ed375321511c98a987ad798353122c21a5c769))))
    (ppxlib+src+ppxlib.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+ppxlib.ml.patch))
      (hashes (
        sha256=d598e4d2359ec08da08644ae866fff9ab67119b7bfc400232609107231b89a5d))))
    (ppxlib+src+utils.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+src+utils.mli.patch))
      (hashes (
        sha256=f1aefb00cc5b06d6564920d80c3dfcda5c7211823f21c7d8bf8feb7efc3dd97d))))
    (ppxlib+stdppx+stdppx.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+stdppx+stdppx.ml.patch))
      (hashes (
        sha256=a0c7a1dfdd49968dadf08353eee30092965129a9f098107d5f0ebd117693e64d))))
    (ppxlib+traverse+ppxlib_traverse.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/ppxlib+traverse+ppxlib_traverse.ml.patch))
      (hashes (
        sha256=51b412cfb18e773d24110c191b234683d2573d34dcb4e6de9e31fea41f9925ff))))
    (utils.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/ppxlib/ppxlib.0.39.0+ox/files/utils.ml.patch))
      (hashes (
        sha256=098c41f07f318c838dacafc753dbba6697c6e365305e8344d77a46f6a7df7853))))))
  (patches (
    dune.patch
    location_check.ml.patch
    ppxlib+ast+ast.ml.patch
    ppxlib+ast+ast_helper_lite.ml.patch
    ppxlib+ast+ast_helper_lite.mli.patch
    ppxlib+ast+location_error.ml.patch
    ppxlib+ast+location_error.mli.patch
    ppxlib+ast+supported_version+supported_version.ml.patch
    ppxlib+ast+versions.ml.patch
    ppxlib+ast+versions.mli.patch
    ppxlib+astlib+ast_414.ml.patch
    ppxlib+astlib+ast_500.ml.patch
    ppxlib+astlib+ast_999.ml.patch
    ppxlib+astlib+ast_metadata.mli.patch
    ppxlib+astlib+astlib.ml.patch
    ppxlib+astlib+cinaps+astlib_cinaps_helpers.ml.patch
    ppxlib+astlib+config+gen.ml.patch
    ppxlib+astlib+keyword.ml.patch
    ppxlib+astlib+keyword.mli.patch
    ppxlib+astlib+location.ml.patch
    ppxlib+astlib+longident.ml.patch
    ppxlib+astlib+longident.mli.patch
    ppxlib+astlib+longident_504.ml.patch
    ppxlib+astlib+longident_504.mli.patch
    ppxlib+astlib+migrate_500_999.ml.patch
    ppxlib+astlib+migrate_999_500.ml.patch
    ppxlib+astlib+parse.mli.patch
    ppxlib+astlib+pprintast.ml.patch
    ppxlib+astlib+pprintast.mli.patch
    ppxlib+astlib+stdlib0.ml.patch
    ppxlib+doc+writing-ppxs.mld.patch
    ppxlib+metaquot+ppxlib_metaquot.ml.patch
    ppxlib+runner_as_ppx+ppxlib_runner_as_ppx.ml.patch
    ppxlib+src+ast_builder.ml.patch
    ppxlib+src+ast_builder.mli.patch
    ppxlib+src+ast_builder_intf.ml.patch
    ppxlib+src+ast_pattern.ml.patch
    ppxlib+src+ast_pattern.mli.patch
    ppxlib+src+ast_traverse.ml.patch
    ppxlib+src+attribute.ml.patch
    ppxlib+src+attribute.mli.patch
    ppxlib+src+cinaps+ppxlib_cinaps_helpers.ml.patch
    ppxlib+src+code_matcher.ml.patch
    ppxlib+src+code_matcher.mli.patch
    ppxlib+src+common.ml.patch
    ppxlib+src+common.mli.patch
    ppxlib+src+context_free.ml.patch
    ppxlib+src+context_free.mli.patch
    ppxlib+src+deriving.ml.patch
    ppxlib+src+deriving.mli.patch
    ppxlib+src+driver.ml.patch
    ppxlib+src+driver.mli.patch
    ppxlib+src+extension.ml.patch
    ppxlib+src+gen+gen_ast_builder.ml.patch
    ppxlib+src+gen+gen_ast_pattern.ml.patch
    ppxlib+src+gen+import.ml.patch
    ppxlib+src+ignore_unused_warning.ml.patch
    ppxlib+src+location.ml.patch
    ppxlib+src+location.mli.patch
    ppxlib+src+longident.ml.patch
    ppxlib+src+longident.mli.patch
    ppxlib+src+name.ml.patch
    ppxlib+src+ppxlib.ml.patch
    ppxlib+src+utils.mli.patch
    ppxlib+stdppx+stdppx.ml.patch
    ppxlib+traverse+ppxlib_traverse.ml.patch
    utils.ml.patch))))

(ppxlib_jane (
  (provides ((ppxlib_jane v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/ppxlib_jane/archive/12f773e1ea623403e4ec280c76954f86d89b95ae.tar.gz))
        (hashes (
          sha256=43681e792023310709467f51417a3a6044204866a3934d0dc9fa668702865e7e)))))))))

(procfs (
  (provides ((procfs v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/procfs/archive/c15c558dda72d177d6f7ea21e8733e92ca3136bc.tar.gz))
        (hashes (
          sha256=069dd6f998e12ba07b0cccdc15290d920aac3f961eae8f028b335d5738711a38)))))))))

(proctopus (
  (provides ((proctopus v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/proctopus/archive/aadf13363e2a4bce45b2f13133763de361d4dd80.tar.gz))
        (hashes (
          sha256=cebf60ad750b92ada29b1276ac4972a7c7b364a0c5a19cef3598b584f6e915e4)))))))))

(profunctor (
  (provides ((profunctor v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/profunctor/archive/14d3cddb10a2be247b6052e51fb520abfbb1d793.tar.gz))
        (hashes (
          sha256=ff2cb9964538cff0d6d2fb2fe481df472291e7fb2f0fb1700f5c5946d692bd57)))))))))

(protocol_version_header (
  (provides ((protocol_version_header v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/protocol_version_header/archive/77507594b1cd434d96fca43fdf5c2a09fe0a43ff.tar.gz))
        (hashes (
          sha256=9de8fa706c5066f424963b451000931e4d3f2644f8a19b5ba25a476fab6b80dc)))))))))

(re2 (
  (provides ((re2 v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/re2/archive/6b63e9063d6944c46794b5d3489f46ce555279a0.tar.gz))
        (hashes (
          sha256=5ad323a93787fbfd63e5c8817453189236f8436db163ab8fa63c08b0a4646c50)))))))))

(re_parser (
  (provides ((re_parser v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/re_parser/archive/fc1770e7caed9cbf11bb6d75d20ef4c230621c2d.tar.gz))
        (hashes (
          sha256=59ee6be2d2edde5ea6617af0ef58858eaac2714e802d04c8e6196e9c668925b0)))))))))

(react (
  (provides ((react 1.2.2)))
  (source ((
    base (
      Http (
        (urls (https://erratique.ch/software/react/releases/react-1.2.2.tbz))
        (hashes (
          sha512=18cdd544d484222ba02db6bd9351571516532e7a1c107b59bbe39193837298f5c745eab6754f8bc6ff125b387be7018c6d6e6ac99f91925a5e4f53af688522b1)))))))))

(record_builder (
  (provides ((record_builder v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/record_builder/archive/f8d90d8cd1a59b010bb3317ae9b915295ae2928b.tar.gz))
        (hashes (
          sha256=85ef8978d39b84f932b80ed9bf83e7dc9e4b19b8fd560c117d390b75c0fcb6df)))))))))

(redis-async (
  (provides ((redis-async v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/redis-async/archive/97f9a58174242b808650e9e228464980f6d49cce.tar.gz))
        (hashes (
          sha256=3f81116b02f7cfdf736f261487b9c2034792cde1ab115f3b3e9259f2a65a8dbc)))))))))

(regex_parser_intf (
  (provides ((regex_parser_intf v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/regex_parser_intf/archive/8ca70692301a60ac5b928ebaec36a9dc97a57c73.tar.gz))
        (hashes (
          sha256=073d1ca294bc3aecd84440cd3e781e49ea5a05ba6f11b8652e65ad9d0a06e820)))))))))

(resource_cache (
  (provides ((resource_cache v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/resource_cache/archive/bd9018266823bb4f2f57322fcaeaaad4f89de5bf.tar.gz))
        (hashes (
          sha256=d6b432e0784af35789ce688f8df56b7778514da4cc9e3063713495338ab7aadd)))))))))

(result (
  (provides ((result 1.5)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/result/releases/download/1.5/result-1.5.tbz))
        (hashes (
          sha256=7c3a5e238558f4c1a4f5acca816bc705a0e12f68dc0005c61ddbf2e6cab8ee32
          md5=1b82dec78849680b49ae9a8a365b831b)))))))))

(roundtrippable_command_param (
  (provides ((roundtrippable_command_param v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/roundtrippable_command_param/archive/ad09d86dfbae570ad61dd86ff274424bd754e881.tar.gz))
        (hashes (
          sha256=a94128d473466ec20174383d32b14f83d9a41d401724ec1a6bda925a5c445aa7)))))))))

(rpc_parallel (
  (provides ((rpc_parallel v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/rpc_parallel/archive/d2b0dd9065619f5c2d89bbcda8b4f4bebc7067a1.tar.gz))
        (hashes (
          sha256=3492f0e1f3603d0aebe7001990b214091f41f5d9e493efef03e64c1d42d2a7fc)))))))))

(sedlex (
  (provides ((sedlex 3.7+ox)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocaml-community/sedlex/archive/refs/tags/v3.7.tar.gz))
        (hashes (
          md5=893790268f68a1bb60dcc139f390a2d3
          sha512=053bceea4944309705e6b8014381711a2c4f7f0ab235cd239e2d2f5a2dbd3efe1b1c2d533631a8545dacf563cdb5b7469fe53982ef79ace270ee8a4a471f1fe2)))))))
  (extra ((
    sedlex+syntax+ppx_sedlex.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/sedlex/sedlex.3.7+ox/files/sedlex+syntax+ppx_sedlex.ml.patch))
      (hashes (
        sha256=08231e9b4a12d7ce662031b104c91f2765be67da114ea26891a656e254a3e075))))))
  (patches (sedlex+syntax+ppx_sedlex.ml.patch))))

(semantic_version (
  (provides ((semantic_version v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/semantic_version/archive/102463a120e1bac6117382c83dbef38391c9f0fd.tar.gz))
        (hashes (
          sha256=7c6f0e81bda3f4332163802ffe114b55016d44fb4af8f965d8130244d51dfd9e)))))))))

(seq (
  (provides ((seq base+dune)))
  (source ((
    base (
      Http (
        (urls (https://github.com/c-cube/seq/archive/0.2.2.tar.gz))
        (hashes (
          md5=9033e02283aa3bde9f97f24e632902e3
          sha512=cab0eb4cb6d9788b7cbd7acbefefc15689d706c97ff7f75dd97faf3c21e466af4d0ff110541a24729db587e7172b1a30a3c2967e17ec2e49cbd923360052c07c)))))))))

(sequencer_table (
  (provides ((sequencer_table v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/sequencer_table/archive/ad8d3b4de98da2bbdfa9455682c9dfc7376a15d0.tar.gz))
        (hashes (
          sha256=f5edb715bfe2d43dab4c42bf6d252cef571f24110db876e95d9bc1b8506252e6)))))))))

(sexp (
  (provides ((sexp v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/sexp/archive/8304429f5bd66df1de9008a4f1c30757273ce4f8.tar.gz))
        (hashes (
          sha256=04ab5a4a9577f9206399442e573efef4ece8fd3aa72500cd3eccccaf1f3b9f9e)))))))))

(sexp_diff (
  (provides ((sexp_diff v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/sexp_diff/archive/86c19bedfc56ccdff9cae9fdb5a1b41591cc57fb.tar.gz))
        (hashes (
          sha256=64943423b4da160b365af79719c3f8e4ace4dc11e5eaa8bb0c6b44b91a136624)))))))))

(sexp_grammar (
  (provides ((sexp_grammar v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/sexp_grammar/archive/180c76c43ebd89e55e6be1dc7bbc80f5b909dee2.tar.gz))
        (hashes (
          sha256=ccf5dca248e7f29bff59e4c2c3e602afa1b464a1080e36f3123f7694a05c66a2)))))))))

(sexp_macro (
  (provides ((sexp_macro v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/sexp_macro/archive/cbfe2fdd9f2ec457d85aaa934d4e1d8861877044.tar.gz))
        (hashes (
          sha256=8278f30a45de83f0f44003fa2bb009b881568d57b6caff625182f6ed0aaae120)))))))))

(sexp_pretty (
  (provides ((sexp_pretty v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/sexp_pretty/archive/16a3fd2877c62428ecf0de031e33a702bf0bb8a7.tar.gz))
        (hashes (
          sha256=e0decf43cb1b3d92fbd8dea140585c8419cce3160c2ea65c44611de951ea5db7)))))))))

(sexp_select (
  (provides ((sexp_select v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/sexp_select/archive/41d050f4a8e148f145dc52e52a164f61516b5afa.tar.gz))
        (hashes (
          sha256=afecb11020195bb2e6c1f541dee25c22b865fc50cca6787b83144ec08d3ee556)))))))))

(sexp_string_quickcheck (
  (provides ((sexp_string_quickcheck v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/sexp_string_quickcheck/archive/4f5fcd51597323f1c181cdc3fb26f91da3af5b03.tar.gz))
        (hashes (
          sha256=d496e180566cd3a6a38d0a30b29e83d0eb6c98fee16bf0b7708c6d914fb99a86)))))))))

(sexp_type (
  (provides ((sexp_type v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/sexp_type/archive/98c8ea4b9a7866bbd05069b020a12f273e96c915.tar.gz))
        (hashes (
          sha256=b0d3a7773555cfaf59482ed8759c8b9a99fb3dac39022989cc076d17fc6b6618)))))))))

(sexplib (
  (provides ((sexplib v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/sexplib/archive/e4dc4231b213fa71ab3034581a992a215a6899a4.tar.gz))
        (hashes (
          sha256=ba1359935821e5aa1d0d9cfd54270804d030bbce61b20137e86732a39fd71c05)))))))))

(sexplib0 (
  (provides ((sexplib0 v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/sexplib0/archive/1881eb81ea2d842ac62a112a3d95abb9201fbce8.tar.gz))
        (hashes (
          sha256=97e166d1a91e777e3e7a27313854126b4422474d7bbce29f66f7b15ba493105e)))))))))

(sexplib0_test (
  (provides ((sexplib0_test v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/sexplib0_test/archive/0ab7d8af7e03909b3a1d6d64629f2399c996a5d5.tar.gz))
        (hashes (
          sha256=f9a08b967bcd0f2901c8c09bd41d828a7c222e766c1c44ba806dec02c34226e1)))))))))

(shell (
  (provides ((shell v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/shell/archive/35c9a5b605e02288f138b324ea56bf35cb5223d3.tar.gz))
        (hashes (
          sha256=2a9a1ac6edfdd4e7fb180221a44fcd45b7e18277bbbbdd4392516323879f531f)))))))))

(shexp (
  (provides ((shexp v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/shexp/archive/0ce26fe38e5316db89bfe0c5badb7386eda02448.tar.gz))
        (hashes (
          sha256=a287928f5f8e5932a0a3965941aee616a30a719c3cb02c3738f598268c050e6c)))))))))

(simple_xml (
  (provides ((simple_xml v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/simple_xml/archive/c54b449c6699ac4531e6b967b50d41ace8ea255f.tar.gz))
        (hashes (
          sha256=cd6ba8cc9eaad4a9871a2797faf2601a0dae163edae34e8cb201549df11af0a3)))))))))

(skyline (
  (provides ((skyline v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/skyline/archive/69d54ddb0fb7718ed4ed4161818cee3d4770a90d.tar.gz))
        (hashes (
          sha256=834870295866fd9ded93af36f5cbcf9a40a5f7e6a224496859f60c6bfc7db799)))))))))

(small_numbers_shim (
  (provides ((small_numbers_shim v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/small_numbers_shim/archive/633b35c01ae35e0bbd56a71cfe624daf145f34c4.tar.gz))
        (hashes (
          sha256=ba384e1538f8a623044d652e483a8ec63c52a1f1220bf788b6581d0a59ea285b)))))))))

(spawn (
  (provides ((spawn v0.17.0+ox)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/spawn/archive/085ea6d333be59451c5fde6b50d9e4e1264fbb9c.tar.gz))
        (hashes (
          sha256=a3f008c9244a9574cf0fc4d1c7a46a650bd99a6aadf72c1dcbd09fd3c399fb86)))))))
  (extra (
    (spawn+src+spawn.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/spawn/spawn.v0.17.0+ox/files/spawn+src+spawn.ml.patch))
      (hashes (
        sha256=6e8807e75b12196d1bb93c43115a2e1dc04d1a0c5c7b40eff521c94d7321f859))))
    (spawn+src+spawn.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/spawn/spawn.v0.17.0+ox/files/spawn+src+spawn.mli.patch))
      (hashes (
        sha256=9e328908c00e934c88151682ceb38814187488c2e88c4458a1f8f3eadf2bcd0d))))))
  (patches (spawn+src+spawn.ml.patch spawn+src+spawn.mli.patch))))

(splay_tree (
  (provides ((splay_tree v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/splay_tree/archive/46c488ed23b435afeb2629ffce0dfa9ec339dc8f.tar.gz))
        (hashes (
          sha256=ac57a55edfbe6610d5580f1e7439dbe0cbc02d780f4933ea3e75ef9c9d60d1c4)))))))))

(splittable_random (
  (provides ((splittable_random v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/splittable_random/archive/2d813edfea0e695137faa2192465c3e13f66831d.tar.gz))
        (hashes (
          sha256=95385fa3527ad86372b06a9fe20aae0ea63af6c5ec829f137a50057151091a9d)))))))))

(stdio (
  (provides ((stdio v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/stdio/archive/79b9129e9bf8b4c66e955d8589e4d2feefcb3303.tar.gz))
        (hashes (
          sha256=39893082f4104ba8416bedababb727616879c9dfe0093276625366453363bb82)))))))))

(stdlib-shims (
  (provides ((stdlib-shims 0.3.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocaml/stdlib-shims/releases/download/0.3.0/stdlib-shims-0.3.0.tbz))
        (hashes (
          sha256=babf72d3917b86f707885f0c5528e36c63fccb698f4b46cf2bab5c7ccdd6d84a
          sha512=1151d7edc8923516e9a36995a3f8938d323aaade759ad349ed15d6d8501db61ffbe63277e97c4d86149cf371306ac23df0f581ec7e02611f58335126e1870980)))))))))

(stored_reversed (
  (provides ((stored_reversed v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/stored_reversed/archive/ed1f12c6ef70cd87e8395eda97f27ce102dfa25e.tar.gz))
        (hashes (
          sha256=0801f1c5afaf9cc0a467049e5648921a306e28d0893fae94deb8e293339e5e73)))))))))

(strace_ui (
  (provides ((strace_ui v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/strace_ui/archive/7f6273ec566f47a91bbac67b61f50be84549fb76.tar.gz))
        (hashes (
          sha256=a4f2160329d378deef4e08571073fe3b1da77a3c8b73419bbb0d9f0874dbd4f3)))))))))

(streamable (
  (provides ((streamable v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/streamable/archive/897fc9ab7526fe6abe1fe6269cc4a49aa6c8b7c0.tar.gz))
        (hashes (
          sha256=529bb97390beb915d667cc3473587923a686e941fadb5b7c8ebea25e71a8c097)))))))))

(string_dict (
  (provides ((string_dict v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/string_dict/archive/a30285e34ca4b04bfed0de13d8e505035f1abde8.tar.gz))
        (hashes (
          sha256=1ee63b7e954dde330ec20564ca49f973e5031bf797bda208f39d0e0213355951)))))))))

(stringext (
  (provides ((stringext 1.6.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/rgrinberg/stringext/releases/download/1.6.0/stringext-1.6.0.tbz))
        (hashes (
          sha256=db41f5d52e9eab17615f110b899dfeb27dd7e7f89cd35ae43827c5119db206ea
          sha512=d8ebe40f42b598a9bd99f1ef4b00ba93458385a4accd121af66a0bf3b3f8d7135f576740adf1a43081dd409977c2219fd4bdbb5b3d1308890d301d553ed49900)))))))))

(testable_timeout (
  (provides ((testable_timeout v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/testable_timeout/archive/ddadc1ab2ba1fbb92c7f02389acc51b8f3f8b169.tar.gz))
        (hashes (
          sha256=83a3ac650c8727a6759ec3316528164448bea9f3df5e4586f290308af5ca4e36)))))))))

(textutils (
  (provides ((textutils v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/textutils/archive/1593990c02c69dcd74f4f43a5c68594419fe1ace.tar.gz))
        (hashes (
          sha256=cae636e867b5835806cc1fe730f4069f6da26538be7a467b6eaf38252e22fede)))))))))

(textutils_kernel (
  (provides ((textutils_kernel v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/textutils_kernel/archive/58d6eea86545dade4de0e66a70bc1af29daab792.tar.gz))
        (hashes (
          sha256=82ebf297a4bc090446610c0e722da1ec31ef3bb8382537aae18792b229cd9710)))))))))

(tilde_f (
  (provides ((tilde_f v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/tilde_f/archive/b831d4ffa6d73e4cb3a208dbc7c3e2d5633ad5b8.tar.gz))
        (hashes (
          sha256=520bb0f6122efc41e596438acb8e1a03e8efb1f7f3ac4ce76761cfe1c8fbc5cd)))))))))

(time_ago (
  (provides ((time_ago v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/time_ago/archive/05450fa5724b35e2f1e142d1e0031ffc5ebc865f.tar.gz))
        (hashes (
          sha256=571775841f6bb66633ad5cf8961b993f5106f6a05c880a9e78520843639f1716)))))))))

(time_now (
  (provides ((time_now v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/time_now/archive/e53440d4219124bc34613fff0079554f850aba7f.tar.gz))
        (hashes (
          sha256=387d81bfd95ce38072257399e96c8cb067ce6c63093e865d175a6d8beed9542c)))))))))

(timezone (
  (provides ((timezone v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/timezone/archive/f9880eded6f6e76360ceaf1fda54887ab0de98bb.tar.gz))
        (hashes (
          sha256=c372e600be9e3f391d8d0545a0c24859b8d420e9c2e29804272664560ab0729b)))))))))

(tmux (
  (provides ((tmux v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/tmux/archive/73196122357c8c30f971baff8da642e676967eb5.tar.gz))
        (hashes (
          sha256=dd5abe8818d6ae673ad0cd37f4ffca1be1b005735dda586440c391098e3a4c01)))))))))

(topkg (
  (provides ((topkg 1.1.1+ox)))
  (source ((
    base (
      Http (
        (urls (https://erratique.ch/software/topkg/releases/topkg-1.1.1.tbz))
        (hashes (
          sha512=c36c549a362ddf5b7fe3f6ff91c79b7ab531c43633bb9737576370bcbd69db7e1625d247c278a869b503d45a175e9753231ccf595e5bfa4e3b7e2602ac3d3b42)))))))
  (extra ((
    topkg_string.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/topkg/topkg.1.1.1+ox/files/topkg_string.patch))
      (hashes (
        sha256=014eda5595d4b93685d9c9641e8c6d3e6179932ca55a3a2575aa29e53ead28f9))))))
  (patches (topkg_string.patch))))

(toplayer (
  (provides ((toplayer v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/toplayer/archive/120006216dbb57aee01107748f37863a7c65a52d.tar.gz))
        (hashes (
          sha256=b9f98d5bcc98546643b3dfc07b7175dc3d319e944fec487952f06b312dc4fc08)))))))))

(toplevel_backend (
  (provides ((toplevel_backend v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/toplevel_backend/archive/0a8407255baf409b53370b95e22e079d542ea652.tar.gz))
        (hashes (
          sha256=a6ea73419e99deef87646aea6519c1ee9a7816571360d898afbb04400e83d11a)))))))))

(toplevel_expect_test (
  (provides ((toplevel_expect_test v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/toplevel_expect_test/archive/eab5a4c1926a36b2cf26a9979d14afb12166f4f3.tar.gz))
        (hashes (
          sha256=79ec48e8a10c5c080e2f51c8f52eafc484db6f082319524ed64019f0525b313a)))))))))

(topological_sort (
  (provides ((topological_sort v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/topological_sort/archive/487fc298f7e521a56fc6791472fcba2384413c45.tar.gz))
        (hashes (
          sha256=c33f839b2e6b3b1b340eb11ba15780aabc52ab8e95e6e146aace780e3045d59b)))))))))

(tracing (
  (provides ((tracing v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/tracing/archive/b8a82c5149014c11af5d85cbf98b530941f31212.tar.gz))
        (hashes (
          sha256=f49f5d13d473ff5d4639047bb1666fe7b01851c07c0b0d89a01a459ec6743fe4)))))))))

(typerep (
  (provides ((typerep v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/typerep/archive/9a366bf011d970de2e61900c3c0a8b5eb3985262.tar.gz))
        (hashes (
          sha256=88cbc3c004aed5efc784b18daf55387957916e3c188bdfcdae50588f08404742)))))))))

(tyxml (
  (provides ((tyxml 5.0.0)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocsigen/tyxml/releases/download/5.0.0/tyxml-5.0.0.tbz))
        (hashes (
          sha256=c725bb8918ff1b601e7926b7b6b4799f8f4ab70f5fba9f0970da657cb82c07f2
          sha512=61881aa7101b5072b887802e78897920516c9c2b484d51ac281509e83c79969c7654caa31b125ad843b45740dfe143ed5218fd7e4d98dfba8e0b24b272308ed6)))))))))

(uchar (
  (provides ((uchar 0.0.2+dune2)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/dune-universe/uchar/releases/download/v0.0.2%2Bdune2/uchar-0.0.2.dune2.tbz))
        (hashes (
          sha256=de4d427925ef25af0a605f3a91fee1c00b402bd2bea7849d05acbb225252983f
          sha512=a568b7a040f3c7ebb5c15d0a9e5f84ce9c80307c132159e3f139f96db16e89e0cb4bbaadefea55557b6b9f26b79238e45223806570c6f2b95d5045ff71413d23)))))))))

(unboxed (
  (provides ((unboxed v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/unboxed/archive/4b1c656acbe2d27a0a407b58a3d8a3bac420d591.tar.gz))
        (hashes (
          sha256=9b00d12e8865ec2d57a8975bc4b614bfaca584734fa8374c9d2466dc84613d16)))))))))

(unboxed_datatypes (
  (provides ((unboxed_datatypes v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/unboxed_datatypes/archive/e27e1eee5e8188ae789f8246d6ab290cf2bcf2ec.tar.gz))
        (hashes (
          sha256=529765b2f6058cc381a9b708dfe4cf6a1cc49381b82bc1334defa9cc9eb3fc90)))))))))

(unboxed_indexing (
  (provides ((unboxed_indexing v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/unboxed_indexing/archive/8761279d969f4f10a308ab04b77c9859b4dc3566.tar.gz))
        (hashes (
          sha256=06378eca57a697a0997f5221fd54cf9c1cfc6576d6583b882bee0da4545ebb71)))))))))

(unique (
  (provides ((unique v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/unique/archive/d7c055e02147257b208086315b05a6f748563700.tar.gz))
        (hashes (
          sha256=687a617f8434d751cd6bd1ad1ae606a98d726b75e168590e6ae9a353c47f0b0e)))))))))

(univ_map (
  (provides ((univ_map v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/univ_map/archive/c8e3f1b141f1fbaa5aaf80e70db63f4a080904b7.tar.gz))
        (hashes (
          sha256=6c0e97b2cbe8bcbe1215583acbd968d59656a3e709fe8ebfd60fa9eafdbe650e)))))))))

(unsafe_clear (
  (provides ((unsafe_clear v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/unsafe_clear/archive/edde87a7516a79d2c3bc8c2cb490000c323c29dd.tar.gz))
        (hashes (
          sha256=d771ab66b05bb2f70e7c9e0caa94e10bcb7719607558a84a17ff9cffd7c3a3c7)))))))))

(unstring (
  (provides ((unstring v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/unstring/archive/5351d29799f7afe14d43e2f18820912b86347b8f.tar.gz))
        (hashes (
          sha256=896cf32de9061d2909fe784683b72d833f940243094499109ed25b646df4d7eb)))))))))

(uopt (
  (provides ((uopt v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/uopt/archive/04d77b99c8054d9e1c74a918c1f746a53695076d.tar.gz))
        (hashes (
          sha256=3e11e18bf944e308b04b4ecc2693a8bb5aadbab8914ff04764448ef62c1fecb2)))))))))

(uri_parsing (
  (provides ((uri_parsing v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/uri_parsing/archive/70e48070fd1b4949a43ee49d9a3b98359911d8bb.tar.gz))
        (hashes (
          sha256=02c983ea996e1fa4271b68c1a9d30d1a39b1358a99b5b06deea19558047fd34c)))))))))

(username (
  (provides ((username v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/username/archive/d2b99b9154864e4033a8836b57f89704b02d2d1a.tar.gz))
        (hashes (
          sha256=e9002279c24c33ca2a1fa9199cfe2a53d07bc45b3c5a72a57fc44013ae76a7bb)))))))))

(username_kernel (
  (provides ((username_kernel v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/username_kernel/archive/2b0f0a834b5c629e0bcc704d0b5effb7b80a506f.tar.gz))
        (hashes (
          sha256=6a950349075c4cdba9e69451ff41097b64839fba939833bf1d6c8fe8c340e40d)))))))))

(uucp (
  (provides ((uucp 15.0.0+dune)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/dune-universe/uucp/releases/download/v15.0.0%2Bdune/uucp-15.0.0.dune.tbz))
        (hashes (
          sha256=e89d2730a7d8a709cf9868cd2f654fb7df282e9bdc3e778a5c56ef388195f475
          sha512=ffe8c7facefeb6912089a4e5c3a7d6346ac71af1a543dc665793a04b692ecbc70015298e770775b63e9e18a643f251fc6d6be3cc6b77ace1f888f324b56dad36)))))))))

(uuid_v7 (
  (provides ((uuid_v7 v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/uuid_v7/archive/37fa6ea52a046320b28373a7da30c071428d085e.tar.gz))
        (hashes (
          sha256=3da6babcb865e3017ca8456c8220e1f174c8d55509c95deb8669f4cead9c3fe8)))))))))

(uunf (
  (provides ((uunf 17.0.0+dune)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/dune-universe/uunf/releases/download/v17.0.0%2Bdune/uunf-17.0.0.dune.tbz))
        (hashes (
          sha256=2bb5209143d7c682ef8e831441a30d390828a8dd1c8ba28418235fe19c2ca12a
          sha512=0b3acad96f64ad4ba368bd8894d2fa578faac4222d79fcde4092b2799e453c041ce4e39111dce1c537853287817e4332de9b09faeced989cb9ca85abf75e0a7a)))))))))

(uuseg (
  (provides ((uuseg 15.0.0)))
  (source ((
    base (
      Http (
        (urls (https://erratique.ch/software/uuseg/releases/uuseg-15.0.0.tbz))
        (hashes (
          sha512=37ea83b582dd779a026cfae11f08f5d67ef79fce65a2cf03f2a9aabc7eb5de60c8e812524fa7531e4ff6e22a3b18228e3438a0143ce43be95f23237cc283576f)))))))))

(uutf (
  (provides ((uutf 1.0.4+ox)))
  (source ((
    base (
      Http (
        (urls (https://erratique.ch/software/uutf/releases/uutf-1.0.4.tbz))
        (hashes (
          sha512=e35f408bc971cd8da3077e6c3321e0d8f4eb569898e0e219fde62dae78fbd0a0095cb7f036287656f6a1b346584f7b9f0c6dec0a5a092180da36e43247027598)))))))
  (extra (
    (uutf-locals.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/uutf/uutf.1.0.4+ox/files/uutf-locals.patch))
      (hashes (
        sha256=9608bf0cf599003d823f26ee97bdfa7980135a06544e7729e0983b9f94be87bb))))
    (uutf-portable.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/uutf/uutf.1.0.4+ox/files/uutf-portable.patch))
      (hashes (
        sha256=97791952b254b37c3948d26b5e37e98a648f9483e973e51774aaac5eadda9c80))))))
  (patches (uutf-locals.patch uutf-portable.patch))))

(variantslib (
  (provides ((variantslib v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/variantslib/archive/863fe62e00e59c4ef29ce69fca7fe0f15e7378b8.tar.gz))
        (hashes (
          sha256=e725f01a4a8d03e1ae7f1f30442e48b39b9db502de74c647dac87a58de385a64)))))))))

(vcaml (
  (provides ((vcaml v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/vcaml/archive/bd6042c475e3d758434e3f2dcbe53924a8386f87.tar.gz))
        (hashes (
          sha256=10dc08156b96c74c06355618848797d92435b46f9fedbb858424f088ddda8b90)))))))))

(vec (
  (provides ((vec v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/vec/archive/eb692d9fdc9c8c697be1d4602c3b398bb1620894.tar.gz))
        (hashes (
          sha256=2c2d0ab74b817149b2a568e7b83d0a58e0b97d26113f53529430a8acddac3a33)))))))))

(versioned_polling_state_rpc (
  (provides ((versioned_polling_state_rpc v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/versioned_polling_state_rpc/archive/ce715db95a3096356d769ccbad2670a075beafe3.tar.gz))
        (hashes (
          sha256=b0a19d85a564637acf910d83a70319fbc77d85b6635bcee17fe8c408c7e5aeb5)))))))))

(virtual_dom (
  (provides ((virtual_dom v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/virtual_dom/archive/b9e97ccc3f6d2031f30190417dd64afbaab100a0.tar.gz))
        (hashes (
          sha256=d42147064d5d304de2bee9c395ff0ab9a2f37b31fa93347f26650735b42db9db)))))))))

(xmlm (
  (provides ((xmlm 1.4.0+dune)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/dune-universe/xmlm/releases/download/v1.4.0%2Bdune/xmlm-1.4.0.dune.tbz))
        (hashes (
          sha256=415d3280cc201290cafe7fc80d391bb45723292740ac78a3773431048e9c443e
          sha512=52611353dbb2ed347db69623c3cbbad544459c6e963a7c0ff1b3b86bfe4cdfc61ff5a22c8b5ac00c4a55bd63546598b65460a7f70145f68cb2d6a7c925ba6bdd)))))))))

(xpath (
  (provides ((xpath v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/xpath/archive/8ccde982b54c80b640147b1954024561ed033199.tar.gz))
        (hashes (
          sha256=9957628b898715d172680c27fa49a7b672e76e58219398101df2753de53bdbf8)))))))))

(year_week (
  (provides ((year_week v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/year_week/archive/391694d10cc41aa0f3dedc6d52740fa2eab9b6fb.tar.gz))
        (hashes (
          sha256=a6996ce31cabc58cbebc706059990b1372f4dd6c071891e1a783592215ad6ff7)))))))))

(yield_timer (
  (provides ((yield_timer v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/yield_timer/archive/0f406be8a212c0a9d4ac7b255d81a0198913af97.tar.gz))
        (hashes (
          sha256=72ecfcd9c572ab659a935850f2f947a30b5330079f4091e9076294c821a822f7)))))))))

(yojson (
  (provides ((yojson 2.2.2+ox)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/ocaml-community/yojson/releases/download/2.2.2/yojson-2.2.2.tbz))
        (hashes (
          sha256=9abfad8c9a79d4723ad2f6448e669c1e68dbfc87cc54a1b7c064b0c90912c595
          sha512=ac52eae3ca1d3129a7885ca638e6ae5bcfc387598a82cc30d3e4988fd154f1756719c399f96e950d898c79a6dbd4ccc44b6f468bcafbd620e6945a0415b41e0c)))))))
  (extra ((
    oxcaml-yojson.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/yojson/yojson.2.2.2+ox/files/oxcaml-yojson.patch))
      (hashes (
        sha256=3982e97317555a8d4930a2c137b2ef83c8c41a69f57e511776f8351a0d90937a))))))
  (patches (oxcaml-yojson.patch))))

(zarith (
  (provides ((zarith 1.14+ox1)))
  (source ((
    base (
      Http (
        (urls (https://github.com/ocaml/Zarith/archive/release-1.14.tar.gz))
        (hashes (
          sha256=5db9dcbd939153942a08581fabd846d0f3f2b8c67fe68b855127e0472d4d1859
          sha512=8a7f3e82dfa5699c8dda54dd5398c712f3ac4fe04f5208d43d8ba198fb8152de5f91cbb59c15c0a4ba010d4dfcc79f52e405bdd0abbf2798167e9e4216bcb3dd)))))))
  (extra (
    (zarith+src+q.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/zarith/zarith.1.14+ox1/files/zarith+src+q.ml.patch))
      (hashes (
        sha256=ffa29b3eadb003507997559e86c1c22776055f17357449ed7359c3852b735f78))))
    (zarith+src+q.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/zarith/zarith.1.14+ox1/files/zarith+src+q.mli.patch))
      (hashes (
        sha256=7408b28cf6a1cf9c5d4c22f8b806ef0b1447a2fb985bf6d317ec14f6c926d0b1))))
    (zarith+src+z.ml.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/zarith/zarith.1.14+ox1/files/zarith+src+z.ml.patch))
      (hashes (
        sha256=c16178ca1cb1b8a7ace4aa7f817c0b6228d210849df8cc1445d53b44746eed0e))))
    (zarith+src+z.mli.patch (
      (urls (
        https://raw.githubusercontent.com/oxcaml/opam-repository/b55228f98b66180813286ab3b6719436efb29529/packages/zarith/zarith.1.14+ox1/files/zarith+src+z.mli.patch))
      (hashes (
        sha256=fbccfc2bfe3c9b6a06f6e125980a0b137d039bda51c3fc2efd2ffe23ef3ae63f))))))
  (patches (
    zarith+src+q.ml.patch
    zarith+src+q.mli.patch
    zarith+src+z.ml.patch
    zarith+src+z.mli.patch))))

(zarith_stubs_js (
  (provides ((zarith_stubs_js v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/zarith_stubs_js/archive/5d9b44e258a5ee6a699afc3c8684246f5bc5c1b2.tar.gz))
        (hashes (
          sha256=c155f06495ce080558f4ab8a91763463aad2901788e67a74fc092f895e7a6667)))))))))

(zstandard (
  (provides ((zstandard v0.18~preview.133.03+642)))
  (source ((
    base (
      Http (
        (urls (
          https://github.com/janestreet/zstandard/archive/c7ccba431e3e512af92e1f21dd59a073cb8077ae.tar.gz))
        (hashes (
          sha256=f79341ec9c08884d31a489cb740d9b3a657d7f0a1f476e84c3bf5cf8cfd68ee4)))))))))
