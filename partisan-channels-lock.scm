(list (channel
        (name 'guix-records)
        (url "https://codeberg.org/fishinthecalculator/guix-records.git")
        (branch "main")
        (commit "e77ee9c89f34cae0b19f929f926758ce046186a3"))
      (channel
        (name 'bluebox)
        (branch "main")
        (commit "db72ed92aca17d4ca7b85e6bd6ee3c210c7cb2ae")
        (url "https://codeberg.org/lapislazuli/bluebox")
        (introduction
         (make-channel-introduction
          "63350484aaacc362aea28fb14236019fced4050f"
          (openpgp-fingerprint
           "5132 3571 CEED 988F 52FC 467C 6F98 DBF3 EA7F 4B37"))))
      (channel
       (name 'guix)
       (url "https://git.guix.gnu.org/guix.git")
       (branch "master")
       (commit "d6c8829bf6a6963b582b41592f999c1e2b6d6573")
       (introduction
        (make-channel-introduction
         "9edb3f66fd807b096b48283debdcddccfea34bad"
         (openpgp-fingerprint
          "BBB0 2DDF 2CEA F6A8 0D1D  E643 A2A0 6DF2 A33A 54FA")))))
