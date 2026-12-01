module MachineSpec (spec) where

import Nixtune.Catalog.Machine (cpuLine, isNetwork, mountOf, ownFromStat)
import Test.Hspec

mounts :: String
mounts =
  unlines
    [ "/dev/sda2 / ext4 rw,relatime 0 0"
    , "tmpfs /run tmpfs rw 0 0"
    , "nas:/volume1/music /home/bismuth/NAS/music nfs4 ro,vers=4.2 0 0"
    , "//nas/films /mnt/my\\040films cifs rw 0 0"
    ]

spec :: Spec
spec = describe "the machine" $ do
  it "finds the mount a library root is on: the longest one above it" $ do
    mountOf mounts "/home/bismuth/NAS/music/Music" `shouldBe` Just ("/home/bismuth/NAS/music", "nfs4")
    mountOf mounts "/home/bismuth/NAS/musical" `shouldBe` Just ("/", "ext4")
    mountOf mounts "/srv/music" `shouldBe` Just ("/", "ext4")
    mountOf mounts "/mnt/my films/x" `shouldBe` Just ("/mnt/my films", "cifs")
  it "knows a network mount from a disk" $ do
    map isNetwork [ "nfs", "nfs4", "cifs", "fuse.sshfs", "ext4", "btrfs", "zfs", "tmpfs" ] `shouldBe` [ True, True, True, True, False, False, False, False ]
  it "reads the processors' time from /proc/stat, in seconds" $
    cpuLine "cpu  1000 0 500 8000 500 0 0 0 0 0\ncpu0 1 2 3 4 5 6 7 8 9 10\n" `shouldBe` Just (100, 85)
  it "refuses a first line that is not the processors' line" $
    cpuLine "intr 1 2 3" `shouldBe` Nothing
  it "reads its own time and its children's past a name with spaces and brackets in it" $
    ownFromStat "4242 (nixtune (cat) x) S 1 4242 4242 0 -1 4194560 100 200 0 0 150 50 300 100 20 0 3 0 100 1000 10 18446744073709551615 0 0" `shouldBe` Just 6
