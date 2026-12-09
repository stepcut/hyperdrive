-- | Which packet-protection key is used for what (docs/quic-design.md,
-- "Step 2: the handshake", Modules). Keys are held in C; the core names
-- them by 'KeyId' and the shell keeps the table from 'KeyId' to the
-- shim's handle. Pure.
--
-- When to start a key update, and the KEY_UPDATE_ERROR that needs the
-- sent packets' key phases, are the connection's (Space keeps those
-- phases); this module keeps the generations and chooses among them.
module Hyperdrive.QUIC.Keys
  ( KeyId(..)
  , Keys
  , noKeys
    -- * Installing and discarding
  , installRead
  , installWrite
  , keysDerived
  , discardLevel
  , discardPrevious
  , discardAll
  , discardForClosing
  , maskKey
    -- * Reading
  , Generation(..)
  , ReadChoice(..)
  , chooseRead
  , KeyUpdateError(..)
  , opened
  , ackSentInPhase
  , failedDecryption
  , failedDecryptions
    -- * Writing
  , writeKey
  , sealed
  , sealedInPhase
  , startUpdate
    -- * Asked of the shell
  , KeyAction(..)
  , readPhase
  , writePhase
  ) where

import Data.Word (Word64)
import Hyperdrive.QUIC.Space (SpaceKind(..))

-- | A key the core names; the shell maps it to the shim's handle.
newtype KeyId = KeyId Word64
  deriving (Eq, Ord, Show)

-- | What the shell is asked to do with keys: derive the next generation
-- from a key ("quic ku", answered by 'keysDerived'), or free one.
data KeyAction
  = DeriveNext !KeyId
  | Discard !KeyId
  deriving (Eq, Show)

data Keys = Keys
  { kInitial   :: !(Maybe KeyId, Maybe KeyId)   -- ^ read, write
  , kHandshake :: !(Maybe KeyId, Maybe KeyId)
  , kOneRtt    :: !OneRtt
  , kFailed    :: !Word64                       -- ^ packets that failed to open, all keys
  } deriving (Eq, Show)

-- | The 1-RTT generations. Read and write phases differ while an update
-- we started waits for the peer's first packet under the new keys.
data OneRtt = OneRtt
  { rPhase    :: !Bool
  , rPrevious :: !(Maybe KeyId)
  , rCurrent  :: !(Maybe KeyId)
  , rNext     :: !(Maybe KeyId)
  , rLowest   :: !Bound            -- ^ the lowest packet number opened in the current phase
  , rHighest  :: !Bound            -- ^ the highest
  , rPrevHighest :: !Bound         -- ^ the highest opened with the previous keys
  , rAcked    :: !Bool             -- ^ we sent an ACK in a 1-RTT packet since the read phase advanced
  , wPhase    :: !Bool
  , wCurrent  :: !(Maybe KeyId)
  , wNext     :: !(Maybe KeyId)
  , wSealed   :: !Word64           -- ^ packets sealed with the current write key
  } deriving (Eq, Show)

-- | A packet number seen so far, or none. Its number is strict, so a
-- bound updated with every packet for a connection's life is always a
-- number, never a chain of 'min' and 'max' (space-leak review L-1).
data Bound = Unseen | Seen {-# UNPACK #-} !Word64
  deriving (Eq, Show)

-- | Whether a packet number is below the bound; never, with none.
below :: Word64 -> Bound -> Bool
below pn b = case b of
  Seen x -> pn < x
  Unseen -> False

lowest, highest :: Word64 -> Bound -> Bound
lowest pn b = Seen (case b of
  Seen x -> min pn x
  Unseen -> pn)
highest pn b = Seen (case b of
  Seen x -> max pn x
  Unseen -> pn)

noKeys :: Keys
noKeys = Keys (Nothing, Nothing) (Nothing, Nothing)
              (OneRtt False Nothing Nothing Nothing Unseen Unseen Unseen True False Nothing Nothing 0) 0

------------------------------------------------------------------------
-- Installing and discarding

-- | TLS's read key for a level. For 1-RTT the next generation is asked
-- for at once, so it is ready before a peer's update arrives (RFC 9001
-- Section 6.3: "Endpoints are generally expected to have current and
-- next receive packet protection keys available").
--
-- Key identifiers are forced as they are kept, here and in
-- 'installWrite' and 'keysDerived', so the keys hold none of the
-- caller's thunks.
installRead :: SpaceKind -> KeyId -> Keys -> (Keys, [KeyAction])
installRead lvl !k ks = case lvl of
  InitialSpace -> (ks { kInitial = withRead (Just k) (kInitial ks) }, [])
  HandshakeSpace -> (ks { kHandshake = withRead (Just k) (kHandshake ks) }, [])
  ApplicationSpace -> (ks { kOneRtt = (kOneRtt ks) { rCurrent = Just k } }, [DeriveNext k])

installWrite :: SpaceKind -> KeyId -> Keys -> (Keys, [KeyAction])
installWrite lvl !k ks = case lvl of
  InitialSpace -> (ks { kInitial = withWrite (Just k) (kInitial ks) }, [])
  HandshakeSpace -> (ks { kHandshake = withWrite (Just k) (kHandshake ks) }, [])
  ApplicationSpace -> (ks { kOneRtt = (kOneRtt ks) { wCurrent = Just k } }, [DeriveNext k])

-- | A level's keys with one direction replaced. The other is taken out
-- of the old pair by matching it, not with 'fst' or 'snd': a selector
-- kept in the new pair would be a thunk holding the previous 'Keys'
-- until something forced it or the garbage collector, which evaluates
-- selectors of evaluated pairs, removed it (space-leak review L-8).
withRead, withWrite :: Maybe KeyId -> (Maybe KeyId, Maybe KeyId) -> (Maybe KeyId, Maybe KeyId)
withRead r (_, w) = (r, w)
withWrite w (r, _) = (r, w)

-- | The shell's answer to 'DeriveNext': the key derived from, and the
-- next generation.
keysDerived :: KeyId -> KeyId -> Keys -> Keys
keysDerived old !new ks
  | rCurrent o == Just old = ks { kOneRtt = o { rNext = Just new } }
  | wCurrent o == Just old = ks { kOneRtt = o { wNext = Just new } }
  | otherwise = ks
  where o = kOneRtt ks

-- | Initial or Handshake keys, both directions (RFC 9001 Section 4.9).
discardLevel :: SpaceKind -> Keys -> (Keys, [KeyAction])
discardLevel lvl ks = case lvl of
  InitialSpace -> (ks { kInitial = (Nothing, Nothing) }, both (kInitial ks))
  HandshakeSpace -> (ks { kHandshake = (Nothing, Nothing) }, both (kHandshake ks))
  ApplicationSpace -> (ks, [])
  where both (r, w) = map Discard (maybe [] pure r ++ maybe [] pure w)

-- | The previous read keys, three PTOs after the phase advanced (RFC
-- 9001 Section 6.5).
discardPrevious :: Keys -> (Keys, [KeyAction])
discardPrevious ks = case rPrevious (kOneRtt ks) of
  Nothing -> (ks, [])
  Just k -> (ks { kOneRtt = (kOneRtt ks) { rPrevious = Nothing } }, [Discard k])

-- | Every key still held, when the connection ends.
discardAll :: Keys -> (Keys, [KeyAction])
discardAll ks = (noKeys { kFailed = kFailed ks }, map Discard (initial ++ handshake ++ oneRtt))
  where
    pair (r, w) = maybe [] pure r ++ maybe [] pure w
    initial = pair (kInitial ks)
    handshake = pair (kHandshake ks)
    o = kOneRtt ks
    oneRtt = concatMap (maybe [] pure) [rPrevious o, rCurrent o, rNext o, wCurrent o, wNext o]

-- | On entering the closing state: every write key, since the close is
-- already sealed (docs/quic-design.md, part 4, S1), and the previous
-- and next 1-RTT read keys. The current read keys stay, to read the
-- peer's CONNECTION_CLOSE; a packet in the other key phase finds no key.
--
-- = https://www.rfc-editor.org/rfc/rfc9000#section-10.2.1
-- # An endpoint MAY retain packet protection keys for incoming packets to
-- # allow it to read and process a CONNECTION_CLOSE frame.
discardForClosing :: Keys -> (Keys, [KeyAction])
discardForClosing ks =
  ( ks { kInitial = withWrite Nothing (kInitial ks), kHandshake = withWrite Nothing (kHandshake ks)
       , kOneRtt = o { rPrevious = Nothing, rNext = Nothing, wCurrent = Nothing, wNext = Nothing } }
  , map Discard (concatMap (maybe [] pure) [snd (kInitial ks), snd (kHandshake ks), rPrevious o, rNext o, wCurrent o, wNext o]) )
  where o = kOneRtt ks

------------------------------------------------------------------------
-- Reading

-- | The key whose header-protection key removes a packet's header
-- protection at a level: its read key, for 1-RTT the current one, since
-- "The header protection key is not updated" (RFC 9001 Section 6.1).
maskKey :: SpaceKind -> Keys -> Maybe KeyId
maskKey lvl ks = case lvl of
  InitialSpace -> fst (kInitial ks)
  HandshakeSpace -> fst (kHandshake ks)
  ApplicationSpace -> rCurrent (kOneRtt ks)

data Generation = Previous | Current | Next
  deriving (Eq, Show)

data ReadChoice
  = ReadWith !KeyId !Generation
  | NoReadKey             -- ^ none for this level or generation: drop the packet
  deriving (Eq, Show)

-- | The key to try on a packet: its level, its Key Phase bit (1-RTT
-- only), and its recovered packet number.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.5
-- # A recovered packet number that is lower than any
-- # packet number from the current key phase uses the previous packet
-- # protection keys; a recovered packet number that is higher than any
-- # packet number from the current key phase requires the use of the next
-- # packet protection keys.
chooseRead :: SpaceKind -> Bool -> Word64 -> Keys -> ReadChoice
chooseRead lvl phase pn ks = case lvl of
  InitialSpace -> current (fst (kInitial ks))
  HandshakeSpace -> current (fst (kHandshake ks))
  ApplicationSpace
    | phase == rPhase o -> current (rCurrent o)
    | below pn (rLowest o) -> maybe NoReadKey (`ReadWith` Previous) (rPrevious o)
    -- the peer's update is only followed once we could answer it
    | wPhase o == rPhase o, Nothing <- wNext o -> NoReadKey
    | otherwise -> maybe NoReadKey (`ReadWith` Next) (rNext o)
  where
    o = kOneRtt ks
    current = maybe NoReadKey (`ReadWith` Current)

data KeyUpdateError
  = ConsecutiveUpdate   -- ^ the peer updated again before we acknowledged its last update
  | OlderKeysAbove      -- ^ a packet used older keys than one numbered below it
  deriving (Eq, Show)

-- | A 1-RTT packet opened with a generation. With 'Next' the read phase
-- advances, and the write phase with it if the peer started the update.
--
-- 'chooseRead' tries old keys only below every packet of the current
-- phase, but that lowest number can still fall: a packet of the current
-- phase opening below one that opened with the previous keys, or one
-- opening with the next keys below one of the current phase.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.4
-- # An endpoint that successfully removes protection with old
-- # keys when newer keys were used for packets with lower packet numbers
-- # MUST treat this as a connection error of type KEY_UPDATE_ERROR.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.2
-- # If an endpoint detects a second update before it has
-- # sent any packets with updated keys containing an acknowledgment for
-- # the packet that initiated the key update, it indicates that its peer
-- # has updated keys twice without awaiting confirmation.  An endpoint
-- # MAY treat such consecutive key updates as a connection error of type
-- # KEY_UPDATE_ERROR.
opened :: Generation -> Word64 -> Keys -> Either KeyUpdateError (Keys, [KeyAction])
opened gen pn ks = case gen of
  Previous -> Right (ks { kOneRtt = o { rPrevHighest = highest pn (rPrevHighest o) } }, [])
  Current
    | below pn (rPrevHighest o) -> Left OlderKeysAbove
    | otherwise -> Right (ks { kOneRtt = o { rLowest = lowest pn (rLowest o)
                                           , rHighest = highest pn (rHighest o) } }, [])
  Next
    | below pn (rHighest o) -> Left OlderKeysAbove
    -- only when the peer starts it: answering ours is not an update
    | not (rAcked o), wPhase o == rPhase o -> Left ConsecutiveUpdate
    | otherwise ->
        let phase' = not (rPhase o)
            read' = o { rPhase = phase', rPrevious = rCurrent o, rCurrent = rNext o, rNext = Nothing
                      , rLowest = Seen pn, rHighest = Seen pn, rPrevHighest = rHighest o, rAcked = False }
            -- the peer started it: we answer under new keys too (RFC 9001
            -- Section 6.2), before any packet acknowledging this one
            (o', writeActions)
              | wPhase o == phase' = (read', [])
              | otherwise = advanceWrite read'
        in Right ( ks { kOneRtt = o' }
                 , maybe [] (pure . Discard) (rPrevious o)
                   ++ maybe [] (pure . DeriveNext) (rNext o)
                   ++ writeActions )
  where o = kOneRtt ks

-- | We sent an ACK in a 1-RTT packet, which is under keys at least as
-- new as the read phase's; a further update by the peer is now allowed.
ackSentInPhase :: Keys -> Keys
ackSentInPhase ks = ks { kOneRtt = (kOneRtt ks) { rAcked = True } }

failedDecryption :: Keys -> Keys
failedDecryption ks = ks { kFailed = kFailed ks + 1 }

-- | Packets that failed to open in this connection, for the integrity
-- limit (RFC 9001 Section 6.6).
failedDecryptions :: Keys -> Word64
failedDecryptions = kFailed

------------------------------------------------------------------------
-- Writing

-- | The key to seal a packet at a level with, and for 1-RTT its Key
-- Phase bit. Only the current write key is ever used (RFC 9001 Section
-- 6.4).
writeKey :: SpaceKind -> Keys -> Maybe (KeyId, Bool)
writeKey lvl ks = case lvl of
  InitialSpace -> fmap (, False) (snd (kInitial ks))
  HandshakeSpace -> fmap (, False) (snd (kHandshake ks))
  ApplicationSpace -> fmap (, wPhase o) (wCurrent o)
  where o = kOneRtt ks

-- | A 1-RTT packet was sealed with the current write key.
sealed :: Keys -> Keys
sealed ks = ks { kOneRtt = (kOneRtt ks) { wSealed = wSealed (kOneRtt ks) + 1 } }

-- | Packets sealed with the current write key, for the confidentiality
-- limit (RFC 9001 Section 6.6).
sealedInPhase :: Keys -> Word64
sealedInPhase = wSealed . kOneRtt

-- | Starts a key update: the next write keys become current. Nothing if
-- one is already under way or the next keys are not derived yet; the
-- connection checks the rest of RFC 9001 Section 6.1 first.
startUpdate :: Keys -> Maybe (Keys, [KeyAction])
startUpdate ks
  | wPhase o /= rPhase o = Nothing
  | Nothing <- wNext o = Nothing
  | otherwise = let (o', actions) = advanceWrite o in Just (ks { kOneRtt = o' }, actions)
  where o = kOneRtt ks

-- | The next write key becomes current; the old one is freed at once
-- (RFC 9001 Section 6.4) and the one after asked for.
advanceWrite :: OneRtt -> (OneRtt, [KeyAction])
advanceWrite o =
  ( o { wPhase = not (wPhase o), wCurrent = wNext o, wNext = Nothing, wSealed = 0 }
  , maybe [] (pure . Discard) (wCurrent o) ++ maybe [] (pure . DeriveNext) (wNext o) )

readPhase, writePhase :: Keys -> Bool
readPhase = rPhase . kOneRtt
writePhase = wPhase . kOneRtt
