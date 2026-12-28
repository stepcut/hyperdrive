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
  , derivesDue
  , discardLevel
  , discardPrevious
  , discardAll
  , discardForClosing
  , maskKey
  , currentRead
    -- * Reading
  , Generation(..)
  , ReadChoice(..)
  , chooseRead
  , KeyUpdateError(..)
  , generationOf
  , opened
  , ackSentInPhase
  , failedDecryption
  , failedDecryptions
    -- * Writing
  , writeKey
  , sealed
  , sealedInPhase
  , readGeneration
  , writeGeneration
  , startUpdate
    -- * Asked of the shell
  , KeyAction(..)
  , readPhase
  , writePhase
  ) where

import Data.Maybe (isJust, isNothing)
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
  , rGen      :: !Word64           -- ^ the current read keys' generation: 0 from TLS, one more each update
  , wPhase    :: !Bool
  , wCurrent  :: !(Maybe KeyId)
  , wNext     :: !(Maybe KeyId)
  , wSealed   :: !Word64           -- ^ packets sealed with the current write key
  , wGen      :: !Word64           -- ^ the current write key's generation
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
              (OneRtt False Nothing Nothing Nothing Unseen Unseen Unseen True 0 False Nothing Nothing 0 0) 0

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
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.3
-- # For this reason, endpoints MUST be able to retain two sets of packet
-- # protection keys for receiving packets: the current and the next.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.3
-- # Endpoints responding to an apparent key update MUST NOT generate a
-- # timing side-channel signal that might indicate that the Key Phase bit
-- # was invalid (see Section 9.5).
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

-- | Whether an answer to a 'DeriveNext' is still to come: a 1-RTT key
-- without its next. A peer's update asks for two.
derivesDue :: Keys -> Bool
derivesDue ks = due (rCurrent o) (rNext o) || due (wCurrent o) (wNext o)
  where o = kOneRtt ks
        due current next = isJust current && isNothing next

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

-- | The generation of the keys a 1-RTT packet opened with: from the
-- keys before 'opened', which advances the read generation for 'Next'.
-- For an ACK it carries, compared with the generation each packet it
-- acknowledges was sealed with (part 6, review 4). 'chooseRead' gives
-- 'Previous' only once there are previous keys, so after an update;
-- a hand-built 'Previous' at generation 0 is taken as 0, not wrapped
-- (part 6 implementation review, nit 8).
generationOf :: Generation -> Keys -> Word64
generationOf gen ks = case gen of
  Previous -> max 1 (rGen o) - 1
  Current -> rGen o
  Next -> rGen o + 1
  where o = kOneRtt ks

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
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.1
-- # An endpoint MUST retain old keys until it has successfully
-- # unprotected a packet sent using the new keys.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.2
-- # The endpoint MUST update its
-- # send keys to the corresponding key phase in response, as described in
-- # Section 6.1.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.2
-- # Sending keys MUST be updated before sending an
-- # acknowledgment for the packet that was received with updated keys.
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
                      , rLowest = Seen pn, rHighest = Seen pn, rPrevHighest = rHighest o, rAcked = False
                      , rGen = rGen o + 1 }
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

-- | A packet that failed to open: counted, and nothing else changes;
-- in particular nothing here frees the next keys ('rNext') it failed
-- with, so they are there for the peer's real update.
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.3
-- # Once generated, the next set of packet protection keys SHOULD be
-- # retained, even if the packet that was received was subsequently
-- # discarded.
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
--
-- = https://www.rfc-editor.org/rfc/rfc9001#section-6.4
-- # Packets with higher packet numbers MUST be protected with either the
-- # same or newer packet protection keys than packets with lower packet
-- # numbers.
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

-- | The current read keys' generation.
readGeneration :: Keys -> Word64
readGeneration = rGen . kOneRtt

-- | The current 1-RTT read key.
currentRead :: Keys -> Maybe KeyId
currentRead = rCurrent . kOneRtt

-- | The current write key's generation, which each 1-RTT packet sent
-- records.
writeGeneration :: Keys -> Word64
writeGeneration = wGen . kOneRtt

-- | Whether 'startUpdate' would start one: no update under way (read
-- and write phases equal) and the next write key derived.
canUpdate :: Keys -> Bool
canUpdate ks = let o = kOneRtt ks in wPhase o == rPhase o && isJust (wNext o)

-- | Starts a key update: the next write keys become current. Nothing if
-- one is already under way or the next keys are not derived yet; the
-- connection checks the rest of RFC 9001 Section 6.1 first.
startUpdate :: Keys -> Maybe (Keys, [KeyAction])
startUpdate ks
  | not (canUpdate ks) = Nothing
  | otherwise = let (o', actions) = advanceWrite o in Just (ks { kOneRtt = o' }, actions)
  where o = kOneRtt ks

-- | The next write key becomes current; the old one is freed at once
-- (RFC 9001 Section 6.4) and the one after asked for.
advanceWrite :: OneRtt -> (OneRtt, [KeyAction])
advanceWrite o =
  ( o { wPhase = not (wPhase o), wCurrent = wNext o, wNext = Nothing, wSealed = 0, wGen = wGen o + 1 }
  , maybe [] (pure . Discard) (wCurrent o) ++ maybe [] (pure . DeriveNext) (wNext o) )

readPhase, writePhase :: Keys -> Bool
readPhase = rPhase . kOneRtt
writePhase = wPhase . kOneRtt
