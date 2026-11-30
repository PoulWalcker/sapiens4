module Sapiens.BrowserFFI (module Native, module Audio, module Crypto) where

import Sapiens.BrowserNative
  ( Socket, Camera, Response, Selector(..), Attribute(..), StyleProperty(..), StyleId(..), StorageKey(..), SocketUrl(..),
    BaseURL(..), Locale(..), CacheName(..), EventSource(..), DigestPrefix(..), HttpRequest, bodyless, environment, now, uuid, request,
    storageRead, storageWrite, storageRemove,
    storageKeys, database, openSocket, socketSend, socketClose, subscribe, callback, eventData, focus,
    selectRange, measure, measureChildren, scroll, scrollIntoView, cssProperty, setStyle, setAttribute,
    title, nativeMessage, showDialog, historyPush, historyReplace, historyBack, reload, confirm, clipboard,
    decodeQR, cameraStart, cameraStop, cameraQR, qrImage, parseMarkup, parseURL, encodeURI, decodeURI,
    base64Encode, base64Decode, byteKey, startHostCrypto, byteLength, digest, parseTime, formatDate,
    registerWorker, updateWorker, installPrompt, workerInstall, workerFetch, cacheAll, cacheKeys,
    cacheDelete, cacheResponse, fetchResponse, activateWorker, requestBytes, removeAttribute, timestamp,
    styleSheet, callbackResult, subscribeEvent, subscribeMedia, FileSelection, chooseFile
  ) as Native
import Sapiens.BrowserAudio (Voice, voiceStart, voiceStop) as Audio
import Sapiens.BrowserCrypto (keyPair, publicKey, randomBytes, box, unbox) as Crypto
