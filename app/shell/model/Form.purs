module Sapiens.Form where

import Prelude
import Data.Argonaut.Core (Json, toObject)
import Data.Array as A
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Sapiens.Domain as X
import Foreign.Object as O
import Sapiens.Data as D

data Field
  = Name | Role | Manager | Description | Lead | Title | Body | Assignee | State | Value | Node | Path | Content
  | Scope | Message | Connection | Invitation | Code | Pending | Link | Expiration | Qr | Accepted | Archived | ShowLink
derive instance eqField :: Eq Field

type Fields =
    { name :: String
    , role :: String
    , manager :: String
    , description :: String
    , lead :: String
    , title :: String
    , body :: String
    , assignee :: String
    , state :: String
    , value :: String
    , node :: String
    , path :: String
    , content :: String
    , scope :: String
    , message :: String
    , connection :: String
    , invitation :: String
    , code :: String
    , pending :: String
    , link :: String
    , expiration :: String
    , qr :: String
    , accepted :: String
    , archived :: String
    , showLink :: String
    , members :: Array String
    , revision :: Number
    , scanning :: Boolean
    , dates :: O.Object String }

decode :: Json -> Fields
decode value =
    { name: D.s "name" value
    , role: D.s "role" value
    , manager: D.s "manager" value
    , description: D.s "description" value
    , lead: D.s "lead" value
    , title: D.s "title" value
    , body: D.s "body" value
    , assignee: D.s "assignee" value
    , state: D.s "state" value
    , value: D.s "value" value
    , node: D.s "node" value
    , path: D.s "path" value
    , content: D.s "content" value
    , scope: D.s "scope" value
    , message: D.s "message" value
    , connection: D.s "connection" value
    , invitation: D.s "invitation" value
    , code: D.s "code" value
    , pending: D.s "pending" value
    , link: D.s "link" value
    , expiration: D.s "expiration" value
    , qr: D.s "qr" value
    , accepted: D.s "accepted" value
    , archived: D.s "archived" value
    , showLink: D.s "showLink" value
    , members:D.strings $ D.get "members" value
    , revision:D.n "revision" value
    , scanning:D.b "scanning" value
    , dates:D.objectStrings $ D.get "dates" value }

name :: Field -> String
name = case _ of
  Name -> "name"
  Role -> "role"
  Manager -> "manager"
  Description -> "description"
  Lead -> "lead"
  Title -> "title"
  Body -> "body"
  Assignee -> "assignee"
  State -> "state"
  Value -> "value"
  Node -> "node"
  Path -> "path"
  Content -> "content"
  Scope -> "scope"
  Message -> "message"
  Connection -> "connection"
  Invitation -> "invitation"
  Code -> "code"
  Pending -> "pending"
  Link -> "link"
  Expiration -> "expiration"
  Qr -> "qr"
  Accepted -> "accepted"
  Archived -> "archived"
  ShowLink -> "showLink"

fieldValue :: Field -> Fields -> String
fieldValue field form = case field of
  Name -> form.name
  Role -> form.role
  Manager -> form.manager
  Description -> form.description
  Lead -> form.lead
  Title -> form.title
  Body -> form.body
  Assignee -> form.assignee
  State -> form.state
  Value -> form.value
  Node -> form.node
  Path -> form.path
  Content -> form.content
  Scope -> form.scope
  Message -> form.message
  Connection -> form.connection
  Invitation -> form.invitation
  Code -> form.code
  Pending -> form.pending
  Link -> form.link
  Expiration -> form.expiration
  Qr -> form.qr
  Accepted -> form.accepted
  Archived -> form.archived
  ShowLink -> form.showLink

update :: Field -> String -> Fields -> Fields
update field text form = case field of
  Name -> form {name=text}
  Role -> form {role=text}
  Manager -> form {manager=text}
  Description -> form {description=text}
  Lead -> form {lead=text}
  Title -> form {title=text}
  Body -> form {body=text}
  Assignee -> form {assignee=text}
  State -> form {state=text}
  Value -> form {value=text}
  Node -> form {node=text}
  Path -> form {path=text}
  Content -> form {content=text}
  Scope -> form {scope=text}
  Message -> form {message=text}
  Connection -> form {connection=text}
  Invitation -> form {invitation=text}
  Code -> form {code=text}
  Pending -> form {pending=text}
  Link -> form {link=text}
  Expiration -> form {expiration=text}
  Qr -> form {qr=text}
  Accepted -> form {accepted=text}
  Archived -> form {archived=text}
  ShowLink -> form {showLink=text}

member :: String -> Boolean -> Fields -> Fields
member id checked form = form {members=if checked then A.nub $ A.snoc form.members id else A.filter (_ /= id) form.members}

type Prompt = {node :: String, path :: String, content :: String}
type Relay = {id :: String, name :: String, address :: String, archived :: Boolean, available :: Boolean, beta :: Boolean}
type Relays = {servers :: Array Relay, selected :: String, revision :: Number, beta_accepted :: Boolean}
type Device = {name :: String, platform :: String, client :: String}
type Confirmation = {confirmation_code :: String, peer :: String}
type PairStatus = {available :: Boolean, paired :: Boolean, enabled :: Boolean, invitation :: X.Invitation, pending :: Maybe Confirmation, device :: Device, paired_at :: Number, last_connected_at :: Number, error :: String}

type Access = {built :: Boolean, trusted :: Boolean, foregroundAvailable :: Boolean, error :: String}

data Content = NoContent | ComputerAccess Access | Prompts (Array Prompt) | RelayRegistry Relays | Pairing PairStatus | ModelPreview ModelDraft | Setup Json
derive instance eqContent :: Eq Content

type ModelChoice = {provider :: String, model :: String, effort :: String}
type CatalogModel = {model :: String, label :: String, isDefault :: Boolean, defaultEffort :: String, efforts :: Array String}
type ModelProvider = {id :: String, name :: String, recommended :: ModelChoice, models :: Array CatalogModel}
type ModelDraft =
  { providers :: Array ModelProvider, defaults :: ModelChoice, overrides :: O.Object ModelChoice
  , loaded :: Boolean, revision :: Number, saved :: Json }
data ModelTarget = CorporaDefault | SapiOverride String
data ModelEdit = InheritDefault | ChooseProvider String | ChooseModel String | ChooseEffort String

modelDraft :: ModelDraft
modelDraft = {providers:[],defaults:{provider:"",model:"",effort:""},overrides:O.empty,loaded:false,revision:0.0,saved:D.null}

modelProviders :: Json -> Array ModelProvider
modelProviders value = map provider $ D.rows "providers" value
  where
  provider row = {id:D.s "id" row,name:D.s "name" row,recommended:choice (D.get "recommended" row),models:map model $ D.rows "models" row}
  choice raw = {provider:D.s "provider" raw,model:D.s "model" raw,effort:D.s "effort" raw}
  model row =
    { model:D.s "model" row, label:D.s "displayName" row, isDefault:D.b "isDefault" row
    , defaultEffort:D.s "defaultReasoningEffort" row, efforts:D.strings $ D.get "efforts" row }

catalogModels :: ModelDraft -> String -> Array CatalogModel
catalogModels draft provider = A.concatMap _.models $ A.filter ((_ == provider) <<< _.id) draft.providers

catalogModel :: ModelDraft -> ModelChoice -> Maybe CatalogModel
catalogModel draft choice = A.find ((_ == choice.model) <<< _.model) $ catalogModels draft choice.provider

modelChoiceValid :: ModelDraft -> ModelChoice -> Boolean
modelChoiceValid draft choice = case catalogModel draft choice of
  Just row -> choice.effort == "" || A.elem choice.effort row.efforts
  Nothing -> false

modelDraftPayload :: ModelDraft -> Json
modelDraftPayload draft = D.json {revision:draft.revision,defaults:draft.defaults,overrides:draft.overrides}

modelDraftValid :: ModelDraft -> Boolean
modelDraftValid draft = draft.loaded && A.all (modelChoiceValid draft) (A.cons draft.defaults $ O.values draft.overrides)

modelDraftChanged :: ModelDraft -> Boolean
modelDraftChanged draft = modelDraftPayload draft /= draft.saved

savedModelDraft :: Json -> ModelDraft -> ModelDraft
savedModelDraft value draft = draft
  { defaults=choice (D.get "defaults" value), overrides=map choice $ fromMaybe O.empty $ toObject $ D.get "overrides" value
  , revision=D.n "revision" value, saved=value, loaded=true }
  where
  choice raw = {provider:D.s "provider" raw,model:D.s "model" raw,effort:D.s "effort" raw}

editModel :: ModelTarget -> ModelEdit -> ModelDraft -> ModelDraft
editModel target edit draft = case target, edit of
  SapiOverride id, InheritDefault -> draft {overrides=O.delete id draft.overrides}
  CorporaDefault, _ -> draft {defaults=change draft.defaults}
  SapiOverride id, _ -> draft {overrides=O.insert id (change $ fromMaybe draft.defaults $ O.lookup id draft.overrides) draft.overrides}
  where
  pick provider row = {provider,model:row.model,effort:row.defaultEffort}
  change choice = case edit of
    ChooseProvider provider -> case A.find (modelChoiceValid draft) $ _.recommended <$> A.filter ((_ == provider) <<< _.id) draft.providers of
      Just best -> best
      Nothing -> let rows = catalogModels draft provider in
        maybe choice (pick provider) $ case A.find _.isDefault rows of
          Just row -> Just row
          Nothing -> A.head rows
    ChooseModel model -> maybe choice (pick choice.provider) $ catalogModel draft (choice {model=model})
    ChooseEffort effort -> choice {effort=effort}
    InheritDefault -> choice

computerAccess :: Json -> Content
computerAccess value = ComputerAccess
  { built: D.b "built" value, trusted: D.b "trusted" value
  , foregroundAvailable: D.b "foregroundAvailable" value
  , error: D.s "error" value }

prompt :: Json -> Prompt
prompt row = {node:D.s "node" row,path:D.s "path" row,content:D.s "content" row}

promptFields :: Prompt -> Fields -> Fields
promptFields p fields = fields {node=p.node,path=p.path,content=p.content}

prompts :: Content -> Array Prompt
prompts = case _ of
  Prompts rows -> rows
  _ -> []

relay :: Json -> Relay
relay row = {id:D.s "id" row,name:D.s "name" row,address:D.s "address" row,archived:D.b "archived" row,available:D.b "available" row,beta:D.b "beta" row}

relayRegistry :: Json -> Content
relayRegistry value = RelayRegistry {servers:map relay $ D.rows "servers" value,selected:D.s "selected" value,revision:D.n "revision" value,beta_accepted:D.b "beta_accepted" value}

relays :: Content -> Relays
relays = case _ of
  RelayRegistry value -> value
  _ -> {servers:[],selected:"",revision:0.0,beta_accepted:false}

pairStatus :: Json -> PairStatus
pairStatus value =
  {available:not (D.valid (D.get "available" value)) || D.b "available" value
  ,paired:D.b "paired" value,enabled:D.b "enabled" value,invitation:X.invitation $ D.get "invitation" value
  ,pending:if D.valid $ D.get "pending" value then Just {confirmation_code:D.str $ D.at ["pending","confirmation_code"] value,peer:D.str $ D.at ["pending","peer"] value} else Nothing
  ,device:{name:D.str $ D.at ["device_info","name"] value,platform:D.str $ D.at ["device_info","platform"] value,client:D.str $ D.at ["device_info","client"] value}
  ,paired_at:D.n "paired_at" value,last_connected_at:D.n "last_connected_at" value,error:D.s "error" value}

data PairView = Unavailable | Paired Device | AwaitingApproval Confirmation | Invited X.Invitation | Unpaired

pairView :: PairStatus -> PairView
pairView value
  | not value.available = Unavailable
  | value.paired = Paired value.device
  | otherwise = case value.pending of
      Just pending -> AwaitingApproval pending
      Nothing -> if value.enabled then Invited value.invitation else Unpaired

savedPrompt :: String -> String -> String -> Content -> Content
savedPrompt node path text = case _ of
  Prompts rows -> Prompts $ map (\p -> if p.node == node then p {content=text,path=path} else p) rows
  other -> other

-- Relay connection documents and mutations are opaque wire payloads. UI state
-- carries their typed identity/context, while the host validates their schema.
data Context
  = NoRecord
  | EntityRecord X.Entity
  | TaskRecord X.GroupTask
  | CorporaRecord X.Corpora Boolean
  | RelayRecord {id :: String, name :: String, connection :: Json}
  | ChangeRecord {change :: Json, saving :: Boolean, from :: String, to :: String}
  | NoticeRecord String

derive instance eqContext :: Eq Context

contextId :: Context -> String
contextId = case _ of
  EntityRecord value -> value.id
  TaskRecord value -> value.id
  CorporaRecord value _ -> value.id
  RelayRecord value -> value.id
  _ -> ""

contextName :: Context -> String
contextName = case _ of
  EntityRecord value -> value.name
  CorporaRecord value _ -> value.name
  RelayRecord value -> value.name
  _ -> ""

contextCorpora :: Context -> X.Corpora
contextCorpora = case _ of
  CorporaRecord value _ -> value
  _ -> X.corpora D.empty

contextRevision :: Context -> Number
contextRevision = case _ of
  EntityRecord value -> value.revision
  TaskRecord value -> value.revision
  CorporaRecord value _ -> value.revision
  _ -> 0.0

contextArchived :: Context -> Boolean
contextArchived = case _ of
  EntityRecord value -> value.archived
  _ -> false

contextDeleted :: Context -> Boolean
contextDeleted = case _ of
  TaskRecord value -> value.deleted
  _ -> false

contextReady :: Context -> Boolean
contextReady = case _ of
  CorporaRecord _ ready -> ready
  _ -> false

readyContext :: Context -> Context
readyContext = case _ of
  CorporaRecord value _ -> CorporaRecord value true
  other -> other

contextConnection :: Context -> Json
contextConnection = case _ of
  RelayRecord value -> value.connection
  _ -> D.null

contextChange :: Context -> {change :: Json, saving :: Boolean, from :: String, to :: String}
contextChange = case _ of
  ChangeRecord value -> value
  _ -> {change:D.empty,saving:false,from:"",to:""}

relayContext :: Json -> Context
relayContext value = RelayRecord {id:D.s "id" value,name:D.s "name" value,connection:D.get "connection" value}

fieldsFor :: Context -> Fields
fieldsFor context = case context of
  EntityRecord value -> empty {name=value.name,role=value.role,description=value.description,lead=value.lead,members=value.members,revision=value.revision}
  TaskRecord value -> empty {title=value.title,body=value.body,assignee=value.assignee,state=X.groupStateName value.state}
  RelayRecord value -> empty {name=value.name,connection=if D.valid value.connection then D.encode value.connection else ""}
  NoticeRecord message -> empty {message=message}
  _ -> empty
  where
  empty = decode D.empty
