(*---------------------------------------------------------------------------
   Copyright (c) 2019 Vincent Bernardoff. All rights reserved.
   Distributed under the ISC license, see terms at the end of the file.
  ---------------------------------------------------------------------------*)


(** The error of a parser: a message. *)
module Msg : sig
  type msg = [ `Msg of string ]
  type ('a, 'e) t = ('a, 'e) result

  val error : string -> ('a, [> msg ]) result
  val errorf : ('a, Format.formatter, unit, ('b, [> msg ]) result) format4 -> 'a
  val get_exn : ('a, msg) result -> 'a
  val of_option : none:(unit -> ('a, 'e) result) -> 'a option -> ('a, 'e) result

  module Infix : sig
    val ( >>= ) : ('a, 'e) result -> ('a -> ('b, 'e) result) -> ('b, 'e) result
    val ( >>| ) : ('a, 'e) result -> ('a -> 'b) -> ('b, 'e) result
  end
end

module type IOMIN = sig
  type t

  val t_of_sexp : Sexplib0.Sexp.t -> t

  val sexp_of_t : t -> Sexplib0.Sexp.t

  val parse : string -> (t, Msg.msg) result

  val to_string : t -> string
end

module type IO = sig
  include IOMIN

  val to_char : t -> char

  val of_char : char -> t

  val parse_exn : string -> t

  val pp_fix : Format.formatter -> t -> unit

  val pp_sexp : Format.formatter -> t -> unit

  val show : t -> string

end

module Make (T : IOMIN) : sig
  val parse_exn : string -> T.t

  val pp_fix : Format.formatter -> T.t -> unit

  val pp_sexp : Format.formatter -> T.t -> unit
end

module Ptime : sig
  include module type of Ptime with type t = Ptime.t and type span = Ptime.span

  include Base.Sexpable.S with type t := t

  val date_of_sexp : Sexplib0.Sexp.t -> date

  val sexp_of_date : date -> Sexplib0.Sexp.t

  val time_of_sexp : Sexplib0.Sexp.t -> time

  val sexp_of_time : time -> Sexplib0.Sexp.t
end

module Date : IO with type t := Ptime.date

module TZTimeOnly : IO with type t := Ptime.time

module UTCTimestamp : sig
  val parse : string -> (Ptime.t, Msg.msg) result

  val parse_exn : string -> Ptime.t

  val pp : Format.formatter -> Ptime.t -> unit
end

module YesOrNo : sig
  type t = bool [@@deriving sexp]

  include IO with type t := bool
end

module HandlInst : sig
  type t = Private | Public | Manual [@@deriving sexp]

  include IO with type t := t
end

module ExecTransType : sig
  type t = New | Cancel | Correct | Status [@@deriving sexp]

  include IO with type t := t
end

module OrdStatus : sig
  type t =
    | New
    | PartiallyFilled
    | Filled
    | DoneForDay
    | Canceled
    | Replaced
    | PendingCancel
    | Stopped
    | Rejected
    | Suspended
    | PendingNew
    | Calculated
    | Expired
    | AcceptedForBidding
    | PendingReplace
 [@@deriving hash, sexp]

  val is_working : t -> bool

  include IO with type t := t
end

module PosReqType : sig
  type t =
    | Positions
    | Trades
    | Exercises
    | Assignments
    | SettlementActivity
    | BackoutMessage
    | DeltaPositions
 [@@deriving sexp]

  include IO with type t := t
end

module PosReqResult : sig
  type t =
    | ValidRequest
    | InvalidRequest
    | NoPositionsFound
    | NotAuthorized
    | Unsupported
 [@@deriving sexp]

  include IO with type t := t
end

module OrdType : sig
  type t =
    | Market
    | Limit
    | Stop
    | StopLimit
    | MarketIfTouched
    | LimitIfTouched
 [@@deriving sexp]

  include IO with type t := t
end

module EncryptMethod : sig
  type t = Other | PKCS | DES | PKCS_DES | PGP_DES | PGP_DES_MD5 | PEM_DES_MD5
 [@@deriving sexp]

  include IO with type t := t
end

module SubscriptionRequestType : sig
  type t = Snapshot | Subscribe | Unsubscribe [@@deriving sexp]

  include IO with type t := t
end

module MDUpdateType : sig
  type t = Full | Incremental [@@deriving sexp]

  include IO with type t := t
end

module MDUpdateAction : sig
  type t = New | Change | Delete | DeleteThru | DeleteFrom | Overlay
 [@@deriving sexp]

  include IO with type t := t
end

module MDEntryType : sig
  type t = Bid | Offer | Trade [@@deriving sexp]

  include IO with type t := t
end

module Side : sig
  type t = Buy | Sell [@@deriving sexp]

  val compare : t -> t -> int

  val equal : t -> t -> bool

  include IO with type t := t
end

module TimeInForce : sig
  type t =
    | Session
    | GoodTillCancel
    | AtTheOpening
    | ImmediateOrCancel
    | FillOrKill
    | GoodTillCrossing
    | GoodTillDate
    | AtTheClose
    | GoodThroughCrossing
    | AtCrossing
    | PostOnly (* extension, not in the FIX spec: post-only orders, as Deribit and Coinbase have them *)
 [@@deriving hash, sexp]

  include IO with type t := t
end

module Version : sig
  type t = FIX of int * int | FIXT of int * int [@@deriving sexp]

  val v40 : t

  val v41 : t

  val v42 : t

  val v43 : t

  val v44 : t

  val v5 : t

  include IO with type t := t
end

module MsgType : sig
  type t =
    | Heartbeat
    | TestRequest
    | ResendRequest
    | Reject
    | SequenceReset
    | Logout
    | IOI
    | Advertisement
    | ExecutionReport
    | OrderCancelReject
    | Logon
    | NewOrderSingle
    | NewOrderList
    | OrderCancelRequest
    | OrderCancelReplaceRequest
    | OrderStatusRequest
    | MarketDataRequest
    | MarketDataSnapshotFullRefresh
    | MarketDataIncrementalRefresh
    | MarketDataRequestReject
    | SecurityListRequest
    | SecurityList
    | DerivativeSecurityListRequest
    | OrderMassStatusRequest
    | RequestForPositions
    | PositionReport
    | UserRequest
    | UserResponse
    | NewOrderBatch
    | NewOrderBatchReject
    | OrderCancelBatchRequest
    | OrderCancelBatchReject
 [@@deriving sexp]

  include IO with type t := t
end

module SessionRejectReason : sig
  type t =
    | InvalidTag
    | MissingTag
    | TagNotDefinedForThisMessage
    | UndefinedTag
    | TagWithoutValue
    | TagValueIncorrect
    | IncorrectData
    | DecryptionProblem
    | SignatureProblem
    | CompIDProblem
    | SendingTimeAccuracy
    | InvalidMsgType
    | XMLValidationError
    | InvalidVersion
    | Other
 [@@deriving sexp]

  include IO with type t := t
end

module PutOrCall : sig
  type t = Put | Call [@@deriving hash, compare, sexp]

  include IO with type t := t
end

module SecurityListRequestType : sig
  type t =
    | Symbol
    | SecurityType
    | Product
    | TradingSessionID
    | AllSecurities
    | MarketID
 [@@deriving sexp]

  include IO with type t := t
end

module SecurityRequestResult : sig
  type t = Valid [@@deriving sexp]

  include IO with type t := t
end

module SecurityType : sig
  type t =
    | Future
    | Option
    | Index
    | FxSpot
    | FxSwap
    | Repo
    | FutureCombo (* extension, not in the FIX spec: Deribit combos *)
    | OptionCombo
 [@@deriving sexp, hash, compare]

  include IO with type t := t
end

module QtyType : sig
  type t = Units | Contracts | UnitsPerTime [@@deriving sexp]

  include IO with type t := t
end

module ExecType : sig
  type t =
    | New
    | PartialFill
    | Fill
    | DoneForDay
    | Canceled
    | Replaced
    | PendingCancel
    | Stopped
    | Rejected
    | Suspended
    | PendingNew
    | Calculated
    | Expired
    | Restated
    | PendingReplace
    | Trade
    | TradeCorrect
    | TradeCancel
    | OrderStatus
    | TradeInClearingHold
    | TradeReleasedToClearing
    | TriggeredOrActivatedBySystem
    | Funding
    | Settlement
    | Insurance
    | Rebalance
    | Released
 [@@deriving sexp]

  include IO with type t := t
end

module OrdRejReason : sig
  type t =
    | Broker
    | UnknownSymbol
    | ExchangeClosed
    | OrderExceedsLimit
    | TooLateToEnter
    | UnknownOrder
    | DuplicateOrder
    | StaleOrder
 [@@deriving sexp]

  include IO with type t := t
end

module UserRequestType : sig
  type t = Logon | Logoff | ChangePassword | RequestStatus
 [@@deriving sexp]

  include IO with type t := t
end

module UserStatus : sig
  type t =
    | LoggedIn
    | LoggedOff
    | NotRecognized
    | PasswordIncorrect
    | PasswordChanged
    | Other
    | ForcedLogout
    | SessionShutdownWarning
 [@@deriving sexp]

  include IO with type t := t
end

module MassStatusReqType : sig
  type t =
    | Security
    | UnderlyingSecurity
    | Product
    | CFICode
    | SecurityType
    | TradingSession
    | AllOrders
    | PartyID
    | SecurityIssuer
    | UssuerOfUnderlyingSecurity
 [@@deriving sexp]

  include IO with type t := t
end

module MiscFeeType : sig
  type t = Regulatory | Tax | LocalCommission | ExchangeFees
 [@@deriving sexp]

  include IO with type t := t
end

module CxlRejReason : sig
  type t =
    | TooLateToCancel
    | UnknownOrder
    | BrokerExchangeOption
    | PendingCancelOrReplace
 [@@deriving sexp]

  include IO with type t := t
end

module CxlRejResponseTo : sig
  type t = OrderCancelRequest | OrderReplaceRequest [@@deriving sexp]

  include IO with type t := t
end

module ExecInst : sig
  type t =
    | ParticipateDoNotInitiate
    | DoNotIncrease
    | DoNotDecrease
    | AllOrNone
    | Fixed
    | MarkPrice
    | LastPrice
    | IndexPrice
    | Close
 [@@deriving sexp]

  val of_bits : int -> t list

  val to_bits : t list -> int

  include IO with type t := t
end

module CancelOrdersOnDisconnect : sig
  type t = All | Session [@@deriving sexp]

  include IO with type t := t
end

module LastLiquidityInd : sig
  type t = AddedLiquidity | RemovedLiquidity | LiquidityRoutedOut
 [@@deriving sexp]

  include IO with type t := t
end

module TickDirection : sig
  type t = PlusTick | ZeroPlusTick | MinusTick | ZeroMinusTick
 [@@deriving sexp]

  include IO with type t := t
end

module PegPriceType : sig
  type t =
    | LastPeg
    | MidPricePeg
    | OpeningPeg
    | MarketPeg
    | PrimaryPeg
    | FixedPeg
    | PegToVWAP
    | TrailingStopPeg
    | PegToLimitPrice
 [@@deriving sexp]

  include IO with type t := t
end

module ContingencyType : sig
  type t = OCO | OTO | OUOA | OUOP [@@deriving sexp]

  include IO with type t := t
end

module PosType : sig
  type t = TQ | IAS | IES | FIN | SOD [@@deriving sexp]

  include IO with type t := t
end

module MiscFeeBasis : sig
  type t = Absolute | PerUnit | Percentage [@@deriving sexp]

  include IO with type t := t
end

(*---------------------------------------------------------------------------
   Copyright (c) 2019 Vincent Bernardoff

   Permission to use, copy, modify, and/or distribute this software for any
   purpose with or without fee is hereby granted, provided that the above
   copyright notice and this permission notice appear in all copies.

   THE SOFTWARE IS PROVIDED "AS IS" AND THE AUTHOR DISCLAIMS ALL WARRANTIES
   WITH REGARD TO THIS SOFTWARE INCLUDING ALL IMPLIED WARRANTIES OF
   MERCHANTABILITY AND FITNESS. IN NO EVENT SHALL THE AUTHOR BE LIABLE FOR
   ANY SPECIAL, DIRECT, INDIRECT, OR CONSEQUENTIAL DAMAGES OR ANY DAMAGES
   WHATSOEVER RESULTING FROM LOSS OF USE, DATA OR PROFITS, WHETHER IN AN
   ACTION OF CONTRACT, NEGLIGENCE OR OTHER TORTIOUS ACTION, ARISING OUT OF
   OR IN CONNECTION WITH THE USE OR PERFORMANCE OF THIS SOFTWARE.
  ---------------------------------------------------------------------------*)
