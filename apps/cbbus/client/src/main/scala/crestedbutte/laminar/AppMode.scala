package crestedbutte.laminar

import zio.json.JsonCodec

enum AppMode derives JsonCodec:
  case Production, Local
