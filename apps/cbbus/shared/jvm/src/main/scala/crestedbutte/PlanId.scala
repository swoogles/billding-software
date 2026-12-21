package crestedbutte

private object PlanId:
  def generate(): String = java.util.UUID.randomUUID().toString
