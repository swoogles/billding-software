package com.billding.school

import zio.json.*

/** One weekday on a lunch menu. `date` is ISO (2026-12-08). A no-school day has no items. */
final case class LunchDay(
  date: String,
  noSchool: Boolean = false,
  items: List[String] = Nil,
  vegetarian: Boolean = false,
  allergens: List[String] = Nil,
  note: Option[String] = None,
) derives JsonCodec

/** A month's menu as read: where it came from and what it says every day. `month` is 2026-12. */
final case class MenuInfo(month: String, sourceUrl: String, dailyNote: Option[String], readAt: String) derives JsonCodec

/** What the lunch page shows: days from yesterday on (the phone drops what's past in its own
  * time), the months they came from, and the school's menu page for finding the next one.
  */
final case class Lunch(days: List[LunchDay], menus: List[MenuInfo], menuPage: String) derives JsonCodec

/** What reading a menu found, to show the person right away. */
final case class MenuRead(month: String, schoolDays: Int, noSchoolDays: Int, warnings: List[String]) derives JsonCodec
