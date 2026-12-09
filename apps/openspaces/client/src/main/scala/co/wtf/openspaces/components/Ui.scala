package co.wtf.openspaces.components

import com.jamesward.tailwind4s.tw

/** The Tailwind classes several views share, so a section looks the same everywhere. */
object Ui:
  /** A white panel on the page, holding one group of things. */
  val Section = tw"rounded-3xl bg-white p-4 shadow-sm ring-1 ring-night-100"
  val SectionTitle = tw"m-0 text-lg leading-snug font-bold text-night-900"
  val SectionSubtitle = tw"mt-1 mb-3 text-sm text-night-500"
  /** Where a list will be, while it's empty. */
  val EmptyNote = tw"rounded-2xl border border-dashed border-night-200 px-4 py-6 text-sm text-night-500"
  /** A column of sections. */
  val Stack = tw"flex flex-col gap-4 px-3 pt-3 pb-6"
