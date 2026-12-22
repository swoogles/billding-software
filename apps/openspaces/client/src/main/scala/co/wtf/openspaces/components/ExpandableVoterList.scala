package co.wtf.openspaces.components

import com.billding.platform.client.TapOutside
import co.wtf.openspaces.Avatars
import com.raquo.laminar.api.L.*
import neotype.unwrap

import co.wtf.openspaces.{KnownPerson, Person}

/** Expandable voter list that shows GitHub avatars + names in a vertical list.
  *
  * Smoothly expands/collapses when toggled. Auto-closes when clicking outside.
  * Which one is open is up to the card it is in.
  */
object ExpandableVoterList:

  def apply(
    people: List[Person],
    expanded: Signal[Boolean],
    close: () => Unit,
    knownPeople: Signal[List[KnownPerson]],
  ): HtmlElement =
    div(
      cls := "ExpandableVoterList",
      cls <-- expanded.map(if _ then "ExpandableVoterList--expanded" else ""),
      TapOutside(expanded)(close()),
      div(
        cls := "ExpandableVoterList-content",
        children <-- knownPeople.map { users =>
          val userMap = users.map(u => u.username.toLowerCase -> u.displayName).toMap
          people.map { person =>
            val username = person.unwrap
            val displayName = userMap.getOrElse(username.toLowerCase, None).getOrElse(username)
            div(
              cls := "ExpandableVoterList-item",
              img(
                cls := "ExpandableVoterList-avatar",
                src := Avatars.url(username, 40),
                alt := username,
              ),
              span(
                cls := "ExpandableVoterList-name",
                displayName,
              ),
            )
          }
        },
      ),
    )
