// jquery.greedy-navigation.js
// Keep navigation links accessible at each screen width. Place links that do not
// fit on the first row in a menu that supports the keyboard and screen readers.
// Design: the website accessibility review.
// Run after: the navigation element is available and jQuery is loaded.
// Inputs: #site-nav and its visible and additional navigation lists.
// Outputs: the displayed navigation and the menu button's expanded state.
// Layout:
// SETUP — Define the navigation elements and layout helper
// STEP 1 — Keep navigation accessible when the screen size changes
// STEP 2 — Support opening and closing the additional links

// ==================================================
// SETUP — Define the navigation elements and layout helper
// The widths record how much space is needed to restore each hidden link.
// ==================================================
var $navigation = $('#site-nav');
var $menuButton = $('#site-nav button');
var $visibleLinks = $('#site-nav .visible-links');
var $persistentTail = $visibleLinks.children('.persist.tail');
var $additionalLinks = $('#site-nav .hidden-links');
var linkWidths = [];

function updateNavigation() {
  var availableSpace = $menuButton.hasClass('hidden') ? $navigation.width() : $navigation.width() - $menuButton.width() - 30;

  if ($visibleLinks.width() > availableSpace) {
    while ($visibleLinks.width() > availableSpace && $visibleLinks.children(':not(.persist)').length > 0) {
      linkWidths.push($visibleLinks.width());
      $visibleLinks.children(':not(.persist)').last().prependTo($additionalLinks);
      availableSpace = $menuButton.hasClass('hidden') ? $navigation.width() : $navigation.width() - $menuButton.width() - 30;
      $menuButton.removeClass('hidden');
    }
  } else {
    while (linkWidths.length > 0 && availableSpace > linkWidths[linkWidths.length - 1]) {
      if ($persistentTail.length > 0) {
        $additionalLinks.children().first().insertBefore($persistentTail);
      } else {
        $additionalLinks.children().first().appendTo($visibleLinks);
      }
      linkWidths.pop();
    }

    if (linkWidths.length < 1) {
      $menuButton.addClass('hidden').removeClass('close');
      $additionalLinks.addClass('hidden');
    }
  }

  $menuButton.attr('count', linkWidths.length);
  $menuButton.attr('aria-expanded', !$additionalLinks.hasClass('hidden'));

  // Keep the page content below the fixed navigation bar.
  var navigationHeight = $('.masthead').height();
  $('body').css('padding-top', navigationHeight + 'px');
  if (window.matchMedia('(min-width: 57.8125em)').matches) {
    $('.sidebar').css('padding-top', navigationHeight + 'px');
  } else {
    $('.sidebar').css('padding-top', '');
  }
}

// ==================================================
// STEP 1 — Keep navigation accessible when the screen size changes
// Orientation events supplement resizing on browsers that provide them.
// ==================================================
$(window).on('resize', updateNavigation);
if (screen.orientation) {
  screen.orientation.addEventListener('change', updateNavigation);
}

// ==================================================
// STEP 2 — Support opening and closing the additional links
// Escape returns keyboard focus to the button after closing its menu.
// ==================================================
$menuButton.on('click', function () {
  $additionalLinks.toggleClass('hidden');
  $(this).toggleClass('close');
  $(this).attr('aria-expanded', !$additionalLinks.hasClass('hidden'));
});

$navigation.on('keydown', function (event) {
  if (event.key === 'Escape' && !$additionalLinks.hasClass('hidden')) {
    $additionalLinks.addClass('hidden');
    $menuButton.removeClass('close').attr('aria-expanded', false).trigger('focus');
  }
});

updateNavigation();
