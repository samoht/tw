(** Tailwind CSS v4 utilities as typed values.

    A value of type {!t} is one Tailwind utility: [p 4] is [p-4] and [bg blue]
    is [bg-blue-500]. A misspelt utility is a type error, and a variant such as
    {!hover} or {!md} is a function over a list of utilities.

    {1:model Model}

    + Each utility constructor returns a value of type {!t}.
    + A set of utilities is a [t list].
    + {!to_classes} turns the list into the value of an HTML [class] attribute.
    + {!to_css} generates the stylesheet those classes need.

    Spacing takes the Tailwind scale, so [p 4] is [1rem]. A colour defaults to
    shade 500. [~shade] picks 50, a multiple of 100 up to 900, or 950 instead,
    and a higher shade is darker. [~opacity] adds transparency.

    {1:usage Example}

    {[
    let button_classes =
      to_classes
        [
          bg blue;
          text white;
          py 4;
          px 8;
          font_bold;
          rounded_md;
          hover [ bg ~shade:700 blue ];
          transition_colors;
          sm [ px 6 ];
        ]
    ]} *)

(* Bind tw's own [Cursor] and [Rule] modules before [open Cascade] shadows the
   bare names with [Cascade.Cursor] / [Cascade.Rule]. *)
module Cursor = Cursor
module Rule = Rule
open Cascade

(** {1 Core Types}

    See {{:https://tailwindcss.com/docs/colors}Colors} in the Tailwind
    documentation. *)

type t
(** The abstract type representing a single CSS style utility. *)

type color = Color.color
(** Abstract type for colors. Use color constructors like {!val-red},
    {!val-blue}, etc. Colors can have shades from 50 (lightest) to 900
    (darkest). *)

(** {1:tailwind_colors Tailwind colors}

    Base colors map to the Tailwind v4 palette (shades 50-950). Use
    [bg color shade], [text color shade], and [border_color color shade] to
    produce utilities.

    Palettes include: [black], [white], [gray], [slate], [zinc], [neutral],
    [stone], [red], [orange], [amber], [yellow], [lime], [green], [emerald],
    [teal], [cyan], [sky], [blue], [indigo], [violet], [purple], [fuchsia],
    [pink], [rose].

    For the full palette and OKLCH values, see
    {{:https://tailwindcss.com/docs/colors}Colors}. *)

(** {1 Color Constructors} *)

val black : color
(** [black] is Tailwind black palette. See {!tailwind_colors}. *)

val white : color
(** [white] is Tailwind white palette. See {!tailwind_colors}. *)

val gray : color
(** [gray] is Tailwind gray palette. See {!tailwind_colors}. *)

val slate : color
(** [slate] is Tailwind slate palette. See {!tailwind_colors}. *)

val zinc : color
(** [zinc] is Tailwind zinc palette. See {!tailwind_colors}. *)

val neutral : color
(** [neutral] is Tailwind neutral palette. See {!tailwind_colors}. *)

val stone : color
(** [stone] is Tailwind stone palette. See {!tailwind_colors}. *)

val red : color
(** [red] is Tailwind red palette. See {!tailwind_colors}. *)

val orange : color
(** [orange] is Tailwind orange palette. See {!tailwind_colors}. *)

val amber : color
(** [amber] is Tailwind amber palette. See {!tailwind_colors}. *)

val yellow : color
(** [yellow] is Tailwind yellow palette. See {!tailwind_colors}. *)

val lime : color
(** [lime] is Tailwind lime palette. See {!tailwind_colors}. *)

val green : color
(** [green] is Tailwind green palette. See {!tailwind_colors}. *)

val emerald : color
(** [emerald] is Tailwind emerald palette. See {!tailwind_colors}. *)

val teal : color
(** [teal] is Tailwind teal palette. See {!tailwind_colors}. *)

val cyan : color
(** [cyan] is Tailwind cyan palette. See {!tailwind_colors}. *)

val sky : color
(** [sky] is Tailwind sky palette. See {!tailwind_colors}. *)

val blue : color
(** [blue] is Tailwind blue palette. See {!tailwind_colors}. *)

val indigo : color
(** [indigo] is Tailwind indigo palette. See {!tailwind_colors}. *)

val violet : color
(** [violet] is Tailwind violet palette. See {!tailwind_colors}. *)

val purple : color
(** [purple] is Tailwind purple palette. See {!tailwind_colors}. *)

val fuchsia : color
(** [fuchsia] is Tailwind fuchsia palette. See {!tailwind_colors}. *)

val pink : color
(** [pink] is Tailwind pink palette. See {!tailwind_colors}. *)

val rose : color
(** [rose] is Tailwind rose palette. See {!tailwind_colors}. *)

val hex : string -> color
(** [hex s] is the custom color the hex string [s] spells. The [#] prefix is
    optional.

    Examples:
    - [hex "#1da1f2"] - Twitter blue with # prefix.
    - [hex "ff5733"] - Orange without # prefix.
    - [hex "#f0f"] - 3-character hex codes are supported. *)

val rgb : int -> int -> int -> color
(** [rgb r g b] is the custom color with red [r], green [g] and blue [b], each
    in \[[0];[255]\].

    For example [rgb 29 161 242] is Twitter blue and [rgb 255 87 51] is orange.

    @raise Invalid_argument if a channel is outside \[[0];[255]\]. *)

(** {1 Base Styles} *)

(** {2 Preflight}

    See {{:https://tailwindcss.com/docs/preflight}Preflight} in the Tailwind
    documentation. *)

(** Preflight provides Tailwind's base CSS reset. It is included automatically
    when generating full CSS with this library. *)

val preflight :
  ?theme:Scheme.t -> ?placeholder_supports:Css.t -> ?forms:bool -> unit -> Css.t
(** [preflight ?theme ?placeholder_supports ?forms ()] is Tailwind's Preflight
    base reset, reading the [--default-*] font tokens through [theme] (default
    {!Scheme.default}).

    Use this to compose the base reset manually when needed. When using
    {!to_css} with [~base:true] (the default), the base reset is already
    included.

    If [forms] is [true], omits webkit datetime rules that the forms plugin
    provides (display:inline-flex and fields-wrapper padding) to avoid
    duplicates.

    Usage:
    - [Css.stylesheet (preflight () |> List.map (fun r -> Css.Rule r))]
    - Combine with {!to_css} output for a full stylesheet. *)

(** {1 Layout} *)

(** {2 Aspect Ratio}

    See {{:https://tailwindcss.com/docs/aspect-ratio}Aspect Ratio} in the
    Tailwind documentation. *)

val aspect_auto : t
(** [aspect_auto] sets automatic aspect ratio based on content or CSS rules. *)

val aspect_square : t
(** [aspect_square] sets a square 1:1 aspect ratio. *)

val aspect_video : t
(** [aspect_video] sets a 16:9 aspect ratio. *)

val aspect_ratio : int -> int -> t
(** [aspect_ratio w h] maintains element proportions of [w:h]. *)

(** {2 Columns}

    See {{:https://tailwindcss.com/docs/columns}Columns} in the Tailwind
    documentation. *)

val columns : int -> t
(** [columns n] sets [column-count: n] for multi-column layout. *)

val columns_auto : t
(** [columns_auto] sets [column-count: auto]. *)

val columns_3xs : t
(** [columns_3xs] sets [column-width] to the [--container-3xs] size. *)

val columns_2xs : t
(** [columns_2xs] sets [column-width] to the [--container-2xs] size. *)

val columns_xs : t
(** [columns_xs] sets [column-width] to the [--container-xs] size. *)

val columns_sm : t
(** [columns_sm] sets [column-width] to the [--container-sm] size. *)

val columns_md : t
(** [columns_md] sets [column-width] to the [--container-md] size. *)

val columns_lg : t
(** [columns_lg] sets [column-width] to the [--container-lg] size. *)

val columns_xl : t
(** [columns_xl] sets [column-width] to the [--container-xl] size. *)

val columns_2xl : t
(** [columns_2xl] sets [column-width] to the [--container-2xl] size. *)

val columns_3xl : t
(** [columns_3xl] sets [column-width] to the [--container-3xl] size. *)

val columns_4xl : t
(** [columns_4xl] sets [column-width] to the [--container-4xl] size. *)

val columns_5xl : t
(** [columns_5xl] sets [column-width] to the [--container-5xl] size. *)

val columns_6xl : t
(** [columns_6xl] sets [column-width] to the [--container-6xl] size. *)

val columns_7xl : t
(** [columns_7xl] sets [column-width] to the [--container-7xl] size. *)

(** {2 Break After}

    See {{:https://tailwindcss.com/docs/break-after}Break After} in the Tailwind
    documentation. *)

val break_after_auto : t
(** [break_after_auto] sets [break-after: auto]. *)

val break_after_avoid : t
(** [break_after_avoid] sets [break-after: avoid]. *)

val break_after_all : t
(** [break_after_all] sets [break-after: all]. *)

val break_after_avoid_page : t
(** [break_after_avoid_page] sets [break-after: avoid-page]. *)

val break_after_page : t
(** [break_after_page] sets [break-after: page]. *)

val break_after_left : t
(** [break_after_left] sets [break-after: left]. *)

val break_after_right : t
(** [break_after_right] sets [break-after: right]. *)

val break_after_column : t
(** [break_after_column] sets [break-after: column]. *)

(** {2 Break Before}

    See {{:https://tailwindcss.com/docs/break-before}Break Before} in the
    Tailwind documentation. *)

val break_before_auto : t
(** [break_before_auto] sets [break-before: auto]. *)

val break_before_avoid : t
(** [break_before_avoid] sets [break-before: avoid]. *)

val break_before_all : t
(** [break_before_all] sets [break-before: all]. *)

val break_before_avoid_page : t
(** [break_before_avoid_page] sets [break-before: avoid-page]. *)

val break_before_page : t
(** [break_before_page] sets [break-before: page]. *)

val break_before_left : t
(** [break_before_left] sets [break-before: left]. *)

val break_before_right : t
(** [break_before_right] sets [break-before: right]. *)

val break_before_column : t
(** [break_before_column] sets [break-before: column]. *)

(** {2 Break Inside}

    See {{:https://tailwindcss.com/docs/break-inside}Break Inside} in the
    Tailwind documentation. *)

val break_inside_auto : t
(** [break_inside_auto] sets [break-inside: auto]. *)

val break_inside_avoid : t
(** [break_inside_avoid] sets [break-inside: avoid]. *)

val break_inside_avoid_page : t
(** [break_inside_avoid_page] sets [break-inside: avoid-page]. *)

val break_inside_avoid_column : t
(** [break_inside_avoid_column] sets [break-inside: avoid-column]. *)

(** {2 Box Decoration Break}

    See
    {{:https://tailwindcss.com/docs/box-decoration-break}Box Decoration Break}
    in the Tailwind documentation. *)

val box_decoration_clone : t
(** [box_decoration_clone] replicates the element's box decoration across
    fragment boxes. *)

val box_decoration_slice : t
(** [box_decoration_slice] slices the box decoration across fragment boxes. *)

(** {2 Display}

    See {{:https://tailwindcss.com/docs/display}Display} in the Tailwind
    documentation. *)

val block : t
(** [block] makes the element a block; it takes full width and stacks
    vertically. Default for div, p, h1-h6. *)

val inline : t
(** [inline] makes the element inline; it flows with text and its width is based
    on content. Default for span, a, strong. *)

val inline_block : t
(** [inline_block] flows inline but can have width/height like a block. *)

val table : t
(** [table] makes the element behave like a <table> element. *)

val hidden : t
(** [hidden] completely hides the element; no space is reserved and screen
    readers skip it. Use {!val-sr_only} to hide visually but keep accessible. *)

(** {2 Float}

    See {{:https://tailwindcss.com/docs/float}Float} in the Tailwind
    documentation. *)

val float_left : t
(** [float_left] sets [float: left]. *)

val float_right : t
(** [float_right] sets [float: right]. *)

val float_none : t
(** [float_none] sets [float: none]. *)

val float_start : t
(** [float_start] sets [float: inline-start]. *)

val float_end : t
(** [float_end] sets [float: inline-end]. *)

(** {2 Clear}

    See {{:https://tailwindcss.com/docs/clear}Clear} in the Tailwind
    documentation. *)

val clear_left : t
(** [clear_left] clears left floats. *)

val clear_right : t
(** [clear_right] clears right floats. *)

val clear_none : t
(** [clear_none] does not clear floats. *)

val clear_both : t
(** [clear_both] clears floats on both sides. *)

val clear_start : t
(** [clear_start] clears inline-start floats. *)

val clear_end : t
(** [clear_end] clears inline-end floats. *)

(** {2 Isolation}

    See {{:https://tailwindcss.com/docs/isolation}Isolation} in the Tailwind
    documentation. *)

val isolate : t
(** [isolate] sets [isolation: isolate], which gives the element its own
    stacking context, so z-index values inside it do not interleave with
    elements outside it. *)

(** {2 Object Fit}

    See {{:https://tailwindcss.com/docs/object-fit}Object Fit} in the Tailwind
    documentation. *)

val object_contain : t
(** [object_contain] scales image to fit container while preserving aspect
    ratio. The entire image will be visible but may have empty space. *)

val object_cover : t
(** [object_cover] scales image to cover the entire container while preserving
    aspect ratio. Parts of the image may be clipped to fill the container. *)

val object_fill : t
(** [object_fill] stretches image to fill container, ignoring aspect ratio. May
    cause distortion. *)

val object_none : t
(** [object_none] keeps the image's original size; it may overflow or underflow
    the container. *)

val object_scale_down : t
(** [object_scale_down] scales down only if the image is larger than the
    container; otherwise uses the original size. *)

(** {2 Object Position}

    See {{:https://tailwindcss.com/docs/object-position}Object Position} in the
    Tailwind documentation. *)

val object_top : t
(** [object_top] sets object position to top. *)

val object_right : t
(** [object_right] sets object position to right. *)

val object_bottom : t
(** [object_bottom] sets object position to bottom. *)

val object_left : t
(** [object_left] sets object position to left. *)

val object_center : t
(** [object_center] sets object position to center. *)

(** {2 Overflow}

    See {{:https://tailwindcss.com/docs/overflow}Overflow} in the Tailwind
    documentation. *)

val overflow_auto : t
(** [overflow_auto] uses automatic overflow handling. *)

val overflow_hidden : t
(** [overflow_hidden] clips content that exceeds container bounds (no
    scrolling). *)

val overflow_visible : t
(** [overflow_visible] allows content to extend beyond container bounds
    (default). *)

val overflow_scroll : t
(** [overflow_scroll] always shows scrollbars even if content fits. *)

val overflow_x_auto : t
(** [overflow_x_auto] uses automatic horizontal overflow. *)

val overflow_x_hidden : t
(** [overflow_x_hidden] hides horizontal overflow. *)

val overflow_x_visible : t
(** [overflow_x_visible] shows horizontal overflow. *)

val overflow_x_scroll : t
(** [overflow_x_scroll] always shows a horizontal scrollbar. *)

val overflow_y_auto : t
(** [overflow_y_auto] uses automatic vertical overflow. *)

val overflow_y_hidden : t
(** [overflow_y_hidden] hides vertical overflow. *)

val overflow_y_visible : t
(** [overflow_y_visible] shows vertical overflow. *)

val overflow_y_scroll : t
(** [overflow_y_scroll] always shows a vertical scrollbar. *)

(** {2 Overscroll Behavior}

    See {{:https://tailwindcss.com/docs/overscroll-behavior}Overscroll Behavior}
    in the Tailwind documentation. *)

val overscroll_auto : t
(** [overscroll_auto] uses default scroll chaining behavior. *)

val overscroll_contain : t
(** [overscroll_contain] prevents scroll chaining to parent elements. *)

val overscroll_none : t
(** [overscroll_none] prevents scroll chaining and overscroll effects. *)

val overscroll_x_auto : t
(** [overscroll_x_auto] uses default horizontal overscroll behavior. *)

val overscroll_x_contain : t
(** [overscroll_x_contain] prevents horizontal scroll chaining. *)

val overscroll_x_none : t
(** [overscroll_x_none] prevents horizontal scroll chaining and effects. *)

val overscroll_y_auto : t
(** [overscroll_y_auto] uses default vertical overscroll behavior. *)

val overscroll_y_contain : t
(** [overscroll_y_contain] prevents vertical scroll chaining. *)

val overscroll_y_none : t
(** [overscroll_y_none] prevents vertical scroll chaining and effects. *)

(** {2 Overflow Wrap}

    See {{:https://tailwindcss.com/docs/overflow-wrap}Overflow Wrap} in the
    Tailwind documentation. *)

val wrap_normal : t
(** [wrap_normal] uses default word wrapping behavior. *)

val wrap_break_word : t
(** [wrap_break_word] breaks words to prevent overflow. *)

val wrap_anywhere : t
(** [wrap_anywhere] breaks at any character to prevent overflow. *)

(** {2 Box Sizing}

    See {{:https://tailwindcss.com/docs/box-sizing}Box Sizing} in the Tailwind
    documentation. *)

val box_border : t
(** [box_border] includes borders and padding in the element's size. *)

val box_content : t
(** [box_content] excludes borders and padding from the element's size. *)

(** {2 Position}

    See {{:https://tailwindcss.com/docs/position}Position} in the Tailwind
    documentation. *)

val static : t
(** [static] uses normal document flow positioning. Ignores
    top/right/bottom/left properties. *)

val relative : t
(** [relative] positions relative to the element's normal position. You can use
    top/right/bottom/left to nudge from the original spot. Creates positioning
    context for absolute children. *)

val absolute : t
(** [absolute] removes from normal flow and positions relative to the nearest
    positioned parent. Use with top/right/bottom/left for exact placement.

    Example:
    {[
    let badge_container = to_classes [ relative ]
    let badge = to_classes [ absolute; top (-2); right (-2) ]
    ]} *)

val fixed : t
(** [fixed] is like {!val-absolute} but relative to the viewport; it stays in
    place when scrolling. *)

val sticky : t
(** [sticky] scrolls normally until it reaches a viewport edge, then sticks.
    Great for table headers and sidebars that follow scroll. *)

(** {2 Top / Right / Bottom / Left}

    See
    {{:https://tailwindcss.com/docs/top-right-bottom-left}Top / Right / Bottom /
     Left} in the Tailwind documentation. *)

val inset_0 : t
(** [inset_0] sets all inset values to 0. *)

val inset_x : int -> t
(** [inset_x n] sets horizontal inset (left and right). *)

val inset_x' : float -> t
(** [inset_x' n] is {!inset_x} for a half-step scale value. *)

val inset_x_0 : t
(** [inset_x_0] sets left and right to 0. *)

val inset_y : int -> t
(** [inset_y n] sets vertical inset (top and bottom). *)

val inset_y' : float -> t
(** [inset_y' n] is {!inset_y} for a half-step scale value. *)

val inset_y_0 : t
(** [inset_y_0] sets top and bottom to 0. *)

val top : int -> t
(** [top n] sets top position value. *)

val top' : float -> t
(** [top' n] is {!top} for a half-step scale value (e.g. [top' 0.5] for
    [top-0.5]). *)

val right : int -> t
(** [right n] sets right position value. *)

val right' : float -> t
(** [right' n] is {!right} for a half-step scale value. *)

val bottom : int -> t
(** [bottom n] sets bottom position value. *)

val bottom' : float -> t
(** [bottom' n] is {!bottom} for a half-step scale value. *)

val left : int -> t
(** [left n] sets left position value. *)

val left' : float -> t
(** [left' n] is {!left} for a half-step scale value. *)

val inset : int -> t
(** [inset n] sets all position offsets (top, right, bottom, left) to the same
    value. *)

val inset' : float -> t
(** [inset' n] is {!inset} for a half-step scale value. *)

val top_1_2 : t
(** [top_1_2] positions the element at 50% from the top. *)

val left_1_2 : t
(** [left_1_2] positions the element at 50% from the left. *)

(** {2 Visibility}

    See {{:https://tailwindcss.com/docs/visibility}Visibility} in the Tailwind
    documentation. *)

val visible : t
(** [visible] sets [visibility: visible]. *)

val invisible : t
(** [invisible] sets [visibility: hidden] while preserving layout space. *)

val collapse : t
(** [collapse] sets [visibility: collapse]. *)

(** {2 Z-Index}

    See {{:https://tailwindcss.com/docs/z-index}Z-Index} in the Tailwind
    documentation. *)

val z : int -> t
(** [z n] controls stacking order - higher numbers appear on top.

    Common values:
    - [z 0]: Default layer
    - [z 10]: Dropdowns, tooltips
    - [z 20]: Modals
    - [z 30]: Notifications
    - [z 40]: Critical overlays
    - [z 50]: Maximum (use sparingly)

    Negative values like [z (-1)] place elements behind others. *)

(** {1 Flexbox & Grid} *)

(** {2 Flex Basis}

    See {{:https://tailwindcss.com/docs/flex-basis}Flex Basis} in the Tailwind
    documentation. *)

val basis_0 : t
(** [basis_0] sets flex-basis to 0. *)

val basis_1 : t
(** [basis_1] sets flex-basis to 0.25rem. *)

val basis_auto : t
(** [basis_auto] sets flex-basis to auto. *)

val basis_full : t
(** [basis_full] sets flex-basis to 100%. *)

(** {2 Flex Direction}

    See {{:https://tailwindcss.com/docs/flex-direction}Flex Direction} in the
    Tailwind documentation. *)

val flex_row : t
(** [flex_row] arranges flex items horizontally (left to right). This is the
    default for flex containers. *)

val flex_row_reverse : t
(** [flex_row_reverse] arranges flex items horizontally but reversed (right to
    left). *)

val flex_col : t
(** [flex_col] stacks flex items vertically (top to bottom). Changes the main
    axis to vertical. *)

val flex_col_reverse : t
(** [flex_col_reverse] stacks flex items vertically but reversed (bottom to
    top). *)

(** {2 Flex Wrap}

    See {{:https://tailwindcss.com/docs/flex-wrap}Flex Wrap} in the Tailwind
    documentation. *)

val flex_wrap : t
(** [flex_wrap] allows flex items to wrap onto multiple lines. *)

val flex_wrap_reverse : t
(** [flex_wrap_reverse] wraps flex items in reverse order. *)

val flex_nowrap : t
(** [flex_nowrap] prevents flex items from wrapping. *)

(** {2 Flex}

    See {{:https://tailwindcss.com/docs/flex}Flex} in the Tailwind
    documentation. *)

val flex : t
(** [flex] sets [display: flex], making the element a flex container whose
    children are laid out along one axis.

    Example:
    {[
    let nav_item = to_classes [ flex; items_center; gap 4 ]
    ]} *)

val inline_flex : t
(** [inline_flex] is like {!val-flex} but the container itself is inline. *)

val flex_1 : t
(** [flex_1] item grows and shrinks as needed, ignoring initial size. Perfect
    for elements that should fill available space equally.

    Example:
    {[
    let columns = to_classes [ flex ]
    let column = to_classes [ flex_1 ]
    ]} *)

val flex_auto : t
(** [flex_auto] item grows and shrinks but considers its content size. Good for
    text that should expand but not squish too much. *)

val flex_initial : t
(** [flex_initial] item can shrink but will not grow beyond its content. Default
    flex behavior. *)

val flex_none : t
(** [flex_none] keeps the item at its natural size; it will not grow or shrink.
    Use for fixed-size elements like icons or buttons. *)

(** {2 Flex Grow}

    See {{:https://tailwindcss.com/docs/flex-grow}Flex Grow} in the Tailwind
    documentation. *)

val flex_grow : t
(** [flex_grow] allows the flex item to grow. *)

val flex_grow_0 : t
(** [flex_grow_0] prevents the flex item from growing. *)

(** {2 Flex Shrink}

    See {{:https://tailwindcss.com/docs/flex-shrink}Flex Shrink} in the Tailwind
    documentation. *)

val flex_shrink : t
(** [flex_shrink] allows the flex item to shrink. *)

val flex_shrink_0 : t
(** [flex_shrink_0] prevents the flex item from shrinking. *)

(** {2 Order}

    See {{:https://tailwindcss.com/docs/order}Order} in the Tailwind
    documentation. *)

val order : int -> t
(** [order n] sets order to n. *)

val order_first : t
(** [order_first] sets order to minimum value. *)

val order_last : t
(** [order_last] sets order to maximum value. *)

val order_none : t
(** [order_none] sets order to 0. *)

val grid : t
(** [grid] sets [display: grid], making the element a grid container that lays
    out its children in rows and columns. *)

val inline_grid : t
(** [inline_grid] is like {!val-grid} but the container itself is inline. *)

(** {2 Grid Template Columns}

    See
    {{:https://tailwindcss.com/docs/grid-template-columns}Grid Template Columns}
    in the Tailwind documentation. *)

val grid_cols : int -> t
(** [grid_cols n] sets the grid template to [n] equal columns. *)

val grid_cols_none : t
(** [grid_cols_none] removes grid template columns. *)

val grid_cols_subgrid : t
(** [grid_cols_subgrid] uses subgrid for columns. *)

(** {2 Grid Column}

    See {{:https://tailwindcss.com/docs/grid-column}Grid Column} in the Tailwind
    documentation. *)

val col_auto : t
(** [col_auto] sets grid-column to auto. *)

val col_span : int -> t
(** [col_span n] makes element span n columns. *)

val col_span_full : t
(** [col_span_full] spans all columns. *)

val col_start : int -> t
(** [col_start n] starts at column line n. *)

val col_start_auto : t
(** [col_start_auto] auto-places column start. *)

val col_end : int -> t
(** [col_end n] ends at column line [n]. *)

val col_end_auto : t
(** [col_end_auto] auto-places column end. *)

(** {2 Grid Template Rows}

    See {{:https://tailwindcss.com/docs/grid-template-rows}Grid Template Rows}
    in the Tailwind documentation. *)

val grid_rows : int -> t
(** [grid_rows n] sets the grid template to [n] equal rows. *)

val grid_rows_none : t
(** [grid_rows_none] removes grid template rows. *)

val grid_rows_subgrid : t
(** [grid_rows_subgrid] uses subgrid for rows. *)

(** {2 Grid Row}

    See {{:https://tailwindcss.com/docs/grid-row}Grid Row} in the Tailwind
    documentation. *)

val row_auto : t
(** [row_auto] sets grid-row to auto. *)

val row_span : int -> t
(** [row_span n] makes element span n rows. *)

val row_span_full : t
(** [row_span_full] spans all rows. *)

val row_start : int -> t
(** [row_start n] starts at row line n. *)

val row_start_auto : t
(** [row_start_auto] auto-places row start. *)

val row_end : int -> t
(** [row_end n] ends at row line n. *)

val row_end_auto : t
(** [row_end_auto] auto-places row end. *)

(** {2 Grid Auto Flow}

    See {{:https://tailwindcss.com/docs/grid-auto-flow}Grid Auto Flow} in the
    Tailwind documentation. *)

val grid_flow_row : t
(** [grid_flow_row] sets auto-placement to fill rows. *)

val grid_flow_col : t
(** [grid_flow_col] sets auto-placement to fill columns. *)

val grid_flow_dense : t
(** [grid_flow_dense] uses dense packing algorithm. *)

val grid_flow_row_dense : t
(** [grid_flow_row_dense] fills rows with dense packing. *)

val grid_flow_col_dense : t
(** [grid_flow_col_dense] fills columns with dense packing. *)

(** {2 Grid Auto Columns}

    See {{:https://tailwindcss.com/docs/grid-auto-columns}Grid Auto Columns} in
    the Tailwind documentation. *)

val auto_cols_auto : t
(** [auto_cols_auto] sets implicit columns to auto. *)

val auto_cols_min : t
(** [auto_cols_min] sets implicit columns to min-content. *)

val auto_cols_max : t
(** [auto_cols_max] sets implicit columns to max-content. *)

val auto_cols_fr : t
(** [auto_cols_fr] sets implicit columns to 1fr. *)

(** {2 Grid Auto Rows}

    See {{:https://tailwindcss.com/docs/grid-auto-rows}Grid Auto Rows} in the
    Tailwind documentation. *)

val auto_rows_auto : t
(** [auto_rows_auto] sets implicit rows to auto. *)

val auto_rows_min : t
(** [auto_rows_min] sets implicit rows to min-content. *)

val auto_rows_max : t
(** [auto_rows_max] sets implicit rows to max-content. *)

val auto_rows_fr : t
(** [auto_rows_fr] sets implicit rows to 1fr. *)

(** {2 Gap}

    See {{:https://tailwindcss.com/docs/gap}Gap} in the Tailwind documentation.
*)

val gap : int -> t
(** [gap n] sets spacing between items in flex/grid containers using Tailwind
    scale. More modern and flexible than using margins on children.

    Example:
    {[
    let button_row = to_classes [ flex; gap 4 ]
    ]} *)

val gap' : float -> t
(** [gap' n] is {!gap} for a half-step scale value (e.g. [gap' 0.5] for
    [gap-0.5]). *)

val gap_x : int -> t
(** [gap_x n] sets only horizontal gaps in flex/grid containers. *)

val gap_x' : float -> t
(** [gap_x' n] is {!gap_x} for a half-step scale value. *)

val gap_y : int -> t
(** [gap_y n] sets only vertical gaps in flex/grid containers. *)

val gap_y' : float -> t
(** [gap_y' n] is {!gap_y} for a half-step scale value. *)

val gap_px : t
(** [gap_px] sets 1px gap between items. *)

val gap_full : t
(** [gap_full] sets 100% gap between items. *)

(** {2 Justify Content}

    See {{:https://tailwindcss.com/docs/justify-content}Justify Content} in the
    Tailwind documentation. *)

val justify_start : t
(** [justify_start] aligns content to the start of the container. *)

val justify_end : t
(** [justify_end] aligns content to the end of the container. *)

val justify_center : t
(** [justify_center] centers content in the container. *)

val justify_between : t
(** [justify_between] distributes items evenly with first item at start and last
    at end. *)

val justify_around : t
(** [justify_around] distributes items evenly with equal space around each item.
*)

val justify_evenly : t
(** [justify_evenly] distributes items evenly with equal space between them. *)

(** {2 Justify Items}

    See {{:https://tailwindcss.com/docs/justify-items}Justify Items} in the
    Tailwind documentation. *)

val justify_items_start : t
(** [justify_items_start] justifies items to start. *)

val justify_items_end : t
(** [justify_items_end] justifies items to end. *)

val justify_items_center : t
(** [justify_items_center] centers items. *)

val justify_items_stretch : t
(** [justify_items_stretch] stretches items. *)

(** {2 Justify Self}

    See {{:https://tailwindcss.com/docs/justify-self}Justify Self} in the
    Tailwind documentation. *)

val justify_self_auto : t
(** [justify_self_auto] uses the default justification. *)

val justify_self_start : t
(** [justify_self_start] justifies item to the start. *)

val justify_self_end : t
(** [justify_self_end] justifies item to the end. *)

val justify_self_center : t
(** [justify_self_center] centers the item. *)

val justify_self_stretch : t
(** [justify_self_stretch] stretches the item. *)

(** {2 Align Content}

    See {{:https://tailwindcss.com/docs/align-content}Align Content} in the
    Tailwind documentation. *)

val content_start : t
(** [content_start] aligns lines/rows to the start of the container's cross
    axis. For flex containers with multiple lines or grid containers with
    multiple rows. *)

val content_end : t
(** [content_end] aligns lines/rows to the end of the container's cross axis. *)

val content_center : t
(** [content_center] centers lines/rows along the container's cross axis. *)

val content_between : t
(** [content_between] distributes lines/rows evenly: first at start, last at
    end. *)

val content_around : t
(** [content_around] distributes lines/rows evenly with equal space around each.
*)

val content_evenly : t
(** [content_evenly] distributes lines/rows evenly with equal space between and
    around all. *)

val content_stretch : t
(** [content_stretch] stretches lines/rows to fill the container's cross axis.
*)

(** {2 Align Items}

    See {{:https://tailwindcss.com/docs/align-items}Align Items} in the Tailwind
    documentation. *)

val items_start : t
(** [items_start] aligns items to the start of the cross axis. *)

val items_end : t
(** [items_end] aligns items to the end of the cross axis. *)

val items_center : t
(** [items_center] centers items along the cross axis. *)

val items_baseline : t
(** [items_baseline] aligns items along their text baseline. *)

val items_stretch : t
(** [items_stretch] stretches items to fill the cross axis (default). *)

(** {2 Align Self}

    See {{:https://tailwindcss.com/docs/align-self}Align Self} in the Tailwind
    documentation. *)

val self_auto : t
(** [self_auto] uses parent's align-items value (default). *)

val self_start : t
(** [self_start] aligns the item to the start of the container's cross axis. *)

val self_end : t
(** [self_end] aligns the item to the end of the container's cross axis. *)

val self_center : t
(** [self_center] centers the item along the container's cross axis. *)

val self_baseline : t
(** [self_baseline] aligns the item along the text baseline. *)

val self_stretch : t
(** [self_stretch] stretches the item to fill the container's cross axis. *)

(** {2 Place Content}

    See {{:https://tailwindcss.com/docs/place-content}Place Content} in the
    Tailwind documentation. *)

val place_content_start : t
(** [place_content_start] aligns content to start in both axes. Shorthand for
    align-content and justify-content. *)

val place_content_end : t
(** [place_content_end] aligns content to end in both axes. *)

val place_content_center : t
(** [place_content_center] centers content in both axes. Perfect for centering
    grid content. *)

val place_content_between : t
(** [place_content_between] distributes content with space between in both axes.
*)

val place_content_around : t
(** [place_content_around] distributes content with space around in both axes.
*)

val place_content_evenly : t
(** [place_content_evenly] distributes content evenly in both axes. *)

val place_content_stretch : t
(** [place_content_stretch] stretches content to fill both axes. *)

(** {2 Place Items}

    See {{:https://tailwindcss.com/docs/place-items}Place Items} in the Tailwind
    documentation. *)

val place_items_start : t
(** [place_items_start] aligns items to start in both axes. Shorthand for
    align-items and justify-items. *)

val place_items_end : t
(** [place_items_end] aligns items to end in both axes. *)

val place_items_center : t
(** [place_items_center] centers items in both axes. Common for centering grid
    items. *)

val place_items_stretch : t
(** [place_items_stretch] stretches items to fill both axes (default). *)

(** {2 Place Self}

    See {{:https://tailwindcss.com/docs/place-self}Place Self} in the Tailwind
    documentation. *)

val place_self_auto : t
(** [place_self_auto] uses parent's place-items value. Shorthand for align-self
    and justify-self. *)

val place_self_start : t
(** [place_self_start] aligns to start in both axes. *)

val place_self_end : t
(** [place_self_end] aligns to end in both axes. *)

val place_self_center : t
(** [place_self_center] centers in both axes. *)

val place_self_stretch : t
(** [place_self_stretch] stretches to fill both axes. *)

(** {1 Spacing} *)

(** {2 Padding}

    See {{:https://tailwindcss.com/docs/padding}Padding} in the Tailwind
    documentation. *)

val p : int -> t
(** [p n] sets padding (inner spacing) on all sides using Tailwind scale (n x
    0.25rem).

    Examples:
    - [p 4]: 1rem padding on all sides
    - [p 0]: Remove all padding
    - [p 8]: 2rem padding on all sides. *)

val p' : float -> t
(** [p' n] is {!p} for a half-step scale value (e.g. [p' 0.5] for [p-0.5]). *)

val px : int -> t
(** [px n] sets horizontal padding (left and right). Common for buttons and
    cards to have more horizontal than vertical padding. *)

val px' : float -> t
(** [px' n] is {!px} for a half-step scale value. *)

val py : int -> t
(** [py n] sets vertical padding (top and bottom). Often smaller than horizontal
    padding for better proportions. *)

val py' : float -> t
(** [py' n] is {!py} for a half-step scale value. *)

val pt : int -> t
(** [pt n] sets top padding. *)

val pt' : float -> t
(** [pt' n] is {!pt} for a half-step scale value. *)

val pr : int -> t
(** [pr n] sets right padding. *)

val pr' : float -> t
(** [pr' n] is {!pr} for a half-step scale value. *)

val pb : int -> t
(** [pb n] sets bottom padding. *)

val pb' : float -> t
(** [pb' n] is {!pb} for a half-step scale value. *)

val pl : int -> t
(** [pl n] sets left padding. *)

val pl' : float -> t
(** [pl' n] is {!pl} for a half-step scale value. *)

val p_px : t
(** [p_px] sets 1px padding on all sides. *)

val p_full : t
(** [p_full] sets 100% padding on all sides. *)

val px_px : t
(** [px_px] sets 1px horizontal padding. *)

val px_full : t
(** [px_full] sets 100% horizontal padding. *)

val py_px : t
(** [py_px] sets 1px vertical padding. *)

val py_full : t
(** [py_full] sets 100% vertical padding. *)

val pt_px : t
(** [pt_px] sets 1px top padding. *)

val pt_full : t
(** [pt_full] sets 100% top padding. *)

val pr_px : t
(** [pr_px] sets 1px right padding. *)

val pr_full : t
(** [pr_full] sets 100% right padding. *)

val pb_px : t
(** [pb_px] sets 1px bottom padding. *)

val pb_full : t
(** [pb_full] sets 100% bottom padding. *)

val pl_px : t
(** [pl_px] sets 1px left padding. *)

val pl_full : t
(** [pl_full] sets 100% left padding. *)

(** {2 Margin}

    See {{:https://tailwindcss.com/docs/margin}Margin} in the Tailwind
    documentation. *)

val m : int -> t
(** [m n] sets margin (outer spacing) on all sides using Tailwind scale (n x
    0.25rem).

    Examples:
    - [m 4]: 1rem margin on all sides
    - [m 0]: Remove all margins. *)

val m' : float -> t
(** [m' n] is {!m} for a half-step scale value (e.g. [m' 0.5] for [m-0.5]). *)

val mx : int -> t
(** [mx n] sets horizontal margin (left and right). *)

val mx' : float -> t
(** [mx' n] is {!mx} for a half-step scale value. *)

val my : int -> t
(** [my n] sets vertical margin (top and bottom). Useful for spacing between
    sections. *)

val my' : float -> t
(** [my' n] is {!my} for a half-step scale value. *)

val mt : int -> t
(** [mt n] sets top margin. *)

val mt' : float -> t
(** [mt' n] is {!mt} for a half-step scale value. *)

val mr : int -> t
(** [mr n] sets right margin. *)

val mr' : float -> t
(** [mr' n] is {!mr} for a half-step scale value. *)

val mb : int -> t
(** [mb n] sets bottom margin. *)

val mb' : float -> t
(** [mb' n] is {!mb} for a half-step scale value. *)

val ml : int -> t
(** [ml n] sets left margin. *)

val ml' : float -> t
(** [ml' n] is {!ml} for a half-step scale value. *)

val m_auto : t
(** [m_auto] sets auto margins on all sides (centers if width is defined). *)

val mx_auto : t
(** [mx_auto] centers block elements horizontally. Very commonly used. *)

val my_auto : t
(** [my_auto] sets auto vertical margins. *)

val mt_auto : t
(** [mt_auto] pushes element to bottom by setting auto top margin. *)

val mr_auto : t
(** [mr_auto] pushes element to left by setting auto right margin. *)

val mb_auto : t
(** [mb_auto] pushes element to top by setting auto bottom margin. *)

val ml_auto : t
(** [ml_auto] pushes element to right by setting auto left margin. *)

val space_x : int -> t
(** [space_x n] sets horizontal space between child elements. [n] is the spacing
    multiplier (e.g., 2 for space-x-2). *)

val space_x' : float -> t
(** [space_x' n] is {!space_x} for a half-step scale value (e.g. [space_x' 2.5]
    for [space-x-2.5]). *)

val space_y : int -> t
(** [space_y n] sets vertical space between child elements. [n] is the spacing
    multiplier (e.g., 2 for space-y-2). *)

val space_y' : float -> t
(** [space_y' n] is {!space_y} for a half-step scale value. *)

(** {1 Sizing} *)

(** {2 Width}

    See {{:https://tailwindcss.com/docs/width}Width} in the Tailwind
    documentation. *)

val w : int -> t
(** [w n] sets element width using Tailwind scale (n x 0.25rem). *)

val w' : float -> t
(** [w' n] is {!w} for a half-step scale value (e.g. [w' 0.5] for [w-0.5]). *)

val w_full : t
(** [w_full] sets width to 100% of parent. *)

val w_fit : t
(** [w_fit] uses fit-content sizing. *)

val w_screen : t
(** [w_screen] sets width to full viewport width (100vw). *)

val w_min : t
(** [w_min] sets width to min-content. *)

val w_max : t
(** [w_max] sets width to max-content. *)

(** {2 Min Width}

    See {{:https://tailwindcss.com/docs/min-width}Min Width} in the Tailwind
    documentation. *)

val min_w : int -> t
(** [min_w n] sets minimum width using Tailwind scale. *)

val min_w' : float -> t
(** [min_w' n] is {!min_w} for a half-step scale value. *)

val min_w_full : t
(** [min_w_full] sets minimum width to 100% of parent. *)

(** {2 Max Width}

    See {{:https://tailwindcss.com/docs/max-width}Max Width} in the Tailwind
    documentation. *)

val max_w : int -> t
(** [max_w n] sets maximum width using Tailwind scale. *)

val max_w' : float -> t
(** [max_w' n] is {!max_w} for a half-step scale value. *)

val max_w_xs : t
(** [max_w_xs] sets maximum width to 20rem. *)

val max_w_sm : t
(** [max_w_sm] sets maximum width to 24rem. *)

val max_w_md : t
(** [max_w_md] sets maximum width to 28rem. *)

val max_w_lg : t
(** [max_w_lg] sets maximum width to 32rem. *)

val max_w_xl : t
(** [max_w_xl] sets maximum width to 36rem. *)

val max_w_2xl : t
(** [max_w_2xl] sets maximum width to 42rem. *)

val max_w_3xl : t
(** [max_w_3xl] sets maximum width to 48rem. *)

val max_w_4xl : t
(** [max_w_4xl] sets maximum width to 56rem. *)

val max_w_5xl : t
(** [max_w_5xl] sets maximum width to 64rem. *)

val max_w_6xl : t
(** [max_w_6xl] sets maximum width to 72rem. *)

val max_w_7xl : t
(** [max_w_7xl] sets maximum width to 80rem. *)

val max_w_none : t
(** [max_w_none] removes the maximum width constraint. *)

val max_w_full : t
(** [max_w_full] sets maximum width to 100% of parent. *)

val max_w_min : t
(** [max_w_min] sets maximum width to min-content. *)

val max_w_max : t
(** [max_w_max] sets maximum width to max-content. *)

val max_w_fit : t
(** [max_w_fit] sets maximum width to fit-content. *)

val max_w_prose : t
(** [max_w_prose] sets maximum width to 65ch (ideal for reading). *)

val max_w_screen_sm : t
(** [max_w_screen_sm] sets maximum width to 640px. *)

val max_w_screen_md : t
(** [max_w_screen_md] sets maximum width to 768px. *)

val max_w_screen_lg : t
(** [max_w_screen_lg] sets maximum width to 1024px. *)

val max_w_screen_xl : t
(** [max_w_screen_xl] sets maximum width to 1280px. *)

val max_w_screen_2xl : t
(** [max_w_screen_2xl] sets maximum width to 1536px. *)

(** {2 Height}

    See {{:https://tailwindcss.com/docs/height}Height} in the Tailwind
    documentation. *)

val h : int -> t
(** [h n] sets element height using Tailwind scale (n x 0.25rem). *)

val h' : float -> t
(** [h' n] is {!h} for a half-step scale value. *)

val h_full : t
(** [h_full] sets height to 100% of parent. *)

val h_fit : t
(** [h_fit] uses fit-content sizing for height. *)

val h_screen : t
(** [h_screen] sets height to full viewport height (100vh). *)

val h_min : t
(** [h_min] sets height to min-content. *)

val h_max : t
(** [h_max] sets height to max-content. *)

(** {2 Min Height}

    See {{:https://tailwindcss.com/docs/min-height}Min Height} in the Tailwind
    documentation. *)

val min_h : int -> t
(** [min_h n] sets minimum height using Tailwind scale. *)

val min_h' : float -> t
(** [min_h' n] is {!min_h} for a half-step scale value. *)

val min_h_screen : t
(** [min_h_screen] sets viewport minimum height. *)

val min_h_full : t
(** [min_h_full] sets minimum height to 100% of parent. *)

(** {2 Max Height}

    See {{:https://tailwindcss.com/docs/max-height}Max Height} in the Tailwind
    documentation. *)

val max_h : int -> t
(** [max_h n] sets maximum height using Tailwind scale. *)

val max_h' : float -> t
(** [max_h' n] is {!max_h} for a half-step scale value (e.g. [max_h' 1.5] for
    [max-h-1.5]). *)

val max_h_full : t
(** [max_h_full] sets maximum height to 100% of parent. *)

(** {2 Size}

    See {{:https://tailwindcss.com/docs/size}Size} in the Tailwind
    documentation. *)

val size : int -> t
(** [size n] sets both width and height using Tailwind scale (n x 0.25rem). *)

val size' : float -> t
(** [size' n] is {!size} for a half-step scale value (e.g. [size' 0.5] for
    [size-0.5]). *)

val size_auto : t
(** [size_auto] sets both width and height to auto. *)

val size_full : t
(** [size_full] sets both width and height to 100% of parent. *)

val size_min : t
(** [size_min] sets both width and height to min-content. *)

val size_max : t
(** [size_max] sets both width and height to max-content. *)

val size_fit : t
(** [size_fit] sets both width and height to fit-content. *)

(** {1 Typography} *)

(** {2 Font Family}

    See {{:https://tailwindcss.com/docs/font-family}Font Family} in the Tailwind
    documentation. *)

val font_sans : t
(** [font_sans] selects a sans-serif font family. *)

val font_serif : t
(** [font_serif] selects a serif font family. *)

val font_mono : t
(** [font_mono] selects a monospace font family. *)

(** {2 Font Size}

    See {{:https://tailwindcss.com/docs/font-size}Font Size} in the Tailwind
    documentation. *)

val text_xs : t
(** [text_xs] sets extra small text (12px) for captions, labels, and fine print.
*)

val text_sm : t
(** [text_sm] sets small text (14px) for secondary content and form labels. *)

val text_base : t
(** [text_base] sets base text (16px): default body text size with good
    readability. *)

val text_lg : t
(** [text_lg] sets large text (18px) for emphasized paragraphs and lead text. *)

val text_xl : t
(** [text_xl] sets extra large text (20px) for section introductions. *)

val text_2xl : t
(** [text_2xl] sets 2x large text size (1.5rem). *)

val text_3xl : t
(** [text_3xl] sets 3x large text size (1.875rem). *)

val text_4xl : t
(** [text_4xl] sets 4x large text size (2.25rem). *)

val text_5xl : t
(** [text_5xl] sets 5x large text size (3rem). *)

(** {2 Font Smoothing}

    See {{:https://tailwindcss.com/docs/font-smoothing}Font Smoothing} in the
    Tailwind documentation. *)

val antialiased : t
(** [antialiased] enables font antialiasing for smoother text rendering. *)

(** {2 Font Style}

    See {{:https://tailwindcss.com/docs/font-style}Font Style} in the Tailwind
    documentation. *)

val italic : t
(** [italic] applies italic text style. *)

val not_italic : t
(** [not_italic] removes italic text style. *)

(** {2 Font Weight}

    See {{:https://tailwindcss.com/docs/font-weight}Font Weight} in the Tailwind
    documentation. *)

val font_thin : t
(** [font_thin] uses the thinnest font weight (100). Use sparingly; it may not
    be visible with all fonts. *)

val font_light : t
(** [font_light] uses light font weight (300) for subtle, delicate text. *)

val font_normal : t
(** [font_normal] uses normal font weight (400), the default for body text. *)

val font_medium : t
(** [font_medium] uses medium font weight (500), slightly bolder than normal;
    good for UI labels. *)

val font_semibold : t
(** [font_semibold] uses semi-bold font weight (600) for subheadings and
    emphasis. *)

val font_bold : t
(** [font_bold] uses bold font weight (700) for headings and strong emphasis. *)

val font_extrabold : t
(** [font_extrabold] uses extra bold font weight (800) for major headings. *)

val font_black : t
(** [font_black] uses the heaviest font weight (900) for maximum impact and hero
    text. *)

(** {2 Font Stretch}

    See {{:https://tailwindcss.com/docs/font-stretch}Font Stretch} in the
    Tailwind documentation. *)

val font_stretch_normal : t
(** [font_stretch_normal] uses the normal font stretch. *)

val font_stretch_condensed : t
(** [font_stretch_condensed] uses a condensed font stretch. *)

val font_stretch_expanded : t
(** [font_stretch_expanded] uses an expanded font stretch. *)

val font_stretch_percent : int -> t
(** [font_stretch_percent n] sets font stretch to [n]% when available. *)

(** {2 Numeric Variants}

    See
    {{:https://tailwindcss.com/docs/font-variant-numeric}Font Variant Numeric}
    in the Tailwind documentation. *)

val normal_nums : t
(** [normal_nums] resets to normal numeric glyphs. *)

val ordinal : t
(** [ordinal] enables ordinal markers (e.g. 1st, 2nd). *)

val slashed_zero : t
(** [slashed_zero] uses a zero with a slash. *)

val lining_nums : t
(** [lining_nums] uses lining numbers. *)

val oldstyle_nums : t
(** [oldstyle_nums] uses old-style (text) figures. *)

val proportional_nums : t
(** [proportional_nums] uses proportional width numbers. *)

val tabular_nums : t
(** [tabular_nums] uses tabular width numbers. *)

val diagonal_fractions : t
(** [diagonal_fractions] uses diagonal fraction glyphs. *)

val stacked_fractions : t
(** [stacked_fractions] uses stacked fraction glyphs. *)

(** {2 Letter Spacing}

    See {{:https://tailwindcss.com/docs/letter-spacing}Letter Spacing} in the
    Tailwind documentation. *)

val tracking_tighter : t
(** [tracking_tighter] sets letter spacing to -0.05em. *)

val tracking_tight : t
(** [tracking_tight] sets letter spacing to -0.025em. *)

val tracking_normal : t
(** [tracking_normal] sets letter spacing to 0. *)

val tracking_wide : t
(** [tracking_wide] sets letter spacing to 0.025em. *)

val tracking_wider : t
(** [tracking_wider] sets letter spacing to 0.05em. *)

val tracking_widest : t
(** [tracking_widest] sets letter spacing to 0.1em. *)

(** {2 Line Clamp}

    See {{:https://tailwindcss.com/docs/line-clamp}Line Clamp} in the Tailwind
    documentation. *)

val line_clamp : int -> t
(** [line_clamp n] truncates text to [n] lines with ellipsis. Use 0 to remove
    clamping. Useful for consistent card heights.

    Example:
    {[
    let summary = to_classes [ line_clamp 3 ]
    ]} *)

(** {2 Line Height}

    See {{:https://tailwindcss.com/docs/line-height}Line Height} in the Tailwind
    documentation. *)

val leading_none : t
(** [leading_none] sets line height to 1; text lines touch. Only for large
    display text. *)

val leading_tight : t
(** [leading_tight] sets line height to 1.25; compact spacing for headings. *)

val leading_snug : t
(** [leading_snug] sets line height to 1.375; slightly tighter than normal. *)

val leading_normal : t
(** [leading_normal] sets line height to 1.5 (default), optimal readability for
    body text. *)

val leading_relaxed : t
(** [leading_relaxed] sets line height to 1.625; more open, easier scanning for
    long text. *)

val leading_loose : t
(** [leading_loose] sets line height to 2; very open, good for short text blocks
    that need breathing room. *)

val leading : int -> t
(** [leading n] sets arbitrary line-height from the spacing scale ([n] *
    0.25rem). *)

val leading' : float -> t
(** [leading' n] is {!leading} for a half-step scale value (e.g. [leading' 1.5]
    for [leading-1.5]). *)

(** {2 List Style Image}

    See {{:https://tailwindcss.com/docs/list-style-image}List Style Image} in
    the Tailwind documentation. *)

val list_image_none : t
(** [list_image_none] removes list-style-image. *)

val list_image_url : string -> t
(** [list_image_url url] sets list-style-image to [url]. *)

(** {2 List Style Position}

    See {{:https://tailwindcss.com/docs/list-style-position}List Style Position}
    in the Tailwind documentation. *)

val list_inside : t
(** [list_inside] places list markers inside content box. *)

val list_outside : t
(** [list_outside] places list markers outside content box. *)

(** {2 List Style Type}

    See {{:https://tailwindcss.com/docs/list-style-type}List Style Type} in the
    Tailwind documentation. *)

val list_none : t
(** [list_none] removes bullets/numbers from lists. *)

val list_disc : t
(** [list_disc] uses disc bullets. *)

val list_decimal : t
(** [list_decimal] uses decimal numbering. *)

(** {2 Text Align}

    See {{:https://tailwindcss.com/docs/text-align}Text Align} in the Tailwind
    documentation. *)

val text_left : t
(** [text_left] left-aligns text. *)

val text_center : t
(** [text_center] center-aligns text. *)

val text_right : t
(** [text_right] right-aligns text. *)

val text_justify : t
(** [text_justify] justifies text. *)

(** {2 Color}

    See {{:https://tailwindcss.com/docs/color}Color} in the Tailwind
    documentation. *)

val text : ?opacity:int -> ?shade:int -> color -> t
(** [text color] sets text color. [shade] defaults to 500. {!val-opacity} sets
    the alpha modifier (0-100). *)

val text_inherit : t
(** [text_inherit] inherits color from the parent element. *)

val text_current : t
(** [text_current] sets color to currentColor. *)

val text_transparent : t
(** [text_transparent] makes text fully transparent. *)

(** {2 Text Decoration Line}

    See
    {{:https://tailwindcss.com/docs/text-decoration-line}Text Decoration Line}
    in the Tailwind documentation. *)

val underline : t
(** [underline] applies an underlined text decoration. *)

val line_through : t
(** [line_through] applies a line-through text decoration. *)

val no_underline : t
(** [no_underline] removes text decoration. *)

(** {2 Text Decoration Color}

    See
    {{:https://tailwindcss.com/docs/text-decoration-color}Text Decoration Color}
    in the Tailwind documentation. *)

val decoration_color : ?shade:int -> color -> t
(** [decoration_color ?shade color] sets text-decoration color. *)

(** {2 Text Decoration Style}

    See
    {{:https://tailwindcss.com/docs/text-decoration-style}Text Decoration Style}
    in the Tailwind documentation. *)

val decoration_solid : t
(** [decoration_solid] sets text decoration style to solid (default). *)

val decoration_double : t
(** [decoration_double] sets text decoration style to a double line. *)

val decoration_dotted : t
(** [decoration_dotted] sets text decoration style to a dotted line. *)

val decoration_dashed : t
(** [decoration_dashed] sets text decoration style to a dashed line. *)

val decoration_wavy : t
(** [decoration_wavy] sets text decoration style to a wavy line. Good for spell
    check indicators. *)

(** {2 Text Decoration Thickness}

    See
    {{:https://tailwindcss.com/docs/text-decoration-thickness}Text Decoration
     Thickness} in the Tailwind documentation. *)

val decoration_thickness : int -> t
(** [decoration_thickness n] sets text-decoration thickness to [n]px. *)

val decoration_from_font : t
(** [decoration_from_font] uses the font's default decoration thickness. *)

(** {2 Text Underline Offset}

    See
    {{:https://tailwindcss.com/docs/text-underline-offset}Text Underline Offset}
    in the Tailwind documentation. *)

val underline_offset : int -> t
(** [underline_offset n] sets text underline offset to [n]px. *)

val underline_offset_auto : t
(** [underline_offset_auto] sets text underline offset to auto (browser
    default). *)

val underline_offset_0 : t
(** [underline_offset_0] sets text underline offset to 0 (underline touches
    text). *)

val underline_offset_1 : t
(** [underline_offset_1] sets text underline offset to 1px. *)

val underline_offset_2 : t
(** [underline_offset_2] sets text underline offset to 2px. *)

val underline_offset_4 : t
(** [underline_offset_4] sets text underline offset to 4px. *)

val underline_offset_8 : t
(** [underline_offset_8] sets text underline offset to 8px. *)

(** {2 Text Transform}

    See {{:https://tailwindcss.com/docs/text-transform}Text Transform} in the
    Tailwind documentation. *)

val uppercase : t
(** [uppercase] transforms text to UPPERCASE. Useful for labels, badges, and
    emphasis. *)

val lowercase : t
(** [lowercase] transforms text to lowercase. Less common but useful for
    specific designs. *)

val capitalize : t
(** [capitalize] capitalizes the first letter of each word. Good for titles and
    headings. *)

val normal_case : t
(** [normal_case] removes text transformation (default). Use to override parent
    text-transform. *)

(** {2 Text Overflow}

    See {{:https://tailwindcss.com/docs/text-overflow}Text Overflow} in the
    Tailwind documentation. *)

val text_ellipsis : t
(** [text_ellipsis] uses ellipsis when text overflows. *)

val text_clip : t
(** [text_clip] clips overflowing text. *)

(** {2 Text Wrap}

    See {{:https://tailwindcss.com/docs/text-wrap}Text Wrap} in the Tailwind
    documentation. *)

val text_wrap : t
(** [text_wrap] enables automatic text wrapping. *)

val text_nowrap : t
(** [text_nowrap] disables text wrapping. *)

val text_balance : t
(** [text_balance] balances text across lines. *)

val text_pretty : t
(** [text_pretty] optimizes wrapping for readability. *)

(** {2 Text Indent}

    See {{:https://tailwindcss.com/docs/text-indent}Text Indent} in the Tailwind
    documentation. *)

val indent : int -> t
(** [indent n] sets text-indent to [n] times the spacing scale (n * 0.25rem). *)

val indent' : float -> t
(** [indent' n] is {!indent} for a half-step scale value (e.g. [indent' 0.5] for
    [indent-0.5]). *)

(** {2 Vertical Align}

    See {{:https://tailwindcss.com/docs/vertical-align}Vertical Align} in the
    Tailwind documentation. *)

val align_baseline : t
(** [align_baseline] sets vertical-align to baseline. *)

val align_top : t
(** [align_top] sets vertical-align to top. *)

val align_middle : t
(** [align_middle] sets vertical-align to middle. *)

val align_bottom : t
(** [align_bottom] sets vertical-align to bottom. *)

val align_text_top : t
(** [align_text_top] sets vertical-align to text-top. *)

val align_text_bottom : t
(** [align_text_bottom] sets vertical-align to text-bottom. *)

val align_sub : t
(** [align_sub] sets vertical-align to sub. *)

val align_super : t
(** [align_super] sets vertical-align to super. *)

(** {2 White Space}

    See {{:https://tailwindcss.com/docs/whitespace}White Space} in the Tailwind
    documentation. *)

val whitespace_normal : t
(** [whitespace_normal] uses normal whitespace handling. *)

val whitespace_nowrap : t
(** [whitespace_nowrap] prevents text wrapping. *)

val whitespace_pre : t
(** [whitespace_pre] preserves whitespace. *)

val whitespace_pre_line : t
(** [whitespace_pre_line] preserves line breaks. *)

val whitespace_pre_wrap : t
(** [whitespace_pre_wrap] preserves whitespace and wraps. *)

(** {2 Word Break}

    See {{:https://tailwindcss.com/docs/word-break}Word Break} in the Tailwind
    documentation. *)

val break_normal : t
(** [break_normal] normal word/overflow wrapping. *)

val break_words : t
(** [break_words] break words as needed. *)

val break_all : t
(** [break_all] break within words to prevent overflow. *)

val break_keep : t
(** [break_keep] keep words intact (keep-all). *)

(** {2 Overflow Wrap}

    See {{:https://tailwindcss.com/docs/overflow-wrap}Overflow Wrap} in the
    Tailwind documentation. *)

val overflow_wrap_normal : t
(** [overflow_wrap_normal] uses the browser default overflow wrapping behavior.
*)

val overflow_wrap_anywhere : t
(** [overflow_wrap_anywhere] allows breaks within words to prevent overflow. *)

val overflow_wrap_break_word : t
(** [overflow_wrap_break_word] breaks long words to prevent overflow. *)

(** {2 Hyphens}

    See {{:https://tailwindcss.com/docs/hyphens}Hyphens} in the Tailwind
    documentation. *)

val hyphens_none : t
(** [hyphens_none] disables automatic hyphenation. *)

val hyphens_manual : t
(** [hyphens_manual] enables manual hyphenation via soft hyphen characters. *)

val hyphens_auto : t
(** [hyphens_auto] enables automatic hyphenation when supported. *)

(** {2 Content}

    See {{:https://tailwindcss.com/docs/content}Content} in the Tailwind
    documentation. *)

val content_none : t
(** [content_none] clears pseudo-element content. *)

val content : string -> t
(** [content value] sets pseudo-element content to [value]. *)

(** {1 Backgrounds} *)

(** {2 Background Attachment}

    See
    {{:https://tailwindcss.com/docs/background-attachment}Background Attachment}
    in the Tailwind documentation. *)

val bg_fixed : t
(** [bg_fixed] fixes the background relative to the viewport. *)

val bg_local : t
(** [bg_local] scrolls the background with the element's contents. *)

val bg_scroll : t
(** [bg_scroll] fixes the background relative to the element. *)

(** {2 Background Clip}

    See {{:https://tailwindcss.com/docs/background-clip}Background Clip} in the
    Tailwind documentation. *)

val bg_clip_border : t
(** [bg_clip_border] clips the background to the border box. *)

val bg_clip_padding : t
(** [bg_clip_padding] clips the background to the padding box. *)

val bg_clip_content : t
(** [bg_clip_content] clips the background to the content box. *)

val bg_clip_text : t
(** [bg_clip_text] clips the background to the foreground text. *)

(** {2 Background Color}

    See {{:https://tailwindcss.com/docs/background-color}Background Color} in
    the Tailwind documentation. *)

val bg : ?opacity:int -> ?shade:int -> color -> t
(** [bg color] sets the background color. [shade] defaults to 500.

    Examples:
    - [bg blue 500]: Medium blue background
    - [bg gray 100]: Light gray background
    - [bg slate 900]: Very dark slate background

    Shades range from 50 (lightest) to 900 (darkest). *)

val bg_transparent : t
(** [bg_transparent] makes background fully transparent. *)

val bg_current : t
(** [bg_current] sets background color to match the element's text color. If the
    element has [text ~shade:500 blue], the background will also be blue-500.
    Useful for icons and decorative elements that should match text. *)

(** {2 Background Image}

    See {{:https://tailwindcss.com/docs/background-image}Background Image} in
    the Tailwind documentation. *)

(** Gradient direction variants *)
type direction =
  | Bottom  (** Gradient towards bottom *)
  | Bottom_right  (** Gradient towards bottom-right corner *)
  | Right  (** Gradient towards right *)
  | Top_right  (** Gradient towards top-right corner *)
  | Top  (** Gradient towards top *)
  | Top_left  (** Gradient towards top-left corner *)
  | Left  (** Gradient towards left *)
  | Bottom_left  (** Gradient towards bottom-left corner *)

val bg_gradient_to : direction -> t
(** [bg_gradient_to dir] sets gradient direction using a typed direction.
    Combine with {!val-from_color}/{!val-via_color}/{!val-to_color}.

    Example:
    {[
    let gradient =
      to_classes
        [
          bg_gradient_to Bottom;
          from_color ~shade:100 blue;
          to_color ~shade:600 blue;
        ]
    ]} *)

val from_color : ?shade:int -> color -> t
(** [from_color ~shade:400 blue] sets the starting color of a gradient. Default
    shade is 500. Works with gradient direction utilities like bg_gradient_to_r.

    Example:
    {[
    let gradient =
      to_classes
        [
          bg_gradient_to Right;
          from_color ~shade:400 blue;
          to_color ~shade:600 purple;
        ]
    ]} *)

val via_color : ?shade:int -> color -> t
(** [via_color purple] sets the middle color of a gradient. Default shade is
    500. Creates a three-color gradient when used with {!val-bg_gradient_to} and
    {!val-to_color}. *)

val to_color : ?shade:int -> color -> t
(** [to_color ~shade:600 pink] sets the ending color of a gradient. Default
    shade is 500. *)

(** {2 Background Origin}

    See {{:https://tailwindcss.com/docs/background-origin}Background Origin} in
    the Tailwind documentation. *)

val bg_origin_border : t
(** [bg_origin_border] positions the background from the border box. *)

val bg_origin_padding : t
(** [bg_origin_padding] positions the background from the padding box. *)

val bg_origin_content : t
(** [bg_origin_content] positions the background from the content box. *)

(** {2 Background Position}

    See {{:https://tailwindcss.com/docs/background-position}Background Position}
    in the Tailwind documentation. *)

val bg_bottom : t
(** [bg_bottom] positions the background at the bottom. *)

val bg_bottom_left : t
(** [bg_bottom_left] positions the background at the bottom left. *)

val bg_bottom_right : t
(** [bg_bottom_right] positions the background at the bottom right. *)

val bg_center : t
(** [bg_center] centers the background. *)

val bg_left : t
(** [bg_left] positions the background at the left. *)

val bg_left_bottom : t
(** [bg_left_bottom] positions the background at the left bottom. *)

val bg_left_top : t
(** [bg_left_top] positions the background at the left top. *)

val bg_right : t
(** [bg_right] positions the background at the right. *)

val bg_right_bottom : t
(** [bg_right_bottom] positions the background at the right bottom. *)

val bg_right_top : t
(** [bg_right_top] positions the background at the right top. *)

val bg_top : t
(** [bg_top] positions the background at the top. *)

val bg_top_left : t
(** [bg_top_left] positions the background at the top left. *)

val bg_top_right : t
(** [bg_top_right] positions the background at the top right. *)

(** {2 Background Repeat}

    See {{:https://tailwindcss.com/docs/background-repeat}Background Repeat} in
    the Tailwind documentation. *)

val bg_repeat : t
(** [bg_repeat] repeats the background on both axes. *)

val bg_no_repeat : t
(** [bg_no_repeat] prevents the background from repeating. *)

val bg_repeat_x : t
(** [bg_repeat_x] repeats the background horizontally. *)

val bg_repeat_y : t
(** [bg_repeat_y] repeats the background vertically. *)

val bg_repeat_round : t
(** [bg_repeat_round] repeats and scales the background to avoid clipping. *)

val bg_repeat_space : t
(** [bg_repeat_space] repeats the background with space between tiles. *)

(** {2 Background Size}

    See {{:https://tailwindcss.com/docs/background-size}Background Size} in the
    Tailwind documentation. *)

val bg_auto : t
(** [bg_auto] uses the background image's intrinsic size. *)

val bg_cover : t
(** [bg_cover] scales the background to cover its container. *)

val bg_contain : t
(** [bg_contain] scales the background to fit inside its container. *)

(** {1 Borders} *)

(** {2 Border Radius}

    See {{:https://tailwindcss.com/docs/border-radius}Border Radius} in the
    Tailwind documentation. *)

(** {2 Border Width}

    See {{:https://tailwindcss.com/docs/border-width}Border Width} in the
    Tailwind documentation. *)

val border : t
(** [border] sets the default border (1px). Same as {!border_xs}. *)

val border_none : t
(** [border_none] removes the border (0px). *)

val border_xs : t
(** [border_xs] sets extra small border (1px). Same as {!border}. *)

val border_sm : t
(** [border_sm] sets small border (2px). *)

val border_md : t
(** [border_md] sets medium border (4px). *)

val border_lg : t
(** [border_lg] sets large border (4px). *)

val border_xl : t
(** [border_xl] sets extra large border (8px). *)

val border_2xl : t
(** [border_2xl] sets 2x large border (8px). *)

val border_3xl : t
(** [border_3xl] sets 3x large border (8px). *)

val border_full : t
(** [border_full] sets full border (8px). *)

val border_t : t
(** [border_t] sets top border (1px). *)

val border_r : t
(** [border_r] sets right border (1px). *)

val border_b : t
(** [border_b] sets bottom border (1px). *)

val border_l : t
(** [border_l] sets left border (1px). *)

(** {2 Border Color}

    See {{:https://tailwindcss.com/docs/border-color}Border Color} in the
    Tailwind documentation. *)

val border_color : ?opacity:int -> ?shade:int -> color -> t
(** [border_color color] sets the border color. [shade] defaults to 500.
    {!val-opacity} sets the alpha modifier (0-100). *)

val border_transparent : t
(** [border_transparent] makes border fully transparent. *)

val border_current : t
(** [border_current] sets border color to match the text color. For example:
    {[
    let danger_border =
      to_classes [ text ~shade:600 red; border_xs; border_current ]
    ]}

    This is the default behavior in Tailwind v4, but can be explicitly set. *)

val border_inherit : t
(** [border_inherit] inherits the border color. *)

(** {2 Border Style}

    See {{:https://tailwindcss.com/docs/border-style}Border Style} in the
    Tailwind documentation. *)

val border_solid : t
(** [border_solid] uses a solid border style. *)

val border_dashed : t
(** [border_dashed] uses a dashed border style. *)

val border_dotted : t
(** [border_dotted] uses a dotted border style. *)

val border_double : t
(** [border_double] uses a double border style. *)

(** {2 Outline Width}

    See {{:https://tailwindcss.com/docs/outline-width}Outline Width} in the
    Tailwind documentation. *)

val outline_width : int -> t
(** [outline_width n] sets outline width to [n] pixels. The zero value emits
    [outline-0].

    @raise Invalid_argument if [n] is negative. *)

(** {2 Outline Color}

    See {{:https://tailwindcss.com/docs/outline-color}Outline Color} in the
    Tailwind documentation. *)

val outline_color : ?opacity:int -> ?shade:int -> color -> t
(** [outline_color color] sets the outline color. [shade] defaults to 500 and
    [opacity] sets the alpha modifier (0-100). *)

val outline_transparent : t
(** [outline_transparent] makes the outline fully transparent. *)

val outline_current : t
(** [outline_current] uses [currentColor] for the outline. *)

val outline_inherit : t
(** [outline_inherit] inherits the outline color. *)

(** {2 Outline Style}

    See {{:https://tailwindcss.com/docs/outline-style}Outline Style} in the
    Tailwind documentation. *)

val outline_none : t
(** [outline_none] removes the outline. *)

(** {2 Outline Offset}

    See {{:https://tailwindcss.com/docs/outline-offset}Outline Offset} in the
    Tailwind documentation. *)

val outline_offset_0 : t
(** [outline_offset_0] sets outline offset to 0px. *)

val outline_offset_1 : t
(** [outline_offset_1] sets outline offset to 1px. *)

val outline_offset_2 : t
(** [outline_offset_2] sets outline offset to 2px. *)

val outline_offset_4 : t
(** [outline_offset_4] sets outline offset to 4px. *)

val outline_offset_8 : t
(** [outline_offset_8] sets outline offset to 8px. *)

val rounded_none : t
(** [rounded_none] sets sharp corners (0px). *)

val rounded_xs : t
(** [rounded_xs] sets extra-small rounding (2px). *)

val rounded_sm : t
(** [rounded_sm] sets subtle rounding (2px). *)

val rounded : t
(** [rounded] sets default rounding (4px). Same as {!rounded_md}. *)

val rounded_md : t
(** [rounded_md] sets medium rounding (6px). *)

val rounded_lg : t
(** [rounded_lg] sets noticeably rounded corners (8px). *)

val rounded_xl : t
(** [rounded_xl] sets extra rounded corners (12px). *)

val rounded_2xl : t
(** [rounded_2xl] sets 2x rounded corners (16px). *)

val rounded_3xl : t
(** [rounded_3xl] sets 3x rounded corners (24px). *)

val rounded_4xl : t
(** [rounded_4xl] sets 4x rounded corners (32px). *)

val rounded_full : t
(** [rounded_full] sets fully rounded corners (9999px). Makes circles/pills. *)

(** {2 Side-specific border radius}
    Round specific sides (top, right, bottom, left) with consistent radius
    values. *)

val rounded_t : t
(** [rounded_t] rounds the top corners with the default radius. *)

val rounded_t_none : t
(** [rounded_t_none] sets no rounding on top corners. *)

val rounded_t_xs : t
(** [rounded_t_xs] sets extra-small rounding on top corners. *)

val rounded_t_sm : t
(** [rounded_t_sm] sets subtle rounding on top corners. *)

val rounded_t_md : t
(** [rounded_t_md] sets medium rounding on top corners. *)

val rounded_t_lg : t
(** [rounded_t_lg] sets large rounding on top corners. *)

val rounded_t_xl : t
(** [rounded_t_xl] sets extra large rounding on top corners. *)

val rounded_t_2xl : t
(** [rounded_t_2xl] sets 2x rounding on top corners. *)

val rounded_t_3xl : t
(** [rounded_t_3xl] sets 3x rounding on top corners. *)

val rounded_t_4xl : t
(** [rounded_t_4xl] sets 4x rounding on top corners. *)

val rounded_t_full : t
(** [rounded_t_full] sets full rounding on top corners. *)

val rounded_r : t
(** [rounded_r] rounds the right corners with the default radius. *)

val rounded_r_none : t
(** [rounded_r_none] sets no rounding on right corners. *)

val rounded_r_xs : t
(** [rounded_r_xs] sets extra-small rounding on right corners. *)

val rounded_r_sm : t
(** [rounded_r_sm] sets subtle rounding on right corners. *)

val rounded_r_md : t
(** [rounded_r_md] sets medium rounding on right corners. *)

val rounded_r_lg : t
(** [rounded_r_lg] sets large rounding on right corners. *)

val rounded_r_xl : t
(** [rounded_r_xl] sets extra large rounding on right corners. *)

val rounded_r_2xl : t
(** [rounded_r_2xl] sets 2x rounding on right corners. *)

val rounded_r_3xl : t
(** [rounded_r_3xl] sets 3x rounding on right corners. *)

val rounded_r_4xl : t
(** [rounded_r_4xl] sets 4x rounding on right corners. *)

val rounded_r_full : t
(** [rounded_r_full] sets full rounding on right corners. *)

val rounded_b : t
(** [rounded_b] rounds the bottom corners with the default radius. *)

val rounded_b_none : t
(** [rounded_b_none] sets no rounding on bottom corners. *)

val rounded_b_xs : t
(** [rounded_b_xs] sets extra-small rounding on bottom corners. *)

val rounded_b_sm : t
(** [rounded_b_sm] sets subtle rounding on bottom corners. *)

val rounded_b_md : t
(** [rounded_b_md] sets medium rounding on bottom corners. *)

val rounded_b_lg : t
(** [rounded_b_lg] sets large rounding on bottom corners. *)

val rounded_b_xl : t
(** [rounded_b_xl] sets extra large rounding on bottom corners. *)

val rounded_b_2xl : t
(** [rounded_b_2xl] sets 2x rounding on bottom corners. *)

val rounded_b_3xl : t
(** [rounded_b_3xl] sets 3x rounding on bottom corners. *)

val rounded_b_4xl : t
(** [rounded_b_4xl] sets 4x rounding on bottom corners. *)

val rounded_b_full : t
(** [rounded_b_full] sets full rounding on bottom corners. *)

val rounded_l : t
(** [rounded_l] rounds the left corners with the default radius. *)

val rounded_l_none : t
(** [rounded_l_none] sets no rounding on left corners. *)

val rounded_l_xs : t
(** [rounded_l_xs] sets extra-small rounding on left corners. *)

val rounded_l_sm : t
(** [rounded_l_sm] sets subtle rounding on left corners. *)

val rounded_l_md : t
(** [rounded_l_md] sets medium rounding on left corners. *)

val rounded_l_lg : t
(** [rounded_l_lg] sets large rounding on left corners. *)

val rounded_l_xl : t
(** [rounded_l_xl] sets extra large rounding on left corners. *)

val rounded_l_2xl : t
(** [rounded_l_2xl] sets 2x rounding on left corners. *)

val rounded_l_3xl : t
(** [rounded_l_3xl] sets 3x rounding on left corners. *)

val rounded_l_4xl : t
(** [rounded_l_4xl] sets 4x rounding on left corners. *)

val rounded_l_full : t
(** [rounded_l_full] sets full rounding on left corners. *)

(** {2 Corner-specific border radius}
    Round individual corners (top-left, top-right, bottom-right, bottom-left).
*)

val rounded_tl : t
(** [rounded_tl] rounds the top-left corner with the default radius. *)

val rounded_tl_none : t
(** [rounded_tl_none] sets no rounding on top-left corner. *)

val rounded_tl_xs : t
(** [rounded_tl_xs] sets extra-small rounding on top-left corner. *)

val rounded_tl_sm : t
(** [rounded_tl_sm] sets subtle rounding on top-left corner. *)

val rounded_tl_md : t
(** [rounded_tl_md] sets medium rounding on top-left corner. *)

val rounded_tl_lg : t
(** [rounded_tl_lg] sets large rounding on top-left corner. *)

val rounded_tl_xl : t
(** [rounded_tl_xl] sets extra large rounding on top-left corner. *)

val rounded_tl_2xl : t
(** [rounded_tl_2xl] sets 2x rounding on top-left corner. *)

val rounded_tl_3xl : t
(** [rounded_tl_3xl] sets 3x rounding on top-left corner. *)

val rounded_tl_4xl : t
(** [rounded_tl_4xl] sets 4x rounding on top-left corner. *)

val rounded_tl_full : t
(** [rounded_tl_full] sets full rounding on top-left corner. *)

val rounded_tr : t
(** [rounded_tr] rounds the top-right corner with the default radius. *)

val rounded_tr_none : t
(** [rounded_tr_none] sets no rounding on top-right corner. *)

val rounded_tr_xs : t
(** [rounded_tr_xs] sets extra-small rounding on top-right corner. *)

val rounded_tr_sm : t
(** [rounded_tr_sm] sets subtle rounding on top-right corner. *)

val rounded_tr_md : t
(** [rounded_tr_md] sets medium rounding on top-right corner. *)

val rounded_tr_lg : t
(** [rounded_tr_lg] sets large rounding on top-right corner. *)

val rounded_tr_xl : t
(** [rounded_tr_xl] sets extra large rounding on top-right corner. *)

val rounded_tr_2xl : t
(** [rounded_tr_2xl] sets 2x rounding on top-right corner. *)

val rounded_tr_3xl : t
(** [rounded_tr_3xl] sets 3x rounding on top-right corner. *)

val rounded_tr_4xl : t
(** [rounded_tr_4xl] sets 4x rounding on top-right corner. *)

val rounded_tr_full : t
(** [rounded_tr_full] sets full rounding on top-right corner. *)

val rounded_br : t
(** [rounded_br] rounds the bottom-right corner with the default radius. *)

val rounded_br_none : t
(** [rounded_br_none] sets no rounding on bottom-right corner. *)

val rounded_br_xs : t
(** [rounded_br_xs] sets extra-small rounding on bottom-right corner. *)

val rounded_br_sm : t
(** [rounded_br_sm] sets subtle rounding on bottom-right corner. *)

val rounded_br_md : t
(** [rounded_br_md] sets medium rounding on bottom-right corner. *)

val rounded_br_lg : t
(** [rounded_br_lg] sets large rounding on bottom-right corner. *)

val rounded_br_xl : t
(** [rounded_br_xl] sets extra large rounding on bottom-right corner. *)

val rounded_br_2xl : t
(** [rounded_br_2xl] sets 2x rounding on bottom-right corner. *)

val rounded_br_3xl : t
(** [rounded_br_3xl] sets 3x rounding on bottom-right corner. *)

val rounded_br_4xl : t
(** [rounded_br_4xl] sets 4x rounding on bottom-right corner. *)

val rounded_br_full : t
(** [rounded_br_full] sets full rounding on bottom-right corner. *)

val rounded_bl : t
(** [rounded_bl] rounds the bottom-left corner with the default radius. *)

val rounded_bl_none : t
(** [rounded_bl_none] sets no rounding on bottom-left corner. *)

val rounded_bl_xs : t
(** [rounded_bl_xs] sets extra-small rounding on bottom-left corner. *)

val rounded_bl_sm : t
(** [rounded_bl_sm] sets subtle rounding on bottom-left corner. *)

val rounded_bl_md : t
(** [rounded_bl_md] sets medium rounding on bottom-left corner. *)

val rounded_bl_lg : t
(** [rounded_bl_lg] sets large rounding on bottom-left corner. *)

val rounded_bl_xl : t
(** [rounded_bl_xl] sets extra large rounding on bottom-left corner. *)

val rounded_bl_2xl : t
(** [rounded_bl_2xl] sets 2x rounding on bottom-left corner. *)

val rounded_bl_3xl : t
(** [rounded_bl_3xl] sets 3x rounding on bottom-left corner. *)

val rounded_bl_4xl : t
(** [rounded_bl_4xl] sets 4x rounding on bottom-left corner. *)

val rounded_bl_full : t
(** [rounded_bl_full] sets full rounding on bottom-left corner. *)

(** {1 Effects} *)

(** {2 Box Shadow}

    See {{:https://tailwindcss.com/docs/box-shadow}Box Shadow} in the Tailwind
    documentation. *)

val shadow_none : t
(** [shadow_none] removes the shadow. *)

val shadow_2xs : t
(** [shadow_2xs] applies the smallest shadow. *)

val shadow_xs : t
(** [shadow_xs] applies an extra-small shadow. *)

val shadow_sm : t
(** [shadow_sm] applies a subtle shadow for cards. *)

val shadow : t
(** [shadow] applies the default shadow. Same as {!shadow_md}. *)

val shadow_md : t
(** [shadow_md] applies a medium shadow. Same as {!shadow}. *)

val shadow_lg : t
(** [shadow_lg] applies a large shadow for modals and dropdowns. *)

val shadow_xl : t
(** [shadow_xl] applies an extra large shadow. *)

val shadow_2xl : t
(** [shadow_2xl] applies a 2x large shadow. *)

val shadow_inner : t
(** [shadow_inner] applies an inset shadow for a pressed/sunken effect. *)

(** {2 Opacity}

    See {{:https://tailwindcss.com/docs/opacity}Opacity} in the Tailwind
    documentation. *)

val opacity : int -> t
(** [opacity n] controls transparency (0-100).
    - 0: Fully transparent (invisible but takes space)
    - 50: Half transparent
    - 100: Fully opaque (default). *)

val ring_none : t
(** [ring_none] removes the ring. *)

val ring_xs : t
(** [ring_xs] sets an extra small ring (1px). *)

val ring_sm : t
(** [ring_sm] sets a small ring (2px). *)

val ring : t
(** [ring] applies the default ring (3px). Same as {!ring_md}. *)

val ring_md : t
(** [ring_md] sets a medium ring (3px). Same as {!ring}. *)

val ring_lg : t
(** [ring_lg] sets a large ring (4px). *)

val ring_xl : t
(** [ring_xl] sets an extra large ring (8px). *)

(** Rings use box-shadow and don't affect layout. By default, rings are blue
    with 50% opacity. To customize:
    - Use [ring_color] to change color: [ring_sm; ring_color purple]
    - Rings are often used for focus states: [on_focus [ ring ]]
    - Unlike borders, rings don't take up space in the layout. *)

(** {2 Ring Width}

    See {{:https://tailwindcss.com/docs/ring-width}Ring Width} in the Tailwind
    documentation. *)

(** {2 Ring Color}

    See {{:https://tailwindcss.com/docs/ring-color}Ring Color} in the Tailwind
    documentation. *)

val ring_color : ?opacity:int -> ?shade:int -> color -> t
(** [ring_color color] sets the color of outline rings. Use [~shade] to pick a
    shade (default 500) and [~opacity] to set opacity as a percentage. *)

(** {2 Ring Offset Width}

    See {{:https://tailwindcss.com/docs/ring-offset-width}Ring Offset Width} in
    the Tailwind documentation. *)

val ring_offset_width : int -> t
(** [ring_offset_width n] sets the ring offset width to [n] pixels.

    @raise Invalid_argument if [n] is negative. *)

(** {2 Ring Offset Color}

    See {{:https://tailwindcss.com/docs/ring-offset-color}Ring Offset Color} in
    the Tailwind documentation. *)

val ring_offset_color : ?opacity:int -> ?shade:int -> color -> t
(** [ring_offset_color color] sets the ring offset color. [shade] defaults to
    500 and [opacity] sets the alpha modifier (0-100). *)

val ring_offset_transparent : t
(** [ring_offset_transparent] makes the ring offset transparent. *)

val ring_offset_current : t
(** [ring_offset_current] uses [currentColor] for the ring offset. *)

val ring_offset_inherit : t
(** [ring_offset_inherit] inherits the ring offset color. *)

(** {2 Text Shadow}

    See {{:https://tailwindcss.com/docs/text-shadow}Text Shadow} in the Tailwind
    documentation. *)

val text_shadow_none : t
(** [text_shadow_none] removes the text shadow ([text-shadow: none]). *)

val text_shadow_2xs : t
(** [text_shadow_2xs] applies the 2xs text shadow. *)

val text_shadow_xs : t
(** [text_shadow_xs] applies the xs text shadow. *)

val text_shadow_sm : t
(** [text_shadow_sm] applies the small text shadow. *)

val text_shadow_md : t
(** [text_shadow_md] applies the medium text shadow. *)

val text_shadow_lg : t
(** [text_shadow_lg] applies the large text shadow. *)

val text_shadow_arbitrary : string -> t
(** [text_shadow_arbitrary s] sets an arbitrary [text-shadow] value [s]. *)

(** {2 Mix Blend Mode}

    See {{:https://tailwindcss.com/docs/mix-blend-mode}Mix Blend Mode} in the
    Tailwind documentation. *)

val mix_blend_normal : t
(** [mix_blend_normal] sets [mix-blend-mode: normal]. *)

val mix_blend_multiply : t
(** [mix_blend_multiply] sets [mix-blend-mode: multiply]. *)

val mix_blend_screen : t
(** [mix_blend_screen] sets [mix-blend-mode: screen]. *)

val mix_blend_overlay : t
(** [mix_blend_overlay] sets [mix-blend-mode: overlay]. *)

val mix_blend_darken : t
(** [mix_blend_darken] sets [mix-blend-mode: darken]. *)

val mix_blend_lighten : t
(** [mix_blend_lighten] sets [mix-blend-mode: lighten]. *)

val mix_blend_color_dodge : t
(** [mix_blend_color_dodge] sets [mix-blend-mode: color-dodge]. *)

val mix_blend_color_burn : t
(** [mix_blend_color_burn] sets [mix-blend-mode: color-burn]. *)

val mix_blend_hard_light : t
(** [mix_blend_hard_light] sets [mix-blend-mode: hard-light]. *)

val mix_blend_soft_light : t
(** [mix_blend_soft_light] sets [mix-blend-mode: soft-light]. *)

val mix_blend_difference : t
(** [mix_blend_difference] sets [mix-blend-mode: difference]. *)

val mix_blend_exclusion : t
(** [mix_blend_exclusion] sets [mix-blend-mode: exclusion]. *)

val mix_blend_hue : t
(** [mix_blend_hue] sets [mix-blend-mode: hue]. *)

val mix_blend_saturation : t
(** [mix_blend_saturation] sets [mix-blend-mode: saturation]. *)

val mix_blend_color : t
(** [mix_blend_color] sets [mix-blend-mode: color]. *)

val mix_blend_luminosity : t
(** [mix_blend_luminosity] sets [mix-blend-mode: luminosity]. *)

val mix_blend_plus_darker : t
(** [mix_blend_plus_darker] sets [mix-blend-mode: plus-darker]. *)

val mix_blend_plus_lighter : t
(** [mix_blend_plus_lighter] sets [mix-blend-mode: plus-lighter]. *)

(** {2 Background Blend Mode}

    See
    {{:https://tailwindcss.com/docs/background-blend-mode}Background Blend Mode}
    in the Tailwind documentation. *)

val bg_blend_normal : t
(** [bg_blend_normal] uses normal background blending. *)

val bg_blend_multiply : t
(** [bg_blend_multiply] uses multiply background blending. *)

val bg_blend_screen : t
(** [bg_blend_screen] uses screen background blending. *)

val bg_blend_overlay : t
(** [bg_blend_overlay] uses overlay background blending. *)

val bg_blend_darken : t
(** [bg_blend_darken] uses darken background blending. *)

val bg_blend_lighten : t
(** [bg_blend_lighten] uses lighten background blending. *)

val bg_blend_color_dodge : t
(** [bg_blend_color_dodge] uses color-dodge background blending. *)

val bg_blend_color_burn : t
(** [bg_blend_color_burn] uses color-burn background blending. *)

val bg_blend_hard_light : t
(** [bg_blend_hard_light] uses hard-light background blending. *)

val bg_blend_soft_light : t
(** [bg_blend_soft_light] uses soft-light background blending. *)

val bg_blend_difference : t
(** [bg_blend_difference] uses difference background blending. *)

val bg_blend_exclusion : t
(** [bg_blend_exclusion] uses exclusion background blending. *)

val bg_blend_hue : t
(** [bg_blend_hue] uses hue background blending. *)

val bg_blend_saturation : t
(** [bg_blend_saturation] uses saturation background blending. *)

val bg_blend_color : t
(** [bg_blend_color] uses color background blending. *)

val bg_blend_luminosity : t
(** [bg_blend_luminosity] uses luminosity background blending. *)

(** {2 Mask Clip}

    See {{:https://tailwindcss.com/docs/mask-clip}Mask Clip} in the Tailwind
    documentation. *)

val mask_clip_border : t
(** [mask_clip_border] sets [mask-clip: border-box]. *)

val mask_clip_padding : t
(** [mask_clip_padding] sets [mask-clip: padding-box]. *)

val mask_clip_content : t
(** [mask_clip_content] sets [mask-clip: content-box]. *)

val mask_clip_fill : t
(** [mask_clip_fill] sets [mask-clip: fill-box]. *)

val mask_clip_stroke : t
(** [mask_clip_stroke] sets [mask-clip: stroke-box]. *)

val mask_clip_view : t
(** [mask_clip_view] sets [mask-clip: view-box]. *)

val mask_no_clip : t
(** [mask_no_clip] sets [mask-clip: no-clip]. *)

(** {2 Mask Composite}

    See {{:https://tailwindcss.com/docs/mask-composite}Mask Composite} in the
    Tailwind documentation. *)

val mask_add : t
(** [mask_add] sets [mask-composite: add]. *)

val mask_subtract : t
(** [mask_subtract] sets [mask-composite: subtract]. *)

val mask_intersect : t
(** [mask_intersect] sets [mask-composite: intersect]. *)

val mask_exclude : t
(** [mask_exclude] sets [mask-composite: exclude]. *)

(** {2 Mask Image}

    See {{:https://tailwindcss.com/docs/mask-image}Mask Image} in the Tailwind
    documentation. *)

val mask_none : t
(** [mask_none] sets [mask-image: none]. *)

(** {2 Mask Mode}

    See {{:https://tailwindcss.com/docs/mask-mode}Mask Mode} in the Tailwind
    documentation. *)

val mask_alpha : t
(** [mask_alpha] sets [mask-mode: alpha]. *)

val mask_luminance : t
(** [mask_luminance] sets [mask-mode: luminance]. *)

val mask_match : t
(** [mask_match] sets [mask-mode: match-source]. *)

(** {2 Mask Origin}

    See {{:https://tailwindcss.com/docs/mask-origin}Mask Origin} in the Tailwind
    documentation. *)

val mask_origin_border : t
(** [mask_origin_border] sets [mask-origin: border-box]. *)

val mask_origin_padding : t
(** [mask_origin_padding] sets [mask-origin: padding-box]. *)

val mask_origin_content : t
(** [mask_origin_content] sets [mask-origin: content-box]. *)

val mask_origin_fill : t
(** [mask_origin_fill] sets [mask-origin: fill-box]. *)

val mask_origin_stroke : t
(** [mask_origin_stroke] sets [mask-origin: stroke-box]. *)

val mask_origin_view : t
(** [mask_origin_view] sets [mask-origin: view-box]. *)

(** {2 Mask Position}

    See {{:https://tailwindcss.com/docs/mask-position}Mask Position} in the
    Tailwind documentation. *)

val mask_center : t
(** [mask_center] sets [mask-position: center]. *)

val mask_top : t
(** [mask_top] sets [mask-position: center top]. *)

val mask_top_left : t
(** [mask_top_left] sets [mask-position: 0 0]. *)

val mask_top_right : t
(** [mask_top_right] sets [mask-position: 100% 0]. *)

val mask_bottom : t
(** [mask_bottom] sets [mask-position: center bottom]. *)

val mask_bottom_left : t
(** [mask_bottom_left] sets [mask-position: 0 100%]. *)

val mask_bottom_right : t
(** [mask_bottom_right] sets [mask-position: 100% 100%]. *)

val mask_left : t
(** [mask_left] sets [mask-position: 0]. *)

val mask_right : t
(** [mask_right] sets [mask-position: 100%]. *)

(** {2 Mask Repeat}

    See {{:https://tailwindcss.com/docs/mask-repeat}Mask Repeat} in the Tailwind
    documentation. *)

val mask_repeat : t
(** [mask_repeat] sets [mask-repeat: repeat]. *)

val mask_no_repeat : t
(** [mask_no_repeat] sets [mask-repeat: no-repeat]. *)

val mask_repeat_x : t
(** [mask_repeat_x] sets [mask-repeat: repeat-x]. *)

val mask_repeat_y : t
(** [mask_repeat_y] sets [mask-repeat: repeat-y]. *)

val mask_repeat_round : t
(** [mask_repeat_round] sets [mask-repeat: round]. *)

val mask_repeat_space : t
(** [mask_repeat_space] sets [mask-repeat: space]. *)

(** {2 Mask Size}

    See {{:https://tailwindcss.com/docs/mask-size}Mask Size} in the Tailwind
    documentation. *)

val mask_auto : t
(** [mask_auto] sets [mask-size: auto]. *)

val mask_cover : t
(** [mask_cover] sets [mask-size: cover]. *)

val mask_contain : t
(** [mask_contain] sets [mask-size: contain]. *)

(** {2 Mask Type}

    See {{:https://tailwindcss.com/docs/mask-type}Mask Type} in the Tailwind
    documentation. *)

val mask_type_alpha : t
(** [mask_type_alpha] sets [mask-type: alpha]. *)

val mask_type_luminance : t
(** [mask_type_luminance] sets [mask-type: luminance]. *)

(** {1 Filters} *)

(** {2 Filter}

    See {{:https://tailwindcss.com/docs/filter}Filter} in the Tailwind
    documentation. *)

val brightness : int -> t
(** [brightness n] sets brightness filter (0-200, where 100 is normal). *)

val contrast : int -> t
(** [contrast n] sets contrast filter (0-200, where 100 is normal). *)

val blur_none : t
(** [blur_none] applies no blur. *)

val blur_xs : t
(** [blur_xs] applies an extra small blur (2px). *)

val blur_sm : t
(** [blur_sm] applies a small blur (4px). *)

val blur : t
(** [blur] applies the default blur (8px). Same as {!blur_md}. *)

val blur_md : t
(** [blur_md] applies a medium blur (12px). *)

val blur_lg : t
(** [blur_lg] applies a large blur (16px). *)

val blur_xl : t
(** [blur_xl] applies an extra large blur (24px). *)

val blur_2xl : t
(** [blur_2xl] applies a 2x large blur (40px). *)

val blur_3xl : t
(** [blur_3xl] applies a 3x large blur (64px). *)

val grayscale : int -> t
(** [grayscale n] sets the grayscale filter (0-100). *)

val saturate : int -> t
(** [saturate n] sets the saturation filter (0-200, where 100 is normal). *)

val sepia : int -> t
(** [sepia n] sets the sepia filter (0-100). *)

val invert : int -> t
(** [invert n] sets the invert filter (0-100). *)

val hue_rotate : int -> t
(** [hue_rotate n] rotates the hue by n degrees. *)

(** {2 Backdrop Filter}

    See {{:https://tailwindcss.com/docs/backdrop-filter}Backdrop Filter} in the
    Tailwind documentation. *)

val backdrop_brightness : int -> t
(** [backdrop_brightness n] applies brightness filter to content behind element.
    Values: 0-200, where 100 is normal. Useful for frosted glass effects.

    Example:
    {[
    let frosted_overlay =
      to_classes
        [
          backdrop_brightness 75;
          backdrop_saturate 150;
          bg ~shade:100 white;
          opacity 30;
        ]
    ]} *)

val backdrop_contrast : int -> t
(** [backdrop_contrast n] sets backdrop contrast filter (0-200, where 100 is
    normal). *)

val backdrop_opacity : float -> t
(** [backdrop_opacity n] sets backdrop opacity filter (0-100). *)

val backdrop_saturate : int -> t
(** [backdrop_saturate n] sets backdrop saturation filter (0-200, where 100 is
    normal). *)

val backdrop_blur_none : t
(** [backdrop_blur_none] applies no backdrop blur. *)

val backdrop_blur_xs : t
(** [backdrop_blur_xs] applies an extra small backdrop blur (2px). *)

val backdrop_blur_sm : t
(** [backdrop_blur_sm] applies a small backdrop blur (4px). *)

val backdrop_blur : t
(** [backdrop_blur] applies the default backdrop blur (8px). Same as
    {!backdrop_blur_md}. *)

val backdrop_blur_md : t
(** [backdrop_blur_md] applies a medium backdrop blur (12px). *)

val backdrop_blur_lg : t
(** [backdrop_blur_lg] applies a large backdrop blur (16px). *)

val backdrop_blur_xl : t
(** [backdrop_blur_xl] applies an extra large backdrop blur (24px). *)

val backdrop_blur_2xl : t
(** [backdrop_blur_2xl] applies a 2x large backdrop blur (40px). *)

val backdrop_blur_3xl : t
(** [backdrop_blur_3xl] applies a 3x large backdrop blur (64px). *)

(** {1 Tables} *)

(** {2 Border Collapse}

    See {{:https://tailwindcss.com/docs/border-collapse}Border Collapse} in the
    Tailwind documentation. *)

val border_collapse : t
(** [border_collapse] collapses table borders. *)

val border_separate : t
(** [border_separate] separates table borders. *)

(** {2 Border Spacing}

    See {{:https://tailwindcss.com/docs/border-spacing}Border Spacing} in the
    Tailwind documentation. *)

val border_spacing : int -> t
(** [border_spacing n] sets border spacing using spacing scale. [n] is the
    spacing multiplier (e.g., 4 for border-spacing-4). *)

val border_spacing' : float -> t
(** [border_spacing' n] is {!border_spacing} for a half-step scale value (e.g.
    [border_spacing' 0.5] for [border-spacing-0.5]). *)

(** {2 Table Layout}

    See {{:https://tailwindcss.com/docs/table-layout}Table Layout} in the
    Tailwind documentation. *)

val table_auto : t
(** [table_auto] uses automatic table layout. *)

val table_fixed : t
(** [table_fixed] uses fixed table layout. *)

(** {2 Caption Side}

    See {{:https://tailwindcss.com/docs/caption-side}Caption Side} in the
    Tailwind documentation. *)

val caption_top : t
(** [caption_top] sets [caption-side: top]. *)

val caption_bottom : t
(** [caption_bottom] sets [caption-side: bottom]. *)

(** {1 Transitions & Animations} *)

(** {2 Transition Property}

    See {{:https://tailwindcss.com/docs/transition-property}Transition Property}
    in the Tailwind documentation. *)

val transition_none : t
(** [transition_none] enables no transition. *)

val transition : t
(** [transition] enables transitions for common properties (colors, opacity,
    shadow, transform). *)

val transition_all : t
(** [transition_all] transitions all properties. *)

val transition_colors : t
(** [transition_colors] smoothly animates color changes (background, text,
    border). Essential for hover effects to feel polished.

    Example:
    {[
    let button =
      to_classes [ bg blue; transition_colors; hover [ bg ~shade:700 blue ] ]
    ]}

    Duration is 150ms by default. *)

val transition_opacity : t
(** [transition_opacity] transitions opacity. *)

val transition_shadow : t
(** [transition_shadow] transitions box shadow. *)

val transition_transform : t
(** [transition_transform] transitions transform. *)

(** {2 Transition Behavior}

    See {{:https://tailwindcss.com/docs/transition-behavior}Transition Behavior}
    in the Tailwind documentation. *)

val transition_behavior_normal : t
(** [transition_behavior_normal] uses normal transition behavior (default). *)

val transition_behavior_allow_discrete : t
(** [transition_behavior_allow_discrete] allows discrete transitions where
    supported. Useful for toggling properties like visibility in a discrete
    manner. *)

(** {2 Transition Duration}

    See {{:https://tailwindcss.com/docs/transition-duration}Transition Duration}
    in the Tailwind documentation. *)

val duration : int -> t
(** [duration n] sets transition duration in milliseconds. *)

(** {2 Transition Timing Function}

    See
    {{:https://tailwindcss.com/docs/transition-timing-function}Transition Timing
     Function} in the Tailwind documentation. *)

val ease_linear : t
(** [ease_linear] uses a linear transition timing function. *)

val ease_in : t
(** [ease_in] uses an ease-in transition timing function. *)

val ease_out : t
(** [ease_out] uses an ease-out transition timing function. *)

val ease_in_out : t
(** [ease_in_out] uses an ease-in-out transition timing function. *)

(** {2 Transition Delay}

    See {{:https://tailwindcss.com/docs/transition-delay}Transition Delay} in
    the Tailwind documentation. *)

val delay : int -> t
(** [delay ms] sets transition/animation delay in milliseconds. *)

(** {1 Transforms} *)

(** {2 Backface Visibility}

    See {{:https://tailwindcss.com/docs/backface-visibility}Backface Visibility}
    in the Tailwind documentation. *)

val backface_visible : t
(** [backface_visible] shows the element's back face when rotated (default). *)

val backface_hidden : t
(** [backface_hidden] hides the element's back face when rotated. *)

(** {2 Perspective}

    See {{:https://tailwindcss.com/docs/perspective}Perspective} in the Tailwind
    documentation. *)

val perspective_none : t
(** [perspective_none] removes perspective ({i perspective: none}). *)

val perspective_dramatic : t
(** [perspective_dramatic] sets a short perspective distance for dramatic 3D
    effects. *)

val perspective_normal : t
(** [perspective_normal] sets a normal perspective distance. *)

(** {2 Perspective Origin}

    See {{:https://tailwindcss.com/docs/perspective-origin}Perspective Origin}
    in the Tailwind documentation. *)

val perspective_origin_center : t
(** [perspective_origin_center] sets perspective origin to center (default). *)

val perspective_origin_top : t
(** [perspective_origin_top] sets perspective origin to top, making 3D
    transforms appear from above. *)

val perspective_origin_bottom : t
(** [perspective_origin_bottom] sets perspective origin to bottom, making 3D
    transforms appear from below. *)

val perspective_origin_left : t
(** [perspective_origin_left] sets perspective origin to left side. *)

val perspective_origin_right : t
(** [perspective_origin_right] sets perspective origin to right side. *)

(** {2 Rotate}

    See {{:https://tailwindcss.com/docs/rotate}Rotate} in the Tailwind
    documentation. *)

val rotate : int -> t
(** [rotate n] sets rotate transformation (degrees). *)

(** {2 Scale}

    See {{:https://tailwindcss.com/docs/scale}Scale} in the Tailwind
    documentation. *)

val scale : int -> t
(** [scale n] resizes element by percentage (100 = normal size).

    Examples:
    - [scale 95]: Slightly smaller (95%)
    - [scale 100]: Normal size
    - [scale 105]: Slightly larger (105%) - nice for hover effects
    - [scale 150]: 1.5x larger

    Often combined with transition_transform for smooth scaling. *)

(** {2 Skew}

    See {{:https://tailwindcss.com/docs/skew}Skew} in the Tailwind
    documentation. *)

val skew_x : int -> t
(** [skew_x n] adds [skewX(n deg)] to the transform chain. *)

val skew_y : int -> t
(** [skew_y n] adds [skewY(n deg)] to the transform chain. *)

(** {2 Transform}

    See {{:https://tailwindcss.com/docs/transform}Transform} in the Tailwind
    documentation. *)

val transform : t
(** [transform] enables transform utilities. *)

val transform_none : t
(** [transform_none] disables transforms. *)

val transform_gpu : t
(** [transform_gpu] uses GPU acceleration for transforms. *)

(** {2 Transform Origin}

    See {{:https://tailwindcss.com/docs/transform-origin}Transform Origin} in
    the Tailwind documentation. *)

val origin_center : t
(** [origin_center] sets [transform-origin: center]. *)

val origin_top : t
(** [origin_top] sets [transform-origin: top]. *)

val origin_bottom : t
(** [origin_bottom] sets [transform-origin: bottom]. *)

val origin_left : t
(** [origin_left] sets [transform-origin: left]. *)

val origin_right : t
(** [origin_right] sets [transform-origin: right]. *)

val origin_top_left : t
(** [origin_top_left] sets [transform-origin: top left]. *)

val origin_top_right : t
(** [origin_top_right] sets [transform-origin: top right]. *)

val origin_bottom_left : t
(** [origin_bottom_left] sets [transform-origin: bottom left]. *)

val origin_bottom_right : t
(** [origin_bottom_right] sets [transform-origin: bottom right]. *)

(** {2 Transform Style}

    See {{:https://tailwindcss.com/docs/transform-style}Transform Style} in the
    Tailwind documentation. *)

(** {2 Translate}

    See {{:https://tailwindcss.com/docs/translate}Translate} in the Tailwind
    documentation. *)

val translate_x : int -> t
(** [translate_x n] sets horizontal translation. *)

val translate_x' : float -> t
(** [translate_x' n] is {!translate_x} for a half-step scale value (e.g.
    [translate_x' 0.5] for [translate-x-0.5]). *)

val translate_y : int -> t
(** [translate_y n] sets vertical translation. *)

val translate_y' : float -> t
(** [translate_y' n] is {!translate_y} for a half-step scale value. *)

val neg_translate_x_1_2 : t
(** [neg_translate_x_1_2] translates the element -50% horizontally (for
    centering). *)

val neg_translate_y_1_2 : t
(** [neg_translate_y_1_2] translates the element -50% vertically (for
    centering). *)

val rotate_x : int -> t
(** [rotate_x n] rotates element around X-axis by n degrees. Positive values
    tilt element away from viewer at top. *)

val rotate_y : int -> t
(** [rotate_y n] rotates element around Y-axis by n degrees. Positive values
    rotate element clockwise when viewed from above. *)

val rotate_z : int -> t
(** [rotate_z n] rotates element around Z-axis by n degrees. Equivalent to
    regular rotate, positive values rotate clockwise. *)

val translate_z : int -> t
(** [translate_z n] moves element along Z-axis (toward/away from viewer).
    Positive values move element closer, negative values move it away. *)

val translate_z' : float -> t
(** [translate_z' n] is {!translate_z} for a half-step scale value. *)

val scale_z : int -> t
(** [scale_z n] scales element along Z-axis for 3D effects. Requires
    transform-style: preserve-3d on parent. *)

val transform_style_3d : t
(** [transform_style_3d] preserves 3D positioning of child elements. Required
    for nested 3D transforms. *)

val transform_style_flat : t
(** [transform_style_flat] flattens child elements into the parent's plane
    (default). *)

(** {2 Container Query Utilities}

    Container queries allow elements to respond to their container's size rather
    than the viewport. Inspired by modern CSS capabilities. *)

val container : t
(** [container] is Tailwind's [.container]: [width: 100%], with a [max-width]
    equal to each breakpoint's width from that breakpoint up. *)

val at_container : t
(** [at_container] enables container queries based on inline-size (equivalent to
    [@container] in Tailwind v4). Sets [container-type: inline-size]. *)

val at_container_normal : t
(** [at_container_normal] disables container queries (equivalent to
    [@container-normal] in Tailwind v4). Sets [container-type: normal]. *)

val at_container_named : string -> t
(** [at_container_named name] is Tailwind's [@container/name]: a container named
    [name]. Sets [container-type: inline-size] and [container-name: name]. *)

val container_sm : t list -> t
(** [container_sm styles] applies [styles] when container is >=640px wide. *)

val container_md : t list -> t
(** [container_md styles] applies [styles] when container is >=768px wide. *)

val container_lg : t list -> t
(** [container_lg styles] applies [styles] when container is >=1024px wide. *)

val container_xl : t list -> t
(** [container_xl styles] applies [styles] when container is >=1280px wide. *)

val container_2xl : t list -> t
(** [container_2xl styles] applies [styles] when container is >=1536px wide. *)

val container_query : ?name:string -> int -> t list -> t
(** [container_query 500 styles] applies styles when container is >=500px.
    [container_query ~name:"sidebar" 500 styles] targets a named container. *)

val animate_none : t
(** [animate_none] applies no animation. *)

val animate_spin : t
(** [animate_spin] spins the element 360 degrees continuously. Perfect for
    loading spinners. *)

val animate_ping : t
(** [animate_ping] scales and fades out like a radar ping. Great for
    notification badges or attention-grabbing indicators. *)

val animate_pulse : t
(** [animate_pulse] gently fades in and out. Useful for skeleton screens or
    loading placeholders. *)

val animate_bounce : t
(** [animate_bounce] makes the element bounce up and down. Good for scroll
    indicators or playful UI elements. *)

(** {1 Forms}

    See the {{:https://github.com/tailwindlabs/tailwindcss-forms}Forms Plugin}.
*)

val form_input : t
(** [form_input] provides base styles for input elements; resets browser
    defaults and provides consistent styling across browsers. Use with input
    elements. *)

val form_textarea : t
(** [form_textarea] provides base styles for textarea elements; ensures
    consistent cross-browser appearance and behavior. *)

val form_select : t
(** [form_select] provides base styles for select dropdowns; normalizes
    appearance across browsers while maintaining native functionality. *)

val form_multiselect : t
(** [form_multiselect] provides base styles for multi-select lists ([select]
    with [multiple]); matches the input styling without the dropdown chevron. *)

val form_checkbox : t
(** [form_checkbox] provides base styles for checkbox inputs; enables custom
    styling while maintaining accessibility. *)

val form_radio : t
(** [form_radio] provides base styles for radio inputs; enables custom styling
    while maintaining accessibility. *)

(** {1 Interactivity & Scroll} *)

(** {2 Accent Color}

    See {{:https://tailwindcss.com/docs/accent-color}Accent Color} in the
    Tailwind documentation. *)

val accent : ?opacity:int -> ?shade:int -> color -> t
(** [accent color] sets the accent color for form controls like checkboxes and
    radio buttons. [shade] defaults to 500. {!val-opacity} sets the alpha
    modifier (0-100). *)

val accent_current : t
(** [accent_current] sets accent color to currentColor. *)

val accent_inherit : t
(** [accent_inherit] sets accent color to inherit. *)

(** {2 Caret Color}

    See {{:https://tailwindcss.com/docs/caret-color}Caret Color} in the Tailwind
    documentation. *)

val caret : ?opacity:int -> ?shade:int -> color -> t
(** [caret color] sets the caret color. [shade] defaults to 500. {!val-opacity}
    sets the alpha modifier (0-100). *)

val caret_current : t
(** [caret_current] sets caret color to currentColor. *)

val caret_inherit : t
(** [caret_inherit] sets caret color to inherit. *)

val caret_transparent : t
(** [caret_transparent] sets caret color to transparent. *)

(** {2 Color Scheme}

    See {{:https://tailwindcss.com/docs/color-scheme}Color Scheme} in the
    Tailwind documentation. *)

val scheme_normal : t
(** [scheme_normal] sets [color-scheme: normal]. *)

val scheme_light : t
(** [scheme_light] sets [color-scheme: light]. *)

val scheme_dark : t
(** [scheme_dark] sets [color-scheme: dark]. *)

val scheme_light_dark : t
(** [scheme_light_dark] sets [color-scheme: light dark]. *)

val scheme_only_light : t
(** [scheme_only_light] sets [color-scheme: only light]. *)

val scheme_only_dark : t
(** [scheme_only_dark] sets [color-scheme: only dark]. *)

(** {2 Cursor}

    See {{:https://tailwindcss.com/docs/cursor}Cursor} in the Tailwind
    documentation. *)

val cursor_auto : t
(** [cursor_auto] uses the automatic cursor. *)

val cursor_default : t
(** [cursor_default] uses the default cursor. *)

val cursor_pointer : t
(** [cursor_pointer] uses the pointer cursor. *)

val cursor_wait : t
(** [cursor_wait] uses the wait cursor. *)

val cursor_move : t
(** [cursor_move] uses the move cursor. *)

val cursor_not_allowed : t
(** [cursor_not_allowed] uses the not-allowed cursor. *)

(** {2 Field Sizing}

    See {{:https://tailwindcss.com/docs/field-sizing}Field Sizing} in the
    Tailwind documentation. *)

val field_sizing_content : t
(** [field_sizing_content] sets [field-sizing: content]. *)

val field_sizing_fixed : t
(** [field_sizing_fixed] sets [field-sizing: fixed]. *)

(** {2 User Select}

    See {{:https://tailwindcss.com/docs/user-select}User Select} in the Tailwind
    documentation. *)

val select_none : t
(** [select_none] disables text selection. *)

val select_text : t
(** [select_text] enables text selection. *)

val select_all : t
(** [select_all] selects all text on focus. *)

val select_auto : t
(** [select_auto] uses automatic text selection. *)

(** {2 Pointer Events}

    See {{:https://tailwindcss.com/docs/pointer-events}Pointer Events} in the
    Tailwind documentation. *)

val pointer_events_none : t
(** [pointer_events_none] disables pointer events. *)

val pointer_events_auto : t
(** [pointer_events_auto] enables pointer events. *)

(** {2 Scroll Snap Type}

    See {{:https://tailwindcss.com/docs/scroll-snap-type}Scroll Snap Type} in
    the Tailwind documentation. *)

val snap_none : t
(** [snap_none] disables scroll snapping. *)

val snap_x : t
(** [snap_x] enables horizontal scroll snapping for carousel-like interfaces.
    Must be used with snap_start/center/end on children.

    Example:
    {[
    let carousel = to_classes [ flex; overflow_x_auto; snap_x; snap_mandatory ]
    let slide = to_classes [ snap_center; flex_shrink_0; w_full ]
    ]} *)

val snap_y : t
(** [snap_y] enables vertical scroll snapping. Similar to {!val-snap_x} but for
    vertical scrolling. *)

val snap_both : t
(** [snap_both] enables both horizontal and vertical scroll snapping. *)

val snap_mandatory : t
(** [snap_mandatory] enforces mandatory scroll snapping. *)

val snap_proximity : t
(** [snap_proximity] enables proximity-based scroll snapping. *)

(** {2 Scroll Snap Align}

    See {{:https://tailwindcss.com/docs/scroll-snap-align}Scroll Snap Align} in
    the Tailwind documentation. *)

val snap_start : t
(** [snap_start] snaps to the start of the container. *)

val snap_end : t
(** [snap_end] snaps to the end of the container. *)

val snap_center : t
(** [snap_center] snaps to the center of the container. *)

val snap_align_none : t
(** [snap_align_none] disables snap alignment. *)

(** {2 Scroll Snap Stop}

    See {{:https://tailwindcss.com/docs/scroll-snap-stop}Scroll Snap Stop} in
    the Tailwind documentation. *)

val snap_normal : t
(** [snap_normal] uses normal snap stop behavior. *)

val snap_always : t
(** [snap_always] always stops at snap positions. *)

(** {2 Scroll Behavior}

    See {{:https://tailwindcss.com/docs/scroll-behavior}Scroll Behavior} in the
    Tailwind documentation. *)

val scroll_auto : t
(** [scroll_auto] uses auto scroll behavior. *)

val scroll_smooth : t
(** [scroll_smooth] uses smooth scroll behavior. *)

(** {2 Touch Action}

    See {{:https://tailwindcss.com/docs/touch-action}Touch Action} in the
    Tailwind documentation. *)

val touch_auto : t
(** [touch_auto] sets touch-action to auto. *)

val touch_none : t
(** [touch_none] disables touch gestures. *)

val touch_manipulation : t
(** [touch_manipulation] enables panning and pinch zoom gestures. *)

val touch_pan_x : t
(** [touch_pan_x] enables horizontal panning. *)

val touch_pan_y : t
(** [touch_pan_y] enables vertical panning. *)

val touch_pan_left : t
(** [touch_pan_left] enables left panning. *)

val touch_pan_right : t
(** [touch_pan_right] enables right panning. *)

val touch_pan_up : t
(** [touch_pan_up] enables upward panning. *)

val touch_pan_down : t
(** [touch_pan_down] enables downward panning. *)

val touch_pinch_zoom : t
(** [touch_pinch_zoom] enables pinch-to-zoom gesture. *)

(** {2 Divide}

    See {{:https://tailwindcss.com/docs/divide-width}Divide Width} in the
    Tailwind documentation. *)

val divide_x : int -> t
(** [divide_x n] sets the border width between horizontal children, in pixels:
    [divide_x 2] is [divide-x-2]. *)

val divide_y : int -> t
(** [divide_y n] sets the border width between vertical children. *)

val divide_x_length : Css.border_width -> t
(** [divide_x_length w] is {!val-divide_x} with an arbitrary width, as
    [divide-x-[3px]].

    @raise Invalid_argument
      if [w] is a keyword or a CSS function, which has no spelling inside a
      class name. *)

val divide_y_length : Css.border_width -> t
(** [divide_y_length w] is {!val-divide_y} with an arbitrary width.

    @raise Invalid_argument
      if [w] is a keyword or a CSS function, which has no spelling inside a
      class name. *)

val divide_x_reverse : t
(** [divide_x_reverse] reverses horizontal divide borders for RTL layouts. *)

val divide_y_reverse : t
(** [divide_y_reverse] reverses vertical divide borders. *)

val divide_color : ?opacity:int -> ?shade:int -> color -> t
(** [divide_color color] sets the colour of the dividing borders. [shade]
    defaults to 500; [opacity] is the alpha modifier (0-100). *)

val divide_transparent : t
(** [divide_transparent] makes the dividing borders transparent. *)

val divide_current : t
(** [divide_current] takes the dividing border colour from [currentColor]. *)

val divide_inherit : t
(** [divide_inherit] inherits the dividing border colour. *)

val divide_style : Css.border_style -> t
(** [divide_style s] sets the style of the dividing borders, as [divide-dashed].
*)

(** {2 Scroll Margin}

    See {{:https://tailwindcss.com/docs/scroll-margin}Scroll Margin} in the
    Tailwind documentation. *)

val scroll_m : int -> t
(** [scroll_m n] sets [scroll-margin] to [n] spacing units (negative allowed).
*)

val scroll_m' : float -> t
(** [scroll_m' n] is {!scroll_m} for a half-step scale value (e.g.
    [scroll_m' 0.5] for [scroll-m-0.5]). *)

val scroll_mx : int -> t
(** [scroll_mx n] sets [scroll-margin-inline] to [n] spacing units. *)

val scroll_mx' : float -> t
(** [scroll_mx' n] is {!scroll_mx} for a half-step scale value. *)

val scroll_my : int -> t
(** [scroll_my n] sets [scroll-margin-block] to [n] spacing units. *)

val scroll_my' : float -> t
(** [scroll_my' n] is {!scroll_my} for a half-step scale value. *)

val scroll_mt : int -> t
(** [scroll_mt n] sets [scroll-margin-top] to [n] spacing units. *)

val scroll_mt' : float -> t
(** [scroll_mt' n] is {!scroll_mt} for a half-step scale value. *)

val scroll_mr : int -> t
(** [scroll_mr n] sets [scroll-margin-right] to [n] spacing units. *)

val scroll_mr' : float -> t
(** [scroll_mr' n] is {!scroll_mr} for a half-step scale value. *)

val scroll_mb : int -> t
(** [scroll_mb n] sets [scroll-margin-bottom] to [n] spacing units. *)

val scroll_mb' : float -> t
(** [scroll_mb' n] is {!scroll_mb} for a half-step scale value. *)

val scroll_ml : int -> t
(** [scroll_ml n] sets [scroll-margin-left] to [n] spacing units. *)

val scroll_ml' : float -> t
(** [scroll_ml' n] is {!scroll_ml} for a half-step scale value. *)

val scroll_ms : int -> t
(** [scroll_ms n] sets [scroll-margin-inline-start] to [n] spacing units. *)

val scroll_ms' : float -> t
(** [scroll_ms' n] is {!scroll_ms} for a half-step scale value. *)

val scroll_me : int -> t
(** [scroll_me n] sets [scroll-margin-inline-end] to [n] spacing units. *)

val scroll_me' : float -> t
(** [scroll_me' n] is {!scroll_me} for a half-step scale value. *)

val scroll_mbs : int -> t
(** [scroll_mbs n] sets [scroll-margin-block-start] to [n] spacing units. *)

val scroll_mbs' : float -> t
(** [scroll_mbs' n] is {!scroll_mbs} for a half-step scale value. *)

val scroll_mbe : int -> t
(** [scroll_mbe n] sets [scroll-margin-block-end] to [n] spacing units. *)

val scroll_mbe' : float -> t
(** [scroll_mbe' n] is {!scroll_mbe} for a half-step scale value. *)

(** {2 Scroll Padding}

    See {{:https://tailwindcss.com/docs/scroll-padding}Scroll Padding} in the
    Tailwind documentation. *)

val scroll_p : int -> t
(** [scroll_p n] sets [scroll-padding] to [n] spacing units. *)

val scroll_p' : float -> t
(** [scroll_p' n] is {!scroll_p} for a half-step scale value. *)

val scroll_px : int -> t
(** [scroll_px n] sets [scroll-padding-inline] to [n] spacing units. *)

val scroll_px' : float -> t
(** [scroll_px' n] is {!scroll_px} for a half-step scale value. *)

val scroll_py : int -> t
(** [scroll_py n] sets [scroll-padding-block] to [n] spacing units. *)

val scroll_py' : float -> t
(** [scroll_py' n] is {!scroll_py} for a half-step scale value. *)

val scroll_pt : int -> t
(** [scroll_pt n] sets [scroll-padding-top] to [n] spacing units. *)

val scroll_pt' : float -> t
(** [scroll_pt' n] is {!scroll_pt} for a half-step scale value. *)

val scroll_pr : int -> t
(** [scroll_pr n] sets [scroll-padding-right] to [n] spacing units. *)

val scroll_pr' : float -> t
(** [scroll_pr' n] is {!scroll_pr} for a half-step scale value. *)

val scroll_pb : int -> t
(** [scroll_pb n] sets [scroll-padding-bottom] to [n] spacing units. *)

val scroll_pb' : float -> t
(** [scroll_pb' n] is {!scroll_pb} for a half-step scale value. *)

val scroll_pl : int -> t
(** [scroll_pl n] sets [scroll-padding-left] to [n] spacing units. *)

val scroll_pl' : float -> t
(** [scroll_pl' n] is {!scroll_pl} for a half-step scale value. *)

val scroll_ps : int -> t
(** [scroll_ps n] sets [scroll-padding-inline-start] to [n] spacing units. *)

val scroll_ps' : float -> t
(** [scroll_ps' n] is {!scroll_ps} for a half-step scale value. *)

val scroll_pe : int -> t
(** [scroll_pe n] sets [scroll-padding-inline-end] to [n] spacing units. *)

val scroll_pe' : float -> t
(** [scroll_pe' n] is {!scroll_pe} for a half-step scale value. *)

val scroll_pbs : int -> t
(** [scroll_pbs n] sets [scroll-padding-block-start] to [n] spacing units. *)

val scroll_pbs' : float -> t
(** [scroll_pbs' n] is {!scroll_pbs} for a half-step scale value. *)

val scroll_pbe : int -> t
(** [scroll_pbe n] sets [scroll-padding-block-end] to [n] spacing units. *)

val scroll_pbe' : float -> t
(** [scroll_pbe' n] is {!scroll_pbe} for a half-step scale value. *)

(** {2 Appearance}

    See {{:https://tailwindcss.com/docs/appearance}Appearance} in the Tailwind
    documentation. *)

val appearance_none : t
(** [appearance_none] removes default browser styling from form elements. *)

(** {2 Resize}

    See {{:https://tailwindcss.com/docs/resize}Resize} in the Tailwind
    documentation. *)

val resize_none : t
(** [resize_none] prevents textarea resizing. *)

val resize_y : t
(** [resize_y] allows vertical resizing only. *)

val resize_x : t
(** [resize_x] allows horizontal resizing only. *)

val resize : t
(** [resize] allows both horizontal and vertical resizing. *)

(** {2 Will Change}

    See {{:https://tailwindcss.com/docs/will-change}Will Change} in the Tailwind
    documentation. *)

val will_change_auto : t
(** [will_change_auto] sets will-change to auto. *)

val will_change_scroll : t
(** [will_change_scroll] optimizes for scroll position changes. *)

val will_change_contents : t
(** [will_change_contents] optimizes for content changes. *)

val will_change_transform : t
(** [will_change_transform] optimizes for transform changes. *)

(** {1 SVG} *)

(** {2 Fill}

    See {{:https://tailwindcss.com/docs/fill}Fill} in the Tailwind
    documentation. *)

(** Fill utilities are available in the Svg module. *)

(** {2 Stroke}

    See {{:https://tailwindcss.com/docs/stroke}Stroke} in the Tailwind
    documentation. *)

(** Stroke utilities are available in the Svg module. *)

(** {2 Stroke Width}

    See {{:https://tailwindcss.com/docs/stroke-width}Stroke Width} in the
    Tailwind documentation. *)

(** Stroke width utilities are available in the Svg module. *)

(** {1 Accessibility} *)

(** {2 Forced Color Adjust}

    See {{:https://tailwindcss.com/docs/forced-color-adjust}Forced Color Adjust}
    in the Tailwind documentation. *)

(** Accessibility utilities (e.g., sr-only) are available above. *)

val sr_only : t
(** [sr_only] Screen reader only; visually hides content while keeping it
    accessible. *)

val not_sr_only : t
(** [not_sr_only] reverses {!val-sr_only}: it makes screen-reader-only content
    visible again. *)

(** {1 Prose Typography}

    The prose classes provide beautiful typographic defaults for long-form
    content like articles, blog posts, or documentation. They automatically
    style headings, paragraphs, lists, code blocks, and more.

    See {{:https://tailwindcss.com/docs/typography-plugin}Typography Plugin} in
    the Tailwind documentation. *)

val prose : t
(** [prose] applies default prose styling for article-like content.
    Automatically styles h1-h6, p, ul, ol, blockquote, code, and more.

    Example:
    {[
    let article = to_classes [ prose; prose_lg; max_w_none ]
    ]} *)

val prose_sm : t
(** [prose_sm] applies small prose styling (0.875rem base font). *)

val prose_lg : t
(** [prose_lg] applies large prose styling (1.125rem base font). *)

val prose_xl : t
(** [prose_xl] applies extra large prose styling (1.25rem base font). *)

val prose_2xl : t
(** [prose_2xl] applies 2x large prose styling (1.5rem base font). *)

val prose_lead : t
(** [prose_lead] applies lead paragraph styling for prose. *)

val prose_gray : t
(** [prose_gray] uses the gray prose color theme. *)

val prose_slate : t
(** [prose_slate] uses the slate prose color theme. *)

val prose_zinc : t
(** [prose_zinc] uses the zinc prose color theme. *)

val prose_neutral : t
(** [prose_neutral] uses the neutral prose color theme. *)

val prose_stone : t
(** [prose_stone] uses the stone prose color theme. *)

val prose_invert : t
(** [prose_invert] remaps the prose palette to its inverted (dark) variant. *)

val prose_orange : t
(** [prose_orange] uses the orange accent (link) prose color theme. *)

(** {2 Prose markers}

    Convenience utilities to apply marker classes used by prose selectors. *)

val not_prose : t
(** [not_prose] marks a subtree to be excluded from prose styling. Alias of
    [Prose.not_prose]. *)

(** {1 Class Generation & Internals} *)

val to_classes : t list -> string
(** [to_classes styles] converts your style list to a CSS class string. This is
    the main function you'll use with HTML elements.

    Example:
    {[
    let button_styles = [ bg blue; text white; px 4; py 2 ]
    let button_class = to_classes button_styles
    ]} *)

val pp : t -> string
(** [pp style] is the class name of [style]. *)

val of_string : ?theme:Scheme.t -> string -> (t, [ `Msg of string ]) result
(** [of_string ?theme class_str] parses a Tailwind class string into a style.
    [theme] (default {!Scheme.default}) is consulted to validate custom tokens
    such as named colors and opacities defined in an [@theme] block.

    Example:
    {[
    let parsed = of_string "bg-blue-500"
    let spacing = of_string "p-4"
    let centered = of_string "text-center"
    let invalid = of_string "unknown-class"
    ]}

    The result is [Error (`Msg reason)] if [class_str] is not a known class. *)

val split_whitespace : string -> string list
(** [split_whitespace s] splits a [class] attribute into its class names on any
    HTML whitespace - space, tab, newline, carriage return or form feed - and
    drops empty runs. This is the split {!str} performs, exposed so that a
    consumer parsing each name itself, such as {!Tw_html}, agrees with it on
    what a class name is.

    Example:
    {[
    let names = split_whitespace "flex\n  items-center"
    ]} *)

val of_classes : ?theme:Scheme.t -> string -> t list * string list
(** [of_classes s] parses a whitespace-separated string of class names into the
    utilities it recognised and, in source order, the names it did not. It never
    raises.

    A name that is no utility may be a typo or a deliberate non-tw class - a
    framework hook, a JS selector, a third-party widget - and parsing cannot
    tell the two apart, so it reports both and leaves the judgement to the
    caller. The [Tw_html] and [Tw_dom] renderers pass such a name through to the
    rendered [class] attribute and report it the same way.

    Example:
    {[
    let styles, unknown = of_classes "flex my-app-header"
    ]} *)

val str : string -> t list
(** [str s] is the utilities of {!of_classes} [s], dropping the names it did not
    recognise. Use {!of_classes} to see them.

    Example:
    {[
    let classes = str "flex items-center gap-4 p-6 bg-white rounded-lg"
    ]} *)

(** {2 CSS Generation}

    This library generates Tailwind-like class names using [to_classes].

    {b Important}: Class tracking and CSS file generation should be handled by
    the library user. For example, the {!Tw_html} module collects all used Tw
    classes and generates the appropriate CSS file.

    For dynamic styles that change at runtime, use [to_inline_style] to generate
    CSS properties directly for the style attribute. *)

val to_inline_style : ?theme:Scheme.t -> t list -> string
(** [to_inline_style ?theme styles] is the value of an HTML [style] attribute
    that applies [styles].

    {b Note:} This generates {i only} the CSS properties for the given styles,
    without any Tailwind reset/prelude. The reset is only included in
    {!val-to_css} since it's meant for complete stylesheets, not individual
    elements.

    Perfect for tweaking individual HTML nodes with custom styles:
    {[
    let inline_styles =
      to_inline_style [ bg ~shade:100 blue; p 4; rounded_md; text white ]
    ]}

    {b When to use [to_inline_style] vs {!val-to_css}:}

    {b Use [to_inline_style] when:}
    - You need dynamic styles that change at runtime
    - You want to override specific styles on individual elements
    - You're working with existing HTML that you can't modify classes for
    - You need precise control over a single element's styling

    {b Use {!val-to_css} (preferred) when:}
    - You want to generate a stylesheet that can be cached and reused
    - You're building a full website with consistent styling
    - You want better performance (CSS classes are more efficient than inline
      styles)

    {b Performance considerations:} Inline styles are
    {i significantly less performant} for large-scale use compared to
    stylesheets because:
    - They increase HTML payload size (styles are repeated for each element)
    - They cannot be cached by the browser like external stylesheets
    - They have higher CSS specificity, making them harder to override
    - They don't benefit from CSS compression and minification

    Use [to_inline_style] sparingly for dynamic or element-specific styling
    only. *)

module Css = Css
(** CSS generation utilities

    The Css module provides lower-level CSS types and functions for working with
    stylesheets, rules, and properties. Most users will only need the high-level
    functions like {!val-to_css} and [stylesheet_to_string], but the Css module
    is exposed for advanced use cases requiring direct manipulation of CSS
    structures. *)

module Prose = Prose
(** Simple prose utilities

    Provides convenient access to prose variants:
    - Size variants: [Prose.sm], [Prose.lg], [Prose.xl], [Prose.xl2]
    - Color themes: [Prose.gray], [Prose.slate]

    Usage: [div ~tw:[prose; Prose.lg] [...]] *)

module Color = Color
(** Color conversion utilities for Tailwind v4 compatibility

    Provides OKLCH color space conversion and Tailwind v4 color values. *)

module Modifiers = Modifiers

module Variant_parse = Variant_parse
(** Reading a variant token into a typed modifier. *)

module Variant_order = Variant_order
(** The order Tailwind v4 gives variants in the cascade. *)

module Var = Var
(** CSS variable tracking and generation *)

val theme_token_rename : theme:Scheme.t -> (string -> string) option
(** [theme_token_rename ~theme] is the custom-property rename a [prefix(tw)]
    project needs when serialising its sheet, and [None] when the project asked
    for no prefix. Pass it to {!Css.to_string} as [?rename_custom_property]. *)

val property_fallbacks : Css.statement list -> Css.statement list
(** [property_fallbacks rules] is the [\@layer properties] block that gives the
    [\@property] rules among [rules] their initial values in a browser without
    [\@property], under the guard the generated sheet uses for its own: a
    non-inheriting property on every element, an inheriting one on the root,
    [initial] where a rule names no value, and the first rule of a name winning.
    It is empty when [rules] holds no [\@property]. *)

val to_css :
  ?theme:Scheme.t ->
  ?base:bool ->
  ?forms:bool ->
  ?layers:bool ->
  ?extra:(string * (int * int) * Css.statement list) list ->
  t list ->
  Css.t
(** [to_css ~theme ~base ~forms ~layers ~extra styles] is the stylesheet for
    [styles], with:
    - [theme] (defaults to {!Scheme.default}) supplies the theme values the
      utilities read.
    - [base] includes the Preflight base styles (defaults to [true]).
    - [forms] adds the forms plugin's base styles for native HTML form elements
      (defaults to [false]).
    - [layers] wraps the rules in Tailwind's cascade layers (defaults to
      [true]).
    - [extra] carries the rules a project's own [@utility] produced, each as
      [(class name, order, statements)], sorted into the utilities layer at that
      order.

    The generated CSS follows Tailwind's layering and ordering conventions:

    {b 1. Layer Order:}
    - {i base}: resets, preflight styles, and semantic element defaults
    - {i components}: component classes (e.g., container or plugin-provided)
    - {i utilities}: atomic utility classes (p-4, bg-red-500, etc.)

    {b 2. Utility Ordering (within utilities layer):} Utilities are sorted by
    category in the following order:
    - {i Layout}: position, display, float, clear, isolation, object-fit,
      overflow, overscroll
    - {i Flexbox & Grid}: flex properties, grid properties, gap, order,
      place-content/items/self
    - {i Spacing}: padding, margin, space-between
    - {i Sizing}: width, height, min/max dimensions
    - {i Typography}: font-family, font-size, font-weight, letter-spacing,
      line-height, text properties
    - {i Backgrounds}: background-color, background-image, gradients
    - {i Borders}: border-width, border-color, border-radius, border-style
    - {i Effects}: box-shadow, opacity, mix-blend-mode
    - {i Filters}: filter, backdrop-filter, blur, brightness, contrast
    - {i Tables}: border-collapse, border-spacing, table-layout
    - {i Transitions & Animation}: transition, duration, timing, delay,
      animation
    - {i Transforms}: scale, rotate, translate, skew
    - {i Interactivity}: cursor, user-select, resize, scroll-behavior
    - {i SVG}: fill, stroke
    - {i Accessibility}: sr-only, not-sr-only

    Within each category, utilities maintain a stable order. Variants (hover:,
    sm:, etc.) are applied with responsive breakpoints in ascending order (sm ->
    md -> lg -> xl -> 2xl) and state modifiers in Tailwind's predetermined
    priority order.

    Rendering choices such as variable inlining, minification, and optimization
    are handled by {!Css.to_string}.

    Use this to generate your main stylesheet for inclusion in HTML [<head>]. *)

val clip_polygon : (float * float) list -> t
(** [clip_polygon points] clips element to a polygon defined by percentage
    points.

    Example:
    {[
    let triangular_badge =
      to_classes
        [ clip_polygon [ (50., 0.); (0., 100.); (100., 100.) ]; bg red ]
    ]} *)

(** {1 Modifiers}
    Tailwind {e variants} like hover/focus, responsive breakpoints, dark mode,
    group/peer, and pseudo-elements.

    See
    {{:https://tailwindcss.com/docs/hover-focus-and-other-states}Hover, Focus,
     and Other States} in the Tailwind documentation.

    See {{:https://tailwindcss.com/docs/responsive-design}Responsive Design} in
    the Tailwind documentation.

    See {{:https://tailwindcss.com/docs/dark-mode}Dark Mode} in the Tailwind
    documentation. *)

(** {2 State Variants} *)

val hover : t list -> t
(** [hover styles] applies [styles] on :hover. *)

val focus : t list -> t
(** [focus styles] applies [styles] on :focus. *)

val active : t list -> t
(** [active styles] applies [styles] on :active. *)

val disabled : t list -> t
(** [disabled styles] applies [styles] on :disabled. *)

val focus_within : t list -> t
(** [focus_within styles] applies [styles] when any descendant has focus. *)

val focus_visible : t list -> t
(** [focus_visible styles] applies [styles] when focus is {i visible}. *)

(** {2 Group/Peer Variants} *)

val group : t
(** [group] marks an element as a group parent. *)

val peer : t
(** [peer] marks an element as a peer for sibling selectors. *)

val group_hover : t list -> t
(** [group_hover styles] applies [styles] when [.group]:hover matches. *)

val group_focus : t list -> t
(** [group_focus styles] applies [styles] when [.group]:focus matches. *)

val peer_hover : t list -> t
(** [peer_hover styles] applies [styles] when a preceding [.peer]:hover matches.
*)

val peer_focus : t list -> t
(** [peer_focus styles] applies [styles] when a preceding [.peer]:focus matches.
*)

val has : string -> t list -> t
(** [has selector styles] applies [styles] with [:has(selector)]. *)

val group_has : ?name:string -> string -> t list -> t
(** [group_has ?name selector styles] applies [styles] under
    [.group:has(selector)]. *)

val peer_has : ?name:string -> string -> t list -> t
(** [peer_has ?name selector styles] applies [styles] when a preceding
    [.peer:has(selector)]. *)

(** {2 Theme/Motion/Contrast} *)

val dark : t list -> t
(** [dark styles] applies [styles] when user prefers dark mode, or under the
    rules of {!Scheme.dark} when the theme the CSS is generated with redeclares
    the variant.

    See {{:https://tailwindcss.com/docs/dark-mode}Dark Mode} in the Tailwind
    documentation. *)

val motion_safe : t list -> t
(** [motion_safe styles] applies [styles] when reduced motion is not requested.
*)

val motion_reduce : t list -> t
(** [motion_reduce styles] applies [styles] when reduced motion is requested. *)

val contrast_more : t list -> t
(** [contrast_more styles] applies [styles] when higher contrast is preferred.
*)

val contrast_less : t list -> t
(** [contrast_less styles] applies [styles] when lower contrast is preferred. *)

val noscript : t list -> t
(** [noscript styles] applies [styles] when scripting is disabled
    ([\@media (scripting: none)]). *)

val starting : t list -> t
(** [starting styles] applies styles using [@starting-style]. *)

(** {2 Responsive Breakpoints}

    See {{:https://tailwindcss.com/docs/responsive-design}Responsive Design} in
    the Tailwind documentation. *)

val sm : t list -> t
(** [sm styles] applies [styles] at small breakpoint. *)

val md : t list -> t
(** [md styles] applies [styles] at medium breakpoint. *)

val lg : t list -> t
(** [lg styles] applies [styles] at large breakpoint. *)

val xl : t list -> t
(** [xl styles] applies [styles] at extra-large breakpoint. *)

val xl2 : t list -> t
(** [xl2 styles] applies [styles] at 2xl breakpoint. *)

(** {2 Pseudo-elements} *)

val before : t list -> t
(** [before styles] applies [styles] to ::before. Combine with {!val-content}
    utilities. *)

val after : t list -> t
(** [after styles] applies [styles] to ::after. Combine with {!val-content}
    utilities. *)

(** {2 ARIA Variants} *)

val aria_checked : t list -> t
(** [aria_checked styles] applies [styles] when aria-checked=true. *)

val aria_expanded : t list -> t
(** [aria_expanded styles] applies [styles] when aria-expanded=true. *)

val aria_selected : t list -> t
(** [aria_selected styles] applies [styles] when aria-selected=true. *)

val aria_disabled : t list -> t
(** [aria_disabled styles] applies [styles] when aria-disabled=true. *)

val aria_pressed : t list -> t
(** [aria_pressed styles] applies [styles] when aria-pressed=true. *)

(** {2 Data Attributes} *)

val data_state : string -> t -> t
(** [data_state value style] applies [style] when data-state=[value]. *)

val data_variant : string -> t -> t
(** [data_variant value style] applies [style] when data-variant=[value]. *)

val data_custom : string -> string -> t -> t
(** [data_custom key value style] applies [style] when data-[key]=[value]. *)

val data_active : t list -> t
(** [data_active styles] applies [styles] when data-active is present. *)

val data_inactive : t list -> t
(** [data_inactive styles] applies [styles] when data-inactive is present. *)

val peer_checked : t list -> t
(** [peer_checked styles] applies [styles] when a preceding [.peer]:checked. *)

(** {2 Prose Element Variants}

    These target specific HTML elements within prose content. Each variant wraps
    the utility in a descendant selector that targets the specified element(s),
    excluding elements inside [.not-prose].

    See {{:https://tailwindcss.com/docs/typography-plugin}Typography Plugin} in
    the Tailwind documentation. *)

val prose_headings : t list -> t
(** [prose_headings styles] applies [styles] to h1-h6, th within prose. *)

val prose_p : t list -> t
(** [prose_p styles] applies [styles] to p elements within prose. *)

val prose_a : t list -> t
(** [prose_a styles] applies [styles] to a elements within prose. *)

val prose_strong : t list -> t
(** [prose_strong styles] applies [styles] to strong elements within prose. *)

val prose_em : t list -> t
(** [prose_em styles] applies [styles] to em elements within prose. *)

val prose_code : t list -> t
(** [prose_code styles] applies [styles] to code elements within prose. *)

val prose_pre : t list -> t
(** [prose_pre styles] applies [styles] to pre elements within prose. *)

val prose_ol : t list -> t
(** [prose_ol styles] applies [styles] to ol elements within prose. *)

val prose_ul : t list -> t
(** [prose_ul styles] applies [styles] to ul elements within prose. *)

val prose_li : t list -> t
(** [prose_li styles] applies [styles] to li elements within prose. *)

val prose_blockquote : t list -> t
(** [prose_blockquote styles] applies [styles] to blockquote elements within
    prose. *)

val prose_h1 : t list -> t
(** [prose_h1 styles] applies [styles] to h1 elements within prose. *)

val prose_h2 : t list -> t
(** [prose_h2 styles] applies [styles] to h2 elements within prose. *)

val prose_h3 : t list -> t
(** [prose_h3 styles] applies [styles] to h3 elements within prose. *)

val prose_h4 : t list -> t
(** [prose_h4 styles] applies [styles] to h4 elements within prose. *)

val prose_h5 : t list -> t
(** [prose_h5 styles] applies [styles] to h5 elements within prose. *)

val prose_h6 : t list -> t
(** [prose_h6 styles] applies [styles] to h6 elements within prose. *)

val prose_dl : t list -> t
(** [prose_dl styles] applies [styles] to dl elements within prose. *)

val prose_dt : t list -> t
(** [prose_dt styles] applies [styles] to dt elements within prose. *)

val prose_dd : t list -> t
(** [prose_dd styles] applies [styles] to dd elements within prose. *)

val prose_table : t list -> t
(** [prose_table styles] applies [styles] to table elements within prose. *)

val prose_tr : t list -> t
(** [prose_tr styles] applies [styles] to tr elements within prose. *)

val prose_picture : t list -> t
(** [prose_picture styles] applies [styles] to picture elements within prose. *)

val prose_img : t list -> t
(** [prose_img styles] applies [styles] to img elements within prose. *)

val prose_video : t list -> t
(** [prose_video styles] applies [styles] to video elements within prose. *)

val prose_figure : t list -> t
(** [prose_figure styles] applies [styles] to figure elements within prose. *)

val prose_figcaption : t list -> t
(** [prose_figcaption styles] applies [styles] to figcaption elements within
    prose. *)

val prose_hr : t list -> t
(** [prose_hr styles] applies [styles] to hr elements within prose. *)

val prose_th : t list -> t
(** [prose_th styles] applies [styles] to th elements within prose. *)

val prose_td : t list -> t
(** [prose_td styles] applies [styles] to td elements within prose. *)

val prose_thead : t list -> t
(** [prose_thead styles] applies [styles] to thead elements within prose. *)

val prose_kbd : t list -> t
(** [prose_kbd styles] applies [styles] to kbd elements within prose. *)

module Style = Style
module Margin = Margin
module Padding = Padding
module Gap = Gap
module Flex = Flex
module Flex_props = Flex_props
module Flex_layout = Flex_layout
module Alignment = Alignment
module Borders = Borders
module Backgrounds = Backgrounds
module Gradients = Gradients
module Sizing = Sizing
module Layout = Layout
module Overflow = Overflow
module Typography = Typography
module Text_decoration = Text_decoration
module Letter_spacing = Letter_spacing
module Text_transform = Text_transform
module Font_smoothing = Font_smoothing
module Line_breaking = Line_breaking
module Text_overflow = Text_overflow
module Line_clamp = Line_clamp
module Vertical_align = Vertical_align
module Text_indent = Text_indent
module List_style = List_style
module Content = Content
module Font_stretch = Font_stretch
module Font_variant_numeric = Font_variant_numeric
module Grid = Grid
module Grid_item = Grid_item
module Grid_template = Grid_template
module Divide = Divide
module Effects = Effects
module Ring = Ring
module Blend = Blend
module Transforms = Transforms
module Interactivity = Interactivity
module Containers = Containers
module Filters = Filters
module Position = Position
module Animations = Animations
module Transitions = Transitions
module Forms = Forms
module Tables = Tables
module Svg = Svg
module Accessibility = Accessibility
module Output = Output
module Build = Build
module Theme = Theme
module Scheme = Scheme
module Utility = Utility
module Spacing = Spacing
module Box_sizing = Box_sizing
module Tab = Tab
module Scrollbar = Scrollbar
module Zoom = Zoom
module Columns = Columns
module Contain = Contain
module Field_sizing = Field_sizing
module Mask_gradient = Mask_gradient
module Masks = Masks
module Overflow_wrap = Overflow_wrap
module Overscroll = Overscroll
module Scroll = Scroll
module Text_shadow = Text_shadow
module Touch = Touch
module Arbitrary = Arbitrary
module Property = Property
module Parse = Parse
