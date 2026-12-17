# NOTE(experimental): experimental and not reliable. Depends on local data (tension f6/0x35e205,
# public, tall enough to scroll) and on fixed sleeps around a 500ms scroll animation.
# Revisit by seeding a fixture and polling instead of sleeping.

*** Settings ***
Documentation     Test scroll-to-top via the navbar tension title on tension page
Library           Browser

Suite Setup       Setup Browser And Page
Suite Teardown    Close Browser

*** Variables ***
${BASE_URL}       http://localhost:8001
${TENSION_PATH}   /tension/f6/0x35e205

*** Keywords ***
Setup Browser And Page
    New Browser    chromium    headless=True
    New Page       ${BASE_URL}${TENSION_PATH}

*** Test Cases ***
Navbar Tension Title Returns Page To Top
    [Documentation]    Verify clicking the navbar tension title scrolls page back to top
    # Wait for page to load
    Wait For Elements State    css=.tensionTitle    visible    timeout=5s

    # Scroll down 500px
    Evaluate JavaScript    ${None}    window.scrollTo(0, 500)
    Sleep    1s

    # Verify we scrolled down
    ${scroll_y}=    Evaluate JavaScript    ${None}    window.scrollY
    Should Be True    ${scroll_y} > 0    Page should have scrolled down

    # The navbar tension title shows once scrolled away from top; clicking it scrolls up
    Wait For Elements State    css=.navbar-tension-title .tension-title-text    visible
    Click    css=.navbar-tension-title .tension-title-text

    # Wait 1 second for scroll animation
    Sleep    1s

    # Verify page is back at top
    ${final_scroll}=    Evaluate JavaScript    ${None}    window.scrollY
    Should Be Equal As Numbers    ${final_scroll}    0    Page should be at top after clicking scroll button
