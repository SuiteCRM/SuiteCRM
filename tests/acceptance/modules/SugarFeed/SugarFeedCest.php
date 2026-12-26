<?php

use Step\Acceptance\Dashboard;

#[\AllowDynamicProperties]
class SugarFeedCest
{
    /**
     * @param AcceptanceTester $I
     * @param Dashboard $dashboard
     *
     * As an administrator I want the reply form of the activity stream to stay in place when I click reply again.
     */
    public function testScenarioClickReplyRepeatedly(
        AcceptanceTester $I,
        Dashboard $dashboard
    ) {
        $I->wantTo('Click reply on an activity stream entry more than once');

        $message = uniqid('Activity stream ');

        $I->loginAsAdmin();
        $I->visitPage('Home', 'index');
        $dashboard->waitForDashboardVisible();

        $I->waitForElementVisible('form[id^="form_"] input[name="text"]');
        $I->fillField('form[id^="form_"] input[name="text"]', $message);
        $I->click('form[id^="form_"] input[type="submit"]');
        $I->waitForText($message, 10, '.sugarFeedDashlet');

        $I->visitPage('Home', 'index');
        $I->waitForText($message, 10, '.sugarFeedDashlet');

        $I->click('Reply', '.sugarFeedDashlet');
        $I->waitForElementVisible('form[name^="SugarFeedReplyForm_"] input[name="text"]');
        $I->click('Reply', '.sugarFeedDashlet');
        $I->click('Reply', '.sugarFeedDashlet');

        $I->dontSeeElementInDOM('.sugarFeedDashlet blockquote:empty');
    }
}
